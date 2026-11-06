#
# Licensed to the Apache Software Foundation (ASF) under one
# or more contributor license agreements. See the NOTICE file
# distributed with this work for additional information
# regarding copyright ownership. The ASF licenses this file
# to you under the Apache License, Version 2.0 (the
# "License"); you may not use this file except in compliance
# with the License. You may obtain a copy of the License at
#
#   http://www.apache.org/licenses/LICENSE-2.0
#
# Unless required by applicable law or agreed to in writing,
# software distributed under the License is distributed on an
# "AS IS" BASIS, WITHOUT WARRANTIES OR CONDITIONS OF ANY
# KIND, either express or implied. See the License for the
# specific language governing permissions and limitations
# under the License.
#
# A generated send_ method writes the message header into the transport's
# buffer before it serializes the arguments. When an argument fails to
# serialize, the header is already buffered; without a reset the next call
# would flush it in front of its own message.
#

import importlib
import io
import os
import struct
import subprocess
import sys
import tempfile
import unittest

TEST_DIR = os.path.dirname(os.path.dirname(os.path.realpath(__file__)))
sys.path.insert(0, TEST_DIR)

import _import_local_thrift  # noqa: E402,F401
from test_keyword_escape import find_thrift  # noqa: E402
from thrift.protocol import TBinaryProtocol, TCompactProtocol, THeaderProtocol, TJSONProtocol, TMultiplexedProtocol  # noqa: E402
from thrift.transport import THeaderTransport, THttpClient, TTransport, TZlibTransport  # noqa: E402


class SendResetTest(unittest.TestCase):

    @classmethod
    def setUpClass(cls):
        thrift_bin = find_thrift()
        if not thrift_bin:
            raise unittest.SkipTest("thrift compiler not found")
        cls.tmpdir = tempfile.TemporaryDirectory()
        result = subprocess.run(
            [thrift_bin, '-gen', 'py', '-out', cls.tmpdir.name,
             os.path.join(os.path.dirname(__file__), 'Thrift616.thrift')],
            capture_output=True, text=True)
        if result.returncode != 0:
            raise AssertionError("thrift compiler failed: " + result.stderr)
        sys.path.insert(0, cls.tmpdir.name)
        cls.calc = importlib.import_module('thrift616.Calc')

    @classmethod
    def tearDownClass(cls):
        sys.path.remove(cls.tmpdir.name)
        for name in list(sys.modules):
            if name == 'thrift616' or name.startswith('thrift616.'):
                del sys.modules[name]
        cls.tmpdir.cleanup()

    def assert_one_call(self, data, name, seqid, expected_args):
        """data must hold exactly one well-formed CALL, nothing before or after."""
        trans = TTransport.TMemoryBuffer(data)
        iprot = TBinaryProtocol.TBinaryProtocol(trans)
        got_name, mtype, got_seqid = iprot.readMessageBegin()
        self.assertEqual((got_name, mtype, got_seqid),
                         (name, 1, seqid))
        args = getattr(self.calc, name + '_args')()
        args.read(iprot)
        iprot.readMessageEnd()
        self.assertEqual(args.a, expected_args[0])
        self.assertEqual(trans._buffer.read(), b'')

    def check(self, make_transport, extract):
        mem = TTransport.TMemoryBuffer()
        trans = make_transport(mem)
        client = self.calc.Client(TBinaryProtocol.TBinaryProtocol(trans))
        with self.assertRaises(struct.error):
            client.send_add("x", 1)
        client.send_add(1, 2)
        self.assert_one_call(extract(mem.getvalue()), 'add', 0, (1, 2))

    def test_buffered(self):
        self.check(TTransport.TBufferedTransport, lambda b: b)

    def test_framed(self):
        # skip the 4-byte frame length; exactly one frame must be present
        def extract(b):
            (size,) = struct.unpack('!i', b[:4])
            self.assertEqual(len(b), 4 + size)
            return b[4:]
        self.check(TTransport.TFramedTransport, extract)

    def test_protocol_state(self):
        # Compact and JSON track the nesting of what they write, so the protocol
        # object has to start over too, not only the transport's buffer.
        def multiplexed(trans):
            return TMultiplexedProtocol.TMultiplexedProtocol(TCompactProtocol.TCompactProtocol(trans), 'Calc')

        def header(trans):
            return THeaderProtocol.THeaderProtocol(
                trans, None, THeaderTransport.THeaderSubprotocolID.COMPACT)

        def sent(make_protocol, fail_first):
            mem = TTransport.TMemoryBuffer()
            client = self.calc.Client(make_protocol(TTransport.TBufferedTransport(mem)))
            if fail_first:
                with self.assertRaises((TypeError, ValueError)):
                    client.send_add("x", 1)
            client.send_add(1, 2)
            return mem.getvalue()

        for make_protocol in (TCompactProtocol.TCompactProtocol, TJSONProtocol.TJSONProtocol,
                              multiplexed, header):
            with self.subTest(make_protocol.__name__):
                self.assertEqual(sent(make_protocol, True), sent(make_protocol, False))

    def test_memory_buffer_keeps_earlier_messages(self):
        # What TMemoryBuffer holds counts as sent, so it is left alone.
        trans = TTransport.TMemoryBuffer()
        client = self.calc.Client(TBinaryProtocol.TBinaryProtocol(trans))
        client.send_add(1, 2)
        first = trans.getvalue()
        with self.assertRaises(struct.error):
            client.send_add("x", 1)
        self.assertTrue(trans.getvalue().startswith(first))

    def test_transports_that_buffer_until_flush(self):
        # Only the buffer matters here, so nothing is flushed or connected.
        cases = [
            (THttpClient.THttpClient('http://localhost/'), '_THttpClient__wbuf'),
            (TZlibTransport.TZlibTransport(TTransport.TMemoryBuffer()), '_TZlibTransport__wbuf'),
            (THeaderTransport.THeaderTransport(TTransport.TMemoryBuffer(), None), '_write_buffer'),
        ]
        for trans, attr in cases:
            with self.subTest(type(trans).__name__):
                client = self.calc.Client(TBinaryProtocol.TBinaryProtocol(trans))
                with self.assertRaises(struct.error):
                    client.send_add("x", 1)
                self.assertEqual(getattr(trans, attr).getvalue(), b'')

    def test_oneway(self):
        mem = TTransport.TMemoryBuffer()
        trans = TTransport.TBufferedTransport(mem)
        client = self.calc.Client(TBinaryProtocol.TBinaryProtocol(trans))
        with self.assertRaises(struct.error):
            client.send_ping("x")
        client.send_ping(7)
        trans.flush()
        trans2 = TTransport.TMemoryBuffer(mem.getvalue())
        iprot = TBinaryProtocol.TBinaryProtocol(trans2)
        name, mtype, seqid = iprot.readMessageBegin()
        self.assertEqual((name, seqid), ('ping', 0))
        args = self.calc.ping_args()
        args.read(iprot)
        iprot.readMessageEnd()
        self.assertEqual(args.a, 7)
        self.assertEqual(trans2._buffer.read(), b'')

    def test_reset_failure_preserves_send_error(self):
        class FailingResetTransport(TTransport.TBufferedTransport):
            def reset(self):
                raise OSError("reset failed")

        trans = FailingResetTransport(TTransport.TMemoryBuffer())
        client = self.calc.Client(TBinaryProtocol.TBinaryProtocol(trans))
        with self.assertLogs(level='ERROR'):
            with self.assertRaises(struct.error):
                client.send_add("x", 1)

    def test_transport_without_reset(self):
        # a transport that cannot reset must still surface the original error
        trans = TTransport.TFileObjectTransport(io.BytesIO())
        self.assertFalse(hasattr(trans, 'reset'))
        client = self.calc.Client(TBinaryProtocol.TBinaryProtocol(trans))
        with self.assertRaises(struct.error):
            client.send_add("x", 1)


if __name__ == '__main__':
    unittest.main()
