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
# A handler may raise an exception that derives from BaseException but not
# from Exception, as gevent's and eventlet's Timeout and asyncio's
# CancelledError do. The generated processor answers only an Exception with an
# INTERNAL_ERROR reply, so such an exception reaches the server. The servers
# end only that call: they close its connection and serve the next client.
# SystemExit, KeyboardInterrupt, GeneratorExit and greenlet's GreenletExit
# still end serve().
#

import os
import socket
import sys
import threading
import time
import types
import unittest
from unittest import mock

gen_path = os.path.join(os.path.dirname(os.path.dirname(os.path.abspath(__file__))), "gen-py")
sys.path.append(gen_path)
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))

import _import_local_thrift  # noqa
from TestServer import TestServer  # noqa
from thrift.protocol import TBinaryProtocol  # noqa
from thrift.server import THttpServer, TNonblockingServer, TProcessPoolServer, TServer  # noqa
from thrift.transport import THttpClient, TSocket, TTransport  # noqa

TIMEOUT = 2.0


class HandlerBaseError(BaseException):
    """Derives from BaseException alone, as gevent's Timeout does."""


class Handler(object):
    def __init__(self, error):
        self.error = error
        self.calls = 0

    def add_and_get_msg(self, msg):
        self.calls += 1
        if msg == 'raise':
            raise self.error
        return msg


def free_port():
    sock = socket.socket()
    sock.bind(('127.0.0.1', 0))
    port = sock.getsockname()[1]
    sock.close()
    return port


def fake_greenlet_module():
    """A stand-in for the greenlet module, with its GreenletExit."""
    module = types.ModuleType('greenlet')

    class GreenletExit(BaseException):
        pass

    module.GreenletExit = GreenletExit
    return module


class ServerTest(unittest.TestCase):
    """Runs a server in a thread and calls it as a client would."""

    def setUp(self):
        self.port = free_port()
        self.ended = []
        self.thread = None
        self.stop = None

    def tearDown(self):
        if self.stop:
            self.stop()
            self.thread.join(TIMEOUT)

    def start(self, server, stop):
        self.stop = stop

        def serve():
            try:
                server.serve()
            except BaseException as e:  # what ended serve()
                self.ended.append(e)

        self.thread = threading.Thread(target=serve, daemon=True)
        self.thread.start()
        deadline = time.monotonic() + TIMEOUT
        while True:
            try:
                socket.create_connection(('127.0.0.1', self.port), timeout=0.2).close()
                return
            except OSError:
                if time.monotonic() > deadline:
                    self.fail('the server does not listen')
                time.sleep(0.02)

    def call(self, msg, framed=False, http=False):
        if http:
            trans = THttpClient.THttpClient('http://127.0.0.1:%d/' % self.port)
            trans.setTimeout(TIMEOUT * 1000)
        else:
            sock = TSocket.TSocket('127.0.0.1', self.port)
            sock.setTimeout(TIMEOUT * 1000)
            if framed:
                trans = TTransport.TFramedTransport(sock)
            else:
                trans = TTransport.TBufferedTransport(sock)
        client = TestServer.Client(TBinaryProtocol.TBinaryProtocol(trans))
        trans.open()
        try:
            return client.add_and_get_msg(msg)
        finally:
            trans.close()

    def assertServesNextClient(self, handler, **kwargs):
        start = time.monotonic()
        with self.assertRaises(Exception):
            self.call('raise', **kwargs)
        self.assertLess(time.monotonic() - start, TIMEOUT,
                        'the server closes the connection of the call')
        self.assertEqual(self.call('next', **kwargs), 'next')
        self.assertEqual(handler.calls, 2)
        self.assertEqual(self.ended, [])
        self.assertTrue(self.thread.is_alive())

    def socket_server(self, server_class, handler, **kwargs):
        processor = TestServer.Processor(handler)
        server = server_class(processor, TSocket.TServerSocket('127.0.0.1', self.port),
                              TTransport.TBufferedTransportFactory(),
                              TBinaryProtocol.TBinaryProtocolFactory(), **kwargs)
        if server_class is TServer.TSimpleServer:
            self.start(server, lambda: self.end_simple_server(server))
        else:
            # Their accept loops log and retry any error, so they are left
            # waiting in accept(), in daemon threads.
            self.start(server, None)
        return server

    def end_simple_server(self, server):
        server.serverTransport.close()
        try:  # wakes up the accept() that still waits on the closed socket
            socket.create_connection(('127.0.0.1', self.port), timeout=0.2).close()
        except OSError:
            pass

    def test_simple_server(self):
        handler = Handler(HandlerBaseError('raised by the handler'))
        self.socket_server(TServer.TSimpleServer, handler)
        self.assertServesNextClient(handler)

    def test_threaded_server(self):
        handler = Handler(HandlerBaseError('raised by the handler'))
        self.socket_server(TServer.TThreadedServer, handler, daemon=True)
        self.assertServesNextClient(handler)

    def test_thread_pool_server(self):
        handler = Handler(HandlerBaseError('raised by the handler'))
        processor = TestServer.Processor(handler)
        server = TServer.TThreadPoolServer(processor, TSocket.TServerSocket('127.0.0.1', self.port),
                                           TTransport.TBufferedTransportFactory(),
                                           TBinaryProtocol.TBinaryProtocolFactory(), daemon=True)
        server.setNumThreads(1)
        self.start(server, None)
        self.assertServesNextClient(handler)

    def test_nonblocking_server(self):
        handler = Handler(HandlerBaseError('raised by the handler'))
        server = TNonblockingServer.TNonblockingServer(
            TestServer.Processor(handler), TSocket.TServerSocket('127.0.0.1', self.port), threads=1)

        def stop():
            server.stop()
            server.close()

        self.start(server, stop)
        self.assertServesNextClient(handler, framed=True)

    def test_http_server(self):
        handler = Handler(HandlerBaseError('raised by the handler'))
        server = THttpServer.THttpServer(TestServer.Processor(handler), ('127.0.0.1', self.port),
                                         TBinaryProtocol.TBinaryProtocolFactory())
        self.start(server, server.shutdown)
        self.assertServesNextClient(handler, http=True)

    def assertEndsServe(self, error):
        self.socket_server(TServer.TSimpleServer, Handler(error))
        with self.assertRaises(Exception):
            self.call('raise')
        self.thread.join(TIMEOUT)
        self.assertFalse(self.thread.is_alive())
        self.assertEqual(self.ended, [error])

    def test_simple_server_still_ends_on_system_exit(self):
        self.assertEndsServe(SystemExit(3))

    def test_simple_server_still_ends_on_keyboard_interrupt(self):
        self.assertEndsServe(KeyboardInterrupt())

    def test_simple_server_still_ends_on_greenlet_exit(self):
        greenlet = fake_greenlet_module()
        with mock.patch.dict(sys.modules, {'greenlet': greenlet}):
            self.assertEndsServe(greenlet.GreenletExit())


class FakeTransport(object):
    def __init__(self):
        self.closed = False

    def close(self):
        self.closed = True


class FakeServerTransport(object):
    """Hands out the given clients, then fails the next accept."""

    def __init__(self, clients):
        self.clients = list(clients)

    def listen(self):
        pass

    def accept(self):
        if not self.clients:
            raise RuntimeError('no more clients')
        return self.clients.pop(0)


class RaisingProcessor(object):
    def __init__(self, error):
        self.error = error

    def process(self, iprot, oprot):
        raise self.error


class ChildExit(BaseException):
    """Stands for os._exit in a forked child."""


class ProcessServerTest(unittest.TestCase):
    """The per-client code of the servers that fork, run in this process."""

    def test_process_pool_server_closes_the_connection(self):
        server = TProcessPoolServer.TProcessPoolServer(
            RaisingProcessor(HandlerBaseError('raised by the handler')), None)
        client = FakeTransport()
        server.serveClient(client)
        self.assertTrue(client.closed)

    def test_process_pool_server_still_ends_on_exit(self):
        server = TProcessPoolServer.TProcessPoolServer(RaisingProcessor(SystemExit(3)), None)
        with self.assertRaises(SystemExit):
            server.serveClient(FakeTransport())

    @unittest.skipUnless(hasattr(os, 'fork'), 'TForkingServer needs os.fork')
    def test_forking_server_child_exits_after_the_call(self):
        client = FakeTransport()
        server = TServer.TForkingServer(RaisingProcessor(HandlerBaseError('raised by the handler')),
                                        FakeServerTransport([client]))

        def exit_child(code):
            raise ChildExit(code)

        with mock.patch.object(TServer.os, 'fork', return_value=0), \
                mock.patch.object(TServer.os, '_exit', side_effect=exit_child):
            with self.assertRaises(ChildExit) as caught:
                server.serve()
        self.assertEqual(caught.exception.args, (1,))
        self.assertTrue(client.closed)


if __name__ == '__main__':
    unittest.main()
