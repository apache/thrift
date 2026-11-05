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
# THttpClient keeps the HTTP connection open between flush() calls, so a
# server that supports keep-alive sees one TCP connection for many calls.
#

import os
import sys
import threading
import time
import unittest
from unittest.mock import patch
from http.server import BaseHTTPRequestHandler, HTTPServer

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))

import _import_local_thrift  # noqa
from thrift.transport import THttpClient  # noqa


class Handler(BaseHTTPRequestHandler):
    protocol_version = 'HTTP/1.1'

    def do_POST(self):
        self.rfile.read(int(self.headers['Content-Length']))
        self.server.requests += 1
        if self.server.drop_instead_of_reply:
            self.close_connection = True
            return
        # Read the switches first: once the client has the reply, the test
        # changes them for the next call.
        truncate = self.server.truncate_reply
        drop = self.server.drop_after_reply or truncate
        time.sleep(self.server.reply_delay)
        body = b'reply'
        self.send_response(200)
        self.send_header('Content-Length', str(len(body) + truncate))
        if self.server.close_after_reply:
            self.send_header('Connection', 'close')
        self.end_headers()
        self.wfile.write(body)
        if drop:
            self.close_connection = True

    def log_message(self, *args):
        pass


class CountingServer(HTTPServer):
    close_after_reply = False
    drop_after_reply = False
    drop_instead_of_reply = False
    truncate_reply = False
    reply_delay = 0
    connections = 0
    requests = 0

    def __init__(self, *args):
        HTTPServer.__init__(self, *args)
        self.dropped = threading.Event()

    def get_request(self):
        request = HTTPServer.get_request(self)
        self.connections += 1
        return request

    def shutdown_request(self, request):
        HTTPServer.shutdown_request(self, request)
        self.dropped.set()


class THttpClientKeepAliveTest(unittest.TestCase):
    def setUp(self):
        self.server = CountingServer(('127.0.0.1', 0), Handler)
        self.thread = threading.Thread(target=self.server.serve_forever)
        self.thread.daemon = True
        self.thread.start()
        self.client = THttpClient.THttpClient(
            'http://127.0.0.1:%d/' % self.server.server_port)
        self.client.open()

    def tearDown(self):
        self.client.close()
        self.server.shutdown()
        self.server.server_close()
        self.thread.join()

    def call(self, payload=b'ping', read=True):
        self.client.write(payload)
        self.client.flush()
        return self.client.read(5) if read else None

    def test_connection_is_reused(self):
        for _ in range(3):
            self.assertEqual(b'reply', self.call())
        self.assertEqual(1, self.server.connections)

    def test_reconnects_if_idle_socket_probe_fails(self):
        self.assertEqual(b'reply', self.call())
        with patch('selectors.DefaultSelector', side_effect=OSError):
            self.assertEqual(b'reply', self.call())
        self.assertEqual(2, self.server.connections)
        self.assertEqual(2, self.server.requests)

    def test_unread_response_is_drained(self):
        # The reply of the first call is never read; the second call must
        # still work on the same connection.
        self.call(read=False)
        self.assertEqual(b'reply', self.call())
        self.assertEqual(1, self.server.connections)

    def test_reconnects_after_connection_close(self):
        self.server.close_after_reply = True
        self.assertEqual(b'reply', self.call())
        self.assertEqual(b'reply', self.call())
        self.assertEqual(2, self.server.connections)

    def test_reconnects_after_the_server_dropped_the_idle_connection(self):
        # Servers close idle keep-alive connections without telling the client.
        self.server.drop_after_reply = True
        self.assertEqual(b'reply', self.call())
        self.assertTrue(self.server.dropped.wait(5))
        self.assertEqual(b'reply', self.call())
        self.assertEqual(2, self.server.connections)
        self.assertEqual(2, self.server.requests)

    def test_recovers_after_a_failed_call(self):
        # The server closes the connection instead of replying. The call is
        # not retried, because the server may have processed it. The next call
        # uses a new connection.
        self.server.drop_instead_of_reply = True
        with self.assertRaises(ConnectionError):
            self.call()
        self.assertEqual(1, self.server.requests)
        # The failed call closed the connection; closing it again is harmless.
        self.assertFalse(self.client.isOpen())
        self.client.close()
        self.server.drop_instead_of_reply = False
        self.assertEqual(b'reply', self.call())
        self.assertEqual(2, self.server.connections)

    def test_timeout_applies_to_a_reused_connection(self):
        self.assertEqual(b'reply', self.call())
        self.server.reply_delay = 2
        self.client.setTimeout(100)
        with self.assertRaises(TimeoutError):
            self.call()
        self.assertEqual(1, self.server.connections)

    def test_reconnects_when_the_previous_response_is_incomplete(self):
        self.server.truncate_reply = True
        self.call(read=False)
        self.server.truncate_reply = False
        self.assertEqual(b'reply', self.call())
        self.assertEqual(2, self.server.connections)

    def test_flush_opens_a_closed_client(self):
        self.client.close()
        self.assertEqual(b'reply', self.call())
        self.assertTrue(self.client.isOpen())


if __name__ == '__main__':
    unittest.main()
