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

import inspect
import logging
import time
import os
import platform
import socket
import ssl
import sys
import tempfile
import threading
import unittest
import warnings
from contextlib import contextmanager

import _import_local_thrift  # noqa

SCRIPT_DIR = os.path.realpath(os.path.dirname(__file__))
ROOT_DIR = os.path.dirname(os.path.dirname(os.path.dirname(SCRIPT_DIR)))
SERVER_PEM = os.path.join(ROOT_DIR, 'test', 'keys', 'server.pem')
SERVER_CERT = os.path.join(ROOT_DIR, 'test', 'keys', 'server.crt')
SERVER_KEY = os.path.join(ROOT_DIR, 'test', 'keys', 'server.key')
CLIENT_CERT_NO_IP = os.path.join(ROOT_DIR, 'test', 'keys', 'client.crt')
CLIENT_KEY_NO_IP = os.path.join(ROOT_DIR, 'test', 'keys', 'client.key')
CLIENT_CERT = os.path.join(ROOT_DIR, 'test', 'keys', 'client_v3.crt')
CLIENT_KEY = os.path.join(ROOT_DIR, 'test', 'keys', 'client_v3.key')
CLIENT_CA = os.path.join(ROOT_DIR, 'test', 'keys', 'CA.pem')

TEST_CIPHERS = 'DES-CBC3-SHA:ECDHE-RSA-AES128-GCM-SHA256'


class ServerAcceptor(threading.Thread):
    def __init__(self, server, expect_failure=False):
        super(ServerAcceptor, self).__init__()
        self.daemon = True
        self._server = server
        self._listening = threading.Event()
        self._port = None
        self._port_bound = threading.Event()
        self._client = None
        self._client_accepted = threading.Event()
        self._expect_failure = expect_failure
        frame = inspect.stack(3)[2]
        self.name = frame[3]
        del frame

    def run(self):
        self._server.listen()
        self._listening.set()

        try:
            address = self._server.handle.getsockname()
            if len(address) > 1:
                # AF_INET addresses are 2-tuples (host, port) and AF_INET6 are
                # 4-tuples (host, port, ...), but in each case port is in the second slot.
                self._port = address[1]
        finally:
            self._port_bound.set()

        try:
            self._client = self._server.accept()
            if self._client:
                data = self._client.read(5)  # hello/sleep
                if data == b"sleep":
                    time.sleep(2)
                self._client.write(b"there")
        except Exception:
            logging.exception('error on server side (%s):' % self.name)
            if not self._expect_failure:
                raise
        finally:
            self._client_accepted.set()

    def await_listening(self):
        self._listening.wait()

    @property
    def port(self):
        self._port_bound.wait()
        return self._port

    @property
    def client(self):
        self._client_accepted.wait()
        return self._client

    def close(self):
        if self._client:
            self._client.close()
        self._server.close()


# Python 2.6 compat
class AssertRaises(object):
    def __init__(self, expected):
        self._expected = expected

    def __enter__(self):
        pass

    def __exit__(self, exc_type, exc_value, traceback):
        if not exc_type or not issubclass(exc_type, self._expected):
            raise Exception('fail')
        return True


@unittest.skip("failing SSL test to be fixed in subsequent pull request")
class TSSLSocketTest(unittest.TestCase):
    def _server_socket(self, **kwargs):
        return TSSLServerSocket(port=0, **kwargs)

    @contextmanager
    def _connectable_client(self, server, expect_failure=False, path=None, **client_kwargs):
        acc = ServerAcceptor(server, expect_failure)
        try:
            acc.start()
            acc.await_listening()

            host, port = ('localhost', acc.port) if path is None else (None, None)
            client = TSSLSocket(host, port, unix_socket=path, **client_kwargs)
            yield acc, client
        finally:
            acc.close()

    def _assert_connection_failure(self, server, path=None, **client_args):
        logging.disable(logging.CRITICAL)
        try:
            with self._connectable_client(server, True, path=path, **client_args) as (acc, client):
                # We need to wait for a connection failure, but not too long.  20ms is a tunable
                # compromise between test speed and stability
                client.setTimeout(20)
                with self._assert_raises(TTransportException):
                    client.open()
                    client.write(b"hello")
                    client.read(5)  # b"there"
        finally:
            logging.disable(logging.NOTSET)

    def _assert_raises(self, exc):
        if sys.hexversion >= 0x020700F0:
            return self.assertRaises(exc)
        else:
            return AssertRaises(exc)

    def _assert_connection_success(self, server, path=None, **client_args):
        with self._connectable_client(server, path=path, **client_args) as (acc, client):
            try:
                self.assertFalse(client.isOpen())
                client.open()
                self.assertTrue(client.isOpen())
                client.write(b"hello")
                self.assertEqual(client.read(5), b"there")
                self.assertTrue(acc.client is not None)
            finally:
                client.close()

    # deprecated feature
    def test_deprecation(self):
        with warnings.catch_warnings(record=True) as w:
            warnings.filterwarnings('always', category=DeprecationWarning, module=self.__module__)
            TSSLSocket('localhost', 0, validate=True, ca_certs=SERVER_CERT)
            self.assertEqual(len(w), 1)

        with warnings.catch_warnings(record=True) as w:
            warnings.filterwarnings('always', category=DeprecationWarning, module=self.__module__)
            # Deprecated signature
            # def __init__(self, host='localhost', port=9090, validate=True, ca_certs=None, keyfile=None, certfile=None, unix_socket=None, ciphers=None):
            TSSLSocket('localhost', 0, True, SERVER_CERT, CLIENT_KEY, CLIENT_CERT, None, TEST_CIPHERS)
            self.assertEqual(len(w), 7)

        with warnings.catch_warnings(record=True) as w:
            warnings.filterwarnings('always', category=DeprecationWarning, module=self.__module__)
            # Deprecated signature
            # def __init__(self, host=None, port=9090, certfile='cert.pem', unix_socket=None, ciphers=None):
            TSSLServerSocket(None, 0, SERVER_PEM, None, TEST_CIPHERS)
            self.assertEqual(len(w), 3)

    # deprecated feature
    def test_set_cert_reqs_by_validate(self):
        with warnings.catch_warnings(record=True) as w:
            warnings.filterwarnings('always', category=DeprecationWarning, module=self.__module__)
            c1 = TSSLSocket('localhost', 0, validate=True, ca_certs=SERVER_CERT)
            self.assertEqual(c1.cert_reqs, ssl.CERT_REQUIRED)

            c1 = TSSLSocket('localhost', 0, validate=False)
            self.assertEqual(c1.cert_reqs, ssl.CERT_NONE)

            self.assertEqual(len(w), 2)

    # deprecated feature
    def test_set_validate_by_cert_reqs(self):
        with warnings.catch_warnings(record=True) as w:
            warnings.filterwarnings('always', category=DeprecationWarning, module=self.__module__)
            c1 = TSSLSocket('localhost', 0, cert_reqs=ssl.CERT_NONE)
            self.assertFalse(c1.validate)

            c2 = TSSLSocket('localhost', 0, cert_reqs=ssl.CERT_REQUIRED, ca_certs=SERVER_CERT)
            self.assertTrue(c2.validate)

            c3 = TSSLSocket('localhost', 0, cert_reqs=ssl.CERT_OPTIONAL, ca_certs=SERVER_CERT)
            self.assertTrue(c3.validate)

            self.assertEqual(len(w), 3)

    def test_unix_domain_socket(self):
        if platform.system() == 'Windows':
            print('skipping test_unix_domain_socket')
            return
        fd, path = tempfile.mkstemp()
        os.close(fd)
        os.unlink(path)
        try:
            server = self._server_socket(unix_socket=path, keyfile=SERVER_KEY, certfile=SERVER_CERT)
            self._assert_connection_success(server, path=path, cert_reqs=ssl.CERT_NONE)
        finally:
            os.unlink(path)

    def test_server_cert(self):
        server = self._server_socket(keyfile=SERVER_KEY, certfile=SERVER_CERT)
        self._assert_connection_success(server, cert_reqs=ssl.CERT_REQUIRED, ca_certs=SERVER_CERT)

        server = self._server_socket(keyfile=SERVER_KEY, certfile=SERVER_CERT)
        # server cert not in ca_certs
        self._assert_connection_failure(server, cert_reqs=ssl.CERT_REQUIRED, ca_certs=CLIENT_CERT)

        server = self._server_socket(keyfile=SERVER_KEY, certfile=SERVER_CERT)
        self._assert_connection_success(server, cert_reqs=ssl.CERT_NONE)

    def test_set_server_cert(self):
        server = self._server_socket(keyfile=SERVER_KEY, certfile=CLIENT_CERT)
        with self._assert_raises(Exception):
            server.certfile = 'foo'
        with self._assert_raises(Exception):
            server.certfile = None
        server.certfile = SERVER_CERT
        self._assert_connection_success(server, cert_reqs=ssl.CERT_REQUIRED, ca_certs=SERVER_CERT)

    def test_client_cert(self):
        from thrift.transport.sslcompat import _match_has_ipaddress
        if not _match_has_ipaddress:
            print('skipping test_client_cert')
            return
        server = self._server_socket(
            cert_reqs=ssl.CERT_REQUIRED, keyfile=SERVER_KEY,
            certfile=SERVER_CERT, ca_certs=CLIENT_CERT)
        self._assert_connection_failure(server, cert_reqs=ssl.CERT_NONE, certfile=SERVER_CERT, keyfile=SERVER_KEY)

        server = self._server_socket(
            cert_reqs=ssl.CERT_REQUIRED, keyfile=SERVER_KEY,
            certfile=SERVER_CERT, ca_certs=CLIENT_CA)
        self._assert_connection_failure(server, cert_reqs=ssl.CERT_NONE, certfile=CLIENT_CERT_NO_IP, keyfile=CLIENT_KEY_NO_IP)

        server = self._server_socket(
            cert_reqs=ssl.CERT_REQUIRED, keyfile=SERVER_KEY,
            certfile=SERVER_CERT, ca_certs=CLIENT_CA)
        self._assert_connection_success(server, cert_reqs=ssl.CERT_NONE, certfile=CLIENT_CERT, keyfile=CLIENT_KEY)

        server = self._server_socket(
            cert_reqs=ssl.CERT_OPTIONAL, keyfile=SERVER_KEY,
            certfile=SERVER_CERT, ca_certs=CLIENT_CA)
        self._assert_connection_success(server, cert_reqs=ssl.CERT_NONE, certfile=CLIENT_CERT, keyfile=CLIENT_KEY)

    def test_ciphers(self):
        server = self._server_socket(keyfile=SERVER_KEY, certfile=SERVER_CERT, ciphers=TEST_CIPHERS)
        self._assert_connection_success(server, ca_certs=SERVER_CERT, ciphers=TEST_CIPHERS)

        if not TSSLSocket._has_ciphers:
            # unittest.skip is not available for Python 2.6
            print('skipping test_ciphers')
            return
        server = self._server_socket(keyfile=SERVER_KEY, certfile=SERVER_CERT)
        self._assert_connection_failure(server, ca_certs=SERVER_CERT, ciphers='NULL')

        server = self._server_socket(keyfile=SERVER_KEY, certfile=SERVER_CERT, ciphers=TEST_CIPHERS)
        self._assert_connection_failure(server, ca_certs=SERVER_CERT, ciphers='NULL')

    def test_ssl2_and_ssl3_disabled(self):
        if not hasattr(ssl, 'PROTOCOL_SSLv3'):
            print('PROTOCOL_SSLv3 is not available')
        else:
            server = self._server_socket(keyfile=SERVER_KEY, certfile=SERVER_CERT)
            self._assert_connection_failure(server, ca_certs=SERVER_CERT, ssl_version=ssl.PROTOCOL_SSLv3)

            server = self._server_socket(keyfile=SERVER_KEY, certfile=SERVER_CERT, ssl_version=ssl.PROTOCOL_SSLv3)
            self._assert_connection_failure(server, ca_certs=SERVER_CERT)

        if not hasattr(ssl, 'PROTOCOL_SSLv2'):
            print('PROTOCOL_SSLv2 is not available')
        else:
            server = self._server_socket(keyfile=SERVER_KEY, certfile=SERVER_CERT)
            self._assert_connection_failure(server, ca_certs=SERVER_CERT, ssl_version=ssl.PROTOCOL_SSLv2)

            server = self._server_socket(keyfile=SERVER_KEY, certfile=SERVER_CERT, ssl_version=ssl.PROTOCOL_SSLv2)
            self._assert_connection_failure(server, ca_certs=SERVER_CERT)

    def test_newer_tls(self):
        if not TSSLSocket._has_ssl_context:
            # unittest.skip is not available for Python 2.6
            print('skipping test_newer_tls')
            return
        if not hasattr(ssl, 'PROTOCOL_TLSv1_2'):
            print('PROTOCOL_TLSv1_2 is not available')
        else:
            server = self._server_socket(keyfile=SERVER_KEY, certfile=SERVER_CERT, ssl_version=ssl.PROTOCOL_TLSv1_2)
            self._assert_connection_success(server, ca_certs=SERVER_CERT, ssl_version=ssl.PROTOCOL_TLSv1_2)

        if not hasattr(ssl, 'PROTOCOL_TLSv1_1'):
            print('PROTOCOL_TLSv1_1 is not available')
        else:
            server = self._server_socket(keyfile=SERVER_KEY, certfile=SERVER_CERT, ssl_version=ssl.PROTOCOL_TLSv1_1)
            self._assert_connection_success(server, ca_certs=SERVER_CERT, ssl_version=ssl.PROTOCOL_TLSv1_1)

        if not hasattr(ssl, 'PROTOCOL_TLSv1_1') or not hasattr(ssl, 'PROTOCOL_TLSv1_2'):
            print('PROTOCOL_TLSv1_1 and/or PROTOCOL_TLSv1_2 is not available')
        else:
            server = self._server_socket(keyfile=SERVER_KEY, certfile=SERVER_CERT, ssl_version=ssl.PROTOCOL_TLSv1_2)
            self._assert_connection_failure(server, ca_certs=SERVER_CERT, ssl_version=ssl.PROTOCOL_TLSv1_1)

    def test_ssl_context(self):
        if not TSSLSocket._has_ssl_context:
            # unittest.skip is not available for Python 2.6
            print('skipping test_ssl_context')
            return
        server_context = ssl.create_default_context(ssl.Purpose.CLIENT_AUTH)
        server_context.load_cert_chain(SERVER_CERT, SERVER_KEY)
        server_context.load_verify_locations(CLIENT_CA)
        server_context.verify_mode = ssl.CERT_REQUIRED
        server = self._server_socket(ssl_context=server_context)

        client_context = ssl.create_default_context(ssl.Purpose.SERVER_AUTH)
        client_context.load_cert_chain(CLIENT_CERT, CLIENT_KEY)
        client_context.load_verify_locations(SERVER_CERT)
        client_context.verify_mode = ssl.CERT_REQUIRED

        self._assert_connection_success(server, ssl_context=client_context)


class TestMatchHostname(unittest.TestCase):
    def test_match_hostname_is_from_sslcompat(self):
        from thrift.transport.TSSLSocket import _match_hostname as ssl_match
        from thrift.transport.sslcompat import _match_hostname as compat_match
        self.assertIs(ssl_match, compat_match,
                      "_match_hostname in TSSLSocket must be the sslcompat version, not an inline no-op")

    @unittest.skipIf(sys.version_info >= (3, 12),
                     "ssl.match_hostname removed in Python 3.12; OpenSSL handles hostname verification")
    def test_match_hostname_rejects_mismatch(self):
        from thrift.transport.TSSLSocket import _match_hostname
        fake_cert = {"subject": ((("commonName", "evil.attacker.com"),),)}
        with self.assertRaises(Exception):
            _match_hostname(fake_cert, "real-server.com")


class TSSLSocketHostnameTest(unittest.TestCase):
    """The server host name is checked whatever protocol the caller asked for.

    Deliberately not part of TSSLSocketTest: that class is skipped wholesale,
    and a test that never runs is worse than no test. These drive real
    handshakes against a plain ssl listener, so they depend on nothing that is
    currently disabled.
    """

    def _listener(self):
        context = ssl.SSLContext(ssl.PROTOCOL_TLS_SERVER)
        context.load_cert_chain(SERVER_CERT, SERVER_KEY)
        sock = socket.socket()
        sock.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)
        sock.bind(('127.0.0.1', 0))
        sock.listen(8)

        def serve():
            while True:
                try:
                    client, _ = sock.accept()
                except OSError:
                    return
                try:
                    context.wrap_socket(client, server_side=True)
                except Exception:
                    pass

        thread = threading.Thread(target=serve)
        thread.daemon = True
        thread.start()
        self.addCleanup(sock.close)
        return sock.getsockname()[1]

    def _connect(self, port, hostname, **kwargs):
        from thrift.transport.TSSLSocket import TSSLSocket
        # Imported here rather than relying on the module-level names, which
        # this file only binds under __main__.
        client = TSSLSocket('127.0.0.1', port, cert_reqs=ssl.CERT_REQUIRED,
                            ca_certs=SERVER_CERT, server_hostname=hostname,
                            **kwargs)
        client.setTimeout(2000)
        try:
            client.open()
        finally:
            try:
                client.close()
            except Exception:
                pass

    # The certificate under test is issued for "localhost" and 127.0.0.1, so a
    # connection announcing any other name must not be accepted.
    MISMATCH = 'wrong.example'

    def test_hostname_checked_on_the_default_path(self):
        from thrift.transport.TTransport import TTransportException
        port = self._listener()
        self._connect(port, 'localhost')
        with self.assertRaises(TTransportException):
            self._connect(port, self.MISMATCH)

    def test_hostname_checked_with_an_explicit_ssl_version(self):
        # The regression this pins: an explicit ssl_version builds a context
        # with check_hostname off, and on Python 3.12 and later the
        # post-handshake callback had nothing left to check with.
        from thrift.transport.TTransport import TTransportException
        port = self._listener()
        self._connect(port, 'localhost', ssl_version=ssl.PROTOCOL_TLS)
        with self.assertRaises(TTransportException):
            self._connect(port, self.MISMATCH, ssl_version=ssl.PROTOCOL_TLS)

    def test_peer_address_matcher_does_not_pass_on_a_name(self):
        # Whatever the interpreter version, the fallback must not report
        # success for a check it cannot perform.
        from thrift.transport.sslcompat import match_peer_ipaddress
        cert = {'subjectAltName': (('IP Address', '127.0.0.1'),)}
        match_peer_ipaddress(cert, '127.0.0.1')
        with self.assertRaises(Exception):
            match_peer_ipaddress(cert, '127.0.0.2')
        with self.assertRaises(Exception):
            match_peer_ipaddress(cert, 'localhost')

    def test_peer_address_matcher_unmaps_ipv4(self):
        # A dual-stack listener reports an IPv4 peer as ::ffff:127.0.0.1,
        # which is the address the certificate carries as 127.0.0.1.
        from thrift.transport.sslcompat import match_peer_ipaddress
        mapped = {'subjectAltName': (('IP Address', '::ffff:127.0.0.1'),)}
        plain = {'subjectAltName': (('IP Address', '127.0.0.1'),)}
        match_peer_ipaddress(plain, '::ffff:127.0.0.1')
        match_peer_ipaddress(mapped, '127.0.0.1')
        with self.assertRaises(Exception):
            match_peer_ipaddress(
                {'subjectAltName': (('IP Address', '127.0.0.2'),)},
                '::ffff:127.0.0.1')
        with self.assertRaises(Exception):
            match_peer_ipaddress(plain, '::1')

    def test_refused_server_leaves_the_transport_closed(self):
        # A validate_callback that refuses the server ends the connection: the
        # transport is not open afterwards, a write is refused, and the next
        # open() connects and checks again.
        from thrift.transport.TSSLSocket import TSSLSocket
        from thrift.transport.TTransport import TTransportException
        checked = []

        def refuse(cert, hostname):
            checked.append(hostname)
            raise TTransportException(message='server certificate not allowed')

        port = self._listener()
        client = TSSLSocket('127.0.0.1', port, cert_reqs=ssl.CERT_REQUIRED,
                            ca_certs=SERVER_CERT, server_hostname='localhost',
                            validate_callback=refuse)
        client.setTimeout(2000)
        self.addCleanup(client.close)

        with self.assertRaises(TTransportException):
            client.open()
        self.assertFalse(client.isOpen())
        with self.assertRaises(TTransportException) as cm:
            client.write(b'x')
        self.assertEqual(cm.exception.type, TTransportException.NOT_OPEN)

        with self.assertRaises(TTransportException) as cm:
            client.open()
        self.assertNotEqual(cm.exception.type, TTransportException.ALREADY_OPEN)
        self.assertEqual(checked, ['localhost', 'localhost'])
        self.assertFalse(client.isOpen())
        # Closing a transport that is not open is harmless.
        client.close()


class TSSLSocketCertNoneTest(unittest.TestCase):
    """Verification is off only when the caller asks for it (THRIFT-6521).

    Kept out of TSSLSocketTest, which is skipped as a whole. The listener
    presents the self-signed server.crt, which no client trusts unless it
    is given as ca_certs.
    """

    def _listener(self):
        context = ssl.SSLContext(ssl.PROTOCOL_TLS_SERVER)
        context.load_cert_chain(SERVER_CERT, SERVER_KEY)
        sock = socket.socket()
        sock.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)
        sock.bind(('127.0.0.1', 0))
        sock.listen(8)

        def serve():
            while True:
                try:
                    client, _ = sock.accept()
                except OSError:
                    return
                try:
                    tls = context.wrap_socket(client, server_side=True)
                    tls.recv(5)
                    tls.sendall(b'there')
                    tls.close()
                except Exception:
                    pass

        thread = threading.Thread(target=serve)
        thread.daemon = True
        thread.start()
        self.addCleanup(sock.close)
        return sock.getsockname()[1]

    def _exchange(self, port, host='127.0.0.1', **kwargs):
        from thrift.transport.TSSLSocket import TSSLSocket
        client = TSSLSocket(host, port, **kwargs)
        client.setTimeout(2000)
        try:
            client.open()
            client.write(b'hello')
            return client.read(5)
        finally:
            try:
                client.close()
            except Exception:
                pass

    def test_cert_none_connects_to_a_self_signed_server(self):
        port = self._listener()
        self.assertEqual(
            self._exchange(port, cert_reqs=ssl.CERT_NONE), b'there')

    def test_cert_none_ignores_a_host_name_mismatch(self):
        port = self._listener()
        self.assertEqual(
            self._exchange(port, cert_reqs=ssl.CERT_NONE,
                           server_hostname='wrong.example'), b'there')

    def test_cert_none_with_an_explicit_ssl_version(self):
        port = self._listener()
        self.assertEqual(
            self._exchange(port, cert_reqs=ssl.CERT_NONE,
                           ssl_version=ssl.PROTOCOL_TLS), b'there')

    def test_validate_false_connects_to_a_self_signed_server(self):
        port = self._listener()
        with warnings.catch_warnings():
            warnings.simplefilter('ignore', DeprecationWarning)
            self.assertEqual(self._exchange(port, validate=False), b'there')

    def test_default_still_needs_ca_certs(self):
        from thrift.transport.TSSLSocket import TSSLSocket
        with self.assertRaises(ValueError):
            TSSLSocket('127.0.0.1', 0)

    def test_default_rejects_an_untrusted_server(self):
        from thrift.transport.TTransport import TTransportException
        port = self._listener()
        # CLIENT_CERT is a different self-signed certificate.
        with self.assertRaises(TTransportException):
            self._exchange(port, ca_certs=CLIENT_CERT,
                           server_hostname='localhost')

    def test_default_still_checks_the_host_name(self):
        from thrift.transport.TTransport import TTransportException
        port = self._listener()
        self.assertEqual(
            self._exchange(port, ca_certs=SERVER_CERT,
                           server_hostname='localhost'), b'there')
        with self.assertRaises(TTransportException):
            self._exchange(port, ca_certs=SERVER_CERT,
                           server_hostname='wrong.example')

    def test_custom_context_is_left_alone(self):
        from thrift.transport.TTransport import TTransportException
        port = self._listener()
        context = ssl.SSLContext(ssl.PROTOCOL_TLS_CLIENT)
        context.load_verify_locations(SERVER_CERT)
        self.assertEqual(
            self._exchange(port, ssl_context=context,
                           server_hostname='localhost'), b'there')
        self.assertEqual(context.verify_mode, ssl.CERT_REQUIRED)
        self.assertTrue(context.check_hostname)
        # No trust anchor: the verifying context must still refuse.
        strict = ssl.SSLContext(ssl.PROTOCOL_TLS_CLIENT)
        with self.assertRaises(TTransportException):
            self._exchange(port, ssl_context=strict,
                           server_hostname='localhost')


class TSSLServerSocketClientCertTest(unittest.TestCase):
    """A client certificate is matched against the peer address by default.

    These tests are kept out of TSSLSocketTest, which is skipped as a whole.
    They drive TSSLServerSocket.accept() under the running interpreter, so
    every Python in the matrix exercises the same default. Both client
    certificates are self-signed, so the server trusts each one directly.
    """

    def _serve(self, host='127.0.0.1', **server_kwargs):
        from thrift.transport.TSSLSocket import TSSLServerSocket
        # The server protocol is named explicitly, as test/py/TestServer.py
        # does: the class default is the client protocol, whose context
        # insists on a server_hostname that a listener cannot supply.
        server = TSSLServerSocket(host=host, port=0,
                                  cert_reqs=ssl.CERT_REQUIRED,
                                  certfile=SERVER_CERT, keyfile=SERVER_KEY,
                                  ssl_version=ssl.PROTOCOL_TLS_SERVER,
                                  **server_kwargs)
        acc = ServerAcceptor(server, expect_failure=True)
        acc.start()
        acc.await_listening()
        self.addCleanup(acc.close)
        return acc

    def _exchange(self, port, certfile, keyfile):
        """Return the server's reply, or None when it dropped the connection."""
        from thrift.transport.TSSLSocket import TSSLSocket
        client = TSSLSocket('127.0.0.1', port, cert_reqs=ssl.CERT_REQUIRED,
                            ca_certs=SERVER_CERT, server_hostname='localhost',
                            certfile=certfile, keyfile=keyfile)
        client.setTimeout(2000)
        try:
            client.open()
            client.write(b"hello")
            return client.read(5)
        except Exception:
            return None
        finally:
            try:
                client.close()
            except Exception:
                pass

    @contextmanager
    def _quiet(self):
        # A refused client is logged as a warning with the traceback.
        logging.disable(logging.CRITICAL)
        try:
            yield
        finally:
            logging.disable(logging.NOTSET)

    def test_default_is_the_peer_address_matcher_on_every_version(self):
        from thrift.transport.TSSLSocket import TSSLServerSocket
        from thrift.transport.sslcompat import match_peer_ipaddress
        server = TSSLServerSocket(host='127.0.0.1', port=0,
                                  certfile=SERVER_CERT, keyfile=SERVER_KEY,
                                  ssl_version=ssl.PROTOCOL_TLS_SERVER)
        self.assertIs(server._validate_callback, match_peer_ipaddress)

    def test_client_cert_with_address_accepted(self):
        acc = self._serve(ca_certs=CLIENT_CERT)
        self.assertEqual(
            self._exchange(acc.port, CLIENT_CERT, CLIENT_KEY), b"there")
        self.assertIsNotNone(acc.client)

    def test_client_cert_without_address_refused(self):
        acc = self._serve(ca_certs=CLIENT_CERT_NO_IP)
        with self._quiet():
            self.assertIsNone(
                self._exchange(acc.port, CLIENT_CERT_NO_IP, CLIENT_KEY_NO_IP))
        self.assertIsNone(acc.client)

    def test_ipv4_mapped_peer_matches_the_plain_address(self):
        # A dual-stack listener reports an IPv4 client as ::ffff:127.0.0.1.
        # ssl.match_hostname refused that peer on Python 3.11 and earlier
        # unless the certificate listed the mapped address itself.
        # client_v3.crt carried that entry for this reason until THRIFT-6275
        # removed it, because Go 1.27 refuses to load a certificate with one.
        # The cross-test Python server listens like this, with client_v3.crt
        # as its CA.
        try:
            acc = self._serve(host=None, ca_certs=CLIENT_CERT)
        except OSError as ex:
            self.skipTest('no dual-stack listener here: %s' % ex)
        if acc._server.handle.family != socket.AF_INET6:
            self.skipTest('listener is not dual-stack')
        self.assertEqual(
            self._exchange(acc.port, CLIENT_CERT, CLIENT_KEY), b"there")
        self.assertIsNotNone(acc.client)

    def test_custom_callback_decides_on_the_subject(self):
        from thrift.transport.TTransport import TTransportException
        seen = []

        def refuse_thrift_clients(cert, peer_address):
            seen.append((cert, peer_address))
            subject = dict(x[0] for x in cert.get('subject', ()))
            if subject.get('organizationalUnitName') == 'Apache Thrift':
                raise TTransportException(
                    message='client certificate not allowed')

        acc = self._serve(ca_certs=CLIENT_CERT,
                          validate_callback=refuse_thrift_clients)
        with self._quiet():
            self.assertIsNone(
                self._exchange(acc.port, CLIENT_CERT, CLIENT_KEY))
        self.assertIsNone(acc.client)
        self.assertEqual(len(seen), 1)
        cert, peer_address = seen[0]
        self.assertIn('subject', cert)
        self.assertEqual(peer_address, '127.0.0.1')


# Add a dummy test because starting from python 3.12, if all tests in a test
# file are skipped that's considered an error.
class DummyTest(unittest.TestCase):
    def test_dummy(self):
        self.assertEqual(0, 0)


if __name__ == '__main__':
    logging.basicConfig(level=logging.WARN)
    from thrift.transport.TSSLSocket import TSSLSocket, TSSLServerSocket
    from thrift.transport.TTransport import TTransportException

    unittest.main()
