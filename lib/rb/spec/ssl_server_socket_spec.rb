# frozen_string_literal: true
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

require "spec_helper"
require File.expand_path("#{File.dirname(__FILE__)}/socket_spec_shared")

describe "SSLServerSocket" do
  describe Thrift::SSLServerSocket do
    before(:each) do
      @socket = Thrift::SSLServerSocket.new(1234)
    end

    it "makes to_io readable once accept has a connection to return" do
      server = build_server(client_timeout: 1)
      expect(IO.select([server], nil, nil, 0.1)).to be_nil
      expect(Thread.list.map(&:name)).to include("thrift.ssl.handshake")

      tcp_client, ssl_client = connect_ssl_client(server)

      expect(IO.select([server], nil, nil, 1)).not_to be_nil
      transport = Timeout.timeout(1) { server.accept }
      expect(transport).to be_open
      expect(IO.select([server], nil, nil, 0.1)).to be_nil
    ensure
      transport&.close
      ssl_client&.close
      tcp_client&.close
      server&.close
    end

    it "returns from close while a forked child holds every slot's descriptors" do
      skip unless Process.respond_to?(:fork)

      server = Thrift::SSLServerSocket.new("127.0.0.1", 0, server_context, client_timeout: nil, max_handshakes: 1)
      server.listen
      server.to_io
      idle_client = TCPSocket.new("127.0.0.1", server.handle.to_io.local_address.ip_port)
      sleep 0.1 # let the idle connection take the only slot
      pid = fork do
        sleep 5
        exit!(0)
      end

      expect(Timeout.timeout(1) { server.close }).to be_nil
    ensure
      if pid
        Process.kill("KILL", pid)
        Process.wait(pid)
      end
      idle_client&.close
      server&.close
    end

    it "raises an error from the TLS context that is not a StandardError from accept, then keeps accepting", skip_jruby: "JRuby-OpenSSL does not raise an error from servername_cb out of accept" do
      context = server_context
      context.servername_cb = proc { raise LoadError, "callback failed" }
      server = build_server(client_timeout: 1, context: context)
      accept_thread = Thread.new do
        server.accept
      rescue Exception => e # rubocop:disable Lint/RescueException
        e
      end
      tcp_client = TCPSocket.new("127.0.0.1", server.handle.to_io.local_address.ip_port)
      ssl_client = OpenSSL::SSL::SSLSocket.new(tcp_client, OpenSSL::SSL::SSLContext.new)
      ssl_client.hostname = "localhost"
      begin
        ssl_client.connect
      rescue OpenSSL::SSL::SSLError, SystemCallError
        nil
      end

      expect(accept_thread.join(1)).not_to be_nil
      expect(accept_thread.value).to be_a(LoadError)

      # This client sends no server name, so the callback does not run.
      next_accept = capture_accept(server)
      next_tcp_client, next_ssl_client = connect_ssl_client(server)
      expect(next_accept.join(1)).not_to be_nil
      status, transport = next_accept.value
      expect(status).to eq(:ok)
      expect(transport).to be_open
    ensure
      transport&.close
      next_ssl_client&.close
      next_tcp_client&.close
      tcp_client&.close
      server&.close
      stop_thread(accept_thread)
      stop_thread(next_accept)
    end

    it "raises IOError from accept once its listening socket is closed directly" do
      server = build_server(client_timeout: 1)
      accept_thread = Thread.new do
        server.accept
      rescue IOError => e
        e
      end
      sleep 0.1 # let accept start waiting

      server.handle.close

      expect(accept_thread.join(2)).not_to be_nil
      expect(accept_thread.value).to be_a(IOError)
    ensure
      server&.close
      stop_thread(accept_thread)
    end

    it "frees its port before a signal handler's close returns" do
      server = build_server(client_timeout: 1)
      port = server.handle.to_io.local_address.ip_port
      accept_thread = capture_accept(server)
      sleep 0.1 # let accept start waiting
      rebound = Queue.new
      previous = Signal.trap("USR1") do
        server.close
        TCPServer.new("127.0.0.1", port).close
        rebound << :rebound
      rescue Exception => e # rubocop:disable Lint/RescueException
        rebound << e
      end

      Process.kill("USR1", Process.pid)

      expect(Timeout.timeout(1) { rebound.pop }).to eq(:rebound)
    ensure
      Signal.trap("USR1", previous || "DEFAULT")
      server&.close
      stop_thread(accept_thread)
    end

    it "can be closed from a signal handler while accept waits", skip_jruby: "on JRuby, accept does not return after a signal handler closes the server socket" do
      server = build_server(client_timeout: 1)
      accept_thread = capture_accept(server)
      sleep 0.1 # let accept start waiting
      closed = Queue.new
      lockable = nil
      previous = Signal.trap("USR1") do
        # CRuby does not let a signal handler take a lock; TruffleRuby does.
        lockable = begin
          Mutex.new.synchronize { true }
        rescue ThreadError
          false
        end
        server.close
        closed << :closed
      rescue Exception => e # rubocop:disable Lint/RescueException
        closed << e
      end

      Process.kill("USR1", Process.pid)

      expect(Timeout.timeout(1) { closed.pop }).to eq(:closed)
      expect(server).to be_closed
      # Without its lock, close closes only the listening socket, and accept
      # raises IOError. With it, close runs as in any other thread, and
      # accept returns nil.
      expected = lockable ? [:ok, nil] : [:error, a_kind_of(IOError)]
      expect(accept_thread.join(2)&.value).to match(expected)
    ensure
      Signal.trap("USR1", previous || "DEFAULT")
      server&.close
      stop_thread(accept_thread)
    end

    it "returns a finished connection before the IOError of a listening socket closed directly" do
      server = Thrift::SSLServerSocket.new("127.0.0.1", 0, server_context, client_timeout: 1, max_handshakes: 1)
      server.listen
      server.to_io
      tcp_client, ssl_client = connect_ssl_client(server)
      expect(server.to_io.wait_readable(1)).to be_truthy

      server.handle.close
      sleep 1.2 # let the handshake thread notice the closed socket and end

      transport = Timeout.timeout(1) { server.accept }
      expect(transport).to be_open
      expect { Timeout.timeout(1) { server.accept } }.to raise_error(IOError)
    ensure
      transport&.close
      ssl_client&.close
      tcp_client&.close
      server&.close
    end

    it "raises IOError from listen while it is already listening" do
      server = build_server(client_timeout: 1)
      listener = server.handle

      expect { server.listen }.to raise_error(IOError, "already listening")
      expect(server.handle).to equal(listener)
    ensure
      server&.close
    end

    it "keeps the context it listened with when another is assigned" do
      server = build_server(client_timeout: 1)
      # Has no certificate, so a handshake with it would fail.
      server.ssl_context = OpenSSL::SSL::SSLContext.new
      accept_thread = capture_accept(server)
      tcp_client, ssl_client = connect_ssl_client(server)

      expect(accept_thread.join(1)).not_to be_nil
      status, transport = accept_thread.value
      expect(status).to eq(:ok)
    ensure
      transport&.close if status == :ok
      ssl_client&.close
      tcp_client&.close
      server&.close
      stop_thread(accept_thread)
    end

    it "closes the finished connections accept has not returned when the server socket closes" do
      server = build_server(client_timeout: 1)
      ready = server.to_io
      tcp_client, ssl_client = connect_ssl_client(server)
      expect(ready.wait_readable(1)).to be_truthy

      server.close

      expect(Timeout.timeout(1) { ssl_client.read(1) }).to be_nil
    ensure
      ssl_client&.close
      tcp_client&.close
      server&.close
    end

    it "raises IOError from to_io once closed" do
      server = build_server(client_timeout: 1)
      server.close

      expect { server.to_io }.to raise_error(IOError)
      expect(server.accept).to be_nil
    end

    it "should default accepted sockets to a finite client timeout" do
      expect(@socket.client_timeout).to eq(5)
    end

    it "should preserve the positional ssl context argument" do
      context = double("SSLContext")
      socket = Thrift::SSLServerSocket.new(nil, 1234, context)

      expect(socket.ssl_context).to eq(context)
      expect(socket.client_timeout).to eq(5)
    end

    it "should accept a custom client timeout" do
      context = double("SSLContext")
      socket = Thrift::SSLServerSocket.new(nil, 1234, context, client_timeout: 2.5)

      expect(socket.ssl_context).to eq(context)
      expect(socket.client_timeout).to eq(2.5)
    end

    it "does not classify an unexpected nonblocking result as a peer TLS error" do
      ssl_socket = double("SSLSocket")
      expect(ssl_socket).to receive(:accept_nonblock).with(exception: false).and_return(:unexpected)

      expect { @socket.send(:step_handshake, ssl_socket) }.to raise_error(Thrift::TransportException) do |error|
        expect(error.type).to eq(Thrift::TransportException::NOT_OPEN)
        expect(error.message).to eq("SSL server socket: Unexpected TLS handshake result")
      end
    end

    it "does not queue repeated listener errors while the server is busy" do
      server = build_server(client_timeout: 1)
      retries = Queue.new
      attempts = 0
      allow(server.handle.to_io).to receive(:accept_nonblock) do
        attempts += 1
        retries << true if attempts > 1
        raise Errno::EMFILE
      end
      # Keeps the listening socket readable, so that only the server holds back retries.
      client = TCPSocket.new("127.0.0.1", server.handle.to_io.local_address.ip_port)
      expect(server.to_io.wait_readable(1)).to be_truthy
      expect { Timeout.timeout(0.1) { retries.pop } }.to raise_error(Timeout::Error)
      expect { server.accept }.to raise_error(Errno::EMFILE)
      expect(Timeout.timeout(1) { retries.pop }).to be(true)
    ensure
      client&.close
      server&.close
    end

    it "drops inherited connections without shutting down the parent's TLS session" do
      skip unless Process.respond_to?(:fork)

      server = build_server(client_timeout: 1)
      ready = server.to_io
      tcp, client = connect_ssl_client(server)
      expect(ready.wait_readable(1)).to be_truthy
      pid = fork do
        server.to_io
        exit!(ready.closed?)
      end
      expect(Process.wait2(pid).last).to be_success
      transport = Timeout.timeout(1) { server.accept }
      transport.write("ping")
      expect(Timeout.timeout(1) { client.read(4) }).to eq("ping")
    ensure
      transport&.close
      client&.close
      tcp&.close
      server&.close
    end

    it "should provide a reasonable to_s" do
      expect(@socket.to_s).to eq("ssl(socket(:1234))")
    end

    it "times out and closes a TCP client that sends no TLS handshake" do
      server = build_server(client_timeout: 0.05)
      client = TCPSocket.new("127.0.0.1", server.handle.to_io.local_address.ip_port)
      accept_thread = capture_accept(server)

      expect(accept_thread.join(1)).not_to be_nil
      status, error = accept_thread.value
      expect(status).to eq(:error)
      expect(error).to be_a(OpenSSL::SSL::SSLError)
      expect(error.message).to eq("SSL server socket: Timed out accepting TLS connection")
      expect { client.read_nonblock(1) }.to raise_error(EOFError)
    ensure
      client&.close
      server&.close
      stop_thread(accept_thread)
    end

    it "uses the same timeout for a stalled partial TLS handshake", skip_jruby: "JRuby-OpenSSL sends an alert before closing a stalled handshake" do
      server = build_server(client_timeout: 0.05)
      client = TCPSocket.new("127.0.0.1", server.handle.to_io.local_address.ip_port)
      client.write("\x16\x03\x01\x00".b)
      accept_thread = capture_accept(server)

      expect(accept_thread.join(1)).not_to be_nil
      status, error = accept_thread.value
      expect(status).to eq(:error)
      expect(error).to be_a(OpenSSL::SSL::SSLError)
      expect(error.message).to eq("SSL server socket: Timed out accepting TLS connection")
      expect { client.read_nonblock(1) }.to raise_error(EOFError)
    ensure
      client&.close
      server&.close
      stop_thread(accept_thread)
    end

    it "serves a TLS client while another connection has not started its handshake" do
      transport = Thrift::SSLServerSocket.new("127.0.0.1", 0, server_context, client_timeout: 1)
      handler = Class.new { def greeting(_english) = SpecNamespace::Hello.new }.new
      server = Thrift::SimpleServer.new(SpecNamespace::NonblockingService::Processor.new(handler), transport)
      server_thread = Thread.new { server.serve }
      Timeout.timeout(1) { Thread.pass until transport.handle }
      port = transport.handle.to_io.local_address.ip_port
      idle_client = TCPSocket.new("127.0.0.1", port)
      sleep 0.1 # let the server take the idle connection first

      started = Process.clock_gettime(Process::CLOCK_MONOTONIC)
      socket = Thrift::SSLSocket.new("127.0.0.1", port, 5, OpenSSL::SSL::SSLContext.new)
      client_transport = Thrift::BufferedTransport.new(socket)
      client = SpecNamespace::NonblockingService::Client.new(Thrift::BinaryProtocol.new(client_transport))
      client_transport.open
      expect(client.greeting(true)).to eq(SpecNamespace::Hello.new)
      expect(Process.clock_gettime(Process::CLOCK_MONOTONIC) - started).to be < 0.5

      expect(Timeout.timeout(2) { idle_client.read(1) }).to be_nil
      expect(Process.clock_gettime(Process::CLOCK_MONOTONIC) - started).to be_within(0.3).of(0.9)
    ensure
      client_transport&.close
      idle_client&.close
      stop_thread(server_thread)
      transport&.close
    end

    [Thrift::SimpleServer, Thrift::ThreadPoolServer].each do |server_class|
      it "lets #{server_class.name.split("::").last}#serve return after shutdown while a client has not started its handshake" do
        transport = Thrift::SSLServerSocket.new("127.0.0.1", 0, server_context, client_timeout: nil)
        handler = Class.new { def greeting(_english) = SpecNamespace::Hello.new }.new
        server = server_class.new(SpecNamespace::NonblockingService::Processor.new(handler), transport)
        server_thread = Thread.new { server.serve }
        Timeout.timeout(1) { Thread.pass until transport.handle }
        idle_client = TCPSocket.new("127.0.0.1", transport.handle.to_io.local_address.ip_port)
        sleep 0.1 # let the server take the idle connection

        server.shutdown(0.05)

        expect(server_thread.join(1)).not_to be_nil
        expect(Timeout.timeout(1) { idle_client.read(1) }).to be_nil
      ensure
        idle_client&.close
        stop_thread(server_thread)
        transport&.close
      end
    end

    it "reports a reset client as a connection reset when TCP_NODELAY cannot be set", skip_jruby: "JRuby-OpenSSL reports a reset as OpenSSL::SSL::SSLError" do
      server = build_server(client_timeout: 1)
      # macOS rejects setsockopt with EINVAL once the peer has reset the connection.
      allow(server.handle.to_io).to receive(:accept_nonblock).and_wrap_original do |accept, **options|
        accept.call(**options).tap do |socket|
          next if socket == :wait_readable

          allow(socket).to receive(:setsockopt)
            .with(Socket::IPPROTO_TCP, Socket::TCP_NODELAY, 1).and_raise(Errno::EINVAL)
        end
      end
      client = TCPSocket.new("127.0.0.1", server.handle.to_io.local_address.ip_port)
      client.write("\x16\x03\x01\x02\x00\x01".b) # start of a ClientHello record
      client.setsockopt(Socket::SOL_SOCKET, Socket::SO_LINGER, [1, 0].pack("ii"))
      client.close # with a zero linger time, close sends a TCP RST

      expect { server.accept }.to raise_error(Errno::ECONNRESET)
    ensure
      client&.close
      server&.close
    end

    it "closes connections still in their TLS handshake when the server socket closes", skip_jruby: "JRuby-OpenSSL sends an alert before closing a handshake" do
      server = build_server(client_timeout: 5)
      client = TCPSocket.new("127.0.0.1", server.handle.to_io.local_address.ip_port)
      client.write("\x16\x03\x01\x00".b)
      accept_thread = capture_accept(server)
      sleep 0.1 # let the server start the handshake

      server.close

      expect(client.wait_readable(1)).to be_truthy
      expect(client.read(1)).to be_nil
      expect(accept_thread.join(1)).not_to be_nil
      expect(accept_thread.value).to eq([:ok, nil])
    ensure
      client&.close
      server&.close
      stop_thread(accept_thread)
    end

    it "waits for a free slot once max_handshakes connections are held" do
      server = Thrift::SSLServerSocket.new("127.0.0.1", 0, server_context, client_timeout: 0.5, max_handshakes: 1)
      server.listen
      idle_client = TCPSocket.new("127.0.0.1", server.handle.to_io.local_address.ip_port)
      accept_thread = Thread.new do
        Array.new(2) do
          server.accept
        rescue OpenSSL::SSL::SSLError => e
          e
        end
      end
      sleep 0.1 # let the idle connection take the only slot

      started = Process.clock_gettime(Process::CLOCK_MONOTONIC)
      tcp_client, ssl_client = connect_ssl_client(server)
      waited = Process.clock_gettime(Process::CLOCK_MONOTONIC) - started

      expect(waited).to be > 0.25
      expect(accept_thread.join(1)).not_to be_nil
      timed_out, transport = accept_thread.value
      expect(timed_out).to be_a(OpenSSL::SSL::SSLError)
      expect(transport).to be_open
    ensure
      transport&.close
      ssl_client&.close
      tcp_client&.close
      idle_client&.close
      server&.close
      stop_thread(accept_thread)
    end

    it "closes an accepted socket when transport handoff is interrupted" do
      server = build_server(client_timeout: 1)
      transport_ready = Queue.new
      accepted_transport = Thrift::Socket.new
      set_handle = accepted_transport.method(:handle=)
      accepted_transport.define_singleton_method(:handle=) do |handle|
        set_handle.call(handle)
        transport_ready << self
        Thread.current.kill
      end
      allow(Thrift::Socket).to receive(:new).and_return(accepted_transport)
      accept_thread = Thread.new { server.accept }
      tcp_client, ssl_client = connect_ssl_client(server)

      Timeout.timeout(1) { transport_ready.pop }
      accept_thread.join

      expect(accepted_transport).not_to be_open
    ensure
      accepted_transport&.close
      ssl_client&.close
      tcp_client&.close
      server&.close
      stop_thread(accept_thread)
    end

    it "accepts a completed TLS handshake and preserves the client timeout", skip_jruby: "getsockopt(TCP_NODELAY) raises ENOPROTOOPT on JRuby" do
      server = build_server(client_timeout: 1)
      accept_thread = capture_accept(server)
      tcp_client, ssl_client = connect_ssl_client(server)

      expect(accept_thread.join(1)).not_to be_nil
      status, transport = accept_thread.value
      expect(status).to eq(:ok)
      expect(transport).to be_open
      expect(transport.timeout).to eq(1)
      expect(transport.handle.to_io.getsockopt(Socket::IPPROTO_TCP, Socket::TCP_NODELAY).bool).to be(true)
    ensure
      transport&.close
      ssl_client&.close
      tcp_client&.close
      server&.close
      stop_thread(accept_thread)
    end

    it "returns an open transport when accept is called while handling an exception" do
      server = build_server(client_timeout: 1)
      accept_thread = Thread.new do
        raise "caller error"
      rescue
        server.accept
      end
      tcp_client, ssl_client = connect_ssl_client(server)
      ssl_client.write("ping")

      expect(accept_thread.join(1)).not_to be_nil
      transport = accept_thread.value
      expect(transport).to be_open
      expect(transport.read(4)).to eq("ping")
    ensure
      transport&.close
      ssl_client&.close
      tcp_client&.close
      server&.close
      stop_thread(accept_thread)
    end

    it "supports resumed client-authenticated TLS sessions", skip_jruby: "JRuby-OpenSSL does not resume client-authenticated TLS sessions" do
      context = server_context
      context.verify_mode = OpenSSL::SSL::VERIFY_PEER | OpenSSL::SSL::VERIFY_FAIL_IF_NO_PEER_CERT
      # The legacy client certificate fixture is self-issued; this test exercises
      # authenticated session resumption rather than certificate-chain validation.
      context.verify_callback = proc { true }
      context.min_version = OpenSSL::SSL::TLS1_2_VERSION
      context.max_version = OpenSSL::SSL::TLS1_2_VERSION
      context.session_cache_mode = OpenSSL::SSL::SSLContext::SESSION_CACHE_SERVER
      server = build_server(client_timeout: 1, context: context)
      results = Queue.new
      accept_thread = Thread.new do
        2.times do
          results << [:ok, server.accept]
        rescue => error
          results << [:error, error]
          break
        end
      end

      client_context = OpenSSL::SSL::SSLContext.new
      client_context.verify_mode = OpenSSL::SSL::VERIFY_NONE
      client_context.cert = OpenSSL::X509::Certificate.new(File.read(File.join(ssl_keys_dir, "client.crt")))
      client_context.key = OpenSSL::PKey::RSA.new(File.read(File.join(ssl_keys_dir, "client.key")))
      client_context.min_version = OpenSSL::SSL::TLS1_2_VERSION
      client_context.max_version = OpenSSL::SSL::TLS1_2_VERSION
      client_context.session_cache_mode = OpenSSL::SSL::SSLContext::SESSION_CACHE_CLIENT

      first_client = build_ssl_client(server, client_context)
      first_client.connect
      status, first_transport = results.pop
      expect(status).to eq(:ok)
      session = first_client.session
      first_client.close
      first_transport.close

      second_client = build_ssl_client(server, client_context, session)
      client_error = begin
        second_client.connect
        nil
      rescue => error
        error
      end
      status, second_transport = results.pop

      expect(status).to eq(:ok), "server accept failed: #{second_transport.inspect}"
      expect(client_error).to be_nil
      expect(second_client.session_reused?).to be(true)
    ensure
      first_client&.close
      first_transport&.close
      second_client&.close
      second_transport&.close if status == :ok
      server&.close
      stop_thread(accept_thread)
    end

    def build_server(client_timeout:, context: server_context)
      Thrift::SSLServerSocket.new("127.0.0.1", 0, context, client_timeout: client_timeout).tap(&:listen)
    end

    def server_context
      context = OpenSSL::SSL::SSLContext.new
      context.cert = OpenSSL::X509::Certificate.new(File.read(File.join(ssl_keys_dir, "server.crt")))
      context.key = OpenSSL::PKey::RSA.new(File.read(File.join(ssl_keys_dir, "server.key")))
      context
    end

    def build_ssl_client(server, context, session = nil)
      tcp_client = TCPSocket.new("127.0.0.1", server.handle.to_io.local_address.ip_port)
      OpenSSL::SSL::SSLSocket.new(tcp_client, context).tap do |ssl_client|
        ssl_client.sync_close = true
        ssl_client.session = session unless session.nil?
      end
    end

    def connect_ssl_client(server)
      tcp_client = TCPSocket.new("127.0.0.1", server.handle.to_io.local_address.ip_port)
      ssl_client = OpenSSL::SSL::SSLSocket.new(tcp_client, OpenSSL::SSL::SSLContext.new)
      ssl_client.sync_close = true
      ssl_client.connect
      [tcp_client, ssl_client]
    rescue
      ssl_client&.close
      tcp_client&.close
      raise
    end

    def capture_accept(server)
      Thread.new do
        [:ok, server.accept]
      rescue => error
        [:error, error]
      end
    end

    def stop_thread(thread)
      return if thread.nil?

      thread.kill
      thread.join
    end

    def ssl_keys_dir
      File.expand_path("../../../test/keys", __dir__)
    end
  end
end
