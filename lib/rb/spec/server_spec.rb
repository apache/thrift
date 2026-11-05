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
require "json"
require "openssl"
require "stringio"
require "timeout"

describe "Server" do
  describe Thrift::BaseServer do
    before(:each) do
      @processor = double("Processor")
      @serverTrans = double("ServerTransport")
      @trans = double("BaseTransport")
      @prot = double("BaseProtocol")
      @server = described_class.new(@processor, @serverTrans, @trans, @prot)
    end

    it "should default to BaseTransportFactory and BinaryProtocolFactory when not specified" do
      @server = Thrift::BaseServer.new(double("Processor"), double("BaseServerTransport"))
      expect(@server.instance_variable_get(:'@transport_factory')).to be_an_instance_of(Thrift::BaseTransportFactory)
      expect(@server.instance_variable_get(:'@protocol_factory')).to be_an_instance_of(Thrift::BinaryProtocolFactory)
    end

    it "should not serve" do
      expect { @server.serve }.to raise_error(NotImplementedError)
    end

    it "should provide a reasonable to_s" do
      expect(@serverTrans).to receive(:to_s).once.and_return("serverTrans")
      expect(@trans).to receive(:to_s).once.and_return("trans")
      expect(@prot).to receive(:to_s).once.and_return("prot")
      expect(@server.to_s).to eq("server(prot(trans(serverTrans)))")
    end
  end

  describe Thrift::SimpleServer do
    class EphemeralServerSocket < Thrift::ServerSocket
      def initialize(ready)
        super("127.0.0.1", 0)
        @ready = ready
      end

      def listen
        super
        @ready << handle.addr[1]
      end
    end

    class StopAfterVoidHandler
      attr_reader :calls

      def initialize
        @calls = 0
      end

      def voidMethod
        @calls += 1
        throw :stop
      end
    end

    before(:each) do
      @processor = double("Processor")
      @serverTrans = double("ServerTransport")
      @trans = double("BaseTransport")
      @prot = double("BaseProtocol")
      @client = double("Client")
      @server = described_class.new(@processor, @serverTrans, @trans, @prot)
    end

    it "should provide a reasonable to_s" do
      expect(@serverTrans).to receive(:to_s).once.and_return("serverTrans")
      expect(@trans).to receive(:to_s).once.and_return("trans")
      expect(@prot).to receive(:to_s).once.and_return("prot")
      expect(@server.to_s).to eq("simple(server(prot(trans(serverTrans))))")
    end

    it "should serve in the main thread" do
      expect(@serverTrans).to receive(:listen).ordered
      expect(@serverTrans).to receive(:accept).exactly(3).times.and_return(@client)
      expect(@trans).to receive(:get_transport).exactly(3).times.with(@client).and_return(@trans)
      expect(@prot).to receive(:get_protocol).exactly(3).times.with(@trans).and_return(@prot)
      x = 0
      expect(@processor).to receive(:process).exactly(3).times.with(@prot, @prot) do
        case (x += 1)
        when 1 then raise Thrift::TransportException
        when 2 then raise Thrift::ProtocolException
        when 3 then throw :stop
        end
      end
      expect(@trans).to receive(:close).exactly(3).times
      expect(@serverTrans).to receive(:close).ordered
      expect { @server.serve }.to throw_symbol(:stop)
    end

    it "should continue serving after accept raises Errno::ECONNRESET" do
      expect(@serverTrans).to receive(:listen).ordered
      expect(@serverTrans).to receive(:accept).ordered.and_raise(Errno::ECONNRESET)
      expect(@serverTrans).to receive(:accept).ordered.and_return(@client)
      expect(@trans).to receive(:get_transport).once.with(@client).and_return(@trans)
      expect(@prot).to receive(:get_protocol).once.with(@trans).and_return(@prot)
      expect(@processor).to receive(:process).once.with(@prot, @prot) { throw :stop }
      expect(@trans).to receive(:close).once
      expect(@serverTrans).to receive(:close).ordered
      expect { @server.serve }.to throw_symbol(:stop)
    end

    it "should continue serving after accept raises OpenSSL::SSL::SSLError" do
      expect(@serverTrans).to receive(:listen).ordered
      expect(@serverTrans).to receive(:accept).ordered.and_raise(OpenSSL::SSL::SSLError)
      expect(@serverTrans).to receive(:accept).ordered.and_return(@client)
      expect(@trans).to receive(:get_transport).once.with(@client).and_return(@trans)
      expect(@prot).to receive(:get_protocol).once.with(@trans).and_return(@prot)
      expect(@processor).to receive(:process).once.with(@prot, @prot) { throw :stop }
      expect(@trans).to receive(:close).once
      expect(@serverTrans).to receive(:close).ordered
      expect { @server.serve }.to throw_symbol(:stop)
    end

    [
      [
        "compact unknown type", Thrift::CompactProtocolFactory.new, proc do
          trans = Thrift::MemoryBufferTransport.new
          prot = Thrift::CompactProtocol.new(trans)
          prot.write_message_begin("unknown", Thrift::MessageTypes::CALL, 1)
          trans.write([0x1e, 0].pack("C*"))
          trans.read(trans.available)
        end,
      ],
      ["JSON unknown type", Thrift::JsonProtocolFactory.new, proc { '[1,"unknown",1,1,{"1":{"wat":0}}]' }],
      ["short JSON UUID", Thrift::JsonProtocolFactory.new, proc { '[1,"unknown",1,1,{"1":{"uid":"x"}}]' }],
    ].each do |failure_type, protocol_factory, malformed_request|
      it "closes a malformed #{failure_type} connection and continues accepting clients" do
        ready = Queue.new
        errors = Queue.new
        server_transport = EphemeralServerSocket.new(ready)
        handler = StopAfterVoidHandler.new
        processor = Thrift::Test::Srv::Processor.new(handler)
        server = Thrift::SimpleServer.new(processor, server_transport, nil, protocol_factory)
        server_thread = Thread.new do
          catch(:stop) { server.serve }
        rescue StandardError, ScriptError => error
          errors << error
        end
        server_thread.report_on_exception = false

        port = Timeout.timeout(2) { ready.pop }
        malformed_client = TCPSocket.new("127.0.0.1", port)
        malformed_client.write(malformed_request.call)
        malformed_client.close_write

        expect(IO.select([malformed_client], nil, nil, 2)).not_to be_nil
        peer_closed = begin
          malformed_client.readpartial(1)
          false
        rescue EOFError, Errno::ECONNRESET
          true
        end
        expect(peer_closed).to be(true)
        expect(server_thread).to be_alive

        valid_transport = Thrift::Socket.new("127.0.0.1", port)
        valid_transport.open
        valid_protocol = protocol_factory.get_protocol(valid_transport)
        Thrift::Test::Srv::Client.new(valid_protocol).send_voidMethod

        expect(server_thread.join(2)).to eq(server_thread)
        expect(handler.calls).to eq(1)
        expect(errors).to be_empty
      ensure
        malformed_client&.close
        valid_transport&.close
        server_transport&.close
        server_thread&.kill
        server_thread&.join
      end
    end

    [
      [
        "binary", Thrift::BinaryProtocolFactory.new, proc do
          method_name = [0xff, 0xfe].pack("C*")
          [0x80010000 | Thrift::MessageTypes::CALL].pack("N") +
            [method_name.bytesize].pack("N") + method_name + [1].pack("N") + [Thrift::Types::STOP].pack("C")
        end,
      ],
      [
        "compact", Thrift::CompactProtocolFactory.new, proc do
          method_name = [0xff, 0xfe].pack("C*")
          [0x82, 0x21, 0x01, method_name.bytesize].pack("C*") + method_name + [Thrift::Types::STOP].pack("C")
        end,
      ],
    ].each do |protocol_name, protocol_factory, invalid_request|
      it "answers a #{protocol_name} method name that is not valid UTF-8 with UNKNOWN_METHOD and continues accepting clients" do
        ready = Queue.new
        errors = Queue.new
        server_transport = EphemeralServerSocket.new(ready)
        handler = StopAfterVoidHandler.new
        processor = Thrift::Test::Srv::Processor.new(handler)
        server = Thrift::SimpleServer.new(processor, server_transport, nil, protocol_factory)
        server_thread = Thread.new do
          catch(:stop) { server.serve }
        rescue StandardError, ScriptError => error
          errors << error
        end
        server_thread.report_on_exception = false

        port = Timeout.timeout(2) { ready.pop }
        invalid_client = TCPSocket.new("127.0.0.1", port)
        invalid_client.write(invalid_request.call)
        invalid_client.close_write

        reply_bytes = begin
          Timeout.timeout(2) { invalid_client.read }
        rescue Errno::ECONNRESET
          ""
        end
        expect(reply_bytes).not_to be_empty
        reply = protocol_factory.get_protocol(Thrift::MemoryBufferTransport.new(reply_bytes))
        _name, message_type, seqid = reply.read_message_begin
        exception = Thrift::ApplicationException.new
        exception.read(reply)
        reply.read_message_end
        expect(message_type).to eq(Thrift::MessageTypes::EXCEPTION)
        expect(seqid).to eq(1)
        expect(exception.type).to eq(Thrift::ApplicationException::UNKNOWN_METHOD)
        expect(server_thread).to be_alive

        valid_transport = Thrift::Socket.new("127.0.0.1", port)
        valid_transport.open
        valid_protocol = protocol_factory.get_protocol(valid_transport)
        Thrift::Test::Srv::Client.new(valid_protocol).send_voidMethod

        expect(server_thread.join(2)).to eq(server_thread)
        expect(handler.calls).to eq(1)
        expect(errors).to be_empty
      ensure
        invalid_client&.close
        valid_transport&.close
        server_transport&.close
        server_thread&.kill
        server_thread&.join
      end
    end

    it "closes a zero-length framed connection and continues accepting clients" do
      ready = Queue.new
      errors = Queue.new
      server_transport = EphemeralServerSocket.new(ready)
      handler = StopAfterVoidHandler.new
      processor = Thrift::Test::Srv::Processor.new(handler)
      transport_factory = Thrift::FramedTransportFactory.new
      protocol_factory = Thrift::CompactProtocolFactory.new
      server = Thrift::SimpleServer.new(processor, server_transport, transport_factory, protocol_factory)
      server_thread = Thread.new do
        catch(:stop) { server.serve }
      rescue StandardError, ScriptError => error
        errors << error
      end
      server_thread.report_on_exception = false

      port = Timeout.timeout(2) { ready.pop }
      malformed_client = TCPSocket.new("127.0.0.1", port)
      malformed_client.write([0].pack("N"))
      malformed_client.close_write

      expect(IO.select([malformed_client], nil, nil, 2)).not_to be_nil
      expect(malformed_client.read).to eq("")
      expect(server_thread).to be_alive

      socket = Thrift::Socket.new("127.0.0.1", port)
      valid_transport = Thrift::FramedTransport.new(socket)
      valid_transport.open
      valid_protocol = Thrift::CompactProtocol.new(valid_transport)
      Thrift::Test::Srv::Client.new(valid_protocol).send_voidMethod

      expect(server_thread.join(2)).to eq(server_thread)
      expect(handler.calls).to eq(1)
      expect(errors).to be_empty
    ensure
      malformed_client&.close
      valid_transport&.close
      server_transport&.close
      server_thread&.kill
      server_thread&.join
    end

    it "closes a connection whose multiplexed dispatch fails and continues accepting clients" do
      ready = Queue.new
      errors = Queue.new
      server_transport = EphemeralServerSocket.new(ready)
      handler = StopAfterVoidHandler.new
      protocol_factory = Thrift::BinaryProtocolFactory.new
      processor = Thrift::MultiplexedProcessor.new
      processor.register_processor("Srv", Thrift::Test::Srv::Processor.new(handler))
      processor.register_default(double("FailingProcessor").tap { |p| allow(p).to receive(:process).and_raise(Thrift::Exception, "processor failed") })
      server = Thrift::SimpleServer.new(processor, server_transport, nil, protocol_factory)
      server_thread = Thread.new do
        catch(:stop) { server.serve }
      rescue StandardError, ScriptError => error
        errors << error
      end
      server_thread.report_on_exception = false

      # A call without a "service:" prefix goes to the default processor, which fails.
      unprefixed_request = Thrift::MemoryBufferTransport.new
      Thrift::Test::Srv::Client.new(protocol_factory.get_protocol(unprefixed_request)).send_voidMethod

      port = Timeout.timeout(2) { ready.pop }
      malformed_client = TCPSocket.new("127.0.0.1", port)
      malformed_client.write(unprefixed_request.read(unprefixed_request.available))
      malformed_client.close_write

      expect(IO.select([malformed_client], nil, nil, 2)).not_to be_nil
      peer_closed = begin
        malformed_client.readpartial(1)
        false
      rescue EOFError, Errno::ECONNRESET
        true
      end
      expect(peer_closed).to be(true)
      expect(server_thread).to be_alive

      valid_transport = Thrift::Socket.new("127.0.0.1", port)
      valid_transport.open
      valid_protocol = Thrift::MultiplexedProtocol.new(protocol_factory.get_protocol(valid_transport), "Srv")
      Thrift::Test::Srv::Client.new(valid_protocol).send_voidMethod

      expect(server_thread.join(2)).to eq(server_thread)
      expect(handler.calls).to eq(1)
      expect(errors).to be_empty
    ensure
      malformed_client&.close
      valid_transport&.close
      server_transport&.close
      server_thread&.kill
      server_thread&.join
    end

    # An application error that inherits from Exception, which no rescue of
    # the processor names.
    class HandlerFailure < Exception; end

    # Reads the first call it is handed and raises the given error for it;
    # hands every later call to the wrapped processor.
    class FailOnceProcessor
      def initialize(inner, error)
        @inner = inner
        @error = error
      end

      def process(iprot, oprot)
        if @error
          error = @error
          @error = nil
          iprot.read_message_begin
          iprot.skip(Thrift::Types::STRUCT)
          iprot.read_message_end
          raise error
        end
        @inner.process(iprot, oprot)
      end
    end

    def serve_simple_server(error)
      ready = Queue.new
      errors = Queue.new
      server_transport = EphemeralServerSocket.new(ready)
      handler = StopAfterVoidHandler.new
      protocol_factory = Thrift::BinaryProtocolFactory.new
      processor = FailOnceProcessor.new(Thrift::Test::Srv::Processor.new(handler), error)
      server = Thrift::SimpleServer.new(processor, server_transport, nil, protocol_factory, logger: Logger.new(IO::NULL))
      server_thread = Thread.new do
        catch(:stop) { server.serve }
      rescue Exception => e # rubocop:disable Lint/RescueException
        errors << e
      end
      server_thread.report_on_exception = false
      port = Timeout.timeout(2) { ready.pop }
      yield port, protocol_factory, server_thread, errors, handler, server_transport
    ensure
      server_transport&.close
      server_thread&.kill
      server_thread&.join
    end

    [NotImplementedError.new("processor not implemented"), HandlerFailure.new("handler failed")].each do |error|
      it "closes a connection whose processor raises #{error.class} and continues accepting clients" do
        serve_simple_server(error) do |port, protocol_factory, server_thread, errors, handler|
          failing_transport = Thrift::Socket.new("127.0.0.1", port)
          failing_transport.open
          Thrift::Test::Srv::Client.new(protocol_factory.get_protocol(failing_transport)).send_voidMethod

          valid_transport = Thrift::Socket.new("127.0.0.1", port)
          valid_transport.open
          Thrift::Test::Srv::Client.new(protocol_factory.get_protocol(valid_transport)).send_voidMethod

          expect(server_thread.join(2)).to eq(server_thread)
          expect(errors).to be_empty
          expect(handler.calls).to eq(1)
        ensure
          failing_transport&.close
          valid_transport&.close
        end
      end
    end

    # serve runs in the caller's thread, which gets Interrupt on Ctrl-C.
    [SystemExit.new(1), Interrupt.new].each do |error|
      it "ends serve when its processor raises #{error.class}" do
        serve_simple_server(error) do |port, protocol_factory, server_thread, errors, _handler, server_transport|
          failing_transport = Thrift::Socket.new("127.0.0.1", port)
          failing_transport.open
          Thrift::Test::Srv::Client.new(protocol_factory.get_protocol(failing_transport)).send_voidMethod

          expect(server_thread.join(2)).to eq(server_thread)
          expect(errors.pop).to equal(error)
          expect(server_transport).to be_closed
        ensure
          failing_transport&.close
        end
      end
    end

    it "ends serve when a Timeout around it expires while it reads a request" do
      ready = Queue.new
      reads = Queue.new
      errors = Queue.new
      server_transport = EphemeralServerSocket.new(ready)
      processor = Thrift::Test::Srv::Processor.new(StopAfterVoidHandler.new)
      server = Thrift::SimpleServer.new(processor, server_transport, nil, nil, logger: Logger.new(IO::NULL))
      allow(server).to receive(:track_read).and_wrap_original do |track, client, reading|
        track.call(client, reading).tap { reads << true if reading }
      end
      server_thread = Thread.new do
        Timeout.timeout(1) { server.serve }
      rescue Exception => e # rubocop:disable Lint/RescueException
        errors << e
      end
      server_thread.report_on_exception = false
      port = Timeout.timeout(2) { ready.pop }
      client = Thrift::Socket.new("127.0.0.1", port)
      client.open
      # The timeout expires while serve waits for this client's request.
      Timeout.timeout(1) { reads.pop }

      expect(server_thread.join(2)).to eq(server_thread)
      expect(errors.pop).to be_a(Timeout::Error)
    ensure
      client&.close
      server_transport&.close
      server_thread&.kill
      server_thread&.join
    end
  end

  describe Thrift::ThreadedServer do
    before(:each) do
      # These examples run stubbed thread blocks on the example thread.
      allow(Thread.current).to receive(:name=)
      @processor = double("Processor")
      @serverTrans = double("ServerTransport")
      @trans = double("BaseTransport")
      @prot = double("BaseProtocol")
      @client = double("Client")
      @server = described_class.new(@processor, @serverTrans, @trans, @prot)
    end

    it "should provide a reasonable to_s" do
      expect(@serverTrans).to receive(:to_s).once.and_return("serverTrans")
      expect(@trans).to receive(:to_s).once.and_return("trans")
      expect(@prot).to receive(:to_s).once.and_return("prot")
      expect(@server.to_s).to eq("threaded(server(prot(trans(serverTrans))))")
    end

    it "should serve using threads" do
      expect(@serverTrans).to receive(:listen).ordered
      expect(@serverTrans).to receive(:accept).exactly(3).times.and_return(@client)
      expect(@trans).to receive(:get_transport).exactly(3).times.with(@client).and_return(@trans)
      expect(@prot).to receive(:get_protocol).exactly(3).times.with(@trans).and_return(@prot)
      expect(Thread).to receive(:new).with(@prot, @trans).exactly(3).times.and_yield(@prot, @trans)
      x = 0
      expect(@processor).to receive(:process).exactly(3).times.with(@prot, @prot) do
        case (x += 1)
        when 1 then raise Thrift::TransportException
        when 2 then raise Thrift::ProtocolException
        when 3 then throw :stop
        end
      end
      expect(@trans).to receive(:close).exactly(3).times
      expect(@serverTrans).to receive(:close).ordered
      expect { @server.serve }.to throw_symbol(:stop)
    end

    it "should continue serving after accept raises Errno::ECONNRESET" do
      expect(@serverTrans).to receive(:listen).ordered
      expect(@serverTrans).to receive(:accept).ordered.and_raise(Errno::ECONNRESET)
      expect(@serverTrans).to receive(:accept).ordered.and_return(@client)
      expect(@trans).to receive(:get_transport).once.with(@client).and_return(@trans)
      expect(@prot).to receive(:get_protocol).once.with(@trans).and_return(@prot)
      expect(Thread).to receive(:new).with(@prot, @trans).once.and_yield(@prot, @trans)
      expect(@processor).to receive(:process).once.with(@prot, @prot) { throw :stop }
      expect(@trans).to receive(:close).once
      expect(@serverTrans).to receive(:close).ordered
      expect { @server.serve }.to throw_symbol(:stop)
    end

    it "should continue serving after accept raises OpenSSL::SSL::SSLError" do
      expect(@serverTrans).to receive(:listen).ordered
      expect(@serverTrans).to receive(:accept).ordered.and_raise(OpenSSL::SSL::SSLError)
      expect(@serverTrans).to receive(:accept).ordered.and_return(@client)
      expect(@trans).to receive(:get_transport).once.with(@client).and_return(@trans)
      expect(@prot).to receive(:get_protocol).once.with(@trans).and_return(@prot)
      expect(Thread).to receive(:new).with(@prot, @trans).once.and_yield(@prot, @trans)
      expect(@processor).to receive(:process).once.with(@prot, @prot) { throw :stop }
      expect(@trans).to receive(:close).once
      expect(@serverTrans).to receive(:close).ordered
      expect { @server.serve }.to throw_symbol(:stop)
    end
  end

  describe Thrift::ThreadPoolServer do
    before(:each) do
      # These examples run stubbed thread blocks on the example thread.
      allow(Thread.current).to receive(:name=)
      @processor = double("Processor")
      @server_trans = double("ServerTransport")
      @trans = double("BaseTransport")
      @prot = double("BaseProtocol")
      @client = double("Client")
      @server = described_class.new(@processor, @server_trans, @trans, @prot)
      sleep(0.15)
    end

    it "should provide a reasonable to_s" do
      expect(@server_trans).to receive(:to_s).once.and_return("server_trans")
      expect(@trans).to receive(:to_s).once.and_return("trans")
      expect(@prot).to receive(:to_s).once.and_return("prot")
      expect(@server.to_s).to eq("threadpool(server(prot(trans(server_trans))))")
    end

    it "should serve inside a thread" do
      exception_q = @server.instance_variable_get(:@exception_q)
      expect_any_instance_of(described_class).to receive(:serve) do
        exception_q.push(StandardError.new("ERROR"))
      end
      expect { @server.rescuable_serve }.to(raise_error("ERROR"))
      sleep(0.15)
    end

    it "should avoid running the server twice when retrying rescuable_serve" do
      exception_q = @server.instance_variable_get(:@exception_q)
      expect_any_instance_of(described_class).to receive(:serve) do
        exception_q.push(StandardError.new("ERROR1"))
        exception_q.push(StandardError.new("ERROR2"))
      end
      expect { @server.rescuable_serve }.to(raise_error("ERROR1"))
      expect { @server.rescuable_serve }.to(raise_error("ERROR2"))
      # The server thread pushes nil once serve has returned.
      expect(Timeout.timeout(2) { exception_q.pop }).to be_nil
    end

    it "should serve using a thread pool" do
      thread_q = double("SizedQueue")
      exception_q = double("Queue")
      logger = double("Logger")
      @server.instance_variable_set(:@thread_q, thread_q)
      @server.instance_variable_set(:@exception_q, exception_q)
      @server.instance_variable_set(:@logger, logger)
      expect(@server_trans).to receive(:listen).ordered
      expect(thread_q).to receive(:push).with(:token)
      expect(thread_q).to receive(:pop)
      expect(Thread).to receive(:new).with(0).and_yield(0)
      expect(@server_trans).to receive(:accept).exactly(3).times.and_return(@client)
      expect(@trans).to receive(:get_transport).exactly(3).times.and_return(@trans)
      expect(@prot).to receive(:get_protocol).exactly(3).times.and_return(@prot)
      x = 0
      error = RuntimeError.new("Stopped")
      expect(@processor).to receive(:process).exactly(3).times.with(@prot, @prot) do
        case (x += 1)
        when 1 then raise Thrift::TransportException
        when 2 then raise Thrift::ProtocolException
        when 3 then raise error
        end
      end
      expect(@trans).to receive(:close).exactly(3).times
      # Only rescuable_serve reads the exception queue, so serve logs the error instead.
      allow(exception_q).to receive(:push).and_throw(:stop)
      expect(logger).to receive(:error).with("Error while serving a client connection: #{error.inspect}").and_throw(:stop)
      expect(@server_trans).to receive(:close)
      expect { @server.serve }.to(throw_symbol(:stop))
      expect(exception_q).not_to have_received(:push)
    end

    [OpenSSL::SSL::SSLError, Errno::ECONNRESET, Errno::EPIPE].each do |error_class|
      it "should keep the worker accepting after accept raises #{error_class}" do
        exception_q = @server.instance_variable_get(:@exception_q)
        expect(@server_trans).to receive(:listen).ordered
        expect(@server_trans).to receive(:accept).ordered.and_raise(error_class)
        expect(@server_trans).to receive(:accept).ordered.and_return(@client)
        expect(@trans).to receive(:get_transport).once.with(@client).and_return(@trans)
        expect(@prot).to receive(:get_protocol).once.with(@trans).and_return(@prot)
        # The first worker accepts the next client; no replacement is spawned.
        expect(Thread).to receive(:new).with(0).once.and_yield(0)
        expect(@processor).to receive(:process).once.with(@prot, @prot) { throw :stop }
        expect(@trans).to receive(:close).once
        expect(@server_trans).to receive(:close)

        catch(:stop) { @server.serve }

        expect(exception_q).to be_empty
      end
    end

    it "accepts a logger" do
      logger = Logger.new(StringIO.new)
      server = described_class.new(@processor, @server_trans, @trans, @prot, 1, logger: logger)
      expect(server.instance_variable_get(:@logger)).to equal(logger)
    end

    context "with client connections" do
      before(:each) do
        @threads = ThreadGroup.new
        @ready = Queue.new
        @log = StringIO.new
        @protocol_factory = Thrift::BinaryProtocolFactory.new
        processor = Thrift::MultiplexedProcessor.new
        processor.register_processor("Srv", Thrift::Test::Srv::Processor.new(double("Handler", voidMethod: nil)))
        processor.register_default(double("FailingProcessor").tap { |p| allow(p).to receive(:process).and_raise(Thrift::Exception, "processor failed") })
        @server_transport = EphemeralServerSocket.new(@ready)
        # With one worker, a replacement worker starts only after the failed one is done.
        @pool_server = described_class.new(processor, @server_transport, nil, @protocol_factory, 1)
        @pool_server.instance_variable_set(:@logger, Logger.new(@log))
      end

      after(:each) do
        until (threads = @threads.list).empty?
          threads.each(&:kill)
          threads.each(&:join)
        end
        @server_transport.close
      end

      def in_server_threads
        previous_group = Thread.current.group
        # Children inherit the group before their thread blocks can run.
        @threads.add(Thread.current)
        yield
      ensure
        previous_group.add(Thread.current)
      end

      # A call without a "service:" prefix goes to the default processor, which fails.
      def send_unprefixed_call(port)
        request = Thrift::MemoryBufferTransport.new
        Thrift::Test::Srv::Client.new(@protocol_factory.get_protocol(request)).send_voidMethod
        client = TCPSocket.new("127.0.0.1", port)
        client.write(request.read(request.available))
        client.close_write

        expect(IO.select([client], nil, nil, 2)).not_to be_nil
        peer_closed = begin
          client.readpartial(1)
          false
        rescue EOFError, Errno::ECONNRESET
          true
        end
        expect(peer_closed).to be(true)
      ensure
        client&.close
      end

      def call_void_method(port)
        transport = Thrift::Socket.new("127.0.0.1", port)
        transport.open
        protocol = Thrift::MultiplexedProtocol.new(@protocol_factory.get_protocol(transport), "Srv")
        Timeout.timeout(2) { Thrift::Test::Srv::Client.new(protocol).voidMethod }
      ensure
        transport&.close
      end

      it "logs a failed connection under serve and keeps serving without keeping the error" do
        server_thread = in_server_threads { Thread.new { @pool_server.serve } }
        port = Timeout.timeout(2) { @ready.pop }

        send_unprefixed_call(port)
        call_void_method(port)

        expect(server_thread).to be_alive
        expect(@pool_server.instance_variable_get(:@exception_q).size).to eq(0)
        expect(@log.string).to include(
          "Error while serving a client connection: #<Thrift::Exception: processor failed>",
        )
      end

      it "relays a worker exception to rescuable_serve" do
        relayed = Queue.new
        in_server_threads do
          Thread.new do
            @pool_server.rescuable_serve
          rescue StandardError => e
            relayed << e
          end
        end
        port = Timeout.timeout(2) { @ready.pop }

        send_unprefixed_call(port)
        error = Timeout.timeout(2) { relayed.pop }

        expect(error).to be_a(Thrift::Exception)
        expect(error.message).to eq("processor failed")
        call_void_method(port)
        expect(@log.string).to be_empty
      end

      it "does not relay a client reset during accept to rescuable_serve" do
        relayed = Queue.new
        accepts = 0
        allow(@server_transport).to receive(:accept).and_wrap_original do |accept|
          # The client went away before the server could accept it.
          raise Errno::ECONNRESET if (accepts += 1) == 1

          accept.call
        end
        caller_thread = in_server_threads do
          Thread.new do
            @pool_server.rescuable_serve
          rescue StandardError => e
            relayed << e
          end
        end
        port = Timeout.timeout(2) { @ready.pop }

        call_void_method(port)

        # A relayed error would end rescuable_serve in the caller's thread.
        expect(caller_thread.join(0.2)).to be_nil
        expect(relayed).to be_empty
        expect(@log.string).to be_empty
      end

      it "returns from serve once the server transport is closed and the running call has finished" do
        entered = Queue.new
        release = Queue.new
        handler = Object.new
        handler.define_singleton_method(:voidMethod) do
          entered << nil
          release.pop
        end
        processor = Thrift::MultiplexedProcessor.new
        processor.register_processor("Srv", Thrift::Test::Srv::Processor.new(handler))
        # One worker serves the call while the other waits in accept.
        server = described_class.new(processor, @server_transport, nil, @protocol_factory, 2, logger: Logger.new(@log))
        server_thread = in_server_threads { Thread.new { server.serve } }
        port = Timeout.timeout(2) { @ready.pop }
        client_thread = Thread.new { call_void_method(port) }
        Timeout.timeout(2) { entered.pop }

        @server_transport.close

        # serve waits for the worker that is still serving the call.
        expect(server_thread.join(0.3)).to be_nil
        release << nil
        expect(client_thread.join(2)).not_to be_nil
        expect(server_thread.join(2)).not_to be_nil
        expect(server_thread.value).to be_nil
        expect(@log.string).to be_empty
      end

      it "returns from rescuable_serve once the server transport is closed" do
        returned = Queue.new
        in_server_threads do
          Thread.new do
            returned << @pool_server.rescuable_serve
          rescue StandardError => e
            returned << e
          end
        end
        Timeout.timeout(2) { @ready.pop }

        @server_transport.close

        expect(Timeout.timeout(2) { returned.pop }).to be_nil
        # The background serve thread and its workers have ended too.
        Timeout.timeout(2) { sleep(0.01) until @threads.list.empty? }
        expect(@log.string).to be_empty
      end

      it "relays an IOError from a call that fails after the server transport is closed" do
        entered = Queue.new
        release = Queue.new
        processor = double("Processor")
        allow(processor).to receive(:process) do
          entered << nil
          release.pop
          raise IOError, "processor failed"
        end
        server = described_class.new(processor, @server_transport, nil, @protocol_factory, 1, logger: Logger.new(@log))
        results = Queue.new
        in_server_threads do
          Thread.new do
            2.times do
              results << server.rescuable_serve
            rescue StandardError => e
              results << e
            end
          end
        end
        port = Timeout.timeout(2) { @ready.pop }
        client = TCPSocket.new("127.0.0.1", port)
        Timeout.timeout(2) { entered.pop }

        @server_transport.close
        release << nil

        error = Timeout.timeout(2) { results.pop }
        expect(error).to be_a(IOError)
        expect(error.message).to eq("processor failed")
        # The worker started in its place finds the transport closed, so serve returns.
        expect(Timeout.timeout(2) { results.pop }).to be_nil
        Timeout.timeout(2) { sleep(0.01) until @threads.list.empty? }
        expect(@log.string).to be_empty
      ensure
        client&.close
      end
    end
  end

  describe "when closing a client connection fails" do
    # Answers each 4-byte request with "pong" once the example releases it.
    class PongAfterReleaseProcessor
      def initialize(handled, release)
        @handled = handled
        @release = release
      end

      def process(iprot, oprot)
        iprot.trans.read_all(4)
        @handled << Thread.current
        @release.pop
        oprot.trans.write("pong")
        oprot.trans.flush
      end
    end

    class RecordingServerSocket < EphemeralServerSocket
      def initialize(ready, accepted)
        super(ready)
        @accepted = accepted
      end

      def accept
        super.tap { |client| @accepted << client.handle }
      end
    end

    before(:each) do
      @threads = ThreadGroup.new
      @ready = Queue.new
      @accepted = Queue.new
      @handled = Queue.new
      @release = Queue.new
      @errors = Queue.new
      @log = StringIO.new
      @processor = PongAfterReleaseProcessor.new(@handled, @release)
      @server_transport = RecordingServerSocket.new(@ready, @accepted)
      @transport_factory = Thrift::BufferedTransportFactory.new
    end

    after(:each) do
      until (threads = @threads.list).empty?
        threads.each(&:kill)
        threads.each(&:join)
      end
      @server_transport.close
    end

    def start_server(server)
      previous_group = Thread.current.group
      # Children inherit the group before their thread blocks can run.
      @threads.add(Thread.current)
      Thread.new do
        server.serve
      rescue StandardError => e
        @errors << e
      end
    ensure
      previous_group.add(Thread.current)
    end

    # The server's reply to the first client fails, so closing its buffered
    # transport cannot flush. Returns the threads that served each client.
    def reset_first_client_then_call_another(server)
      server_thread = start_server(server)
      port = Timeout.timeout(2) { @ready.pop }

      dropped = TCPSocket.new("127.0.0.1", port)
      dropped.write("ping")
      server_side = Timeout.timeout(2) { @accepted.pop }
      dropped_handler = Timeout.timeout(2) { @handled.pop }
      dropped.setsockopt(Socket::SOL_SOCKET, Socket::SO_LINGER, [1, 0].pack("ii"))
      dropped.close
      # Reply only once the server sees the reset.
      expect(IO.select([server_side], nil, nil, 2)).not_to be_nil
      @release << :reply

      second = TCPSocket.new("127.0.0.1", port)
      second.write("ping")
      @release << :reply
      expect(Timeout.timeout(2) { second.read(4) }).to eq("pong")
      [server_thread, dropped_handler, Timeout.timeout(2) { @handled.pop }]
    ensure
      dropped&.close
      second&.close
    end

    def expect_closed_stream_logged_at_debug
      expect(@log.string).to include(
        "DEBUG -- : Error while closing a client connection: #<Thrift::TransportException::NotOpen: closed stream>",
      )
    end

    it "keeps SimpleServer accepting clients" do
      server = Thrift::SimpleServer.new(@processor, @server_transport, @transport_factory, logger: Logger.new(@log))

      server_thread, = reset_first_client_then_call_another(server)

      expect(server_thread).to be_alive
      expect(@errors).to be_empty
      expect_closed_stream_logged_at_debug
    end

    it "ends the ThreadedServer connection thread without an exception" do
      server = Thrift::ThreadedServer.new(@processor, @server_transport, @transport_factory, logger: Logger.new(@log))

      server_thread, dropped_handler, = reset_first_client_then_call_another(server)

      expect(dropped_handler.join(2)).to equal(dropped_handler)
      expect(server_thread).to be_alive
      expect_closed_stream_logged_at_debug
    end

    it "keeps the ThreadPoolServer worker serving clients" do
      server = Thrift::ThreadPoolServer.new(@processor, @server_transport, @transport_factory, nil, 1, logger: Logger.new(@log))

      server_thread, dropped_handler, second_handler = reset_first_client_then_call_another(server)

      expect(second_handler).to equal(dropped_handler)
      expect(server_thread).to be_alive
      expect(@log.string).not_to include("Error in thread pool worker")
      expect_closed_stream_logged_at_debug
    end

    [Thrift::SimpleServer, Thrift::ThreadedServer, Thrift::ThreadPoolServer].each do |server_class|
      it "logs an unexpected #{server_class.name.split("::").last} close error at error level" do
        failing_close = Class.new(Thrift::BaseTransportFactory) do
          def get_transport(socket)
            Thrift::BufferedTransport.new(socket).tap do |transport|
              transport.define_singleton_method(:close) do
                super()
                raise "close bug"
              end
            end
          end
        end
        logged = Queue.new
        logger = Logger.new(@log)
        logger.formatter = proc do |severity, _, _, message|
          logged << "#{severity} #{message}"
          ""
        end
        start_server(server_class.new(@processor, @server_transport, failing_close.new, logger: logger))
        port = Timeout.timeout(2) { @ready.pop }

        client = TCPSocket.new("127.0.0.1", port)
        client.write("ping")
        @release << :reply
        expect(Timeout.timeout(2) { client.read(4) }).to eq("pong")
        client.close

        expect(Timeout.timeout(2) { logged.pop }).to eq(
          "ERROR Error while closing a client connection: #<RuntimeError: close bug>",
        )
      ensure
        client&.close
      end
    end
  end

  describe "when a factory fails for an accepted client" do
    # Fails for the first client, then hands out the socket itself.
    class FailingOnceTransportFactory < Thrift::BaseTransportFactory
      def get_transport(transport)
        return transport if @failed

        @failed = true
        raise "transport factory bug"
      end
    end

    # Reports each close of the buffered transports it makes.
    class CloseReportingTransportFactory < Thrift::BufferedTransportFactory
      def initialize(closed)
        super()
        @closed = closed
      end

      def get_transport(transport)
        closed = @closed
        super.tap do |buffered|
          buffered.define_singleton_method(:close) do
            closed << self
            super()
          end
        end
      end
    end

    class FailingOnceProtocolFactory < Thrift::BinaryProtocolFactory
      def get_protocol(trans)
        return super if @failed

        @failed = true
        raise "protocol factory bug"
      end
    end

    before(:each) do
      @threads = ThreadGroup.new
      @ready = Queue.new
      @accepted = Queue.new
      @closed = Queue.new
      @handled = Queue.new
      @release = Queue.new
      @errors = Queue.new
      @log = StringIO.new
      @processor = PongAfterReleaseProcessor.new(@handled, @release)
      @server_transport = RecordingServerSocket.new(@ready, @accepted)
    end

    after(:each) do
      until (threads = @threads.list).empty?
        threads.each(&:kill)
        threads.each(&:join)
      end
      @server_transport.close
    end

    # Serves with a +failing+ ("transport" or "protocol") factory that raises
    # for the first client. Returns the port.
    def start_server(server_class, failing, *args)
      factories = if failing == "transport"
        [FailingOnceTransportFactory.new, nil]
      else
        [CloseReportingTransportFactory.new(@closed), FailingOnceProtocolFactory.new]
      end
      server = server_class.new(@processor, @server_transport, *factories, *args, logger: Logger.new(@log))
      previous_group = Thread.current.group
      # Children inherit the group before their thread blocks can run.
      @threads.add(Thread.current)
      Thread.new do
        server.serve
      rescue StandardError => e
        @errors << e
      end
      Timeout.timeout(2) { @ready.pop }
    ensure
      previous_group.add(Thread.current)
    end

    # RecordingServerSocket keeps the accepted socket, so only the server can
    # have closed it, not the garbage collector.
    def expect_first_client_closed(port, failing)
      client = TCPSocket.new("127.0.0.1", port)
      server_side = Timeout.timeout(2) { @accepted.pop }
      expect(IO.select([client], nil, nil, 2)).not_to be_nil
      expect(client.read_nonblock(1, exception: false)).to be_nil
      expect(server_side).to be_closed
      # A transport made before the failure owns the socket and closes it.
      expect(@closed.size).to eq(failing == "protocol" ? 1 : 0)
    ensure
      client&.close
    end

    %w[transport protocol].each do |failing|
      [Thrift::SimpleServer, Thrift::ThreadedServer].each do |server_class|
        it "closes the client and ends #{server_class.name.split("::").last} with the error of its #{failing} factory" do
          port = start_server(server_class, failing)

          expect_first_client_closed(port, failing)

          error = Timeout.timeout(2) { @errors.pop }
          expect(error).to be_a(RuntimeError)
          expect(error.message).to eq("#{failing} factory bug")
          expect(@log.string).to be_empty
        end
      end

      it "closes the client, logs the error of its #{failing} factory and keeps ThreadPoolServer serving" do
        port = start_server(Thrift::ThreadPoolServer, failing, 1)

        expect_first_client_closed(port, failing)

        second = TCPSocket.new("127.0.0.1", port)
        second.write("ping")
        @release << :reply
        expect(Timeout.timeout(2) { second.read(4) }).to eq("pong")
        expect(@log.string.lines.grep(/ERROR/)).to contain_exactly(
          a_string_including("Error in thread pool worker: #<RuntimeError: #{failing} factory bug>"),
        )
        expect(@errors).to be_empty
      ensure
        second&.close
      end
    end
  end

  describe "#shutdown" do
    # Reads a 4-byte request, lets the example stop the server from the
    # handler, and answers "pong".
    class ShutdownFromHandlerProcessor
      attr_accessor :server

      def process(iprot, oprot)
        iprot.trans.read_all(4)
        server.shutdown(0)
        oprot.trans.write("pong")
        oprot.trans.flush
      end
    end

    class ShutdownDuringAcceptServerSocket < EphemeralServerSocket
      attr_accessor :server

      def accept
        super.tap { server.shutdown(0) }
      end
    end

    class EphemeralSSLServerSocket < Thrift::SSLServerSocket
      def initialize(ready)
        keys = File.expand_path("../../../test/keys", __dir__)
        context = OpenSSL::SSL::SSLContext.new.tap do |ctx|
          ctx.cert = OpenSSL::X509::Certificate.new(File.read(File.join(keys, "server.crt")))
          ctx.key = OpenSSL::PKey.read(File.read(File.join(keys, "server.key")))
        end
        super("127.0.0.1", 0, context)
        @ready = ready
      end

      def listen
        super
        @ready << handle.to_io.addr[1]
      end
    end

    before(:each) do
      @threads = ThreadGroup.new
      @ready = Queue.new
      @handled = Queue.new
      @release = Queue.new
      @log = StringIO.new
      @processor = PongAfterReleaseProcessor.new(@handled, @release)
      @server_transport = EphemeralServerSocket.new(@ready)
      @transport_factory = Thrift::BufferedTransportFactory.new
    end

    after(:each) do
      until (threads = @threads.list).empty?
        threads.each(&:kill)
        threads.each(&:join)
      end
      @server_transport.close
    end

    def in_server_threads
      previous_group = Thread.current.group
      # Children inherit the group before their thread blocks can run.
      @threads.add(Thread.current)
      yield
    ensure
      previous_group.add(Thread.current)
    end

    # Starts serve in a thread whose value is what serve returned.
    def start_server(server)
      thread = in_server_threads { Thread.new { server.serve } }
      [thread, Timeout.timeout(2) { @ready.pop }]
    end

    def connect(port)
      TCPSocket.new("127.0.0.1", port).tap { |client| @clients << client }
    end

    def expect_closed_by_server(client)
      expect(IO.select([client], nil, nil, 2)).not_to be_nil
      data = begin
        client.read_nonblock(4)
      rescue EOFError, Errno::ECONNRESET
        nil
      end
      expect(data).to be_nil
    end

    def expect_serve_returned(server_thread)
      expect(server_thread.join(2)).to equal(server_thread)
      expect(server_thread.value).to be_nil
    end

    around(:each) do |example|
      @clients = []
      example.run
    ensure
      @clients.each(&:close)
    end

    it "drops a request if shutdown starts before the socket read returns" do
      read = Queue.new
      resume = Queue.new
      allow(@server_transport).to receive(:accept).and_wrap_original do |accept|
        accept.call.tap do |socket|
          allow(socket.handle).to receive(:read_nonblock).and_wrap_original do |receive, size|
            receive.call(size).tap do
              read << true
              resume.pop
            end
          end
        end
      end
      server = Thrift::SimpleServer.new(@processor, @server_transport, @transport_factory)
      thread, port = start_server(server)
      client = connect(port)
      client.write("ping")
      Timeout.timeout(2) { read.pop }

      stop = server.shutdown(0, false)
      Timeout.timeout(2) { sleep 0.01 until @server_transport.closed? }
      @release << :reply
      resume << true

      expect_serve_returned(thread)
      expect(@handled).to be_empty
      expect_closed_by_server(client)
      expect(stop.join(2)).to equal(stop)
    end

    it "lets a call from the read buffer reply even if the client sends more data" do
      skip unless defined?(UNIXSocket)

      # On Linux a write to a UNIX socket whose peer shut down reads fails
      # with EPIPE. Queue both requests before the first read fills the buffer.
      client, peer = UNIXSocket.pair
      @clients.push(client, peer)
      socket = Thrift::UNIXSocket.new(nil)
      socket.handle = peer
      allow(@server_transport).to receive(:accept).and_return(socket)
      client.write("pingping")
      server = Thrift::SimpleServer.new(@processor, @server_transport, @transport_factory)
      thread, = start_server(server)
      @release << :reply
      2.times { Timeout.timeout(2) { @handled.pop } }
      expect(Timeout.timeout(2) { client.read(4) }).to eq("pong")

      stop = server.shutdown(0, false)
      Timeout.timeout(2) { sleep 0.01 until @server_transport.closed? }
      client.write("ping")
      @release << :reply

      expect(Timeout.timeout(2) { client.read(4) }).to eq("pong")
      expect_closed_by_server(client)
      expect_serve_returned(thread)
      expect(stop.join(2)).to equal(stop)
      expect(@handled).to be_empty
    end

    it "waits for the threaded connection to finish closing" do
      closing = Queue.new
      release = Queue.new
      factory = Thrift::BufferedTransportFactory.new
      allow(factory).to receive(:get_transport).and_wrap_original do |get, client|
        get.call(client).tap do |trans|
          trans.define_singleton_method(:close) do
            closing << true
            release.pop
            super()
          end
        end
      end
      server = Thrift::ThreadedServer.new(@processor, @server_transport, factory)
      thread, port = start_server(server)
      client = connect(port)
      client.write("ping")
      Timeout.timeout(2) { @handled.pop }
      stop = server.shutdown(0, false)
      @release << :reply
      Timeout.timeout(2) { closing.pop }
      expect(thread.join(0.1)).to be_nil
      release << true
      expect_serve_returned(thread)
      expect(stop.join(2)).to equal(stop)
    end

    it "returns from rescuable_serve after shutdown" do
      server = Thrift::ThreadPoolServer.new(@processor, @server_transport, @transport_factory, nil, 1)
      thread = in_server_threads { Thread.new { server.rescuable_serve } }
      Timeout.timeout(2) { @ready.pop }
      server.shutdown
      expect_serve_returned(thread)
    end

    it "starts no pool worker in place of one cut off after the timeout" do
      server = Thrift::ThreadPoolServer.new(@processor, @server_transport, @transport_factory, nil, 1, logger: Logger.new(@log))
      server_thread, port = start_server(server)
      client = connect(port)
      client.write("ping")
      Timeout.timeout(2) { @handled.pop }
      allow(Thread).to receive(:new).and_call_original

      # Without Timeout, which can start a thread of its own.
      server.shutdown(0.05)

      expect_serve_returned(server_thread)
      expect(Thread).not_to have_received(:new)
    end

    [Thrift::SimpleServer, Thrift::ThreadedServer, Thrift::ThreadPoolServer].each do |server_class|
      kind = server_class.name.split("::").last

      context "on #{kind}" do
        let(:server) { server_class.new(@processor, @server_transport, @transport_factory, logger: Logger.new(@log)) }

        it "does not process the next buffered request" do
          server_thread, port = start_server(server)
          client = connect(port)
          client.write("pingping")
          Timeout.timeout(2) { @handled.pop }
          stop = server.shutdown(0, false)
          Timeout.timeout(2) { sleep 0.01 until @server_transport.closed? }
          2.times { @release << :reply }
          expect(Timeout.timeout(2) { client.read }).to eq("pong")
          expect(@handled).to be_empty
          expect_serve_returned(server_thread)
          expect(stop.join(2)).to equal(stop)
        end

        it "does not serve a request that arrives after shutdown began" do
          server_thread, port = start_server(server)
          client = connect(port)
          client.write("ping")
          Timeout.timeout(2) { @handled.pop }

          stop = server.shutdown(0, false)
          Timeout.timeout(2) { sleep 0.01 until @server_transport.closed? }
          client.write("ping")
          2.times { @release << :reply }

          expect(Timeout.timeout(2) { client.read(4) }).to eq("pong")
          expect_closed_by_server(client)
          expect_serve_returned(server_thread)
          expect(stop.join(2)).to equal(stop)
          expect(@handled).to be_empty
        end

        it "honors the first shutdown even before its thread runs" do
          stop = server.shutdown(0, false)
          expect(server.shutdown(1, false)).to be_nil
          expect(stop.join(2).name).to eq("thrift.shutdown")
        end

        it "stops accepting, lets a running call reply, and then returns from serve" do
          server_thread, port = start_server(server)
          client = connect(port)
          client.write("ping")
          Timeout.timeout(2) { @handled.pop }

          shutdown_thread = server.shutdown(0, false)
          Timeout.timeout(2) { sleep 0.01 until @server_transport.closed? }

          # IO#close releases the descriptor only once the threads blocked in
          # accept on it have left, so connecting can still succeed briefly.
          # A connect that lands while the listener closes is reset instead
          # of refused.
          expect do
            Timeout.timeout(2) do
              loop do
                TCPSocket.new("127.0.0.1", port).close
                sleep 0.01
              end
            end
          end.to raise_error(SystemCallError) { |e| expect([Errno::ECONNREFUSED, Errno::ECONNRESET]).to include(e.class) }
          # serve waits for the running call
          expect(server_thread.join(0.2)).to be_nil
          @release << :reply
          expect(Timeout.timeout(2) { client.read(4) }).to eq("pong")
          expect_closed_by_server(client)
          expect_serve_returned(server_thread)
          expect(shutdown_thread.join(2)).to equal(shutdown_thread)
          expect(@log.string).not_to include("ERROR")
        end

        it "closes an idle connection at once" do
          server_thread, port = start_server(server)
          client = connect(port)
          client.write("ping")
          handler = Timeout.timeout(2) { @handled.pop }
          @release << :reply
          expect(Timeout.timeout(2) { client.read(4) }).to eq("pong")

          # Well before the connection's 5 s read timeout ends it.
          Timeout.timeout(2) { server.shutdown(0) }

          expect_closed_by_server(client)
          expect_serve_returned(server_thread)
          expect(handler.join(2)).to equal(handler) unless handler == server_thread
          expect(@log.string).not_to include("ERROR")
        end

        it "ends an idle TLS connection with a close_notify" do
          @server_transport = EphemeralSSLServerSocket.new(@ready)
          reads = Queue.new
          allow(server).to receive(:track_read).and_wrap_original do |track, client, reading|
            track.call(client, reading).tap { reads << true if reading }
          end
          server_thread, port = start_server(server)
          client = OpenSSL::SSL::SSLSocket.new(connect(port))
          Timeout.timeout(2) { client.connect }
          client.write("ping")
          @release << :reply
          expect(Timeout.timeout(2) { client.read(4) }).to eq("pong")
          # The handler has started reading the next request.
          2.times { Timeout.timeout(2) { reads.pop } }

          Timeout.timeout(2) { server.shutdown(0) }

          # A connection that ends without close_notify raises SSLError.
          expect { Timeout.timeout(2) { client.sysread(4) } }.to raise_error(EOFError)
          expect_serve_returned(server_thread)
        end

        it "closes an idle connection whose socket class reads by itself" do
          reads = Queue.new
          socket_class = Class.new(Thrift::Socket) do
            define_method(:read) do |sz|
              reads << true
              @handle.readpartial(sz)
            rescue EOFError
              raise Thrift::TransportException.new(Thrift::TransportException::END_OF_FILE)
            end
          end
          allow(@server_transport).to receive(:accept).and_wrap_original do |accept|
            socket_class.new.tap { |socket| socket.handle = accept.call.handle }
          end
          server_thread, port = start_server(server)
          client = connect(port)
          client.write("ping")
          Timeout.timeout(2) { @handled.pop }
          @release << :reply
          expect(Timeout.timeout(2) { client.read(4) }).to eq("pong")
          # The handler has started reading the next request.
          2.times { Timeout.timeout(2) { reads.pop } }

          Timeout.timeout(2) { server.shutdown(0) }

          expect_closed_by_server(client)
          expect_serve_returned(server_thread)
        end

        it "cuts off a call still running after the timeout" do
          server_thread, port = start_server(server)
          client = connect(port)
          client.write("ping")
          handler = Timeout.timeout(2) { @handled.pop }

          started = Process.clock_gettime(Process::CLOCK_MONOTONIC)
          Timeout.timeout(2) { server.shutdown(0.2) }

          expect(Process.clock_gettime(Process::CLOCK_MONOTONIC) - started).to be >= 0.2
          expect_closed_by_server(client)
          if handler == server_thread
            # SimpleServer runs the call in serve, which returns once it does.
            expect(server_thread.join(0.1)).to be_nil
            @release << :reply
          else
            expect(handler.join(2)).to equal(handler)
          end
          expect_serve_returned(server_thread)
        end

        it "returns from serve after a handler stops the server" do
          processor = ShutdownFromHandlerProcessor.new
          server = server_class.new(processor, @server_transport, @transport_factory, logger: Logger.new(@log))
          processor.server = server
          server_thread, port = start_server(server)
          client = connect(port)

          client.write("ping")

          expect(Timeout.timeout(2) { client.read(4) }).to eq("pong")
          expect_closed_by_server(client)
          expect_serve_returned(server_thread)
        end

        it "closes a client it accepts while shutting down without serving it" do
          @server_transport = ShutdownDuringAcceptServerSocket.new(@ready)
          @server_transport.server = server
          server_thread, port = start_server(server)
          client = connect(port)

          client.write("ping")

          expect_closed_by_server(client)
          expect_serve_returned(server_thread)
          expect(@handled).to be_empty
        end

        it "returns from serve at once after an earlier shutdown" do
          server.shutdown(0)
          expect(@server_transport).not_to receive(:listen)
          server_thread = in_server_threads { Thread.new { server.serve } }

          expect_serve_returned(server_thread)
          expect(@server_transport).to be_closed
        end

        it "can be called from a signal trap" do
          server_thread, port = start_server(server)
          client = connect(port)
          client.write("ping")
          @release << :reply
          expect(Timeout.timeout(2) { client.read(4) }).to eq("pong")

          previous = trap("USR2") { server.shutdown(0, false) }
          Process.kill("USR2", Process.pid)

          expect_serve_returned(server_thread)
          expect_closed_by_server(client)
        ensure
          trap("USR2", previous || "DEFAULT")
        end
      end
    end
  end

  describe "thread names" do
    before(:each) do
      @threads = ThreadGroup.new
    end

    after(:each) do
      stop_threads
    end

    def stop_threads
      @server_thread&.kill
      @server_thread&.join
      until (threads = @threads.list).empty?
        threads.each(&:kill)
        threads.each(&:join)
      end
    end

    def with_server_threads
      previous_group = Thread.current.group
      # Children inherit the group before their thread blocks can run.
      @threads.add(Thread.current)
      yield
    ensure
      previous_group.add(Thread.current)
    end

    def start_server(server)
      with_server_threads do
        @server_thread = Thread.new do
          Thread.current.name = "application"
          server.serve
        end
      end
    end

    def receive_threads(queue, count = 1)
      Timeout.timeout(5) { Array.new(count) { queue.pop } }
    end

    it "stops pool workers that have not reported their names" do
      entered = Queue.new
      transport = double("server transport", listen: nil, close: nil)
      allow(transport).to receive(:accept) do
        entered << Thread.current
        sleep
      end
      server = Thrift::ThreadPoolServer.new(nil, transport, nil, nil, 1)

      start_server(server)
      worker = receive_threads(entered).first
      stop_threads

      expect(worker).not_to be_alive
    ensure
      worker&.kill
      worker&.join
    end

    it "names connection handlers before processing without renaming the serving thread" do
      clients = Queue.new
      clients << Thrift::MemoryBufferTransport.new
      transport = double("server transport", listen: nil, close: nil)
      allow(transport).to receive(:accept) { clients.pop }
      names = Queue.new
      processor = double("processor")
      allow(processor).to receive(:process) do
        names << Thread.current.name
        sleep
      end
      server = Thrift::ThreadedServer.new(processor, transport)

      start_server(server)

      expect(receive_threads(names)).to eq(["thrift.threaded"])
      expect(@server_thread.name).to eq("application")
    end

    it "numbers pool workers by creation order, including replacements" do
      accepting = Queue.new
      transport = double("server transport", listen: nil, close: nil)
      allow(transport).to receive(:accept) do
        commands = Queue.new
        accepting << [Thread.current.name, commands]
        commands.pop
        raise "worker failed"
      end
      server = Thrift::ThreadPoolServer.new(nil, transport, nil, nil, 2)

      start_server(server)
      workers = receive_threads(accepting, 2).sort_by(&:first)

      expect(workers.map(&:first)).to eq(["thrift.pool.0", "thrift.pool.1"])
      workers.first.last << :fail
      expect(receive_threads(accepting).first.first).to eq("thrift.pool.2")
      expect(@server_thread.name).to eq("application")
    end

    it "restarts pool worker numbering for each server run" do
      names = Queue.new
      transport = double("server transport", listen: nil, close: nil)
      allow(transport).to receive(:accept) do
        names << Thread.current.name
        sleep
      end
      server = Thrift::ThreadPoolServer.new(nil, transport, nil, nil, 1)

      2.times do
        start_server(server)
        expect(receive_threads(names)).to eq(["thrift.pool.0"])
        stop_threads
      end
    end

    it "names the background server before entering serve" do
      names = Queue.new
      server = Thrift::ThreadPoolServer.new(nil, nil)
      allow(server).to receive(:serve) do
        names << Thread.current.name
        server.instance_variable_get(:@exception_q) << RuntimeError.new("stopped")
      end
      caller_name = Thread.current.name

      expect do
        Timeout.timeout(5) { with_server_threads { server.rescuable_serve } }
      end.to raise_error("stopped")
      expect(receive_threads(names)).to eq(["thrift.server"])
      expect(Thread.current.name).to eq(caller_name)
    end

    it "names nonblocking I/O and indexed workers before their first log messages", skip_jruby: "on JRuby, killing the IO thread in Queue#push raises ThreadError, which it logs" do
      names = Queue.new
      logger = double("logger")
      allow(logger).to receive(:debug) do |message|
        names << Thread.current.name if message.start_with?("Starting ") || message.end_with?("is spawning")
      end
      io_manager = Thrift::NonblockingServer::IOManager.new(nil, nil, nil, nil, 12, logger)
      caller_name = Thread.current.name

      with_server_threads { io_manager.spawn }

      expect(receive_threads(names, 13)).to match_array(["thrift.io", *(0...12).map { |i| "thrift.nb.#{i}" }])
      expect(Thread.current.name).to eq(caller_name)
    ensure
      io_manager&.ensure_closed
    end

    [true, false].each do |blocking|
      it "#{blocking ? "preserves the caller name during synchronous" : "names the asynchronous"} shutdown" do
        names = Queue.new
        io_manager = double("I/O manager")
        allow(io_manager).to receive(:shutdown) { names << Thread.current.name }
        transport = double("server transport", close: nil)
        server = Thrift::NonblockingServer.new(nil, transport)
        server.instance_variable_set(:@io_manager, io_manager)
        caller_name = Thread.current.name

        thread = with_server_threads { server.shutdown(0, blocking) }
        thread.join unless blocking

        expect(receive_threads(names)).to eq([blocking ? caller_name : "thrift.shutdown"])
        expect(Thread.current.name).to eq(caller_name)
      end
    end
  end

  describe "when accept fails" do
    # Ends a scripted run; none of the servers skips it.
    class AcceptScriptDone < StandardError; end

    # Plays back accept results: an exception class is raised, anything else
    # is returned. Once the script is used up, accept blocks. Once closed,
    # accept returns nil, as Thrift::ServerSocket#accept does.
    class ScriptedServerTransport
      def initialize(script)
        @script = script.dup
        @closed = false
      end

      def listen; end

      def close
        @closed = true
      end

      def closed?
        @closed
      end

      def accept
        return if @closed

        sleep if @script.empty?
        step = @script.shift
        raise step if step.is_a?(Class)

        step
      end
    end

    SERVER_KINDS = [:simple, :threaded, :thread_pool, :nonblocking].freeze

    before(:each) do
      @threads = ThreadGroup.new
      @log = StringIO.new
      @served = Queue.new
      @processor = double("processor")
      allow(@processor).to receive(:process) do |iprot, _oprot|
        @served << iprot.trans
        raise Thrift::TransportException
      end
    end

    after(:each) do
      until (threads = @threads.list).empty?
        threads.each(&:kill)
        threads.each(&:join)
      end
    end

    def build_server(kind, transport)
      logger = Logger.new(@log, level: Logger::WARN)
      case kind
      when :simple then Thrift::SimpleServer.new(@processor, transport, nil, nil, logger: logger)
      when :threaded then Thrift::ThreadedServer.new(@processor, transport, nil, nil, logger: logger)
      when :thread_pool then Thrift::ThreadPoolServer.new(@processor, transport, nil, nil, 1, logger: logger)
      when :nonblocking
        Thrift::NonblockingServer.new(@processor, transport, nil, nil, 1, logger).tap do |server|
          io_manager = double("IOManager", spawn: nil, ensure_closed: nil, error: nil)
          allow(io_manager).to receive(:add_connection) { |socket| @served << socket }
          allow(Thrift::NonblockingServer::IOManager).to receive(:new).and_return(io_manager)
          allow(server).to receive(:select).and_return([[transport], nil, nil])
        end
      end
    end

    # Serves the scripted accept results and returns the error that ended the
    # run (nil if it ended without one), the clients served, and the pauses.
    # Yields the transport at each pause.
    def run_script(kind, script, transport: ScriptedServerTransport.new(script))
      server = build_server(kind, transport)
      pauses = []
      allow(server).to receive(:sleep) do |seconds|
        pauses << seconds
        yield transport if block_given?
      end
      finished = Queue.new
      previous_group = Thread.current.group
      # Children inherit the group before their thread blocks can run.
      @threads.add(Thread.current)
      Thread.new do
        # Only rescuable_serve passes a pool worker's error to its caller.
        kind == :thread_pool ? server.rescuable_serve : server.serve
        finished << nil
      rescue StandardError => e
        finished << e
      end
      previous_group.add(Thread.current)
      error = Timeout.timeout(5) { finished.pop }
      clients = script.reject { |step| step.is_a?(Class) }
      served = Timeout.timeout(5) { Array.new(clients.size) { @served.pop } }
      [error, served, pauses]
    end

    def retry_log_lines
      @log.string.lines.grep(/Error while accepting a client connection, retrying/)
    end

    SERVER_KINDS.each do |kind|
      context "in a #{kind} server" do
        [Errno::ECONNRESET, Errno::EPIPE, Errno::ECONNABORTED, Errno::EPROTO].each do |error_class|
          it "skips #{error_class} at once and keeps accepting" do
            client = Thrift::MemoryBufferTransport.new
            error, served, pauses = run_script(kind, [error_class, client, AcceptScriptDone])

            expect(error).to be_a(AcceptScriptDone)
            expect(served).to eq([client])
            expect(pauses).to be_empty
            expect(@log.string).to be_empty
          end
        end

        [Errno::EMFILE, Errno::ENFILE, Errno::ENOBUFS, Errno::ENOMEM].each do |error_class|
          it "pauses after #{error_class}, logs it and keeps accepting" do
            client = Thrift::MemoryBufferTransport.new
            error, served, pauses = run_script(kind, [error_class, client, AcceptScriptDone])

            expect(error).to be_a(AcceptScriptDone)
            expect(served).to eq([client])
            expect(pauses).to eq([0.005])
            expect(retry_log_lines.size).to eq(1)
            expect(retry_log_lines.first).to include(error_class.name)
          end
        end

        it "doubles the pause up to its limit, logs once per run of failures and starts over after a client" do
          first = Thrift::MemoryBufferTransport.new
          second = Thrift::MemoryBufferTransport.new
          script = [*[Errno::EMFILE] * 10, first, Errno::ENFILE, Errno::EMFILE, second, AcceptScriptDone]
          error, served, pauses = run_script(kind, script)

          expect(error).to be_a(AcceptScriptDone)
          # ThreadedServer may run its handlers in either order.
          expect(served).to match_array([first, second])
          doubling = [0.005, 0.01, 0.02, 0.04, 0.08, 0.16, 0.32, 0.64, 1.28, 2.56].map { |pause| [pause, 1.0].min }
          expect(pauses).to eq([*doubling, 0.005, 0.01])
          expect(retry_log_lines.size).to eq(2)
        end

        it "stops on an accept error it does not name" do
          error, _served, pauses = run_script(kind, [Errno::EBADF])

          expect(error).to be_a(Errno::EBADF)
          expect(pauses).to be_empty
        end

        it "starts a new run of pauses after a connection that fails while it is accepted" do
          client = Thrift::MemoryBufferTransport.new
          script = [Errno::EMFILE, Errno::EMFILE, Errno::ECONNRESET, Errno::EMFILE, client, AcceptScriptDone]
          error, served, pauses = run_script(kind, script)

          expect(error).to be_a(AcceptScriptDone)
          expect(served).to eq([client])
          expect(pauses).to eq([0.005, 0.01, 0.005])
          expect(retry_log_lines.size).to eq(2)
        end
      end
    end

    it "ends SimpleServer and ThreadedServer when the transport is closed from another thread" do
      [:simple, :threaded].each do |kind|
        error, _served, _pauses = run_script(kind, [IOError])
        expect(error).to be_a(IOError)
      end
    end

    [:simple, :threaded].each do |kind|
      it "ends a #{kind} server when the transport is closed during a pause" do
        error, _served, _pauses = run_script(kind, [Errno::EMFILE], &:close)

        expect(error).to be_a(IOError)
        expect(@processor).not_to have_received(:process)
      end
    end

    it "ends a thread_pool server without an error when the transport is closed during a pause" do
      error, _served, _pauses = run_script(:thread_pool, [Errno::EMFILE], &:close)

      expect(error).to be_nil
      expect(@processor).not_to have_received(:process)
    end

    [Errno::ECONNRESET, Errno::EMFILE].each do |error_class|
      it "lets NonblockingServer see an IO manager failure after accept raises #{error_class}" do
        failure = RuntimeError.new("IO manager failed")
        server = build_server(:nonblocking, ScriptedServerTransport.new([error_class]))
        io_manager = double("IOManager", spawn: nil, ensure_closed: nil)
        allow(io_manager).to receive(:error).and_return(nil, failure)
        allow(Thrift::NonblockingServer::IOManager).to receive(:new).and_return(io_manager)
        allow(server).to receive(:sleep)

        expect { Timeout.timeout(2) { server.serve } }.to raise_error(failure)
      end
    end

    it "ends NonblockingServer without an error when the transport is closed" do
      error, _served, _pauses = run_script(:nonblocking, [IOError])
      expect(error).to be_nil
    end

    describe "when the process runs out of file descriptors" do
      # Runs in its own process so the descriptor limit stays out of rspec.
      SERVER_SCRIPT = <<~'RUBY'
        require "json"
        require "logger"
        require "socket"
        require "stringio"
        require "thrift"

        class EchoProcessor
          def process(iprot, oprot)
            oprot.trans.write(iprot.trans.read_all(4))
            oprot.trans.flush
          end
        end

        kind = ARGV[0]
        log = StringIO.new
        logger = Logger.new(log)
        transport = Thrift::ServerSocket.new("127.0.0.1", 0)
        server = case kind
        when "simple" then Thrift::SimpleServer.new(EchoProcessor.new, transport, nil, nil, logger: logger)
        when "threaded" then Thrift::ThreadedServer.new(EchoProcessor.new, transport, nil, nil, logger: logger)
        when "thread_pool" then Thrift::ThreadPoolServer.new(EchoProcessor.new, transport, nil, nil, 2, logger: logger)
        when "nonblocking"
          Thrift::NonblockingServer.new(EchoProcessor.new, transport, Thrift::FramedTransportFactory.new, nil, 1, logger)
        end
        request = kind == "nonblocking" ? [4].pack("N") + "ping" : "ping"
        call = lambda do |socket|
          socket.write(request)
          IO.select([socket], nil, nil, 5) ? socket.read(request.bytesize) : nil
        end

        Process.setrlimit(Process::RLIMIT_NOFILE, 64)
        server_thread = Thread.new { kind == "thread_pool" ? server.rescuable_serve : server.serve }
        server_thread.report_on_exception = false
        Thread.pass until transport.handle
        port = transport.handle.addr[1]
        TCPSocket.open("127.0.0.1", port) { |socket| call.(socket) }
        # Let the server close its end of that connection first.
        sleep 0.2

        # This client connects once no descriptor is left to accept it with.
        # Linux keeps it queued, but only the next client counts.
        waiting = Socket.new(:INET, :STREAM)
        # A collection could close a dropped socket and free a descriptor.
        GC.start
        GC.disable
        held = []
        begin
          loop { held << File.open(File::NULL) }
        rescue Errno::EMFILE
        end
        begin
          waiting.connect(Socket.sockaddr_in(port, "127.0.0.1"))
          waiting.write(request)
        rescue SystemCallError
        end
        sleep 0.5
        held.each(&:close)
        GC.enable
        begin
          IO.select([waiting], nil, nil, 2) && waiting.read(request.bytesize)
        rescue SystemCallError
        end
        waiting.close

        reply = begin
          TCPSocket.open("127.0.0.1", port) { |socket| call.(socket) }
        rescue SystemCallError => e
          e.inspect
        end
        error = begin
          server_thread.join(0.2)
          nil
        rescue Exception => e
          e.inspect
        end
        puts JSON.generate(
          reply: reply == request ? "echoed" : reply.inspect,
          serving: server_thread.alive?,
          error: error,
          retry_logs: log.string.scan("Errno::EMFILE").size,
        )
        $stdout.flush
        exit!(0)
      RUBY

      SERVER_KINDS.each do |kind|
        it "keeps a #{kind} server accepting once descriptors are free again" do
          # macOS drops the connection it cannot accept, and Ruby then waits
          # for another instead of raising EMFILE.
          skip "accept(2) reports EMFILE to Ruby only on Linux" unless RUBY_PLATFORM.include?("linux")

          lib = File.expand_path("../lib", __dir__)
          output = Timeout.timeout(30) do
            IO.popen([RbConfig.ruby, "-I", lib, "-e", SERVER_SCRIPT, kind.to_s], err: File::NULL, &:read)
          end
          result = JSON.parse(output.lines.last.to_s)

          expect(result).to include("reply" => "echoed", "serving" => true, "error" => nil)
          # One run of failures per accepting thread; the pool has two workers.
          expect(result["retry_logs"]).to be_between(1, kind == :thread_pool ? 2 : 1)
        end
      end
    end
  end
end
