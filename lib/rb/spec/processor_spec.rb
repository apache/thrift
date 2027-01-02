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
require "stringio"

describe "Processor" do
  class ProcessorSpec
    include Thrift::Processor

    attr_reader :processed

    def process_work(seqid, iprot, _oprot)
      iprot.skip(Thrift::Types::STRUCT)
      iprot.read_message_end
      @processed = seqid
    end
  end

  describe Thrift::Processor do
    before(:each) do
      @processor = ProcessorSpec.new(double("MockHandler"))
      @prot = double("MockProtocol")
    end

    def mock_trans(obj)
      expect(obj).to receive(:trans).ordered do
        double("trans").tap do |trans|
          expect(trans).to receive(:flush).ordered
        end
      end
    end

    def input_protocol(name, type, seqid, args = nil)
      transport = Thrift::MemoryBufferTransport.new
      protocol = Thrift::BinaryProtocol.new(transport)
      protocol.write_message_begin(name, type, seqid)
      if args
        args.write(protocol)
      else
        protocol.write_struct_begin("args")
        protocol.write_field_stop
        protocol.write_struct_end
      end
      protocol.write_message_end
      Thrift::BinaryProtocol.new(transport)
    end

    def output_protocol
      transport = Thrift::MemoryBufferTransport.new
      [transport, Thrift::BinaryProtocol.new(transport)]
    end

    it "should call process_<message> when it receives that message" do
      expect(@prot).to receive(:read_message_begin).ordered.and_return ["testMessage", Thrift::MessageTypes::CALL, 17]
      expect(@processor).to receive(:process_testMessage).with(17, @prot, @prot).ordered
      expect(@processor.process(@prot, @prot)).to eq(true)
    end

    [Thrift::MessageTypes::REPLY, Thrift::MessageTypes::EXCEPTION].each do |message_type|
      it "rejects message type #{message_type} before dispatching" do
        input = input_protocol("work", message_type, 11)
        output_transport, output = output_protocol

        expect(@processor.process(input, output)).to be false
        expect(@processor.processed).to be_nil

        response = Thrift::BinaryProtocol.new(output_transport)
        name, type, seqid = response.read_message_begin
        exception = Thrift::ApplicationException.new
        exception.read(response)
        response.read_message_end

        expect(name).to eq("work")
        expect(type).to eq(Thrift::MessageTypes::EXCEPTION)
        expect(seqid).to eq(11)
        expect(exception.type).to eq(Thrift::ApplicationException::INVALID_MESSAGE_TYPE)
        expect(exception.message).to eq("Invalid message type #{message_type} for function work")
      end
    end

    [Thrift::BinaryProtocol, Thrift::JsonProtocol].each do |protocol_class|
      it "reads past a rejected message so the next call over #{protocol_class} is answered" do
        handler = double("Handler")
        expect(handler).not_to receive(:sleep)
        expect(handler).to receive(:greeting).with(true).and_return(SpecNamespace::Hello.new(greeting: "hi"))
        processor = SpecNamespace::NonblockingService::Processor.new(handler)
        input_transport = Thrift::MemoryBufferTransport.new
        request = protocol_class.new(input_transport)
        request.write_message_begin("sleep", Thrift::MessageTypes::REPLY, 31)
        SpecNamespace::NonblockingService::Sleep_args.new(seconds: 3.0).write(request)
        request.write_message_end
        request.write_message_begin("greeting", Thrift::MessageTypes::CALL, 32)
        SpecNamespace::NonblockingService::Greeting_args.new(english: true).write(request)
        request.write_message_end
        input = protocol_class.new(input_transport)
        output_transport = Thrift::MemoryBufferTransport.new
        output = protocol_class.new(output_transport)
        response = protocol_class.new(output_transport)

        expect(processor.process(input, output)).to be false
        expect(response.read_message_begin).to eq(["sleep", Thrift::MessageTypes::EXCEPTION, 31])
        exception = Thrift::ApplicationException.new
        exception.read(response)
        response.read_message_end
        expect(exception.type).to eq(Thrift::ApplicationException::INVALID_MESSAGE_TYPE)

        expect(processor.process(input, output)).to be true
        expect(response.read_message_begin).to eq(["greeting", Thrift::MessageTypes::REPLY, 32])
        result = SpecNamespace::NonblockingService::Greeting_result.new
        result.read(response)
        response.read_message_end
        expect(result.success).to eq(SpecNamespace::Hello.new(greeting: "hi"))
        expect(input_transport.available).to eq(0)
      end
    end

    [Thrift::MessageTypes::CALL, Thrift::MessageTypes::ONEWAY].each do |message_type|
      it "dispatches valid message type #{message_type}" do
        input = input_protocol("work", message_type, 12)
        output_transport, output = output_protocol

        expect(@processor.process(input, output)).to be true
        expect(@processor.processed).to eq(12)
        expect(output_transport.available).to eq(0)
      end
    end

    it "keeps generated oneway behavior when its envelope is CALL" do
      handler = double("Handler")
      expect(handler).to receive(:unblock).with(9)
      processor = SpecNamespace::NonblockingService::Processor.new(handler)
      args = SpecNamespace::NonblockingService::Unblock_args.new(n: 9)
      input = input_protocol("unblock", Thrift::MessageTypes::CALL, 13, args)
      output_transport, output = output_protocol

      expect(processor.process(input, output)).to be true
      expect(output_transport.available).to eq(0)
    end

    it "keeps generated reply behavior when a normal method envelope is ONEWAY" do
      handler = double("Handler")
      expect(handler).to receive(:sleep).with(3.0)
      processor = SpecNamespace::NonblockingService::Processor.new(handler)
      args = SpecNamespace::NonblockingService::Sleep_args.new(seconds: 3.0)
      input = input_protocol("sleep", Thrift::MessageTypes::ONEWAY, 14, args)
      output_transport, output = output_protocol

      expect(processor.process(input, output)).to be true

      response = Thrift::BinaryProtocol.new(output_transport)
      expect(response.read_message_begin).to eq(["sleep", Thrift::MessageTypes::REPLY, 14])
      response.skip(Thrift::Types::STRUCT)
      response.read_message_end
    end

    it "should raise an ApplicationException when the received message cannot be processed" do
      expect(@prot).to receive(:read_message_begin).ordered.and_return ["testMessage", Thrift::MessageTypes::CALL, 4]
      expect(@prot).to receive(:skip).with(Thrift::Types::STRUCT).ordered
      expect(@prot).to receive(:read_message_end).ordered
      expect(@prot).to receive(:write_message_begin).with("testMessage", Thrift::MessageTypes::EXCEPTION, 4).ordered
      e = double(Thrift::ApplicationException)
      expect(e).to receive(:write).with(@prot).ordered
      expect(Thrift::ApplicationException).to receive(:new).with(Thrift::ApplicationException::UNKNOWN_METHOD, "Unknown function testMessage").and_return(e)
      expect(@prot).to receive(:write_message_end).ordered
      mock_trans(@prot)
      @processor.process(@prot, @prot)
    end

    protocol_classes = [Thrift::BinaryProtocol, Thrift::CompactProtocol]
    protocol_classes << Thrift::BinaryProtocolAccelerated if defined?(Thrift::BinaryProtocolAccelerated)
    protocol_classes.each do |protocol_class|
      it "answers a method name that is not valid UTF-8 with UNKNOWN_METHOD over #{protocol_class}" do
        name = "wo\xFFrk".b.force_encoding(Encoding::UTF_8)
        input_transport = Thrift::MemoryBufferTransport.new
        request = protocol_class.new(input_transport)
        request.write_message_begin(name, Thrift::MessageTypes::CALL, 15)
        request.write_struct_begin("args")
        request.write_field_stop
        request.write_struct_end
        request.write_message_end
        output_transport = Thrift::MemoryBufferTransport.new

        expect(@processor.process(protocol_class.new(input_transport), protocol_class.new(output_transport))).to be false
        expect(@processor.processed).to be_nil
        expect(input_transport.available).to eq(0)

        response = protocol_class.new(output_transport)
        reply_name, type, seqid = response.read_message_begin
        exception = Thrift::ApplicationException.new
        exception.read(response)
        response.read_message_end

        expect(reply_name.b).to eq(name.b)
        expect(type).to eq(Thrift::MessageTypes::EXCEPTION)
        expect(seqid).to eq(15)
        expect(exception.type).to eq(Thrift::ApplicationException::UNKNOWN_METHOD)
        expect(exception.message.b).to eq("Unknown function wo\xFFrk".b)
      end
    end

    it "should pass args off to the args class" do
      args_class = double("MockArgsClass")
      args = double("#<MockArgsClass:mock>").tap do |args|
        expect(args).to receive(:read).with(@prot).ordered
      end
      expect(args_class).to receive(:new).and_return args
      expect(@prot).to receive(:read_message_end).ordered
      expect(@processor.read_args(@prot, args_class)).to eql(args)
    end

    [
      Thrift::IOStreamTransport.new(StringIO.new(""), StringIO.new),
      Thrift::MemoryBufferTransport.new,
    ].each do |transport|
      it "keeps truncated argument input from #{transport.class} as a transport exception" do
        protocol = Thrift::BinaryProtocol.new(transport)

        expect { @processor.read_args(protocol, SpecNamespace::NonblockingService::Sleep_args) }.to raise_error(Thrift::TransportException) do |error|
          expect(error.type).to eq Thrift::TransportException::END_OF_FILE
        end
      end
    end

    it "reports a call whose arguments end early in a memory buffer as malformed" do
      handler = double("Handler")
      expect(handler).not_to receive(:sleep)
      processor = SpecNamespace::NonblockingService::Processor.new(handler)
      transport = input_protocol("sleep", Thrift::MessageTypes::CALL, 25, SpecNamespace::NonblockingService::Sleep_args.new(seconds: 3.0)).trans
      truncated = Thrift::BinaryProtocol.new(Thrift::MemoryBufferTransport.new(transport.read(transport.available - 4)))
      output_transport, output = output_protocol
      errors = []

      expect(processor.process(truncated, output) { |error, kind| errors << [error, kind] }).to be true
      expect(errors).to match [[a_kind_of(Thrift::TransportEndOfFile), :malformed_request]]

      response = Thrift::BinaryProtocol.new(output_transport)
      expect(response.read_message_begin).to eq ["sleep", Thrift::MessageTypes::EXCEPTION, 25]
      exception = Thrift::ApplicationException.new
      exception.read(response)
      expect(exception.type).to eq Thrift::ApplicationException::INTERNAL_ERROR
    end

    it "reports a message header that ends early in a memory buffer as malformed" do
      transport = input_protocol("sleep", Thrift::MessageTypes::CALL, 26).trans
      truncated = Thrift::BinaryProtocol.new(Thrift::MemoryBufferTransport.new(transport.read(6)))
      output_transport, output = output_protocol
      errors = []

      expect { @processor.process(truncated, output) { |error, kind| errors << [error, kind] } }.to raise_error(Thrift::TransportEndOfFile)
      expect(errors).to match [[a_kind_of(Thrift::TransportEndOfFile), :malformed_request]]
      expect(output_transport.available).to eq 0
    end

    it "classifies malformed JSON binary arguments as invalid protocol data" do
      input = Thrift::JsonProtocol.new(
        Thrift::MemoryBufferTransport.new('{"1":{"str":"%"}}'),
      )

      expect { @processor.read_args(input, SpecNamespace::Foo2) }.to raise_error(Thrift::ProtocolException) do |error|
        expect(error.type).to eq(Thrift::ProtocolException::INVALID_DATA)
      end
    end

    it "returns protocol errors for malformed request arguments" do
      handler = double("Handler")
      expect(handler).not_to receive(:sleep)
      processor = SpecNamespace::NonblockingService::Processor.new(handler)
      input = Thrift::JsonProtocol.new(
        Thrift::MemoryBufferTransport.new('[1,"sleep",1,17,{"1":{"dbl":x}}]'),
      )
      output_transport = Thrift::MemoryBufferTransport.new

      errors = []
      expect(processor.process(input, Thrift::JsonProtocol.new(output_transport)) { |error, kind| errors << [error, kind] }).to be true
      expect(errors).to match [[a_kind_of(Thrift::ProtocolInvalidData), :malformed_request]]

      response = Thrift::JsonProtocol.new(output_transport)
      expect(response.read_message_begin).to eq(["sleep", Thrift::MessageTypes::EXCEPTION, 17])
      exception = Thrift::ApplicationException.new
      exception.read(response)
      response.read_message_end

      expect(exception.type).to eq(Thrift::ApplicationException::PROTOCOL_ERROR)
      expect(exception.message).to eq('Expected numeric value; got ""')
    end

    it "keeps protocol exceptions raised by handlers as internal errors" do
      handler = double("Handler")
      expect(handler).to receive(:sleep).with(3.0).and_raise(
        Thrift::ProtocolException.new(Thrift::ProtocolException::INVALID_DATA, "handler failed"),
      )
      processor = SpecNamespace::NonblockingService::Processor.new(handler)
      args = SpecNamespace::NonblockingService::Sleep_args.new(seconds: 3.0)
      input = input_protocol("sleep", Thrift::MessageTypes::CALL, 18, args)
      output_transport, output = output_protocol

      expect(processor.process(input, output)).to be true

      response = Thrift::BinaryProtocol.new(output_transport)
      expect(response.read_message_begin).to eq(["sleep", Thrift::MessageTypes::EXCEPTION, 18])
      exception = Thrift::ApplicationException.new
      exception.read(response)
      response.read_message_end

      expect(exception.type).to eq(Thrift::ApplicationException::INTERNAL_ERROR)
      expect(exception.message).to eq("Internal error")
    end

    [NotImplementedError, SystemStackError].each do |error_class|
      it "answers a handler that raises #{error_class} with an internal error" do
        handler = double("Handler")
        expect(handler).to receive(:sleep).with(3.0).and_raise(error_class, "handler failed")
        processor = SpecNamespace::NonblockingService::Processor.new(handler)
        args = SpecNamespace::NonblockingService::Sleep_args.new(seconds: 3.0)
        input = input_protocol("sleep", Thrift::MessageTypes::CALL, 19, args)
        output_transport, output = output_protocol

        expect(processor.process(input, output)).to be true

        response = Thrift::BinaryProtocol.new(output_transport)
        expect(response.read_message_begin).to eq(["sleep", Thrift::MessageTypes::EXCEPTION, 19])
        exception = Thrift::ApplicationException.new
        exception.read(response)
        response.read_message_end

        expect(exception.type).to eq(Thrift::ApplicationException::INTERNAL_ERROR)
      end
    end

    it "retains the non-Rack error reply for a failed ONEWAY request without a callback" do
      handler = double("Handler")
      expect(handler).to receive(:shutdown).and_raise("handler failed")
      processor = SpecNamespace::NonblockingService::Processor.new(handler)
      input = input_protocol("shutdown", Thrift::MessageTypes::ONEWAY, 21, SpecNamespace::NonblockingService::Shutdown_args.new)
      output_transport, output = output_protocol

      expect(processor.process(input, output)).to be true
      response = Thrift::BinaryProtocol.new(output_transport)
      expect(response.read_message_begin).to eq ["shutdown", Thrift::MessageTypes::EXCEPTION, 21]
      exception = Thrift::ApplicationException.new
      exception.read(response)
      expect(exception.type).to eq Thrift::ApplicationException::INTERNAL_ERROR
    end

    it "reports a failed ONEWAY request to the error block, writes nothing and returns true" do
      error = RuntimeError.new("handler failed")
      handler = double("Handler")
      expect(handler).to receive(:shutdown).and_raise(error)
      processor = SpecNamespace::NonblockingService::Processor.new(handler)
      input = input_protocol("shutdown", Thrift::MessageTypes::ONEWAY, 25, SpecNamespace::NonblockingService::Shutdown_args.new)
      output_transport, output = output_protocol
      errors = []

      expect(processor.process(input, output) { |e, kind| errors << [e, kind] }).to be true
      expect(errors).to eq([[error, :unexpected]])
      expect(output_transport.available).to eq(0)
    end

    it "retains non-Rack fallback behavior after a response writer failure" do
      handler = double("Handler")
      expect(handler).to receive(:sleep).with(3.0)
      processor = SpecNamespace::NonblockingService::Processor.new(handler)
      input = input_protocol("sleep", Thrift::MessageTypes::CALL, 22, SpecNamespace::NonblockingService::Sleep_args.new(seconds: 3.0))
      output_transport, output = output_protocol
      allow(output).to receive(:write_message_begin).with("sleep", Thrift::MessageTypes::REPLY, 22).and_raise(IOError, "writer failed")
      allow(output).to receive(:write_message_begin).with("sleep", Thrift::MessageTypes::EXCEPTION, 22).and_call_original

      expect(processor.process(input, output)).to be true
      response = Thrift::BinaryProtocol.new(output_transport)
      expect(response.read_message_begin).to eq ["sleep", Thrift::MessageTypes::EXCEPTION, 22]
      exception = Thrift::ApplicationException.new
      exception.read(response)
      expect(exception.type).to eq Thrift::ApplicationException::INTERNAL_ERROR
    end

    # THRIFT-6503: an EXCEPTION behind a REPLY that has been started would
    # corrupt the stream, so the server closes the connection instead.
    it "raises the error of a reply that fails after it was started and sends nothing after it" do
      hello = SpecNamespace::Hello.new
      hello.instance_variable_set(:@greeting, 5) # not a string, so writing it fails
      handler = double("Handler", greeting: hello)
      processor = SpecNamespace::NonblockingService::Processor.new(handler, Logger.new(nil))
      args = SpecNamespace::NonblockingService::Greeting_args.new(english: true)
      output_transport, output = output_protocol

      expect {
        processor.process(input_protocol("greeting", Thrift::MessageTypes::CALL, 30, args), output)
      }.to raise_error(StandardError)

      response = Thrift::BinaryProtocol.new(output_transport)
      expect(response.read_message_begin).to eq(["greeting", Thrift::MessageTypes::REPLY, 30])
      expect(output_transport.read(output_transport.available)).not_to include("Internal error")
    end

    it "answers a handler that raises an exception without a backtrace with an internal error and logs it" do
      log = StringIO.new
      handler = double("Handler")
      # A frozen exception has no backtrace.
      expect(handler).to receive(:sleep).with(3.0).and_raise(RuntimeError.new("handler failed").freeze)
      processor = SpecNamespace::NonblockingService::Processor.new(handler, Logger.new(log))
      args = SpecNamespace::NonblockingService::Sleep_args.new(seconds: 3.0)
      input = input_protocol("sleep", Thrift::MessageTypes::CALL, 23, args)
      output_transport, output = output_protocol

      expect(processor.process(input, output)).to be true
      expect(log.string).to include("handler failed")

      response = Thrift::BinaryProtocol.new(output_transport)
      expect(response.read_message_begin).to eq(["sleep", Thrift::MessageTypes::EXCEPTION, 23])
      exception = Thrift::ApplicationException.new
      exception.read(response)
      expect(exception.type).to eq(Thrift::ApplicationException::INTERNAL_ERROR)
    end

    it "logs the original transport backtrace when argument decoding fails" do
      error = Thrift::TransportException.new(Thrift::TransportException::END_OF_FILE, "request ended")
      error.set_backtrace(["request_reader.rb:37:in 'read'"])
      log = StringIO.new
      handler = double("Handler")
      expect(handler).not_to receive(:sleep)
      processor = SpecNamespace::NonblockingService::Processor.new(handler, Logger.new(log))
      input = input_protocol("sleep", Thrift::MessageTypes::CALL, 24, SpecNamespace::NonblockingService::Sleep_args.new(seconds: 3.0))
      allow(input).to receive(:read_message_end).and_raise(error)
      output_transport, output = output_protocol

      expect(processor.process(input, output)).to be true
      expect(log.string).to include(error.message, *error.backtrace)

      response = Thrift::BinaryProtocol.new(output_transport)
      expect(response.read_message_begin).to eq ["sleep", Thrift::MessageTypes::EXCEPTION, 24]
      exception = Thrift::ApplicationException.new
      exception.read(response)
      response.read_message_end
      expect(exception.type).to eq Thrift::ApplicationException::INTERNAL_ERROR
      expect(exception.message).to eq "Internal error"
      expect(output_transport.available).to eq 0
    end

    it "should write out a reply when asked" do
      expect(@prot).to receive(:write_message_begin).with("testMessage", Thrift::MessageTypes::REPLY, 23).ordered
      result = double("MockResult")
      expect(result).to receive(:write).with(@prot).ordered
      expect(@prot).to receive(:write_message_end).ordered
      mock_trans(@prot)
      @processor.write_result(result, @prot, "testMessage", 23)
    end
  end
end
