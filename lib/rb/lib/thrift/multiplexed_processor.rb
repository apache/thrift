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

require "thrift/protocol/protocol_decorator"
require "thrift/protocol/base_protocol"

module Thrift
  class MultiplexedProcessor
    def initialize
      @actual_processors = {}
      @default_processor = nil
    end

    def register_processor(service_name, processor)
      @actual_processors[service_name] = processor
    end

    def register_default(processor)
      @default_processor = processor
    end

    # A call that no processor can take is answered with an
    # ApplicationException, or with nothing for a ONEWAY call, and returns
    # false, as Processor#process does for an unknown method.
    def process(iprot, oprot, &on_error)
      message = decode_request(on_error) { iprot.read_message_begin }
      name, type, seqid = message
      unless type == MessageTypes::CALL || type == MessageTypes::ONEWAY
        on_error.call(Thrift::Exception.new("Invalid message type #{type}"), :malformed_request) if on_error
        return reject(iprot, oprot, message, ApplicationException::INVALID_MESSAGE_TYPE, "Invalid message type #{type} for function #{name}")
      end

      # Look for the separator in the bytes: String#count and #split raise on
      # a name that is not valid UTF-8. The service processor then answers an
      # unknown method part, as it does for any other name.
      name_bytes = name.b
      if name_bytes.count(":") < 1
        unless @default_processor
          return reject(
            iprot, oprot, message, ApplicationException::INVALID_PROTOCOL,
            "Service name not found in message name: #{name}. Did you forget to use a Thrift::Protocol::MultiplexedProtocol in your client?", on_error,
          )
        end
        return @default_processor.process(StoredMessageProtocol.new(iprot, message), oprot, &on_error)
      end

      service_name, method = name_bytes.split(":", 2).map { |part| part.force_encoding(name.encoding) }
      actual_processor = processor(service_name)
      unless actual_processor
        return reject(
          iprot, oprot, message, ApplicationException::INTERNAL_ERROR,
          "Service name not found: #{service_name}. Did you forget to call #{self.class.name}#register_processor?", on_error,
        )
      end
      actual_processor.process(StoredMessageProtocol.new(iprot, [method, type, seqid]), oprot, &on_error)
    end

    protected

    # Returns the processor registered for service_name, or nil.
    def processor(service_name)
      @actual_processors[service_name]
    end

    private

    def decode_request(on_error)
      yield
    rescue ProtocolException, TransportException => e
      on_error.call(e, :malformed_request) if on_error
      raise
    end

    # Reads the rest of the call so the next one starts in step, then answers
    # it unless it is ONEWAY. on_error is nil when the call was reported.
    def reject(iprot, oprot, (name, type, seqid), kind, text, on_error = nil)
      decode_request(on_error) do
        iprot.skip(Types::STRUCT)
        iprot.read_message_end
      end
      unless type == MessageTypes::ONEWAY
        oprot.write_message_begin(name, MessageTypes::EXCEPTION, seqid)
        ApplicationException.new(kind, text).write(oprot)
        oprot.write_message_end
        oprot.trans.flush
      end
      false
    end
  end

  class StoredMessageProtocol < BaseProtocol
    include ProtocolDecorator

    def initialize(protocol, message_begin)
      super(protocol)
      @message_begin = message_begin
    end

    def read_message_begin
      @message_begin
    end
  end
end
