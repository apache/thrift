# encoding: ascii-8bit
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

module Thrift
  class TransportException < Exception
    UNKNOWN = 0
    NOT_OPEN = 1
    ALREADY_OPEN = 2
    TIMED_OUT = 3
    END_OF_FILE = 4
    NEGATIVE_SIZE = 5
    SIZE_LIMIT = 6

    attr_reader :type

    def initialize(type = UNKNOWN, message = nil)
      # `raise SomeException, "message"` passes the message as the only argument
      type, message = UNKNOWN, type if message.nil? && type.is_a?(String)
      super(message)
      @type = type
    end
  end

  class TransportUnknownError < TransportException
    def initialize(message = nil)
      super(TransportException::UNKNOWN, message)
    end
  end

  class TransportNotOpen < TransportException
    def initialize(message = nil)
      super(TransportException::NOT_OPEN, message)
    end
  end

  class TransportAlreadyOpen < TransportException
    def initialize(message = nil)
      super(TransportException::ALREADY_OPEN, message)
    end
  end

  class TransportTimedOut < TransportException
    def initialize(message = nil)
      super(TransportException::TIMED_OUT, message)
    end
  end

  class TransportEndOfFile < TransportException
    def initialize(message = nil)
      super(TransportException::END_OF_FILE, message)
    end
  end

  class TransportNegativeSize < TransportException
    def initialize(message = nil)
      super(TransportException::NEGATIVE_SIZE, message)
    end
  end

  class TransportSizeLimitExceeded < TransportException
    def initialize(message = nil)
      super(TransportException::SIZE_LIMIT, message)
    end
  end

  module TransportUtils
    # Deprecated: Use Thrift::Bytes instead
    def self.get_string_byte(string, index)
      Bytes.get_string_byte(string, index)
    end

    # Deprecated: Use Thrift::Bytes instead
    def self.set_string_byte(string, index, byte)
      Bytes.set_string_byte(string, index, byte)
    end
  end

  class BaseTransport
    # The most bytes a single underlying read is asked for; read_all requests
    # the remainder in further calls. 16 KiB is also the largest TLS record.
    READ_CHUNK_SIZE = 16_384

    def open?; end

    def open; end

    def close; end

    # Returns true when the transport needs protocol message boundary notifications.
    def message_boundaries?
      false
    end

    # Reads a number of bytes from the transports. The String returned will have a BINARY (aka ASCII-8BIT) encoding.
    #
    # sz - The number of bytes to read from the transport.
    #
    # Returns a String acting as a byte buffer.
    def read(sz)
      raise NotImplementedError
    end

    # Returns an unsigned byte as a Integer in the range (0..255).
    def read_byte
      buf = read_all(1)
      Bytes.get_string_byte(buf, 0)
    end

    # Reads size bytes and copies them into buffer[0..size].
    def read_into_buffer(buffer, size)
      tmp = read_all(size)
      i = 0
      tmp.each_byte do |byte|
        Bytes.set_string_byte(buffer, i, byte)
        i += 1
      end
      i
    end

    def read_all(size)
      raise TransportNegativeSize, "Negative size" unless size >= 0
      return Bytes.empty_byte_buffer if size == 0

      buf = read(size)
      if buf.nil? || buf.empty?
        raise TransportEndOfFile, "No more data available"
      end

      buf = Bytes.force_binary_encoding(buf)
      return buf if buf.length >= size

      buf = buf.dup if buf.frozen?
      while (buf.length < size)
        chunk = read(size - buf.length)
        if chunk.nil? || chunk.empty?
          raise TransportEndOfFile, "No more data available"
        end

        buf << Bytes.force_binary_encoding(chunk)
      end

      buf
    end

    # Writes the byte buffer to the transport. The buffer will be forced into BINARY encoding.
    #
    # buf - A String acting as a byte buffer.
    #
    # Returns nothing.
    def write(buf); end

    # Writes the byte buffer through #write, so subclasses that override #write are used.
    #
    # Returns the transport, so calls can be chained like IO#<<.
    def <<(buf)
      write(buf)
      self
    end

    def flush; end

    def to_s
      "base"
    end
  end

  class BaseTransportFactory
    def get_transport(trans)
      trans
    end

    def to_s
      "base"
    end
  end
end
