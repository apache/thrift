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
  class FramedTransport < BaseTransport
    # The largest frame accepted by default. The value the Java, netstd, C++
    # and Python framed transports use.
    DEFAULT_MAX_FRAME_SIZE = 16_384_000

    # The frame length field is 30 bits, so no frame can usefully be larger
    # than this whatever a caller configures.
    HARD_MAX_FRAME_SIZE = 0x3FFFFFFF

    def initialize(transport, read = true, write = true, max_frame_size: DEFAULT_MAX_FRAME_SIZE)
      unless max_frame_size > 0 && max_frame_size <= HARD_MAX_FRAME_SIZE
        raise ArgumentError, "max_frame_size must be > 0 and <= #{HARD_MAX_FRAME_SIZE}"
      end

      @transport = transport
      @rbuf      = Bytes.empty_byte_buffer
      @wbuf      = Bytes.empty_byte_buffer
      @read      = read
      @write     = write
      @index     = 0
      @max_frame_size = max_frame_size
    end

    attr_reader :max_frame_size

    def open?
      @transport.open?
    end

    def open
      @transport.open
    end

    def close
      @transport.close
    end

    def read(sz)
      return @transport.read(sz) unless @read

      return Bytes.empty_byte_buffer if sz <= 0

      read_frame if @index >= @rbuf.length

      rest = @rbuf.bytesize - @index
      @index += sz
      @rbuf.slice(@index - sz, sz < rest ? sz : rest) || Bytes.empty_byte_buffer
    ensure
      clear_consumed_read_buffer if @rbuf && @index >= @rbuf.size
    end

    def read_byte
      return @transport.read_byte unless @read

      if @index < @rbuf.size - 1
        @index += 1
        return Bytes.get_string_byte(@rbuf, @index - 1)
      end

      begin
        read_frame if @index >= @rbuf.length

        # The read buffer has some data now, read a single byte. Using get_string_byte() avoids
        # allocating a temp string of size 1 unnecessarily.
        @index += 1
        Bytes.get_string_byte(@rbuf, @index - 1)
      ensure
        clear_consumed_read_buffer if @rbuf && @index >= @rbuf.size
      end
    end

    def read_into_buffer(buffer, size)
      i = 0
      while i < size
        read_frame if @index >= @rbuf.length

        # The read buffer has some data now, so copy bytes over to the output buffer.
        byte = Bytes.get_string_byte(@rbuf, @index)
        Bytes.set_string_byte(buffer, i, byte)
        @index += 1
        i += 1
      end
      i
    ensure
      clear_consumed_read_buffer if @rbuf && @index >= @rbuf.size
    end

    def write(buf, sz = nil)
      return @transport.write(buf) unless @write

      buf = Bytes.force_binary_encoding(buf)
      @wbuf << (sz ? buf[0...sz] : buf)
    end

    #
    # Writes the output buffer to the stream in the format of a 4-byte length
    # followed by the actual data.
    #
    def flush
      return @transport.flush unless @write

      out = [@wbuf.length].pack("N")
      # Array#pack should return a BINARY encoded String, so it shouldn't be necessary to force encoding
      out << @wbuf
      @transport.write(out)
      @transport.flush
      @wbuf = Bytes.empty_byte_buffer
    end

    def to_s
      "framed(#{@transport})"
    end

    private

    # Replace exhausted storage; clearing it in place could change returned slices.
    def clear_consumed_read_buffer
      unless @rbuf.empty?
        @rbuf = Bytes.empty_byte_buffer
        @index = 0
      end
    end

    def read_frame
      clear_consumed_read_buffer if @index >= @rbuf.size
      sz = @transport.read_all(4).unpack1("N")
      raise TransportException.new(TransportException::END_OF_FILE, "Cannot read from a zero-length frame") if sz == 0

      # Checked before the read, not after: read_all accumulates whatever the
      # four bytes declare while the peer decides how much of it to send.
      if sz > @max_frame_size
        raise TransportException.new(
          TransportException::UNKNOWN,
          "Frame size #{sz} exceeds maximum #{@max_frame_size}",
        )
      end

      @rbuf = @transport.read_all(sz)
      @index = 0
    end
  end

  class FramedTransportFactory < BaseTransportFactory
    def get_transport(transport)
      FramedTransport.new(transport)
    end

    def to_s
      "framed"
    end
  end
end
