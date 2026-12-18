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

require "zlib"

module Thrift
  # Compresses what it writes and inflates what it reads, as one zlib stream in
  # each direction for the life of the connection. Each flush ends the data
  # written so far with a zlib sync flush, so the peer can inflate all of it
  # without waiting for more. This is the wire format of the zlib transports in
  # the C++, Java, Go, Python and D libraries.
  class ZlibTransport < BaseTransport
    # The largest message, after decompression, accepted by default. The value
    # HeaderTransport applies to its ZLIB transform.
    DEFAULT_MAX_DECOMPRESSED_SIZE = 16_384_000

    # Compressed bytes requested from the underlying transport at a time.
    # Deflate expands data at most about 1032 times, so the bytes inflated but
    # not yet read stay under about 4.2 MB whatever max_decompressed_size is.
    READ_BUFFER_SIZE = 4096

    # CRuby shares the inflated data only with the last read, which read copies.
    # JRuby shares it with every read, so read copies each one there.
    COPY_EVERY_READ = RUBY_ENGINE == "jruby"
    private_constant :COPY_EVERY_READ

    def self.validate_options(level, max_decompressed_size)
      unless level.is_a?(Integer) && level >= Zlib::DEFAULT_COMPRESSION && level <= Zlib::BEST_COMPRESSION
        raise ArgumentError, "level must be an Integer from #{Zlib::DEFAULT_COMPRESSION} to #{Zlib::BEST_COMPRESSION}"
      end
      unless max_decompressed_size.is_a?(Integer) && max_decompressed_size > 0
        raise ArgumentError, "max_decompressed_size must be a positive Integer"
      end
    end

    # level - The zlib compression level, from 0 (none) to 9 (best), or -1 for
    #         zlib's default.
    # max_decompressed_size - The decompressed bytes one message may read.
    #         Reading more raises TransportException::SIZE_LIMIT, after which
    #         the connection should be closed. The count starts again on
    #         flush, and when a binary, compact, JSON or header protocol
    #         directly on this transport begins reading a message.
    def initialize(transport, level: Zlib::DEFAULT_COMPRESSION, max_decompressed_size: DEFAULT_MAX_DECOMPRESSED_SIZE)
      self.class.validate_options(level, max_decompressed_size)

      @transport = transport
      @level = level
      @max_decompressed_size = max_decompressed_size
      # MemoryBufferTransport raises instead of returning fewer bytes than
      # asked for, so ask it only for what it holds.
      @read_available = transport.respond_to?(:available)
      reset_streams
    end

    attr_reader :max_decompressed_size

    def open?
      @transport.open?
    end

    def open
      @transport.open
    end

    # Closes the underlying transport without flushing, as FramedTransport
    # does. Data written since the last flush is discarded, and a reopened
    # transport starts new zlib streams.
    def close
      @transport.close
    ensure
      reset_streams
    end

    def message_boundaries?
      true
    end

    def reset_message_size
      @message_size = 0
    end

    def read(sz)
      return Bytes.empty_byte_buffer if sz <= 0

      fill_read_buffer if @rbuf.empty?

      rest = @rbuf.bytesize - @index
      data = @rbuf.byteslice(@index, sz < rest ? sz : rest)
      @message_size += data.bytesize
      if @message_size > @max_decompressed_size
        raise TransportException.new(
          TransportException::SIZE_LIMIT,
          "Decompressed size exceeds limit of #{@max_decompressed_size}",
        )
      end

      @index += data.bytesize
      if @index >= @rbuf.bytesize
        # A slice that ends where the inflated data ends shares all of it, so
        # copy it before letting the inflated data go.
        data = Bytes.copy(data) if data.bytesize < @rbuf.bytesize
        @rbuf = Bytes.empty_byte_buffer
        @index = 0
      elsif COPY_EVERY_READ
        data = Bytes.copy(data)
      end
      data
    end

    # Compresses buf. The compressed bytes are held until flush.
    def write(buf)
      buf = Bytes.force_binary_encoding(buf)
      @wbuf << @deflater.deflate(buf)
      @unflushed ||= !buf.empty?
    end

    def flush
      # zlib reports an error for a sync flush that has nothing to flush.
      @wbuf << @deflater.flush(Zlib::SYNC_FLUSH) if @unflushed
      @unflushed = false
      out = @wbuf
      @wbuf = Bytes.empty_byte_buffer
      @transport.write(out) unless out.empty?
      @transport.flush
      reset_message_size
    end

    def to_s
      "zlib(#{@transport})"
    end

    private

    def reset_streams
      @deflater&.close
      @inflater&.close
      @deflater = Zlib::Deflate.new(@level)
      @inflater = Zlib::Inflate.new
      # A new stream has its zlib header to send even with nothing written.
      @unflushed = true
      @wbuf = Bytes.empty_byte_buffer
      @rbuf = Bytes.empty_byte_buffer
      @index = 0
      @message_size = 0
    end

    # Reads compressed data until it inflates to at least one byte. A sync
    # flush from the peer makes everything it wrote before it available here.
    def fill_read_buffer
      while @rbuf.empty?
        size = @read_available ? [@transport.available, READ_BUFFER_SIZE].min : READ_BUFFER_SIZE
        compressed = @inflater.finished? ? nil : @transport.read(size)
        if compressed.nil? || compressed.empty?
          raise TransportException.new(TransportException::END_OF_FILE, "No more data available")
        end

        begin
          @rbuf = @inflater.inflate(compressed)
        rescue Zlib::DataError, Zlib::BufError, Zlib::NeedDict
          raise TransportException.new(TransportException::UNKNOWN, "Invalid ZLIB payload")
        end
      end
    end
  end

  class ZlibTransportFactory < BaseTransportFactory
    def initialize(level: Zlib::DEFAULT_COMPRESSION, max_decompressed_size: ZlibTransport::DEFAULT_MAX_DECOMPRESSED_SIZE)
      ZlibTransport.validate_options(level, max_decompressed_size)

      @level = level
      @max_decompressed_size = max_decompressed_size
    end

    def get_transport(transport)
      ZlibTransport.new(transport, level: @level, max_decompressed_size: @max_decompressed_size)
    end

    def to_s
      "zlib"
    end
  end
end
