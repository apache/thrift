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

require "net/http"
require "net/https"
require "openssl"
require "uri"
require "stringio"
require "zlib"

module Thrift
  class HTTPClientTransport < BaseTransport
    # The largest response body read by default, the same as the default
    # frame and string size limits.
    DEFAULT_MAX_RESPONSE_SIZE = 16_384_000

    def initialize(url, opts = {})
      @url = URI url
      @headers = {"Content-Type" => "application/x-thrift"}
      @outbuf = Bytes.empty_byte_buffer
      @inbuf = StringIO.new(Bytes.empty_byte_buffer)
      @ssl_verify_mode = opts.fetch(:ssl_verify_mode, OpenSSL::SSL::VERIFY_PEER)
      @ssl_ca_file = opts[:ssl_ca_file]
      @max_response_size = opts.fetch(:max_response_size, DEFAULT_MAX_RESPONSE_SIZE)
      unless @max_response_size.is_a?(Integer) && @max_response_size > 0
        raise ArgumentError, "max_response_size must be a positive Integer"
      end
    end

    def open?; true end

    def read(sz)
      data = @inbuf.read sz
      return data unless data.nil?

      raise TransportException.new(TransportException::END_OF_FILE, "#{self.class.name} reached EOF reading response from #{self}, HTTP status code #{@response_code}")
    ensure
      if @inbuf.eof? && !@inbuf.string.empty?
        @inbuf.string = Bytes.empty_byte_buffer
      end
    end

    def read_byte
      return super if @inbuf.eof?

      byte = @inbuf.getbyte
      @inbuf.string = Bytes.empty_byte_buffer if @inbuf.eof?
      byte
    end

    def write(buf); @outbuf << Bytes.force_binary_encoding(buf) end

    def add_headers(headers)
      @headers = @headers.merge(headers)
    end

    def flush
      http = Net::HTTP.new @url.hostname, @url.port
      http.use_ssl = @url.scheme == "https"
      if @url.scheme == "https"
        http.verify_mode = @ssl_verify_mode
        http.ca_file = @ssl_ca_file if @ssl_ca_file
      end
      request = Net::HTTP::Post.new(@url.request_uri, @headers)
      request.body = @outbuf
      data = Bytes.empty_byte_buffer
      http.request(request) do |resp|
        response_code = resp.code.to_i
        raise TransportException.new(TransportException::UNKNOWN, "#{self.class.name} Could not connect to #{self}, HTTP status code #{response_code}") unless (200..299).cover?(response_code)

        # Inflate a gzip or deflate body here rather than in Net::HTTP, which
        # keeps any bytes after the end of the compressed stream where the
        # limit cannot see them.
        encoding = resp["content-encoding"]
        if encoding && %w[gzip x-gzip deflate].include?(encoding.downcase) && resp.decode_content && !resp["content-range"]
          resp.decode_content = false
          inflater = Zlib::Inflate.new(32 + Zlib::MAX_WBITS)
        end
        # Content-Length is the size on the wire, which for an inflated body
        # is not the size counted against the limit.
        if !inflater && (length = resp.content_length) && length > @max_response_size
          raise TransportException.new(TransportException::SIZE_LIMIT, "HTTP response larger than the maximum (#{@max_response_size})")
        end
        # With an encoding set, a streamed body fails in Net::HTTP's force_encoding.
        resp.body_encoding = false if resp.respond_to?(:body_encoding=)
        too_large = nil
        check = lambda do |size|
          return if size <= @max_response_size

          too_large = TransportException.new(TransportException::SIZE_LIMIT, "HTTP response larger than the maximum (#{@max_response_size})")
          # Without the connection, Net::HTTP cannot wait for the rest of a chunk.
          http.finish
          raise too_large
        end
        received = 0
        begin
          resp.read_body do |chunk|
            if inflater
              received += chunk.bytesize
              unless inflater.finished?
                inflater.inflate(chunk) do |decoded|
                  check.call(data.bytesize + decoded.bytesize)
                  data << decoded
                end
              end
              # total_out includes output zlib still holds back. Bytes after
              # the end of the compressed stream are counted and dropped.
              check.call(inflater.total_out + (inflater.finished? ? received - inflater.total_in : 0))
            else
              check.call(data.bytesize + chunk.bytesize)
              data << chunk
            end
          end
          # Raises Zlib::BufError for a truncated stream, as Net::HTTP does.
          inflater.finish if inflater && inflater.total_in > 0
        rescue IOError, SystemCallError => e
          # Net::HTTP fails to read the end of the chunk from the closed
          # connection: IOError on a plain socket, Errno::EBADF over TLS.
          raise too_large || e
        ensure
          inflater&.close
        end
        @response_code = response_code
      end
      @inbuf = StringIO.new data
    ensure
      @outbuf = Bytes.empty_byte_buffer
    end

    def to_s
      path = @url.path.to_s
      path = "/" if path.empty?
      "#{@url.scheme}(#{@url.host}:#{@url.port}#{path})"
    end
  end
end
