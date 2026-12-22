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

require "socket"

module Thrift
  class Socket < BaseTransport
    def initialize(host = "localhost", port = 9090, timeout = nil)
      @host = host
      @port = port
      @timeout = timeout
      @desc = "#{host}:#{port}"
      @handle = nil
    end

    attr_accessor :handle, :timeout
    attr_writer :on_read # :nodoc:

    def open
      raise TransportException.new(TransportException::ALREADY_OPEN, "Socket already open") if open?

      deadline = Process.clock_gettime(Process::CLOCK_MONOTONIC) + @timeout unless @timeout.nil? || @timeout == 0
      @handle = connect_socket(deadline)
    end

    def open?
      # Read the handle once: another thread may close the socket meanwhile.
      handle = @handle
      !handle.nil? && !handle.closed?
    end

    def write(str)
      raise TransportException.new(TransportException::NOT_OPEN, "closed stream") unless open?
      str = Bytes.force_binary_encoding(str)
      begin
        if @timeout.nil? || @timeout == 0
          @handle.write(str)
        else
          deadline = Process.clock_gettime(Process::CLOCK_MONOTONIC) + @timeout
          len = 0

          while len < str.length
            begin
              len += @handle.write_nonblock(str[len..])
            rescue IO::WaitWritable
              wait_for(:write, deadline, str.length)
            rescue IO::WaitReadable
              wait_for(:read, deadline, str.length)
            end
          end

          len
        end
      rescue TransportException
        close
        raise
      rescue StandardError => e
        close
        raise TransportException.new(TransportException::NOT_OPEN, e.message)
      end
    end

    def read(sz)
      raise TransportException.new(TransportException::NOT_OPEN, "closed stream") unless open?

      @on_read&.call(true)
      # Ask the handle for at most one chunk; read_all calls read again for the
      # remainder.
      want = [sz, READ_CHUNK_SIZE].min
      begin
        if @timeout.nil? || @timeout == 0
          data = @handle.readpartial(want)
        else
          deadline = Process.clock_gettime(Process::CLOCK_MONOTONIC) + @timeout

          data = loop do
            break @handle.read_nonblock(want)
          rescue IO::WaitReadable
            wait_for(:read, deadline, want)
          rescue IO::WaitWritable
            wait_for(:write, deadline, want)
          end
        end
        # A full chunk means more may have arrived: take it now, without
        # waiting, so that a large message does not cost a call per chunk.
        if data && data.bytesize == want && want < sz
          scratch = @scratch ||= String.new(capacity: READ_CHUNK_SIZE)
          while data.bytesize < sz
            more = @handle.read_nonblock([sz - data.bytesize, READ_CHUNK_SIZE].min, scratch, exception: false)
            break unless more.is_a?(String)

            data << more
          end
        end
      rescue TransportException
        close
        raise
      rescue StandardError => e
        close
        raise TransportException.new(TransportException::NOT_OPEN, e.message)
      end
      if data.nil? || data.length == 0
        raise TransportException.new(TransportException::UNKNOWN, "Socket: Could not read #{sz} bytes from #{@desc}")
      end
      @on_read&.call(false)
      data
    end

    # Reads what has already arrived, without waiting: up to sz bytes and at
    # most READ_CHUNK_SIZE, or over TLS, the rest of the current record (at
    # most 16 KiB) if that is longer. Returns nil at the end of the stream, or
    # :wait_readable or :wait_writable when nothing can be read yet, as
    # IO#read_nonblock(exception: false) does. Given a buffer, it replaces the
    # buffer's contents with the bytes and returns it, instead of a new string.
    # Any error closes the socket and raises a TransportException.
    def read_nonblock(sz, buffer = nil)
      raise TransportException.new(TransportException::NOT_OPEN, "closed stream") unless open?

      want = [sz, READ_CHUNK_SIZE].min
      data = @handle.read_nonblock(want, buffer, exception: false)
      return data unless data.is_a?(String)
      # select cannot see what OpenSSL has already decrypted and buffered.
      # JRuby-OpenSSL before 0.16.1 returns nil from pending.
      while @handle.respond_to?(:pending) && @handle.pending.to_i > 0
        more = @handle.read_nonblock(want, exception: false)
        break unless more.is_a?(String)
        data << more
      end
      data
    rescue TransportException
      close
      raise
    rescue StandardError => e
      close
      raise TransportException.new(TransportException::NOT_OPEN, e.message)
    end

    def close
      close_socket(@handle)
      @handle = nil
    end

    def to_io
      @handle&.to_io || raise(IOError, "closed stream")
    end

    def to_s
      "socket(#{@host}:#{@port})"
    end

    private

    def connect_socket(deadline)
      last_error = nil
      connected_socket = nil

      Addrinfo.foreach(@host, @port, nil, :STREAM) do |addrinfo|
        socket = nil

        begin
          socket = if deadline
            remaining = deadline - Process.clock_gettime(Process::CLOCK_MONOTONIC)
            raise TransportException.new(TransportException::TIMED_OUT, "Socket: Timed out opening connection to #{@desc}") if remaining <= 0

            addrinfo.connect(timeout: remaining)
          else
            addrinfo.connect
          end

          socket.setsockopt(::Socket::IPPROTO_TCP, ::Socket::TCP_NODELAY, 1)
          connected_socket = socket
          break
        rescue Errno::ETIMEDOUT => e
          close_socket(socket)
          last_error = e
        rescue TransportException
          close_socket(socket)
          raise
        rescue StandardError => e
          close_socket(socket)
          last_error = e
        end
      end

      return connected_socket if connected_socket

      if last_error.is_a?(Errno::ETIMEDOUT)
        raise TransportException.new(TransportException::TIMED_OUT, "Socket: Timed out opening connection to #{@desc}")
      end

      if deadline && deadline - Process.clock_gettime(Process::CLOCK_MONOTONIC) <= 0
        raise TransportException.new(TransportException::TIMED_OUT, "Socket: Timed out opening connection to #{@desc}")
      end

      raise TransportException.new(TransportException::NOT_OPEN, "Could not connect to #{@desc}"), cause: last_error
    rescue TransportException
      raise
    rescue StandardError
      raise TransportException.new(TransportException::NOT_OPEN, "Could not connect to #{@desc}")
    end

    def close_socket(socket)
      return if socket.nil?
      return if socket.respond_to?(:closed?) && socket.closed?

      socket.close
    rescue StandardError
      nil
    end

    def wait_for(operation, deadline, sz)
      rd_ary, wr_ary = case operation
      when :read
        [[@handle], nil]
      when :write
        [nil, [@handle]]
      else
        raise ArgumentError, "Unknown IO wait operation: #{operation.inspect}"
      end

      loop do
        remaining = deadline - Process.clock_gettime(Process::CLOCK_MONOTONIC)
        if remaining <= 0
          case operation
          when :read
            raise TransportException.new(TransportException::TIMED_OUT, "Socket: Timed out reading #{sz} bytes from #{@desc}")
          when :write
            raise TransportException.new(TransportException::TIMED_OUT, "Socket: Timed out writing #{sz} bytes to #{@desc}")
          end
        end

        rd, wr, = IO.select(rd_ary, wr_ary, nil, remaining)
        return if (rd && !rd.empty?) || (wr && !wr.empty?)
      end
    end
  end
end
