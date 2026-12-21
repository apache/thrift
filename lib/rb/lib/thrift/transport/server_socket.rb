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

require "io/wait"
require "socket"

module Thrift
  class ServerSocket < BaseServerTransport
    # call-seq: initialize(host = nil, port, client_timeout: DEFAULT_CLIENT_TIMEOUT)
    def initialize(host_or_port, port = nil, client_timeout: DEFAULT_CLIENT_TIMEOUT)
      if port
        @host = host_or_port
        @port = port
      else
        @host = nil
        @port = host_or_port
      end
      @client_timeout = client_timeout
      @handle = nil
    end

    attr_reader :handle, :client_timeout

    def listen
      @handle = TCPServer.new(@host, @port)
    end

    def accept
      handle = @handle
      unless handle.nil?
        # From Ruby 3.4, TCPServer#accept can take a connection and then raise
        # IOError when another thread closes the socket, losing the
        # connection (Ruby bug #22286). On TruffleRuby, closing the socket
        # does not wake a thread in wait_readable, so wait at most a second
        # before accept_nonblock looks at the socket again and raises IOError
        # once it is closed.
        until (sock = handle.accept_nonblock(exception: false)) != :wait_readable
          handle.wait_readable(1)
        end
        begin
          sock.setsockopt(::Socket::IPPROTO_TCP, ::Socket::TCP_NODELAY, 1)
        rescue SystemCallError
          # macOS raises EINVAL when the peer has already reset the connection.
          # The first read or write then reports the reset.
        end
        trans = Socket.new
        trans.timeout = @client_timeout
        trans.handle = sock
        trans
      end
    end

    def close
      handle = @handle
      handle.close unless handle.nil? || handle.closed?
      @handle = nil
    end

    def closed?
      handle = @handle
      handle.nil? || handle.closed?
    end

    def to_io
      @handle&.to_io || raise(IOError, "closed stream")
    end

    def to_s
      "socket(#{@host}:#{@port})"
    end
  end
end
