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
  class UNIXServerSocket < BaseServerTransport
    def initialize(path, client_timeout: DEFAULT_CLIENT_TIMEOUT)
      @path = path
      @client_timeout = client_timeout
      @handle = nil
    end

    attr_accessor :handle
    attr_reader :client_timeout

    def listen
      @handle = ::UNIXServer.new(@path)
    end

    def accept
      handle = @handle
      unless handle.nil?
        # From Ruby 3.4, UNIXServer#accept can take a connection and then raise
        # IOError when another thread closes the socket, losing the
        # connection (Ruby bug #22286). On TruffleRuby, closing the socket
        # does not wake a thread in wait_readable, so wait at most a second
        # before accept_nonblock looks at the socket again and raises IOError
        # once it is closed.
        until (sock = handle.accept_nonblock(exception: false)) != :wait_readable
          handle.wait_readable(1)
        end
        trans = UNIXSocket.new(nil)
        trans.timeout = @client_timeout
        trans.handle = sock
        trans
      end
    end

    def close
      if @handle
        @handle.close unless @handle.closed?
        @handle = nil
        # UNIXServer doesn't delete the socket file, so we have to do it ourselves
        File.delete(@path)
      end
    end

    def closed?
      handle = @handle
      handle.nil? || handle.closed?
    end

    def to_io
      @handle&.to_io || raise(IOError, "closed stream")
    end

    def to_s
      "domain(#{@path})"
    end
  end
end
