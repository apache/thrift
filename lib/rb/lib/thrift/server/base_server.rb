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

require "logger"

module Thrift
  class BaseServer
    # accept errors that end only the connection being accepted; the listening
    # socket is fine. Ruby retries EINTR and EAGAIN itself. Linux also reports
    # pending network errors of the new connection here; see accept(2).
    ACCEPT_CONNECTION_ERRORS = [
      *%w[ECONNRESET EPIPE ECONNABORTED EPROTO],
      *(RUBY_PLATFORM.include?("linux") ? %w[EPERM ENETDOWN ENETUNREACH EHOSTUNREACH EHOSTDOWN ENONET ENOPROTOOPT EOPNOTSUPP] : []),
    ].select { |name| Errno.const_defined?(name) }.map { |name| Errno.const_get(name) }.freeze

    # accept errors when descriptors or memory run out, which pass once other
    # connections close.
    ACCEPT_RESOURCE_ERRORS = %w[EMFILE ENFILE ENOBUFS ENOMEM]
      .select { |name| Errno.const_defined?(name) }.map { |name| Errno.const_get(name) }.freeze

    private_constant :ACCEPT_CONNECTION_ERRORS, :ACCEPT_RESOURCE_ERRORS

    def initialize(processor, server_transport, transport_factory = nil, protocol_factory = nil, logger: nil)
      @processor = processor
      @server_transport = server_transport
      @transport_factory = transport_factory ? transport_factory : Thrift::BaseTransportFactory.new
      @protocol_factory = protocol_factory ? protocol_factory : Thrift::BinaryProtocolFactory.new
      if logger.nil?
        @logger = Logger.new(STDERR)
        @logger.level = Logger::WARN
      else
        @logger = logger
      end
      # A closed queue hands out its one token once, then returns nil. Unlike
      # locking a mutex, taking the token is safe even in a signal trap.
      @shutdown_token = (Queue.new << true).close
      @connections = {}
      @reading = {}
      @lock = Mutex.new
      @drained = ConditionVariable.new
    end

    def serve
      raise NotImplementedError
    end

    # Stops the server and makes serve return. The server stops accepting
    # clients, closes the connections that wait for a request, and waits up
    # to +timeout+ seconds, or with 0 for as long as it takes, for the running
    # calls to reply. Then it cuts off the calls still running.
    #
    # With +block+ false, stops in a new thread and returns that thread.
    # Signal traps and NonblockingServer handlers must pass false and must
    # not join that thread. Calls after the first do nothing.
    def shutdown(timeout = 0, block = true)
      return unless @shutdown_token.pop
      return stop(timeout) if block

      Thread.new do
        Thread.current.name = "thrift.shutdown"
        stop(timeout)
      end
    end

    def to_s
      "server(#{@protocol_factory}(#{@transport_factory}(#{@server_transport})))"
    end

    private

    def stopping?
      @shutdown_token.empty?
    end

    def listen
      @lock.synchronize do
        return false if stopping?

        @serve_thread = Thread.current
        @server_transport.listen
        yield if block_given?
        true
      end
    end

    def stop(timeout)
      deadline = Process.clock_gettime(Process::CLOCK_MONOTONIC) + timeout if timeout > 0
      @lock.synchronize do
        @server_transport.close
        # On macOS, data arriving after shutdown(:RD) resets the connection.
        # Wake only readers, leaving running calls free to send their replies.
        @reading.each do |client, idle|
          close_tls(client) if idle
          shutdown_socket(client, :RD)
        end
        # The handler calling shutdown can only finish after we return.
        own = @connections.value?(Thread.current) ? 1 : 0
        while @connections.size > own
          remaining = deadline && (deadline - Process.clock_gettime(Process::CLOCK_MONOTONIC))
          break if remaining && remaining <= 0

          @drained.wait(@lock, remaining)
        end
        @connections.each do |client, thread|
          next if thread == Thread.current

          # macOS rejects :RDWR if we already shut down the read side.
          shutdown_socket(client, @reading.key?(client) ? :WR : :RDWR)
          thread&.kill unless thread == @serve_thread
        end
      end
      nil
    end

    def process_client(client, prot)
      @lock.synchronize do
        return if stopping?

        @connections[client] = Thread.current
        if client.is_a?(Thrift::Socket) && client.method(:read).owner == Thrift::Socket
          client.on_read = ->(reading) { track_read(client, reading) }
        else
          # Other transports, including Socket subclasses with their own read,
          # only have to provide to_io to wake a reader. They may be running
          # a call, so they count as readers that are not known to be idle.
          @reading[client] = false
        end
      end
      loop do
        break if stopping?

        @processor.process(prot, prot)
      end
    rescue Thrift::TransportException, Thrift::ProtocolException
      # The client hung up or sent an invalid message.
    end

    # Check both sides of the read: shutdown can start before we block or
    # while the socket returns data. In either case, don't dispatch the call.
    def track_read(client, reading)
      @lock.synchronize do
        raise TransportException.new(TransportException::END_OF_FILE, "Server is shutting down") if stopping?

        if reading
          @reading[client] = true
        else
          @reading.delete(client)
        end
      end
    end

    # Returns the transport and the protocol that the factories make for an
    # accepted client. If a factory fails, closes the client and lets the
    # error go on to the caller. A transport made before the failure owns the
    # socket, so the client is closed through it.
    def wrap_client(client)
      trans = @transport_factory.get_transport(client)
      prot = @protocol_factory.get_protocol(trans)
      wrapped = true
      [trans, prot]
    ensure
      close_client(client, trans || client) unless wrapped
    end

    def close_client(client, trans)
      trans.close
    rescue Thrift::TransportException => e
      # Closing can fail to flush a reply to a client that has gone away.
      @logger.debug("Error while closing a client connection: #{e.inspect}")
    rescue => e
      @logger.error("Error while closing a client connection: #{e.inspect}")
    ensure
      # A timeout racing the final close must not leave serve waiting forever.
      Thread.handle_interrupt(Object => :never) do
        @lock.synchronize do
          @connections.delete(client)
          @reading.delete(client)
          client.on_read = nil if client.is_a?(Thrift::Socket)
          @drained.broadcast if stopping? && @connections.size <= 1
        end
      end
    end

    # Closes the server transport, which shutdown may be closing as well.
    def close_server_transport
      @lock.synchronize { @server_transport.close }
    end

    # Sends close_notify on a TLS connection that waits for a request, so the
    # client sees it end cleanly. Otherwise OpenSSL answers the end of stream
    # that shutdown(:RD) causes with a decode_error alert. Once close_notify
    # is out, OpenSSL sends no other alert.
    def close_tls(client)
      io = client.handle
      return unless defined?(OpenSSL::SSL::SSLSocket) && io.is_a?(OpenSSL::SSL::SSLSocket)

      # close_write does not wait for the client's reply. The openssl gem
      # added it in 3.3, which Ruby 3.4 bundles; older gems have only the
      # private method it calls. Drop the fallback once Ruby 3.4 is the floor.
      if io.respond_to?(:close_write)
        io.close_write
      else
        io.__send__(:stop)
      end
    end

    def shutdown_socket(client, how)
      client.to_io.shutdown(how)
    rescue IOError, SystemCallError
      # The connection is already closed.
    end

    # Yields each client accepted from the server transport, for as long as
    # wait_for_client returns true. Skips a connection that fails while it is
    # accepted. While descriptors or memory run out, accepts again after a
    # pause that starts at 5 ms and doubles up to 1 s, and logs the first
    # failure of each such run. Raises IOError once the transport is closed,
    # unless shutdown closed it.
    def accept_clients
      pause = 0
      while wait_for_client
        begin
          client = @server_transport.accept
          # A transport closed during a retry pause can return nil.
          raise IOError, "closed stream" if client.nil?
        rescue *ACCEPT_CONNECTION_ERRORS
          pause = 0
          next
        rescue *ACCEPT_RESOURCE_ERRORS => e
          @logger.error("Error while accepting a client connection, retrying: #{e.inspect}") if pause.zero?
          pause = pause.zero? ? 0.005 : [pause * 2, 1.0].min
          sleep(pause)
          next
        rescue => e
          return if stopping?
          raise unless defined?(OpenSSL::SSL::SSLError) && e.is_a?(OpenSSL::SSL::SSLError)

          pause = 0
          next
        end
        pause = 0
        yield client
      end
    end

    # Called before each accept; return false to stop accepting. The servers
    # that block in accept have nothing to wait for, and stop once shutdown
    # has begun.
    def wait_for_client
      !stopping?
    end
  end
end
