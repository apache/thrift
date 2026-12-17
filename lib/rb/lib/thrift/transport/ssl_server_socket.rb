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
  # Accepts TLS connections. One background thread accepts connections and
  # drives every TLS handshake in progress with nonblocking calls, so a client
  # that is slow to complete its handshake delays no other client. accept
  # returns the next connection whose handshake has finished, or raises the
  # error of the next one that failed; to_io becomes readable once accept has
  # a result to return.
  #
  # At most max_handshakes connections are held at a time, counting those
  # still in their handshake and those accept has not returned yet. At the
  # limit, new connections wait in the listen backlog.
  class SSLServerSocket < ServerSocket
    DEFAULT_MAX_HANDSHAKES = 64

    def initialize(host_or_port, port = nil, ssl_context = nil, client_timeout: DEFAULT_CLIENT_TIMEOUT,
                   max_handshakes: DEFAULT_MAX_HANDSHAKES)
      super(host_or_port, port, client_timeout: client_timeout)
      @ssl_context = ssl_context
      @max_handshakes = max_handshakes
      raise ArgumentError, "max_handshakes must be a positive integer" unless max_handshakes.is_a?(Integer) && max_handshakes.positive?

      @lock = Mutex.new
      @changed = ConditionVariable.new
      @results = []
      # The current handshake thread's connections still in their handshake:
      # TCP socket => [SSL socket, deadline, direction to wait for]. Only that
      # thread uses it, except to close the descriptors after fork.
      @pending = {}
    end

    attr_accessor :ssl_context
    attr_reader :max_handshakes

    def listen
      @lock.synchronize do
        raise IOError, "already listening" if @handle

        tcp_server = TCPServer.new(@host, @port)
        # SSLServer prepares this context for session resumption; a context
        # assigned later is used from the next listen.
        @listener_context = @ssl_context
        # With OpenSSL 3, a read that finds the client's stream ended without
        # a TLS close_notify fails the session, so no reply the server still
        # owes the client can be written. Read it as an ordinary end of stream,
        # as over plain TCP: a request is only processed once its whole frame
        # has arrived. A context already in use is frozen and keeps its options.
        if OpenSSL::SSL.const_defined?(:OP_IGNORE_UNEXPECTED_EOF) && !@listener_context.frozen?
          @listener_context.options |= OpenSSL::SSL::OP_IGNORE_UNEXPECTED_EOF
        end
        @handle = OpenSSL::SSL::SSLServer.new(tcp_server, @listener_context).tap do |server|
          server.start_immediately = false
        end
      end
    end

    def accept
      socket = transport = nil
      @lock.synchronize do
        listener = @handle
        return unless listener

        start_handshakes(listener)
        @changed.wait(@lock) while listener.equal?(@handle) && @results.empty? && !@failure
        return unless listener.equal?(@handle)
        raise @failure if @results.empty?

        Thread.handle_interrupt(Object => :never) do
          result = @results.shift
          @listener_error = nil if result.equal?(@listener_error)
          @ready.read_nonblock(1, exception: false) if @results.empty? && !@failure
          # The handshake thread stops accepting while all slots are taken. After
          # a failure it has ended, and nobody reads the wake pipe.
          @wake_writer.write_nonblock(".", exception: false) if @paused && !@failure
          raise result if result.is_a?(::Exception)

          socket = result
        end
      end
      transport = Socket.new.tap do |client|
        client.timeout = @client_timeout
        client.handle = socket
      end
    ensure
      close_accepted_socket(socket) unless transport
    end

    # Also closes the connections still in their handshake, and waits for the
    # handshake thread to finish.
    def close
      thread = @lock.synchronize do
        super
        stop_handshakes
      end
      thread&.join
      nil
    rescue ThreadError
      # A signal handler cannot take the lock. It closes only the listening
      # socket, as closing that socket directly does: accept then raises
      # IOError, and the next close releases the rest. The handshake thread's
      # IO.select keeps the socket, and its port, open until it returns, so
      # wake that thread and wait for it to end, unless the interrupted thread
      # holds the lock the handshake thread needs.
      handle = @handle
      handle.close unless handle.nil? || handle.closed?
      wake_handshakes
      thread = @thread
      thread.join unless thread.nil? || @lock.owned?
      nil
    end

    def to_io
      @lock.synchronize do
        raise IOError, "closed stream" unless @handle

        start_handshakes(@handle)
        @ready
      end
    end

    def to_s
      "ssl(#{super})"
    end

    private

    # Called with @lock held.
    def start_handshakes(listener)
      return if @pid == Process.pid && (@failure || @thread.alive?)

      Thread.handle_interrupt(Object => :never) do
        stop_handshakes if @ready
        @ready, @ready_writer = IO.pipe
        @wake_reader, @wake_writer = IO.pipe
        @pid = Process.pid
        # Each thread has its own, so that a thread still stopping after close
        # does not close the connections of the next listener.
        @pending = {}
        @thread = Thread.new(@listener_context, @wake_reader, @pending) do |context, wake, pending|
          Thread.handle_interrupt(Object => :immediate) { run_handshakes(listener, context, wake, pending) }
        end
        # Named here, so that the thread has its name before it first runs.
        @thread.name = "thrift.ssl.handshake"
      rescue ThreadError
        stop_handshakes
        raise
      end
    end

    # Called with @lock held. Discards the results accept has not returned and
    # stops the handshake thread. Returns that thread, if this process started
    # it, for the caller to join once it has released the lock.
    def stop_handshakes
      own = @pid == Process.pid && @thread&.alive?
      # After fork the parent still owns the TLS sessions, so a child closes
      # only its copies of the descriptors, without a TLS close_notify.
      @results.each { |result| close_accepted_socket(own ? result : result.to_io) unless result.is_a?(::Exception) }
      @results.clear
      unless own
        @pending.each_key { |io| close_accepted_socket(io) }
        @pending.clear
        @wake_reader&.close
      end
      # The wake byte ends the handshake thread, which closes the connections
      # still in their handshake. End of file alone is not enough: a forked
      # child may hold a copy of the writer.
      wake_handshakes
      [@wake_writer, @ready, @ready_writer].each { |io| io&.close }
      @wake_reader = @wake_writer = @ready = @ready_writer = @listener_error = @failure = @paused = @pid = nil
      @changed.broadcast
      @thread.tap { @thread = nil } if own
    end

    # Takes no lock, so that a signal handler can call it.
    def wake_handshakes
      @wake_writer&.write_nonblock(".", exception: false)
    rescue IOError, SystemCallError
      # The handshake thread has already ended and closed its end, or close
      # has closed the pipe.
    end

    # The handshake thread: accepts connections and drives their handshakes.
    # Once the listening socket is closed directly, or on an error of its own,
    # it ends, and accept raises that error, after any results before it,
    # until the socket is closed.
    def run_handshakes(listener, context, wake, pending)
      loop do
        accepting = @lock.synchronize do
          return unless listener.equal?(@handle)
          raise IOError, "closed stream" if listener.to_io.closed?

          # One listener error at a time, so that the server paces its retries.
          @paused = !@listener_error.nil? || pending.size + @results.size >= @max_handshakes
          !@paused
        end
        readers = [wake]
        readers << listener.to_io if accepting
        writers = []
        deadlines = []
        pending.each_value do |ssl_socket, deadline, direction|
          (direction == :write ? writers : readers) << ssl_socket.to_io
          deadlines << deadline if deadline
        end
        # IO.select does not return when another thread closes the listening
        # socket directly, so look at it again at least once a second.
        timeout = [*deadlines.map { |deadline| deadline - Process.clock_gettime(Process::CLOCK_MONOTONIC) }, 1].min.clamp(0, 1)
        begin
          readable, writable = IO.select(readers, writers, nil, timeout)
        rescue IOError, SystemCallError
          next # A closed listener; the checks above end the loop.
        end
        ready = [*readable, *writable]
        wake.read_nonblock(4096, exception: false) if ready.include?(wake)
        accept_connection(listener, context, pending) if ready.include?(listener.to_io)
        pending.each_key.select { |io| ready.include?(io) }.each { |io| continue_handshake(listener, pending, io) }
        now = Process.clock_gettime(Process::CLOCK_MONOTONIC)
        pending.select { |_, (_, deadline, _)| deadline && deadline <= now }.each_key do |io|
          fail_handshake(listener, pending, io, OpenSSL::SSL::SSLError.new("SSL server socket: Timed out accepting TLS connection"))
        end
      end
    rescue ::Exception => e # rubocop:disable Lint/RescueException
      @lock.synchronize do
        next unless listener.equal?(@handle)

        @failure = e
        @ready_writer.write(".") if @results.empty?
        @changed.broadcast
      end
    ensure
      pending.each_value { |ssl_socket, _| close_accepted_socket(ssl_socket) }
      pending.clear
      wake.close
    end

    def accept_connection(listener, context, pending)
      io = listener.to_io.accept_nonblock(exception: false)
      return if io == :wait_readable

      deadline = Process.clock_gettime(Process::CLOCK_MONOTONIC) + @client_timeout unless @client_timeout.nil? || @client_timeout == 0
      begin
        io.setsockopt(::Socket::IPPROTO_TCP, ::Socket::TCP_NODELAY, 1)
      rescue SystemCallError
        # macOS raises EINVAL when the peer has already reset the connection.
        # The handshake then reports the reset.
      end
      ssl_socket = OpenSSL::SSL::SSLSocket.new(io, context)
      ssl_socket.sync_close = true
      pending[io] = [ssl_socket, deadline, :read]
    rescue ::Exception => e # rubocop:disable Lint/RescueException
      # accept raises it in the caller's thread, as it would have before.
      close_accepted_socket(io) if io.is_a?(IO)
      finish(listener, e, from_listener: true)
    end

    def continue_handshake(listener, pending, io)
      entry = pending[io]
      direction = step_handshake(entry[0])
      return entry[2] = direction if direction

      pending.delete(io)
      finish(listener, entry[0])
    rescue ::Exception => e # rubocop:disable Lint/RescueException
      # Even an error that is not a StandardError, such as one from a TLS
      # callback, belongs to this connection; accept raises it in the
      # caller's thread.
      fail_handshake(listener, pending, io, e)
    end

    def fail_handshake(listener, pending, io, error)
      ssl_socket, = pending.delete(io)
      close_accepted_socket(ssl_socket)
      finish(listener, error)
    end

    # Hands a result to accept, or drops it once the listener has closed.
    def finish(listener, result, from_listener: false)
      @lock.synchronize do
        unless listener.equal?(@handle)
          close_accepted_socket(result) unless result.is_a?(::Exception)
          return
        end

        @listener_error = result if from_listener
        # Queued before the write, which lets other threads run: a process
        # forked meanwhile then finds the connection and closes its copy.
        @results << result
        # One byte signals a nonempty queue, regardless of its size.
        @ready_writer.write(".") if @results.size == 1
        # Every waiter, as one that is being interrupted would not take it.
        @changed.broadcast
      end
    end

    # Advances a handshake without waiting. Returns :read or :write while it
    # waits for the peer, or nil once it has finished.
    def step_handshake(ssl_socket)
      case ssl_socket.accept_nonblock(exception: false)
      when ssl_socket
        nil
      when :wait_readable
        :read
      when :wait_writable
        :write
      else
        raise TransportException.new(TransportException::NOT_OPEN, "SSL server socket: Unexpected TLS handshake result")
      end
    end

    def close_accepted_socket(socket)
      socket&.close
    rescue StandardError
      nil
    end
  end
end
