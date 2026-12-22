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
require "thread"

module Thrift
  # this class expects to always use a FramedTransport for reading messages
  class NonblockingServer < BaseServer
    def initialize(processor, server_transport, transport_factory = nil, protocol_factory = nil, num = 20, logger = nil,
                   max_frame_size: FramedTransport::DEFAULT_MAX_FRAME_SIZE)
      super(processor, server_transport, transport_factory, protocol_factory)
      unless max_frame_size > 0 && max_frame_size <= FramedTransport::HARD_MAX_FRAME_SIZE
        raise ArgumentError, "max_frame_size must be > 0 and <= #{FramedTransport::HARD_MAX_FRAME_SIZE}"
      end
      @num_threads = num
      @max_frame_size = max_frame_size
      if logger.nil?
        @logger = Logger.new(STDERR)
        @logger.level = Logger::WARN
      else
        @logger = logger
      end
    end

    def serve
      @logger.info "Starting #{self}"
      return unless listen { start_io_manager }

      begin
        accept_clients do |socket|
          @logger.debug "Accepted socket: #{socket.inspect}"
          @io_manager.add_connection socket
        end
      rescue IOError
      end
      # without the IO thread no connection would be read
      raise @io_manager.error if @io_manager.error
      # we must be shutting down
      @logger.info "#{self} is shutting down, goodbye"
      nil
    ensure
      close_server_transport
      @io_manager.ensure_closed unless @io_manager.nil?
    end

    private

    def stop(timeout)
      @lock.synchronize { @io_manager }&.shutdown(timeout)
    ensure
      # Also when a Timeout around shutdown ends the wait for the running
      # calls: serve returns only once the server transport is closed.
      close_server_transport
    end

    # Waits until a client is ready to be accepted, and returns false once the
    # server is shutting down or the IO manager has failed.
    def wait_for_client
      until @server_transport.closed? || @io_manager.error
        return true if select([@server_transport], nil, nil, 0.1)
      end
      false
    rescue Errno::EBADF
      # Closing @server_transport in shutdown can make select raise EBADF.
      false
    end

    def start_io_manager
      @io_manager = IOManager.new(
        @processor, @server_transport, @transport_factory, @protocol_factory, @num_threads, @logger,
        max_frame_size: @max_frame_size,
      )
      @io_manager.spawn
    end

    class IOManager # :nodoc:
      DEFAULT_BUFFER = 2**20

      def initialize(processor, server_transport, transport_factory, protocol_factory, num, logger,
                     max_frame_size: FramedTransport::DEFAULT_MAX_FRAME_SIZE)
        @processor = processor
        @server_transport = server_transport
        @transport_factory = transport_factory
        @protocol_factory = protocol_factory
        @num_threads = num
        @logger = logger
        @max_frame_size = max_frame_size
        @connections = []
        @buffers = Hash.new { |h, k| h[k] = Bytes.empty_byte_buffer }
        # The IO thread reads every connection into this string and copies the
        # bytes to the connection's own buffer, so a read allocates no string.
        @read_buffer = Bytes.empty_byte_buffer
        # Connections whose last read returned :wait_writable: a TLS read that
        # must write first, such as a reply to a key update. They are read
        # again once they are writable, not readable, as the bytes still to
        # be read keep them readable meanwhile.
        @read_when_writable = {}
        # Connections with a frame that the workers have not finished. They
        # have one frame of a connection at a time, so that its replies keep
        # their order and the frames held for it are bounded.
        @frames_in_progress = {}
        # The complete frames of each connection that wait for its frame in
        # progress.
        @waiting_frames = {}
        # Connections whose stream ended before the workers finished their frames.
        @ended_connections = {}
        # Set at shutdown and in forced cleanup: from then on no frame starts.
        @stopping = false
        # Guards the three hashes and the flag above.
        @frames_lock = Mutex.new
        @signal_queue = Queue.new
        @signal_pipes = IO.pipe
        @signal_pipes[1].sync = true
        @worker_queue = Queue.new
        @shutdown_queue = Queue.new
      end

      def add_connection(socket)
        signal [:connection, socket]
      end

      # The error that stopped the IO thread, if one did.
      attr_reader :error

      def spawn
        @iom_thread = Thread.new do
          Thread.current.name = "thrift.io"
          @logger.debug "Starting #{self}"
          run
        rescue => e
          # A frozen exception has no backtrace.
          @logger.error "#{self} stopped: #{e.inspect}\n#{e.backtrace.to_a.join("\n")}"
          @error = e
        end
      end

      def shutdown(timeout = 0)
        @logger.debug "#{self} is shutting down workers"
        # An interrupt from another thread, such as a Timeout around shutdown,
        # waits until the discarded frames are accounted for, so that it
        # cannot leave their connections open.
        stopped = false
        Thread.handle_interrupt(Object => :never) do
          discarded = take_queued_frames
          # Frames the IO thread queues after these wait unstarted until it
          # discards them.
          @num_threads.times { @worker_queue.push [:shutdown] }
          begin
            signal [:shutdown, timeout]
          rescue IOError
            # serve has already returned and closed the IO thread down.
            stopped = true
          end
          # After the signal, so that closing connections does not delay it.
          discarded.each { |fd| frame_done(fd, discarded: true) }
        end
        return if stopped

        @shutdown_queue.pop
        close_signal_pipes
        @logger.debug "#{self} is shutting down, goodbye"
      end

      def ensure_closed
        # Before the workers are killed, so that a killed worker hands on no
        # frame and no other worker starts one.
        stop_starting_frames
        # The IO thread first: it starts the workers.
        if @iom_thread&.alive?
          @iom_thread.kill
          @iom_thread.join
        end
        kill_worker_threads if @worker_threads
        # An IO thread stopped before it reached run has not released shutdown.
        @shutdown_queue.push :shutdown
        close_connections
        close_signal_pipes
        # A worker the IO thread started as it was stopped is in no list. It
        # finds its connections closed, and then stops at one of these.
        @num_threads.times { @worker_queue.push [:shutdown] }
      end

      private

      def run
        spin_worker_threads

        loop do
          # A worker closes its connection when writing a reply fails.
          @connections.reject(&:open?).each { |fd| remove_connection fd }
          begin
            # A connection is not read while it has complete frames waiting
            # for its frame in progress: the kernel holds what it sends, and
            # TCP flow control slows the client.
            waiting = @frames_lock.synchronize { @waiting_frames.keys }
            write_blocked = @read_when_writable.keys
            rd, wr = select([@signal_pipes[0], *(@connections - waiting - write_blocked)], write_blocked - waiting)
          rescue IOError, Errno::EBADF
            # A worker closed a connection while select waited on it. Drop it and
            # select again; an error with every connection open is not that.
            raise if @connections.all?(&:open?)
            next
          end
          if rd.delete @signal_pipes[0]
            # ensure_closed stops this thread only once the signals it has
            # taken are kept. The pipe is readable, so nothing here waits.
            break if Thread.handle_interrupt(Object => :never) { read_signals } == :shutdown
          end
          wr.each { |fd| @read_when_writable.delete fd }
          [*rd, *wr].each do |fd|
            read_connection fd
          rescue TransportException
            remove_connection fd
          end
        end
        stop_starting_frames
        # A worker queues only a waiting frame, and this thread has stopped
        # reading, so no frame is queued after this. Taking the queued ones
        # also takes the stop commands shutdown queued, so queue new ones. A
        # worker that takes a frame meanwhile discards it too.
        take_queued_frames.each { |fd| frame_done(fd, discarded: true) }
        @num_threads.times { @worker_queue.push [:shutdown] }
        close_idle_connections
        join_worker_threads(@shutdown_timeout)
      ensure
        @shutdown_queue.push :shutdown
      end

      def read_connection(fd)
        # Read only what has arrived: a blocking read on a TLS connection waits
        # for the rest of a record and holds up every other connection.
        data = fd.read_nonblock(DEFAULT_BUFFER, @read_buffer)
        return end_connection(fd) if data.nil?
        @read_when_writable[fd] = true if data == :wait_writable
        return if data.is_a?(Symbol)
        buf = @buffers[fd]
        buf << data
        # Find where the complete frames end, without copying them.
        offset = 0
        while buf.bytesize - offset >= 4
          # Refuse the size before collecting the frame: the four-byte length
          # is read here and the bytes are then buffered as they arrive, for as
          # long as the declared length allows. FramedTransport applies the
          # same maximum to the frame the worker later reads back.
          size = buf.byteslice(offset, 4).unpack1("N")
          if size > @max_frame_size
            @logger.error "Frame size #{size} exceeds maximum #{@max_frame_size}, closing connection"
            fd.close
            return remove_connection(fd)
          end
          break if buf.bytesize - offset < size + 4
          offset += size + 4
        end
        return if offset == 0

        # Only part of a frame is left: keep none of the bytes before it, so
        # that an idle connection holds no copy of a frame it has sent.
        if offset == buf.bytesize
          @buffers.delete fd
        else
          # A copy, so that the tail does not share the larger string it came from.
          @buffers[fd] = Bytes.copy(buf.byteslice(offset..))
          buf = buf.byteslice(0, offset)
        end
        queue_frames fd, Frames.new(buf)
      end

      # Hands the first of the frames to the workers, unless they have a frame
      # of the connection, and keeps the others waiting for it.
      def queue_frames(fd, frames)
        handed_on = @frames_lock.synchronize do
          in_progress = @frames_in_progress.key?(fd)
          # A worker, or shutdown, closed it after its last frame.
          return remove_connection(fd) unless in_progress || fd.open?

          unless in_progress
            @frames_in_progress[fd] = true
            @worker_queue.push [:frame, fd, frames.shift]
          end
          # It has none waiting: it is read only then.
          @waiting_frames[fd] = frames unless frames.empty?
          !in_progress
        end
        # Outside the lock, which the workers and cleanup need.
        @logger.debug "#{self} is processing a frame" if handed_on
      end

      def spin_worker_threads
        @logger.debug "#{self} is spinning up worker threads"
        @worker_threads = []
        @num_threads.times do |index|
          @worker_threads << spin_thread(index)
        end
      end

      def spin_thread(index)
        Worker.new(
          @processor, @transport_factory, @protocol_factory, @logger, @worker_queue,
          method(:start_frame?), method(:frame_done), method(:close_connection),
        ).spawn(index)
      end

      # From here on no frame starts. Frames that wait behind one in progress
      # are discarded like queued ones: their connection closes once the frame
      # in progress has replied.
      def stop_starting_frames
        @frames_lock.synchronize do
          @stopping = true
          @waiting_frames.each_key { |fd| @ended_connections[fd] = true }
          @waiting_frames.clear
        end
      end

      # Called by a worker that has taken a frame off the queue. False once
      # frames that have not started are discarded: no reply follows such a
      # frame, so its connection is closed.
      def start_frame?(fd)
        @frames_lock.synchronize do
          fd.close if @stopping
          !@stopping
        end
      end

      # Stops reading a connection whose stream has ended, and closes it once
      # the workers have written the replies to the frames already read.
      def end_connection(fd)
        # Before removing it, so that a connection being ended is always in
        # one of the lists close_connections closes.
        @frames_lock.synchronize do
          if @frames_in_progress.key?(fd)
            @ended_connections[fd] = true
          else
            fd.close
          end
        end
        remove_connection fd
      end

      # Empties the worker queue and returns the connection of each frame no
      # worker has started. Passing each to frame_done closes a connection
      # whose stream has ended now, and not only once the running frames
      # finish.
      def take_queued_frames
        fds = []
        loop do
          cmd, fd, = @worker_queue.pop(true)
          fds << fd if cmd == :frame
        rescue ThreadError # the queue is empty
          return fds
        end
      end

      # Called by a worker once it has processed a frame of the connection,
      # and by shutdown for a frame it discards. The next waiting frame of the
      # connection goes to the workers from here, without a turn of the IO
      # thread. No reply follows a discarded frame, so its connection is
      # closed and the frames that wait behind it are dropped.
      def frame_done(fd, discarded: false)
        read_again = @frames_lock.synchronize do
          frames = @waiting_frames[fd]
          # A connection that a worker closed gets no more frames, and none is
          # handed on once the server is stopping.
          if frames && !discarded && !@stopping && fd.open?
            frame = frames.shift
            @waiting_frames.delete fd if frames.empty?
            # Queued inside the lock, so that shutdown, once it has cleared
            # the waiting frames, finds every frame in the queue.
            @worker_queue.push [:frame, fd, frame]
            next frames.empty?
          end

          @waiting_frames.delete fd
          @frames_in_progress.delete fd
          if @stopping || @ended_connections.key?(fd) || discarded
            # Closed before it is forgotten, so that a worker killed in between
            # leaves it where close_connections finds it.
            fd.close
            @ended_connections.delete fd
          end
          !frames.nil?
        end
        # Outside the lock, so that no worker holds it while it signals.
        wake_io_thread if read_again
      end

      # Called by a worker after a call on the connection raised, whether its
      # frame could not be decoded or the processor failed. Closing now makes
      # the workers skip the connection's queued frames.
      def close_connection(fd)
        fd.close
        wake_io_thread
      end

      # Makes the IO thread look at its connections again: it drops the closed
      # ones and reads those that no longer have frames waiting. The write
      # must not block: at shutdown the IO thread stops reading the pipe.
      def wake_io_thread
        @signal_pipes[1].write_nonblock(" ", exception: false)
      rescue IOError, Errno::EPIPE
        # shutdown has closed the signal pipe
      end

      def signal(msg)
        @signal_queue << msg
        # Never wait for room: a full pipe already wakes the IO thread, which
        # then takes every queued signal, and once shutdown has stopped the IO
        # thread nothing reads the pipe.
        @signal_pipes[1].write_nonblock(" ", exception: false)
      end

      def read_signals
        # Clear the signal pipe, then take every queued signal, however many
        # bytes were read: a signal whose byte did not fit in a full pipe has
        # none of its own, and a byte from wake_io_thread has no signal.
        @signal_pipes[0].readpartial(1024)
        begin
          loop do
            signal, obj = @signal_queue.pop(true)
            case signal
            when :connection
              @connections << obj
            when :shutdown
              @shutdown_timeout = obj
              return :shutdown
            end
          end
        rescue ThreadError
          # out of signals
        end
      end

      # At shutdown, closes the connections that wait for a request, rather
      # than once the running ones have replied. No frame starts any more, so
      # a connection without a frame in progress gets no reply.
      def close_idle_connections
        @frames_lock.synchronize do
          @connections.each do |fd|
            fd.close unless @frames_in_progress.key?(fd)
          rescue IOError, SystemCallError, TransportException
          end
        end
      end

      def remove_connection(fd)
        # don't explicitly close it, a thread may still be writing to it
        @connections.delete fd
        @buffers.delete fd
        @read_when_writable.delete fd
      end

      def join_worker_threads(shutdown_timeout)
        start = Time.now
        @worker_threads.each do |t|
          if shutdown_timeout > 0
            timeout = (start + shutdown_timeout) - Time.now
            break if timeout <= 0
            t.join(timeout)
          else
            t.join
          end
        end
        kill_worker_threads
      end

      def kill_worker_threads
        @worker_threads.each do |t|
          t.kill if t.status
        end
        @worker_threads.clear
      end

      def close_connections
        # Connections accepted after the IO thread stopped reading its signals,
        # such as while shutdown waits for the running requests.
        loop do
          signal, obj = @signal_queue.pop(true)
          @connections << obj if signal == :connection
        rescue ThreadError # the queue is empty
          break
        end
        # A killed worker can still report its frame while this runs.
        @frames_lock.synchronize do
          [*@connections, *@ended_connections.keys].each do |fd|
            fd.close
          rescue IOError, SystemCallError, TransportException
          end
          @connections.clear
          @ended_connections.clear
          # Frames no worker will report: those still queued when the IO
          # thread failed, and those of workers killed before reporting.
          @frames_in_progress.clear
          @waiting_frames.clear
          @worker_queue.clear
        end
        @buffers.clear
      end

      # The write end first: a write after it is closed raises IOError, which
      # callers expect, while a write to a pipe without a reader raises
      # Errno::EPIPE.
      def close_signal_pipes
        @signal_pipes.reverse_each do |pipe|
          pipe.close unless pipe.closed?
        rescue IOError
        end
      end

      # Complete frames, kept as the bytes they arrived in and cut out one at a
      # time, so that many small frames take no more memory than their bytes.
      class Frames # :nodoc:
        def initialize(bytes)
          @bytes = bytes
          @offset = 0
          @first = true
        end

        def empty?
          @offset == @bytes.bytesize
        end

        # Removes and returns the first frame, with its four-byte size.
        def shift
          size = @bytes.byteslice(@offset, 4).unpack1("N") + 4
          # A frame that is all there was is handed on as it is: some Rubies
          # copy a short slice even when it covers the whole string.
          if size == @bytes.bytesize
            @offset = size
            return @bytes
          end

          frame = @bytes.byteslice(@offset, size)
          @offset += size
          if empty?
            # A string cut from the end of a longer one keeps all of it: copy
            # the last frame.
            frame = Bytes.copy(frame)
          elsif @first && @bytes.bytesize > DEFAULT_BUFFER
            # The first frame can be far longer than one read, of which the
            # others are part: keep none of its bytes with them.
            @bytes = Bytes.copy(@bytes.byteslice(@offset..))
            @offset = 0
          end
          @first = false
          frame
        end
      end

      class Worker # :nodoc:
        def initialize(processor, transport_factory, protocol_factory, logger, queue, start_frame, frame_done,
                       close_connection)
          @processor = processor
          @transport_factory = transport_factory
          @protocol_factory = protocol_factory
          @logger = logger
          @queue = queue
          @start_frame = start_frame
          @frame_done = frame_done
          @close_connection = close_connection
        end

        def spawn(index)
          Thread.new(index) do |worker_id|
            Thread.current.name = "thrift.nb.#{worker_id}"
            @logger.debug "#{self} is spawning"
            run
          end
        end

        private

        def run
          loop do
            cmd, *args = @queue.pop
            case cmd
            when :shutdown
              @logger.debug "#{self} is shutting down, goodbye"
              break
            when :frame
              fd, frame = args
              begin
                # A connection the server has closed gets no more replies, and
                # no frame starts once the server is stopping.
                next unless fd.open? && @start_frame.call(fd)

                otrans = @transport_factory.get_transport(fd)
                oprot = @protocol_factory.get_protocol(otrans)
                membuf = MemoryBufferTransport.new(frame)
                itrans = @transport_factory.get_transport(membuf)
                iprot = @protocol_factory.get_protocol(itrans)
                @processor.process(iprot, oprot)
              rescue SystemExit
                # exit in a handler ends the process, as it does in any thread.
                raise
              rescue ::Exception => e # rubocop:disable Lint/RescueException
                # The call got no reply: end the connection, as the other
                # servers do, so that the client does not read the reply to a
                # later call as this one's. Writing a reply closes the
                # connection when it fails, so a transport or protocol error
                # on an open one means the frame itself could not be decoded,
                # which is logged without a backtrace.
                #
                # An exception outside StandardError, such as an application
                # error that inherits from Exception, ends the call the same
                # way: the worker keeps serving, so that the server keeps its
                # number of workers.
                undecodable = (e.is_a?(TransportException) || e.is_a?(ProtocolException)) && fd.open?
                @close_connection.call(fd) if fd.open?
                if undecodable
                  @logger.debug "Closed a connection after a frame that could not be decoded: #{e.inspect}"
                else
                  # A frozen exception has no backtrace.
                  @logger.error "#{Thread.current.inspect} raised error: #{e.inspect}\n#{e.backtrace.to_a.join("\n")}"
                end
              ensure
                @frame_done.call(fd)
              end
            end
          end
        end
      end
    end
  end
end
