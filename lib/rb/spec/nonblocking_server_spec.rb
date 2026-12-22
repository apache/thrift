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

require "spec_helper"
require "timeout"

describe "NonblockingServer" do
  class Handler
    def initialize
      @queue = Queue.new
    end

    attr_accessor :server

    def greeting(english)
      if english
        SpecNamespace::Hello.new
      else
        SpecNamespace::Hello.new(greeting: "Aloha!")
      end
    end

    def block
      @queue.pop
    end

    def unblock(n)
      n.times { @queue.push true }
    end

    def sleep(time)
      Kernel.sleep time
    end

    def shutdown
      @server.shutdown(0, false)
    end
  end

  class SpecTransport < Thrift::BaseTransport
    def initialize(transport, queue)
      @transport = transport
      @queue = queue
      @flushed = false
    end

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
      @transport.read(sz)
    end

    def write(buf, sz = nil)
      @transport.write(buf, sz)
    end

    def flush
      @queue.push :flushed unless @flushed or @queue.nil?
      @flushed = true
      @transport.flush
    end
  end

  class SpecServerSocket < Thrift::ServerSocket
    def initialize(host, port, queue)
      super(host, port)
      @queue = queue
    end

    def listen
      super
      @queue.push :listen
    end
  end

  it "does not listen after an earlier shutdown" do
    transport = Thrift::ServerSocket.new(0)
    server = Thrift::NonblockingServer.new(nil, transport)
    server.shutdown
    expect(transport).not_to receive(:listen)
    expect(server.serve).to be_nil
  end

  it "shuts down after serve has returned because its transport was closed" do
    transport = Thrift::ServerSocket.new("localhost", 0)
    server = Thrift::NonblockingServer.new(nil, transport, nil, nil, 1, Logger.new(nil))
    serve = Thread.new { server.serve }
    Thread.pass until server.instance_variable_get(:@io_manager)
    transport.close
    expect(serve.join(5)).not_to be_nil
    expect(Timeout.timeout(5) { server.shutdown(1) }).to be_nil
  end

  # Interrupts the thread, as Timeout does, from another thread.
  def interrupt(thread)
    Thread.new { thread.raise Timeout::Error, "interrupted" }.join
  end

  def expect_stopped(threads)
    threads.each { |thread| expect(thread.join(2)).to equal(thread) }
  ensure
    threads.each(&:kill)
  end

  it "stops its IO thread and workers when an interrupt lands in serve as it starts them" do
    transport = Thrift::ServerSocket.new("localhost", 0)
    server = Thrift::NonblockingServer.new(nil, transport, nil, nil, 1, Logger.new(nil))
    started = Queue.new
    allow_any_instance_of(Thrift::NonblockingServer::IOManager).to receive(:spawn).and_wrap_original do |spawn|
      spawn.call
      iom = spawn.receiver
      Timeout.timeout(2) { sleep 0.01 until iom.instance_variable_get(:@worker_threads)&.size == 1 }
      started << [iom.instance_variable_get(:@iom_thread), *iom.instance_variable_get(:@worker_threads)]
      interrupt(Thread.current) # the thread running serve
    end
    serve = Thread.new do
      Thread.current.report_on_exception = false
      server.serve
    end

    expect { serve.join(5) }.to raise_error(Timeout::Error, "interrupted")
    expect_stopped(Timeout.timeout(1) { started.pop })
  end

  describe Thrift::NonblockingServer do
    before(:each) do
      @port = available_port
      handler = Handler.new
      processor = SpecNamespace::NonblockingService::Processor.new(handler)
      queue = Queue.new
      @transport = SpecServerSocket.new("localhost", @port, queue)
      transport_factory = Thrift::FramedTransportFactory.new
      logger = Logger.new(STDERR)
      logger.level = Logger::WARN
      @server = Thrift::NonblockingServer.new(processor, @transport, transport_factory, nil, 5, logger)
      handler.server = @server
      @server_thread = Thread.new(Thread.current) do |master_thread|
        @server.serve
      rescue => e
        p e
        puts e.backtrace * "\n"
        master_thread.raise e
      end
      queue.pop
      wait_until_listening(@transport, @server_thread)

      # Client threads add to this list at once, and JRuby's Array is not
      # safe to change from several threads.
      @clients = []
      @clients_lock = Mutex.new
      @catch_exceptions = false
    end

    after(:each) do
      @clients.each { |client, trans| trans.close }
      @server.shutdown(1, false) if @server
      @server_thread.join(2) if @server_thread
      @server_thread.kill if @server_thread && @server_thread.alive?
      @server_thread.join(2) if @server_thread
      @transport.close if @transport
    end

    def setup_client(queue = nil)
      transport = SpecTransport.new(Thrift::FramedTransport.new(Thrift::Socket.new("localhost", @port)), queue)
      protocol = Thrift::BinaryProtocol.new(transport)
      client = SpecNamespace::NonblockingService::Client.new(protocol)
      transport.open
      @clients_lock.synchronize { @clients << [client, transport] }
      client
    end

    def setup_client_thread(result)
      queue = Queue.new
      Thread.new do
        client = setup_client
        while (cmd = queue.pop)
          msg, *args = cmd
          case msg
          when :block
            result << client.block
          when :unblock
            client.unblock(args.first)
          when :hello
            result << client.greeting(true) # ignore result
          when :sleep
            client.sleep(args[0] || 0.5)
            result << :slept
          when :shutdown
            client.shutdown
          when :exit
            result << :done
            break
          end
        end
        @clients_lock.synchronize { @clients.each { |c, t| t.close and break if c == client } } # close the transport
      rescue => e
        raise e unless @catch_exceptions
      end
      queue
    end

    it "should handle basic message passing" do
      client = setup_client
      expect(client.greeting(true)).to eq(SpecNamespace::Hello.new)
      expect(client.greeting(false)).to eq(SpecNamespace::Hello.new(greeting: "Aloha!"))
      @server.shutdown
    end

    it "should handle concurrent clients" do
      queue = Queue.new
      trans_queue = Queue.new
      4.times do
        Thread.new(Thread.current) do |main_thread|
          queue.push setup_client(trans_queue).block
        rescue => e
          main_thread.raise e
        end
      end
      4.times { trans_queue.pop }
      setup_client.unblock(4)
      4.times { expect(queue.pop).to be_truthy }
      @server.shutdown
    end

    it "should handle messages from more than 5 long-lived connections" do
      queues = []
      result = Queue.new
      7.times do |i|
        queues << setup_client_thread(result)
        Thread.pass if i == 4 # give the server time to accept connections
      end
      client = setup_client
      # block 4 connections
      4.times { |i| queues[i] << :block }
      queues[4] << :hello
      queues[5] << :hello
      queues[6] << :hello
      3.times { expect(result.pop).to eq(SpecNamespace::Hello.new) }
      expect(client.greeting(true)).to eq(SpecNamespace::Hello.new)
      queues[5] << [:unblock, 4]
      4.times { expect(result.pop).to be_truthy }
      queues[2] << :hello
      expect(result.pop).to eq(SpecNamespace::Hello.new)
      expect(client.greeting(false)).to eq(SpecNamespace::Hello.new(greeting: "Aloha!"))
      7.times { queues.shift << :exit }
      expect(client.greeting(true)).to eq(SpecNamespace::Hello.new)
      @server.shutdown
    end

    it "should close a connection whose frame is over the maximum" do
      socket = TCPSocket.new("localhost", @port)
      begin
        socket.write([Thrift::FramedTransport::DEFAULT_MAX_FRAME_SIZE + 1].pack("N") + ("x" * 1024))
        closed = Timeout.timeout(5) do
          socket.read(1).nil?
        rescue Errno::ECONNRESET
          true
        end
        expect(closed).to be(true)
      ensure
        socket.close
      end
    end

    it "keeps answering other clients while one client has sent part of a frame" do
      partial_client = TCPSocket.new("localhost", @port)
      client = setup_client
      begin
        partial_client.write("\x00\x00\x00".b) # three of the four frame size bytes
        reply = Timeout.timeout(2) { client.greeting(true) }
        expect(reply).to eq(SpecNamespace::Hello.new)
      ensure
        partial_client.close
      end
    end

    # A TLS read can have to write first: OpenSSL answers a TLS 1.3 key update
    # request while it reads, and a client that does not read can leave no room
    # for the answer. The read then returns :wait_writable, while the bytes it
    # could not read yet keep the connection readable.
    it "waits for room to write before it reads again a connection whose read has to write first" do
      reads = 0
      accepted = Queue.new
      allow(@transport).to receive(:accept).and_wrap_original do |accept|
        socket = accept.call
        socket.to_io.setsockopt(Socket::SOL_SOCKET, Socket::SO_SNDBUF, 4096)
        # Like OpenSSL with a record it has yet to send: each read first
        # writes as much of it as the kernel takes.
        socket.instance_variable_set(:@unsent, "x".b * 1_000_000)
        socket.define_singleton_method(:read_nonblock) do |sz, buffer|
          reads += 1
          unless @unsent.empty?
            begin
              written = to_io.write_nonblock(@unsent, exception: false)
            rescue SystemCallError => e
              # As Thrift::Socket#read_nonblock does with any error.
              close
              raise Thrift::TransportException.new(Thrift::TransportException::NOT_OPEN, e.message)
            end
            @unsent = @unsent.byteslice(written..) if written.is_a?(Integer)
            return :wait_writable unless @unsent.empty?
          end
          super(sz, buffer)
        end
        accepted << socket
        socket
      end
      # Its receive buffer is set before it connects, so that it is small.
      address = @transport.to_io.local_address
      tcp = Socket.new(address.afamily, :STREAM)
      tcp.setsockopt(Socket::SOL_SOCKET, Socket::SO_RCVBUF, 4096)
      tcp.connect(address)
      transport = Thrift::FramedTransport.new(Thrift::IOStreamTransport.new(tcp, tcp))
      client = SpecNamespace::NonblockingService::Client.new(Thrift::BinaryProtocol.new(transport))
      Timeout.timeout(2) { accepted.pop }

      client.send_greeting(true)
      # The reads stop once the kernel holds all it takes of what the client
      # does not read; how many writes that takes depends on the platform.
      Timeout.timeout(3) do
        loop do
          before = reads
          sleep 0.2
          break if reads == before
        end
      end

      Timeout.timeout(5) { tcp.read(1_000_000) }
      expect(Timeout.timeout(2) { client.recv_greeting }).to eq(SpecNamespace::Hello.new)
    ensure
      tcp&.close
    end

    it "answers every call of many that arrive in one write" do
      calls = 5000
      request = Thrift::MemoryBufferTransport.new
      calls.times do |seqid|
        body = Thrift::MemoryBufferTransport.new
        protocol = Thrift::BinaryProtocol.new(body)
        protocol.write_message_begin("greeting", Thrift::MessageTypes::CALL, seqid)
        protocol.write_struct_begin("greeting_args")
        protocol.write_field_begin("english", Thrift::Types::BOOL, 1)
        protocol.write_bool(seqid.even?)
        protocol.write_field_end
        # A field the server skips, so that the frames differ in size.
        protocol.write_field_begin("padding", Thrift::Types::STRING, 99)
        protocol.write_string("x" * (seqid % 11))
        protocol.write_field_end
        protocol.write_field_stop
        protocol.write_struct_end
        protocol.write_message_end
        frame = body.read(body.available)
        request.write([frame.bytesize].pack("N") + frame)
      end
      requests = request.read(request.available)

      socket = TCPSocket.new("localhost", @port)
      begin
        # Write from another thread so that the replies are read while the
        # requests are still being sent.
        writer = Thread.new { socket.write(requests) }
        greetings = {}
        Timeout.timeout(30) do
          calls.times do
            reply = Thrift::MemoryBufferTransport.new(socket.read(socket.read(4).unpack1("N")))
            protocol = Thrift::BinaryProtocol.new(reply)
            _, _, seqid = protocol.read_message_begin
            result = SpecNamespace::NonblockingService::Greeting_result.new
            result.read(protocol)
            greetings[seqid] = result.success.greeting
          end
        end
        writer.join

        expect(greetings.size).to eq(calls)
        expect(greetings.keys.sort).to eq((0...calls).to_a)
        expect(greetings.count { |seqid, greeting| greeting == (seqid.even? ? "hello world" : "Aloha!") }).to eq(calls)
      ensure
        socket.close
      end
    end

    it "should shut down when asked" do
      # connect first to ensure it's running
      client = setup_client
      client.greeting(false) # force a message pass
      @server.shutdown
      expect(@server_thread.join(2)).to be_an_instance_of(Thread)
    end

    it "should continue processing active messages when shutting down" do
      result = Queue.new
      client = setup_client_thread(result)
      client << :sleep
      sleep 0.1 # give the server time to start processing the client's message
      @server.shutdown
      expect(@server_thread.join(2)).to be_an_instance_of(Thread)
      expect(result.pop).to eq(:slept)
    end

    it "should kill active messages when they don't expire while shutting down" do
      result = Queue.new
      client = setup_client_thread(result)
      client << [:sleep, 10.0]
      sleep 0.1 # start processing the client's message
      @server.shutdown(1)
      @catch_exceptions = true
      expect(@server_thread.join(3)).not_to be_nil
      expect(result).to be_empty
    end

    it "can be shut down from a signal trap" do
      setup_client.greeting(false)

      previous = trap("USR2") { @server.shutdown(0, false) }
      Process.kill("USR2", Process.pid)

      expect(@server_thread.join(2)).not_to be_nil
    ensure
      trap("USR2", previous || "DEFAULT")
    end

    it "should allow shutting down in response to a message" do
      client = setup_client
      expect(client.greeting(true)).to eq(SpecNamespace::Hello.new)
      client.shutdown
      expect(@server_thread.join(2)).not_to be_nil
    end
  end

  describe "NonblockingServer accept errors" do
    it "preserves the original error when OpenSSL is not loaded" do
      hide_const("OpenSSL")
      error = RuntimeError.new("plain accept failed")
      server_transport = double(
        "server transport",
        listen: nil,
        closed?: false,
        close: nil,
      )
      allow(server_transport).to receive(:accept).and_raise(error)
      io_manager = double("IOManager", spawn: nil, ensure_closed: nil, error: nil)
      server = Thrift::NonblockingServer.new(
        double("processor"),
        server_transport,
        nil,
        nil,
        1,
        Logger.new(IO::NULL),
      )
      allow(Thrift::NonblockingServer::IOManager).to receive(:new).and_return(io_manager)
      allow(server).to receive(:select).and_return([[server_transport], nil, nil])

      expect { server.serve }.to raise_error(error)
    end
  end

  describe "NonblockingServer max_frame_size" do
    def build_server(**options)
      Thrift::NonblockingServer.new(
        double("processor"), double("server_transport"), nil, nil, 1, Logger.new(IO::NULL),
        **options,
      )
    end

    it "is validated" do
      [0, -1, Thrift::FramedTransport::HARD_MAX_FRAME_SIZE + 1].each do |bad|
        expect { build_server(max_frame_size: bad) }.to raise_error(ArgumentError, /max_frame_size/)
      end
    end

    it "is handed to the IOManager" do
      server = build_server(max_frame_size: 100)
      allow(Thrift::NonblockingServer::IOManager).to receive(:new).and_return(double("IOManager", spawn: nil))

      server.send(:start_io_manager)

      expect(Thrift::NonblockingServer::IOManager).to have_received(:new)
        .with(anything, anything, anything, anything, 1, anything, max_frame_size: 100)
    end
  end

  describe Thrift::NonblockingServer::IOManager do
    def build_io_manager(**options)
      logger = Logger.new(IO::NULL)
      logger.level = Logger::FATAL
      Thrift::NonblockingServer::IOManager.new(
        double("processor"),
        double("server_transport"),
        Thrift::BaseTransportFactory.new,
        Thrift::BinaryProtocolFactory.new,
        1,
        logger,
        **options,
      )
    end

    it "lets a worker close a connection after shutdown has closed the signal pipe" do
      io_manager = build_io_manager
      reader, writer = io_manager.instance_variable_get(:@signal_pipes)
      connection = double("connection", close: nil)

      reader.close # as shutdown does first
      expect { io_manager.send(:close_connection, connection) }.not_to raise_error
      writer.close
      expect { io_manager.send(:close_connection, connection) }.not_to raise_error
    ensure
      io_manager&.ensure_closed
    end

    it "still closes an ended connection whose worker is killed while closing it" do
      io_manager = build_io_manager
      closing = Queue.new
      connection = double("connection")
      calls = 0
      allow(connection).to receive(:close) do
        calls += 1
        if calls == 1
          closing << true
          sleep # the worker is killed here
        end
      end
      io_manager.instance_variable_get(:@frames_in_progress)[connection] = 1
      io_manager.instance_variable_get(:@ended_connections)[connection] = true

      worker = Thread.new { io_manager.send(:frame_done, connection) }
      Timeout.timeout(2) { closing.pop }
      worker.kill.join
      io_manager.instance_variable_set(:@worker_threads, [])
      io_manager.ensure_closed

      expect(connection).to have_received(:close).twice
    end

    it "does not wait for room in a full signal pipe" do
      io_manager = build_io_manager
      _, writer = io_manager.instance_variable_get(:@signal_pipes)
      loop { break unless writer.write_nonblock(" " * 4096, exception: false).is_a?(Integer) }
      connection = double("connection", close: nil)

      Timeout.timeout(2) { io_manager.add_connection(connection) }
      expect(io_manager.instance_variable_get(:@signal_queue).size).to eq(1)
    ensure
      io_manager&.ensure_closed
    end

    it "closes tracked connections and signal pipes during forced cleanup" do
      io_manager = build_io_manager
      connection = double("connection", close: nil)
      pipe_a = double("pipe_a", closed?: false, close: nil)
      pipe_b = double("pipe_b", closed?: false, close: nil)

      ended = double("ended connection", close: nil)

      io_manager.instance_variable_set(:@connections, [connection])
      io_manager.instance_variable_set(:@buffers, { connection => "frame" })
      # frames still queued when the IO thread failed
      io_manager.instance_variable_get(:@frames_in_progress).merge!(connection => 1, ended => 1)
      io_manager.instance_variable_set(:@ended_connections, { ended => true })
      io_manager.instance_variable_set(:@signal_pipes, [pipe_a, pipe_b])
      io_manager.instance_variable_set(:@worker_threads, [])

      io_manager.ensure_closed

      expect(connection).to have_received(:close)
      expect(ended).to have_received(:close)
      expect(pipe_a).to have_received(:close)
      expect(pipe_b).to have_received(:close)
      expect(io_manager.instance_variable_get(:@connections)).to be_empty
      expect(io_manager.instance_variable_get(:@buffers)).to be_empty
      expect(io_manager.instance_variable_get(:@frames_in_progress)).to be_empty
      expect(io_manager.instance_variable_get(:@ended_connections)).to be_empty
    end

    it "closes a connection the IO thread has taken from its signals when forced cleanup stops it" do
      io_manager = build_io_manager
      connection = double("connection", close: nil, open?: true)
      taken = Queue.new
      release = Queue.new
      # Park the IO thread after it has taken the connection's signal and
      # before it keeps the connection, and let it go once it has been killed.
      io_manager.instance_variable_get(:@connections).define_singleton_method(:<<) do |fd|
        taken << true
        release.pop
        super(fd)
      end
      io_manager.spawn
      io_manager.add_connection(connection)
      taken.pop
      io_manager.instance_variable_get(:@iom_thread).define_singleton_method(:kill) do
        super().tap { release << true }
      end

      Timeout.timeout(2) { io_manager.ensure_closed }

      expect(connection).to have_received(:close)
    end

    it "lets a waiting shutdown return when forced cleanup stops an IO thread that has not started serving" do
      io_manager = build_io_manager
      waiting = Queue.new
      io_manager.instance_variable_get(:@shutdown_queue).define_singleton_method(:pop) do |*args|
        waiting << true
        super(*args)
      end
      # An IO thread that has started but not yet reached run.
      io_manager.instance_variable_set(:@iom_thread, Thread.new { Queue.new.pop })
      stopping = Thread.new { io_manager.shutdown }
      waiting.pop

      io_manager.ensure_closed

      expect(stopping.join(2)).to eq(stopping)
    ensure
      stopping&.kill
    end

    it "stops the workers an IO thread starts while forced cleanup stops it" do
      io_manager = build_io_manager
      go = Queue.new
      started = Queue.new
      workers = nil
      # An IO thread that starts the workers only once forced cleanup has begun.
      io_thread = Thread.new do
        go.pop
        io_manager.send(:spin_worker_threads)
        workers = io_manager.instance_variable_get(:@worker_threads).dup
        started << true
        Queue.new.pop
      end
      first = true
      io_thread.define_singleton_method(:alive?) do
        if first
          first = false
          go << true
          started.pop
        end
        super()
      end
      io_manager.instance_variable_set(:@iom_thread, io_thread)

      io_manager.ensure_closed

      expect(workers.size).to eq(1)
      expect(workers.map { |t| t.join(2) }).to eq(workers)
    ensure
      workers&.each(&:kill)
    end

    it "stops a worker the IO thread has started but not yet recorded when forced cleanup stops it" do
      io_manager = build_io_manager
      started = Queue.new
      worker = nil
      # Park the IO thread after it starts a worker and before it adds the
      # worker to its list.
      io_manager.define_singleton_method(:spin_thread) do |index|
        super(index).tap do |thread|
          worker = thread
          started << true
          Queue.new.pop
        end
      end
      io_manager.spawn
      started.pop

      io_manager.ensure_closed

      expect(worker.join(2)).to eq(worker)
    ensure
      worker&.kill
    end

    it "continues closing remaining signal pipes when one close raises" do
      io_manager = build_io_manager
      pipe_a = double("pipe_a", closed?: false, close: nil)
      pipe_b = double("pipe_b", closed?: false)

      allow(pipe_b).to receive(:close).and_raise(IOError)

      io_manager.instance_variable_set(:@signal_pipes, [pipe_a, pipe_b])
      io_manager.instance_variable_set(:@worker_threads, [])

      io_manager.send(:close_signal_pipes)

      expect(pipe_a).to have_received(:close)
      expect(pipe_b).to have_received(:close)
    end

    # Runs the block once, right after the first of the two signal pipe ends
    # is closed, and returns what the block raised.
    def between_signal_pipe_closes(io_manager, &block)
      error = nil
      called = false
      io_manager.instance_variable_get(:@signal_pipes).each do |pipe|
        allow(pipe).to receive(:close).and_wrap_original do |close|
          close.call
          next if called

          called = true
          begin
            block.call
          rescue => e
            error = e
          end
        end
      end
      -> { error }
    end

    it "lets shutdown return while forced cleanup is closing the signal pipe" do
      io_manager = build_io_manager
      io_manager.instance_variable_set(:@worker_threads, [])
      error = between_signal_pipe_closes(io_manager) { io_manager.shutdown }

      io_manager.ensure_closed

      expect(error.call).to be_nil
    end

    it "raises IOError, which serve expects, for a connection added while shutdown closes the signal pipe" do
      io_manager = build_io_manager
      # the IO thread's answer to the shutdown signal
      io_manager.instance_variable_get(:@shutdown_queue).push(true)
      error = between_signal_pipe_closes(io_manager) { io_manager.add_connection(double("connection")) }

      io_manager.shutdown

      expect(error.call).to be_a(IOError)
    end

    it "drops removed connections from bookkeeping" do
      io_manager = build_io_manager
      connection = double("connection", close: nil)

      io_manager.instance_variable_set(:@connections, [connection])
      io_manager.instance_variable_set(:@buffers, { connection => "frame" })

      io_manager.send(:remove_connection, connection)

      expect(io_manager.instance_variable_get(:@connections)).to be_empty
      expect(io_manager.instance_variable_get(:@buffers)).to be_empty
    end

    # The IOManager reads the four-byte size of a frame itself and collects
    # that many bytes before a worker sees the frame, so the maximum has to be
    # applied here, to the declared size, and not only by the FramedTransport
    # the worker later reads the collected frame through.
    def connection_sending(bytes)
      double("connection", close: nil, read_nonblock: bytes, open?: true)
    end

    def read_from(io_manager, connection)
      io_manager.instance_variable_set(:@connections, [connection])
      io_manager.send(:read_connection, connection)
    end

    def frames_queued(io_manager)
      queue = io_manager.instance_variable_get(:@worker_queue)
      Array.new(queue.size) { queue.pop }
    end

    it "closes a connection whose frame is over the default maximum, before collecting it" do
      io_manager = build_io_manager
      connection = connection_sending([Thrift::FramedTransport::DEFAULT_MAX_FRAME_SIZE + 1].pack("N") + ("x" * 64))

      read_from(io_manager, connection)

      expect(connection).to have_received(:close)
      expect(io_manager.instance_variable_get(:@connections)).to be_empty
      expect(io_manager.instance_variable_get(:@buffers)).to be_empty
      expect(frames_queued(io_manager)).to be_empty
    end

    it "closes a connection whose frame is over a given maximum, even once the whole frame has arrived" do
      io_manager = build_io_manager(max_frame_size: 100)
      connection = connection_sending([101].pack("N") + ("x" * 101))

      read_from(io_manager, connection)

      expect(connection).to have_received(:close)
      expect(io_manager.instance_variable_get(:@buffers)).to be_empty
      expect(frames_queued(io_manager)).to be_empty
    end

    it "still hands a frame at the maximum to the workers" do
      io_manager = build_io_manager(max_frame_size: 100)
      frame = [100].pack("N") + ("y" * 100)
      connection = connection_sending(frame)

      read_from(io_manager, connection)

      expect(connection).not_to have_received(:close)
      expect(io_manager.instance_variable_get(:@connections)).to eq([connection])
      expect(frames_queued(io_manager)).to eq([[:frame, connection, frame]])
    end

    it "keeps only the bytes of the next frame once it has handed one to the workers" do
      io_manager = build_io_manager(max_frame_size: 100)
      frame = [100].pack("N") + ("y" * 100)
      next_frame = [100].pack("N") + ("z" * 50)
      connection = connection_sending(frame + next_frame)

      read_from(io_manager, connection)

      expect(frames_queued(io_manager)).to eq([[:frame, connection, frame]])
      buffer = io_manager.instance_variable_get(:@buffers).fetch(connection)
      expect(buffer).to eq(next_frame)
      expect(StringStorage.shared?(buffer)).to be(false)
    end

    it "keeps the bytes of each connection apart when their reads take turns" do
      io_manager = build_io_manager(max_frame_size: 100)
      frames = %w[a b].map { |letter| [50].pack("N") + (letter * 50) }
      buffers = []
      connections = frames.map do |frame|
        parts = [frame.byteslice(0, 30), frame.byteslice(30..)]
        double("connection", open?: true).tap do |connection|
          allow(connection).to receive(:read_nonblock) do |_size, buffer|
            buffers << buffer
            buffer.replace(parts.shift)
          end
        end
      end

      2.times { connections.each { |connection| read_from(io_manager, connection) } }

      expect(frames_queued(io_manager)).to eq(connections.zip(frames).map { |connection, frame| [:frame, connection, frame] })
      expect(buffers.uniq(&:object_id).size).to eq(1)
    end

    it "hands no frame to the workers for a connection closed since it was read" do
      io_manager = build_io_manager
      frame = [13].pack("N") + ("z" * 13)
      connection = double("connection", read_nonblock: frame + "\x00", open?: false)

      read_from(io_manager, connection)

      expect(frames_queued(io_manager)).to be_empty
      expect(io_manager.instance_variable_get(:@connections)).to be_empty
      expect(io_manager.instance_variable_get(:@buffers)).to be_empty
    end

    def numbered_frames(count)
      Array.new(count) { |i| [2].pack("N") + format("%02d", i) }
    end

    it "hands a connection's frames to the workers one at a time, each when the one before it is done" do
      io_manager = build_io_manager
      frames = numbered_frames(3)
      connection = connection_sending(frames.join)

      read_from(io_manager, connection)
      expect(frames_queued(io_manager)).to eq([[:frame, connection, frames[0]]])
      # The IO thread does not run in this example: a worker hands on the next frame.
      io_manager.send(:frame_done, connection)
      expect(frames_queued(io_manager)).to eq([[:frame, connection, frames[1]]])
      io_manager.send(:frame_done, connection)
      expect(frames_queued(io_manager)).to eq([[:frame, connection, frames[2]]])
      io_manager.send(:frame_done, connection)
      expect(frames_queued(io_manager)).to be_empty
    end

    def signal_pipe_readable?(io_manager)
      !IO.select([io_manager.instance_variable_get(:@signal_pipes)[0]], nil, nil, 0).nil?
    end

    it "wakes the IO thread to read a connection again once the last frame it read is with the workers" do
      io_manager = build_io_manager
      connection = connection_sending(numbered_frames(3).join)

      read_from(io_manager, connection)
      io_manager.send(:frame_done, connection)
      expect(io_manager.instance_variable_get(:@waiting_frames)).to include(connection)
      expect(signal_pipe_readable?(io_manager)).to be(false)

      io_manager.send(:frame_done, connection)
      expect(io_manager.instance_variable_get(:@waiting_frames)).to be_empty
      expect(signal_pipe_readable?(io_manager)).to be(true)
    end

    it "does not wake the IO thread after a frame with none waiting behind it" do
      io_manager = build_io_manager
      connection = connection_sending(numbered_frames(1).join)

      read_from(io_manager, connection)
      io_manager.send(:frame_done, connection)

      expect(signal_pipe_readable?(io_manager)).to be(false)
      expect(io_manager.instance_variable_get(:@frames_in_progress)).to be_empty
    end

    it "drops the frames that wait for a connection closed while its frame was in progress" do
      io_manager = build_io_manager
      frames = numbered_frames(3)
      open = true
      connection = connection_sending(frames.join)
      allow(connection).to receive(:open?) { open }

      read_from(io_manager, connection)
      expect(frames_queued(io_manager)).to eq([[:frame, connection, frames[0]]])
      open = false # as after a reply that could not be written
      io_manager.send(:frame_done, connection)

      expect(frames_queued(io_manager)).to be_empty
      expect(io_manager.instance_variable_get(:@waiting_frames)).to be_empty
      expect(io_manager.instance_variable_get(:@frames_in_progress)).to be_empty
      expect(signal_pipe_readable?(io_manager)).to be(true) # the IO thread drops the connection
    end

    it "closes a connection and drops its waiting frames once the frame they wait for is discarded" do
      io_manager = build_io_manager
      connection = connection_sending(numbered_frames(3).join)

      read_from(io_manager, connection)
      frames_queued(io_manager) # as shutdown takes them
      io_manager.send(:frame_done, connection, discarded: true)

      expect(connection).to have_received(:close)
      expect(frames_queued(io_manager)).to be_empty
      expect(io_manager.instance_variable_get(:@waiting_frames)).to be_empty
    end

    it "hands on no waiting frame once it has stopped starting frames, and closes the connection after its frame in progress" do
      io_manager = build_io_manager
      connection = connection_sending(numbered_frames(3).join)

      read_from(io_manager, connection)
      frames_queued(io_manager) # a worker has the first frame
      io_manager.send(:stop_starting_frames)
      expect(connection).not_to have_received(:close) # the frame in progress still gets its reply
      io_manager.send(:frame_done, connection)

      expect(frames_queued(io_manager)).to be_empty
      expect(connection).to have_received(:close)
      expect(io_manager.instance_variable_get(:@waiting_frames)).to be_empty
      expect(io_manager.instance_variable_get(:@ended_connections)).to be_empty
    end

    it "discards a frame that a worker takes after it has stopped starting frames" do
      io_manager = build_io_manager
      connection = connection_sending(numbered_frames(1).join)

      read_from(io_manager, connection)
      expect(io_manager.send(:start_frame?, connection)).to be(true)
      io_manager.send(:stop_starting_frames)

      expect(io_manager.send(:start_frame?, connection)).to be(false)
      expect(connection).to have_received(:close) # no reply follows
    end

    it "hands on no frame for a worker that forced cleanup kills, and keeps none queued" do
      io_manager = build_io_manager
      frames = numbered_frames(3)
      connection = connection_sending(frames.join)
      other = connection_sending(frames.join)
      read_from(io_manager, connection)
      read_from(io_manager, other)
      io_manager.instance_variable_set(:@connections, [connection, other])
      io_manager.instance_variable_set(:@worker_threads, [])
      queue = io_manager.instance_variable_get(:@worker_queue)
      expect(queue.pop).to eq([:frame, connection, frames[0]]) # a worker has it
      queued_for_killed_worker = nil
      allow(io_manager).to receive(:kill_worker_threads).and_wrap_original do |kill|
        kill.call
        io_manager.send(:frame_done, connection) # as a killed worker does on its way out
        queued_for_killed_worker = Array.new(queue.size) { queue.pop }.select { |_, fd| fd == connection }
        queue.push [:frame, other, frames[0]] # still queued for the other connection
      end

      io_manager.ensure_closed

      expect(queued_for_killed_worker).to be_empty
      expect(Array.new(queue.size) { queue.pop }.map(&:first)).not_to include(:frame)
    end

    it "keeps none of a long frame's bytes with the frames read after it" do
      stub_const("Thrift::NonblockingServer::IOManager::DEFAULT_BUFFER", 64)
      long = [2000].pack("N") + ("l" * 2000)
      short = Array.new(2) { |i| [200].pack("N") + (i.to_s * 200) }
      frames = Thrift::NonblockingServer::IOManager::Frames.new(long + short.join)

      expect(frames.shift).to eq(long)
      expect(frames.instance_variable_get(:@bytes).bytesize).to eq(short.join.bytesize)
      expect(frames.shift).to eq(short[0])
      last = frames.shift
      expect(last).to eq(short[1])
      expect(frames).to be_empty
      # A string cut from the end of a longer one keeps all of its bytes.
      expect(StringStorage.shared?(last)).to be(false)
    end

    it "hands on a frame read alone without copying it" do
      frame = [200].pack("N") + ("l" * 200)
      frames = Thrift::NonblockingServer::IOManager::Frames.new(frame)

      expect(frames.shift).to equal(frame)
      expect(frames).to be_empty
    end

    it "does not hold up the workers or cleanup while it logs a frame it hands on" do
      io_manager = build_io_manager
      lock = io_manager.instance_variable_get(:@frames_lock)
      locked = nil
      allow(io_manager.instance_variable_get(:@logger)).to receive(:debug) { locked = lock.locked? }

      read_from(io_manager, connection_sending(numbered_frames(1).join))

      expect(locked).to be(false)
    end

    it "closes a connection whose frame is over the maximum and hands on none of the frames read with it" do
      io_manager = build_io_manager(max_frame_size: 100)
      connection = connection_sending(numbered_frames(2).join + [101].pack("N"))

      read_from(io_manager, connection)

      expect(connection).to have_received(:close)
      expect(frames_queued(io_manager)).to be_empty
      expect(io_manager.instance_variable_get(:@waiting_frames)).to be_empty
      expect(io_manager.instance_variable_get(:@buffers)).to be_empty
    end

    it "still hands an ordinary frame to the workers" do
      io_manager = build_io_manager
      frame = [13].pack("N") + ("z" * 13)
      connection = connection_sending(frame)

      read_from(io_manager, connection)

      expect(connection).not_to have_received(:close)
      expect(frames_queued(io_manager)).to eq([[:frame, connection, frame]])
    end

    it "drops and closes a connection at the end of its stream" do
      io_manager = build_io_manager
      connection = connection_sending(nil)

      read_from(io_manager, connection)

      expect(connection).to have_received(:close)
      expect(io_manager.instance_variable_get(:@connections)).to be_empty
      expect(frames_queued(io_manager)).to be_empty
    end

    it "lets a worker close a connection while the IO thread is not reading its signals" do
      io_manager = build_io_manager
      connection = double("connection", close: nil)
      signal_pipe = io_manager.instance_variable_get(:@signal_pipes)[1]
      nil until signal_pipe.write_nonblock(" " * 4096, exception: false) == :wait_writable

      Timeout.timeout(2) { io_manager.send(:close_connection, connection) }

      expect(connection).to have_received(:close)
    ensure
      io_manager.send(:close_signal_pipes)
    end

    it "keeps a connection that has nothing to read yet" do
      io_manager = build_io_manager
      connection = connection_sending(:wait_readable)

      read_from(io_manager, connection)

      expect(io_manager.instance_variable_get(:@connections)).to eq([connection])
      expect(frames_queued(io_manager)).to be_empty
    end
  end

  describe "NonblockingServer connection failures" do
    # An application error that inherits from Exception, which no rescue of
    # the processor names.
    class HandlerFailure < Exception; end

    let(:server_transport_class) { Thrift::ServerSocket }

    before(:each) do
      # A "big!" request gets a reply larger than the socket buffers hold, so
      # writing it times out while the client is not reading. A "slow" request
      # gets "pong" after a pause, a "hold" request once @release lets it go,
      # and a "gate" request once @gate lets it go. A "fail" request raises,
      # and a "die!" or "frz!" request raises an exception outside
      # StandardError, the latter frozen.
      # Anything else gets "pong" at once.
      @write_failures = Queue.new
      @held = Queue.new
      @release = Queue.new
      @gate_started = Queue.new
      @gate = Queue.new
      @started = Queue.new
      processor = double("processor")
      allow(processor).to receive(:process) do |iprot, oprot|
        # As a protocol reads a field: a shorter frame raises.
        request = iprot.trans.read_all(4)
        @started << request
        sleep 0.2 if request == "slow"
        if request == "hold"
          @held << true
          @release.pop
        end
        if request == "gate"
          @gate_started << true
          @gate.pop
        end
        raise "processor failed" if request == "fail"
        raise HandlerFailure, "handler failed" if request == "die!"
        # A frozen exception has no backtrace.
        raise HandlerFailure.new("handler failed").freeze if request == "frz!"

        reply = request == "big!" ? "x" * (32 * 1024 * 1024) : "pong"
        oprot.trans.write(reply)
        oprot.trans.flush
      rescue Thrift::TransportException => e
        @write_failures << e
        raise
      end

      @log = StringIO.new
      @log_messages = Queue.new
      logger = Logger.new(@log)
      formatter = Logger::Formatter.new
      logger.formatter = proc do |severity, time, progname, message|
        @log_messages << [severity, message]
        formatter.call(severity, time, progname, message)
      end
      @transport = server_transport_class.new("127.0.0.1", 0, client_timeout: 0.2)
      @server = Thrift::NonblockingServer.new(
        processor, @transport, Thrift::FramedTransportFactory.new, nil, 2, logger,
      )
      @server_thread = Thread.new do
        Thread.current.report_on_exception = false
        @server.serve
      end
      wait_until_listening(@transport, @server_thread)
      @port = @transport.handle.addr[1]
      @clients = []
    end

    after(:each) do
      @clients.each(&:close)
      @server.shutdown(1, false) if @server_thread.alive?
      begin
        @server_thread.join(2)
      rescue RuntimeError
        # the example checks how serve ended
      end
      @server_thread.kill if @server_thread.alive?
      @transport.close
    end

    def connect
      client = TCPSocket.new("127.0.0.1", @port)
      @clients << client
      client
    end

    def frame(payload)
      [payload.bytesize].pack("N") + payload
    end

    it "keeps serving other connections after a reply cannot be written" do
      connect.write(frame("big!")) # and never read the reply
      failure = Timeout.timeout(5) { @write_failures.pop }
      expect(failure.type).to eq(Thrift::TransportException::TIMED_OUT)
      # logged as before, not as a frame that could not be decoded
      Timeout.timeout(2) { sleep 0.01 until @log.string.include?("raised error") }
      expect(@log.string).to include("ERROR").and include(__FILE__)
      expect(@log.string).not_to include("could not be decoded")

      client = connect
      client.write(frame("ping"))
      expect(Timeout.timeout(2) { client.read(8) }).to eq(frame("pong"))
      expect(io_thread).to be_alive
      expect(@server_thread).to be_alive
    end

    def logged_messages
      messages = []
      messages << @log_messages.pop until @log_messages.empty?
      messages
    end

    it "closes a connection after a frame that cannot be decoded and logs it once" do
      client = connect
      client.write(frame("")) # a zero-length frame holds no message

      expect(Timeout.timeout(2) { client.read }).to eq("") # the server closed the connection
      Timeout.timeout(2) { sleep 0.01 until @log.string.include?("TransportException") }
      about_it = logged_messages.select { |_, message| message.include?("TransportException") }
      expect(about_it.size).to eq(1)
      severity, message = about_it.first
      expect(severity).to eq("DEBUG")
      expect(message).not_to include("\n")

      other = connect
      other.write(frame("ping"))
      expect(Timeout.timeout(2) { other.read(8) }).to eq(frame("pong"))
    end

    it "closes a connection after a frame that ends before its message does and logs it once" do
      client = connect
      client.write(frame("pi")) # shorter than the message it starts

      expect(Timeout.timeout(2) { client.read }).to eq("") # the server closed the connection
      Timeout.timeout(2) { sleep 0.01 until @log.string.include?("TransportException") }
      about_it = logged_messages.select { |_, message| message.include?("TransportException") }
      expect(about_it.size).to eq(1)
      severity, message = about_it.first
      expect(severity).to eq("DEBUG")
      expect(message).not_to include("\n")

      other = connect
      other.write(frame("ping"))
      expect(Timeout.timeout(2) { other.read(8) }).to eq(frame("pong"))
    end

    it "drops the requests still queued for a connection it closed after a frame that cannot be decoded" do
      connect.write(frame("hold")) # one worker is left, taking the frames below in order
      Timeout.timeout(2) { @held.pop }
      client = connect
      client.write(frame("") + frame("ping"))

      expect(Timeout.timeout(2) { client.read }).to eq("") # no reply to the ping
      in_progress = io_manager.instance_variable_get(:@frames_in_progress)
      Timeout.timeout(2) { sleep 0.01 until in_progress.size == 1 } # only the held request is left
      expect(@log.string).not_to include("raised error") # the ping was not processed
    ensure
      @release << true
    end

    it "closes a connection after a processor failure, drops its later requests, and logs the failure with its backtrace" do
      client = connect
      client.write(frame("fail") + frame("ping"))

      expect(Timeout.timeout(2) { client.read }).to eq("") # no reply to either request
      expect(Timeout.timeout(2) { @started.pop }).to eq("fail")
      expect(@started).to be_empty # the ping was not processed
      Timeout.timeout(2) { sleep 0.01 until @log.string.include?("processor failed") }
      errors = logged_messages.select { |severity, _| severity == "ERROR" }
      expect(errors.size).to eq(1)
      expect(errors.first[1]).to include("processor failed").and include(__FILE__)

      other = connect
      other.write(frame("ping"))
      expect(Timeout.timeout(2) { other.read(8) }).to eq(frame("pong"))
    end

    it "keeps its workers, closes the connection, and logs it when a handler raises outside StandardError" do
      # More such calls than the server has workers.
      %w[frz! frz! die!].each do |request|
        client = connect
        client.write(frame(request))
        expect(Timeout.timeout(2) { client.read }).to eq("") # the server closed the connection
      end
      # The worker logs after it closes the connection.
      Timeout.timeout(2) { sleep 0.01 until @log.string.scan("handler failed").size == 3 }
      errors = logged_messages.select { |severity, _| severity == "ERROR" }
      expect(errors.size).to eq(3)
      expect(errors.map(&:last)).to all(include("HandlerFailure"))
      expect(errors.map(&:last)).to include(a_string_including(__FILE__)) # the backtrace of "die!"

      client = connect
      client.write(frame("ping"))
      expect(Timeout.timeout(2) { client.read(8) }).to eq(frame("pong"))
    end

    it "keeps serving other connections after a worker closes a connection select is waiting on" do
      # A worker closes the connection when writing its reply fails. If the
      # close lands while select waits on it, select can raise EBADF rather
      # than IOError; the window is too narrow to hit reliably, so the first
      # select that sees a connection closes it and raises the same way.
      Timeout.timeout(2) { sleep 0.01 until @server.instance_variable_get(:@io_manager) }
      closed = Queue.new
      raised = false
      allow(@server.instance_variable_get(:@io_manager)).to receive(:select).and_wrap_original do |select, readers, *rest|
        connection = readers[1]
        if connection && !raised
          raised = true
          connection.close
          closed << connection
          raise Errno::EBADF
        end
        select.call(readers, *rest)
      end

      connect
      expect(Timeout.timeout(2) { closed.pop }).not_to be_open

      client = connect
      client.write(frame("ping"))
      expect(Timeout.timeout(2) { client.read(8) }).to eq(frame("pong"))
      expect(io_thread).to be_alive
      expect(@server_thread).to be_alive
    end

    # Writes the frames without blocking until the server stops reading them,
    # and returns the frames not yet written.
    def write_until_server_stops_reading(client, frames)
      data = frames.join
      Timeout.timeout(10) do
        until data.empty?
          written = client.write_nonblock(data, exception: false)
          if written == :wait_writable
            # still unwritable after half a second: the server stopped reading
            break unless client.wait_writable(0.5)
          else
            data = data.byteslice(written..)
          end
        end
      end
      data
    end

    # 16 MiB of requests that each get "pong"
    def ping_frames
      Array.new(16_384) { frame("ping#{"." * 1020}") }
    end

    it "stops reading a connection while the workers handle one of its frames", skip_truffleruby: ("TruffleRuby before 40.1 resets this connection" if Gem::Version.new(RUBY_ENGINE_VERSION) < Gem::Version.new("40.1")) do
      client = connect
      client.write(frame("hold"))
      Timeout.timeout(2) { @held.pop }
      requests = ping_frames

      unwritten = write_until_server_stops_reading(client, requests)
      expect(unwritten).not_to be_empty
      expect(io_manager.instance_variable_get(:@worker_queue)).to be_empty

      @release << true
      writer = Thread.new { client.write(unwritten) }
      replies = Timeout.timeout(20) { client.read(8 * (requests.size + 1)) }
      expect(replies).to eq(frame("pong") * (requests.size + 1))
      writer.join
    end

    it "starts a connection's next request only once its current one is done" do
      client = connect
      client.write(frame("hold") + frame("ping"))
      Timeout.timeout(2) { @held.pop }
      other = connect
      other.write(frame("slow")) # the other worker is free for another connection
      expect(Timeout.timeout(2) { other.read(8) }).to eq(frame("pong"))
      expect(IO.select([client], nil, nil, 0.2)).to be_nil

      @release << true
      expect(Timeout.timeout(2) { client.read(16) }).to eq(frame("pong") * 2)
      expect(Array.new(@started.size) { @started.pop }).to eq(["hold", "slow", "ping"])
    end

    it "runs the requests one connection sent together in order, with a worker free for other connections" do
      client = connect
      requests = Array.new(500) { |i| format("%04d", i) }
      client.write(frame("hold") + requests.map { |request| frame(request) }.join)
      Timeout.timeout(2) { @held.pop }
      other = connect
      other.write(frame("ping"))
      expect(Timeout.timeout(2) { other.read(8) }).to eq(frame("pong"))

      @release << true
      expect(Timeout.timeout(10) { client.read(8 * 501) }).to eq(frame("pong") * 501)
      expect(Array.new(@started.size) { @started.pop }).to eq(["hold", "ping", *requests])
    end

    it "closes a connection whose next frame is over the maximum while one of its frames is in progress" do
      client = connect
      client.write(frame("hold"))
      Timeout.timeout(2) { @held.pop }
      client.write([Thrift::FramedTransport::DEFAULT_MAX_FRAME_SIZE + 1].pack("N"))
      closed = Timeout.timeout(2) do
        client.read.empty?
      rescue Errno::ECONNRESET
        true
      end
      expect(closed).to be(true)
    ensure
      @release << true
    end

    it "shuts down while it is not reading a connection" do
      client = connect
      client.write(frame("hold"))
      Timeout.timeout(2) { @held.pop }
      unwritten = write_until_server_stops_reading(client, ping_frames)
      expect(unwritten).not_to be_empty

      shutdown_thread = @server.shutdown(0.5, false)
      expect(shutdown_thread.join(3)).to eq(shutdown_thread)
      expect(@server_thread.join(3)).to eq(@server_thread)
    end

    it "closes its end of a connection once the client's stream ends and the replies are written" do
      client = connect
      client.write(frame("slow"))
      client.close_write # the stream ends while the request is still being processed

      reply_and_end = Timeout.timeout(2) { client.read } # reads until the server closes
      expect(reply_and_end).to eq(frame("pong"))
    end

    it "closes a connection whose stream has ended once shutdown discards its requests" do
      2.times { connect.write(frame("hold")) } # keeps both workers busy
      2.times { Timeout.timeout(2) { @held.pop } }
      client = connect
      client.write(frame("ping"))
      client.close_write
      ended = io_manager.instance_variable_get(:@ended_connections)
      Timeout.timeout(2) { sleep 0.01 while ended.empty? } # its request is queued

      @server.shutdown(0, false) # waits for the held requests, and discards the queued one
      expect(Timeout.timeout(2) { client.read }).to eq("")
    ensure
      2.times { @release << true }
    end

    it "closes a connection whose stream has ended once shutdown discards its request, before reading to the end" do
      2.times { connect.write(frame("hold")) } # keeps both workers busy
      2.times { Timeout.timeout(2) { @held.pop } }
      client = connect
      client.write(frame("ping") * 2) # one queued for the workers, one held back
      client.close_write
      # set only once a complete frame waits behind the one handed on
      waiting = io_manager.instance_variable_get(:@waiting_frames)
      Timeout.timeout(2) { sleep 0.01 while waiting.empty? }

      @server.shutdown(0, false) # waits for the held requests, and discards the queued one
      expect(Timeout.timeout(2) { client.read }).to eq("")
    ensure
      2.times { @release << true }
    end

    it "closes a connection whose stream has ended once shutdown discards the request held back behind a running one" do
      connect.write(frame("hold")) # keeps the other worker busy
      Timeout.timeout(2) { @held.pop }
      client = connect
      client.write(frame("gate") + frame("ping")) # one with a worker, one held back
      client.close_write
      Timeout.timeout(2) { @gate_started.pop }
      # set only once a complete frame waits behind the one handed on
      waiting = io_manager.instance_variable_get(:@waiting_frames)
      Timeout.timeout(2) { sleep 0.01 while waiting.empty? }

      @server.shutdown(0, false) # waits for the running requests, and discards the held-back one
      # marked once the IO thread has stopped reading and discarded it
      ended = io_manager.instance_variable_get(:@ended_connections)
      Timeout.timeout(2) { sleep 0.01 while ended.empty? }
      @gate << true
      expect(Timeout.timeout(2) { client.read }).to eq(frame("pong"))
    ensure
      @gate << true
      @release << true
    end

    it "still closes those connections when a timeout interrupts shutdown as it discards their requests" do
      2.times { connect.write(frame("hold")) } # keeps both workers busy
      2.times { Timeout.timeout(2) { @held.pop } }
      client = connect
      client.write(frame("ping"))
      client.close_write
      ended = io_manager.instance_variable_get(:@ended_connections)
      Timeout.timeout(2) { sleep 0.01 while ended.empty? } # its request is queued

      # Interrupts shutdown from another thread, as Timeout does, once it has
      # taken the queued requests and before it has closed their connections.
      shutdown_thread = Thread.current
      allow(io_manager).to receive(:take_queued_frames).and_wrap_original do |take|
        take.call.tap do
          next unless Thread.current == shutdown_thread # the IO thread takes them too

          Thread.new { shutdown_thread.raise Timeout::Error, "interrupted" }.join
          sleep 0.1
        end
      end
      expect { @server.shutdown }.to raise_error(Timeout::Error, "interrupted")
      expect(Timeout.timeout(2) { client.read }).to eq("")
    ensure
      2.times { @release << true }
    end

    it "closes the connections waiting for a request before the running request replies" do
      busy = connect
      busy.write(frame("hold"))
      Timeout.timeout(2) { @held.pop }
      idle = Array.new(2) do
        connect.tap do |client|
          client.write(frame("ping"))
          expect(Timeout.timeout(2) { client.read(8) }).to eq(frame("pong"))
        end
      end

      shutdown_thread = @server.shutdown(0, false)
      idle.each { |client| expect(Timeout.timeout(2) { client.read }).to eq("") }
      expect(shutdown_thread).to be_alive # waiting for the held request

      @release << true
      expect(Timeout.timeout(2) { busy.read(8) }).to eq(frame("pong"))
      expect(shutdown_thread.join(2)).to equal(shutdown_thread)
      expect(@server_thread.join(2)).to equal(@server_thread)
    ensure
      @release << true
    end

    it "closes a connection once its running request replies while shutdown waits for another" do
      connect.write(frame("hold"))
      Timeout.timeout(2) { @held.pop }
      client = connect
      client.write(frame("gate"))
      Timeout.timeout(2) { @gate_started.pop }

      shutdown_thread = @server.shutdown(0, false)
      Timeout.timeout(2) { sleep 0.01 until io_manager.instance_variable_get(:@shutdown_timeout) }
      @gate << true

      expect(Timeout.timeout(2) { client.read }).to eq(frame("pong"))
      expect(shutdown_thread).to be_alive # waiting for the held request
    ensure
      @gate << true
      @release << true
    end

    it "returns from serve when a timeout interrupts shutdown as it waits for a running request" do
      busy = connect
      busy.write(frame("hold"))
      Timeout.timeout(2) { @held.pop }

      expect { Timeout.timeout(0.2) { @server.shutdown } }.to raise_error(Timeout::Error)
      expect(@server_thread.join(2)).to equal(@server_thread)
      expect(Timeout.timeout(2) { busy.read }).to eq("") # the held request was cut off
    ensure
      @release << true
    end

    it "closes a connection it accepts while shutdown waits for a running request" do
      busy = connect
      busy.write(frame("hold"))
      Timeout.timeout(2) { @held.pop }

      @server.shutdown(0, false) # waits for the held request
      # Set once the IO thread has taken the shutdown signal and stopped
      # reading its signals.
      Timeout.timeout(2) { sleep 0.01 until io_manager.instance_variable_get(:@shutdown_timeout) }
      late = connect
      signals = io_manager.instance_variable_get(:@signal_queue)
      Timeout.timeout(2) { sleep 0.01 while signals.empty? } # accepted
      @release << true

      expect(Timeout.timeout(2) { busy.read(8) }).to eq(frame("pong"))
      Timeout.timeout(2) { @server_thread.join }
      expect(Timeout.timeout(1) { late.read }).to eq("")
    end

    # A frozen exception has no backtrace.
    [false, true].each do |frozen|
      context "when the IO thread fails#{" with an exception without a backtrace" if frozen}" do
        let(:server_transport_class) do
          failure = RuntimeError.new("unexpected failure")
          failure.freeze if frozen
          Class.new(Thrift::ServerSocket) do
            define_method(:accept) do
              super().tap do |socket|
                socket.define_singleton_method(:to_io) { raise failure }
              end
            end
          end
        end

        it "logs the failure and stops serving" do
          connect

          expect { @server_thread.join(2) }.to raise_error(RuntimeError, "unexpected failure")
          expect(@log.string).to include("unexpected failure")
          expect(@transport).to be_closed
        end
      end
    end
  end

  describe "#{Thrift::NonblockingServer} with TLS transport" do
    let(:client_timeout) { Thrift::BaseServerTransport::DEFAULT_CLIENT_TIMEOUT }

    before(:each) do
      @port = available_port
      handler = Handler.new
      processor = SpecNamespace::NonblockingService::Processor.new(handler)
      @transport = Thrift::SSLServerSocket.new(
        "localhost",
        @port,
        create_server_ssl_context,
        client_timeout: client_timeout,
      )
      transport_factory = Thrift::FramedTransportFactory.new
      logger = Logger.new(STDERR)
      logger.level = Logger::WARN
      @server = Thrift::NonblockingServer.new(processor, @transport, transport_factory, nil, 5, logger)
      handler.server = @server

      @server_thread = Thread.new(Thread.current) do |master_thread|
        @server.serve
      rescue => e
        master_thread.raise e
      end

      @clients = []
      wait_until_listening(@transport, @server_thread)
    end

    after(:each) do
      @clients.each(&:close)
      @server.shutdown if @server && @server_thread&.alive?
      @server_thread.join(2) if @server_thread
      @transport.close if @transport
    end

    it "should handle requests over TLS" do
      expect(@server_thread).to be_alive

      client = setup_tls_client
      expect(client.greeting(true)).to eq(SpecNamespace::Hello.new)

      @server.shutdown
      expect(@server_thread.join(2)).to be_an_instance_of(Thread)
    end

    context "when a TLS handshake times out" do
      let(:client_timeout) { 0.1 }

      it "continues accepting connections", skip_jruby: "a cold JRuby often takes longer than 0.1 s for the next client's TLS handshake" do
        stalled_client = TCPSocket.new("localhost", @port)

        expect(Timeout.timeout(1) { stalled_client.read(1) }).to be_nil
        expect(@server_thread).to be_alive

        client = setup_tls_client
        expect(client.greeting(true)).to eq(SpecNamespace::Hello.new)
      ensure
        stalled_client&.close
      end
    end

    context "when a client resets the connection during the TLS handshake" do
      it "continues accepting connections" do
        reset_client = TCPSocket.new("localhost", @port)
        reset_client.write("\x16\x03\x01\x02\x00\x01".b) # start of a ClientHello record
        reset_client.setsockopt(Socket::SOL_SOCKET, Socket::SO_LINGER, [1, 0].pack("ii"))
        reset_client.close # with a zero linger time, close sends a TCP RST

        client = setup_tls_client
        expect(client.greeting(true)).to eq(SpecNamespace::Hello.new)
        expect(@server_thread).to be_alive
      ensure
        reset_client&.close
      end
    end

    it "keeps answering other clients while one client has sent part of a TLS record" do
      stalled_socket = Thrift::SSLSocket.new("localhost", @port, nil, create_client_ssl_context)
      stalled_client = setup_tls_client(stalled_socket)
      expect(stalled_client.greeting(true)).to eq(SpecNamespace::Hello.new)
      client = setup_tls_client

      stalled_io = stalled_socket.to_io
      stalled_io.write("\x17\x03\x03".b) # the start of an application data record header
      reply = Timeout.timeout(2) { client.greeting(true) }
      expect(reply).to eq(SpecNamespace::Hello.new)
    ensure
      # Reset the connection so the unfinished record ends with ECONNRESET, not an SSL error.
      stalled_io&.setsockopt(Socket::SOL_SOCKET, Socket::SO_LINGER, [1, 0].pack("ii"))
      stalled_io&.close
    end

    it "reads a request that arrives in several TLS records, each larger than one read", skip_jruby: "the reply sometimes never arrives on JRuby" do
      # What is left of a record after one read is buffered by OpenSSL, where
      # select cannot see it, so the server has to read it without waiting.
      stub_const("Thrift::NonblockingServer::IOManager::DEFAULT_BUFFER", 4)
      socket = Thrift::SSLSocket.new("localhost", @port, nil, create_client_ssl_context)
      records = []
      allow(socket).to receive(:write).and_wrap_original do |write, data|
        data.b.scan(/.{1,10}/m).each do |record| # one TLS record per write
          records << record
          write.call(record)
        end
      end
      client = setup_tls_client(socket)

      reply = Timeout.timeout(2) { client.greeting(true) }
      expect(reply).to eq(SpecNamespace::Hello.new)
      expect(records.length).to be > 2
    end

    it "replies to a request whose client ends its stream without a TLS close_notify" do
      socket = Thrift::SSLSocket.new("localhost", @port, nil, create_client_ssl_context)
      client = setup_tls_client(socket)
      client.send_block
      in_progress = io_manager.instance_variable_get(:@frames_in_progress)
      Timeout.timeout(2) { sleep 0.01 while in_progress.empty? }

      socket.to_io.close_write # a TCP half-close, with no close_notify before it
      connections = io_manager.instance_variable_get(:@connections)
      Timeout.timeout(2) { sleep 0.01 until connections.empty? } # the server has read the end of the stream
      setup_tls_client.unblock(1)

      expect { Timeout.timeout(2) { client.recv_block } }.not_to raise_error
    end

    context "when a connection's stream ends inside a TLS record" do
      it "keeps serving other connections" do
        broken = Thrift::SSLSocket.new("localhost", @port, nil, create_client_ssl_context)
        broken.open
        broken.to_io.write("\x17\x03\x03".b) # the start of a record header
        broken.close

        client = setup_tls_client
        expect(Timeout.timeout(2) { client.greeting(true) }).to eq(SpecNamespace::Hello.new)
        expect(io_thread).to be_alive
      end
    end

    def setup_tls_client(socket = Thrift::SSLSocket.new("localhost", @port, nil, create_client_ssl_context))
      transport = Thrift::FramedTransport.new(socket)
      protocol = Thrift::BinaryProtocol.new(transport)
      client = SpecNamespace::NonblockingService::Client.new(protocol)
      transport.open
      @clients << transport
      client
    end

    def ssl_keys_dir
      File.expand_path("../../../test/keys", __dir__)
    end

    def create_server_ssl_context
      OpenSSL::SSL::SSLContext.new.tap do |ctx|
        ctx.verify_mode = OpenSSL::SSL::VERIFY_PEER
        if ctx.respond_to?(:min_version=) && OpenSSL::SSL.const_defined?(:TLS1_2_VERSION)
          ctx.min_version = OpenSSL::SSL::TLS1_2_VERSION
        end
        ctx.ca_file = File.join(ssl_keys_dir, "CA.pem")
        ctx.cert = OpenSSL::X509::Certificate.new(File.read(File.join(ssl_keys_dir, "server.crt")))
        ctx.cert_store = OpenSSL::X509::Store.new
        ctx.cert_store.add_file(File.join(ssl_keys_dir, "client.pem"))
        ctx.key = OpenSSL::PKey::RSA.new(File.read(File.join(ssl_keys_dir, "server.key")))
      end
    end

    def create_client_ssl_context
      OpenSSL::SSL::SSLContext.new.tap do |ctx|
        ctx.verify_mode = OpenSSL::SSL::VERIFY_PEER
        if ctx.respond_to?(:min_version=) && OpenSSL::SSL.const_defined?(:TLS1_2_VERSION)
          ctx.min_version = OpenSSL::SSL::TLS1_2_VERSION
        end
        ctx.ca_file = File.join(ssl_keys_dir, "CA.pem")
        ctx.cert = OpenSSL::X509::Certificate.new(File.read(File.join(ssl_keys_dir, "client.crt")))
        ctx.cert_store = OpenSSL::X509::Store.new
        ctx.cert_store.add_file(File.join(ssl_keys_dir, "server.pem"))
        ctx.key = OpenSSL::PKey::RSA.new(File.read(File.join(ssl_keys_dir, "client.key")))
      end
    end
  end

  describe "NonblockingServer workers" do
    # Raises a ScriptError, outside StandardError, for the first frame it is
    # handed, and hands every later frame to the wrapped processor.
    class NotImplementedOnceFrameProcessor
      attr_reader :raised

      def initialize(inner)
        @inner = inner
        @raised = Queue.new
        @done = false
      end

      def process(iprot, oprot)
        unless @done
          @done = true
          @raised << true
          raise NotImplementedError, "processor not implemented"
        end
        @inner.process(iprot, oprot)
      end
    end

    it "keep serving after the processor raises outside StandardError" do
      port = available_port
      queue = Queue.new
      transport = SpecServerSocket.new("localhost", port, queue)
      processor = NotImplementedOnceFrameProcessor.new(SpecNamespace::NonblockingService::Processor.new(Handler.new))
      server = Thrift::NonblockingServer.new(
        processor, transport, Thrift::FramedTransportFactory.new, nil, 1, Logger.new(nil),
      )
      server_thread = Thread.new { server.serve }
      queue.pop
      wait_until_listening(transport, server_thread)

      # The server's one worker is handed this frame first.
      failing_transport = Thrift::FramedTransport.new(Thrift::Socket.new("localhost", port, 5))
      failing_transport.open
      SpecNamespace::NonblockingService::Client.new(Thrift::BinaryProtocol.new(failing_transport)).send_greeting(true)
      Timeout.timeout(5) { processor.raised.pop }

      client_transport = Thrift::FramedTransport.new(Thrift::Socket.new("localhost", port, 5))
      client = SpecNamespace::NonblockingService::Client.new(Thrift::BinaryProtocol.new(client_transport))
      client_transport.open
      expect(client.greeting(true)).to eq(SpecNamespace::Hello.new)
    ensure
      failing_transport&.close
      client_transport&.close
      server&.shutdown(1, false)
      server_thread&.join(2)
      server_thread&.kill if server_thread&.alive?
      transport&.close
    end
  end

  def wait_until_listening(server_transport, server_thread)
    Timeout.timeout(2) do
      until server_transport.handle
        raise "Server thread exited unexpectedly" unless server_thread.alive?
        sleep 0.01
      end
    end
  end

  def io_manager
    @server.instance_variable_get(:@io_manager)
  end

  def io_thread
    io_manager.instance_variable_get(:@iom_thread)
  end

  def available_port
    TCPServer.open("localhost", 0) { |server| server.addr[1] }
  end
end
