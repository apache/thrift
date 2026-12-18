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
require "stringio"
require "objspace"
require "timeout"
require "zlib"

describe Thrift::ZlibTransport do
  # Hands out at most chunk_size bytes per read, as a socket may, and an
  # empty string once the input is exhausted.
  class ZlibSpecPipe < Thrift::BaseTransport
    attr_reader :output, :flushes

    def initialize(input = "", chunk_size: 4096)
      @input = StringIO.new(input.b)
      @chunk_size = chunk_size
      @output = String.new(encoding: Encoding::BINARY)
      @flushes = 0
      @open = true
    end

    def open?
      @open
    end

    def open
      @open = true
    end

    def close
      @open = false
    end

    def read(sz)
      @input.read([sz, @chunk_size].min) || String.new(encoding: Encoding::BINARY)
    end

    def write(buf)
      @output << buf
    end

    def flush
      @flushes += 1
    end
  end

  def deflate_messages(*messages, finish: false)
    deflater = Zlib::Deflate.new
    out = messages.map { |message| deflater.deflate(message) + deflater.flush(Zlib::SYNC_FLUSH) }.join
    out << deflater.finish if finish
    out
  end

  def expect_transport_error(type)
    expect { yield }.to raise_error(Thrift::TransportException) { |error| expect(error.type).to eq(type) }
  end

  it "writes one zlib stream and ends each flush with a sync flush the peer can inflate at once" do
    pipe = ZlibSpecPipe.new
    transport = described_class.new(pipe)

    transport.write("hello ")
    transport.write("world")
    transport.flush
    first = pipe.output.dup
    transport.write("again")
    transport.flush

    expect(pipe.flushes).to eq(2)
    expect(first.byteslice(-4, 4).bytes).to eq([0x00, 0x00, 0xff, 0xff])

    inflater = Zlib::Inflate.new
    expect(inflater.inflate(first)).to eq("hello world")
    expect(inflater.inflate(pipe.output.byteslice(first.bytesize..))).to eq("again")
    expect(inflater).not_to be_finished
  end

  it "flushes repeatedly with nothing written in between" do
    pipe = ZlibSpecPipe.new
    transport = described_class.new(pipe)

    transport.flush
    transport.flush
    transport.write("abc")
    transport.flush
    transport.flush

    expect(pipe.flushes).to eq(4)
    expect(Zlib::Inflate.new.inflate(pipe.output)).to eq("abc")
  end

  it "refuses to write nil instead of ending the stream" do
    pipe = ZlibSpecPipe.new
    transport = described_class.new(pipe)

    expect { transport.write(nil) }.to raise_error(NoMethodError)
    transport.write("still open")
    transport.flush
    expect(Zlib::Inflate.new.inflate(pipe.output)).to eq("still open")
  end

  it "round-trips through a MemoryBufferTransport, which cannot return short reads" do
    buffer = Thrift::MemoryBufferTransport.new
    transport = described_class.new(buffer)
    transport.write("hello world")
    transport.flush

    expect(transport.read_all(11)).to eq("hello world")
  end

  [(2**31) - 1, 2**31].each do |size|
    it "returns the rest of the inflated data when asked for #{size} bytes" do
      transport = described_class.new(ZlibSpecPipe.new(deflate_messages("abcd")))
      expect(transport.read(1)).to eq("a")

      data = transport.read(size)
      expect(data.bytesize).to eq(3)
      expect(data).to eq("bcd")
    end
  end

  it "returns strings that do not keep the rest of the inflated data alive" do
    payload = (0...100_000).map { |i| (97 + (i % 26)).chr }.join
    transport = described_class.new(ZlibSpecPipe.new(deflate_messages(payload)))

    50.times do |i|
      data = transport.read_all(2000)
      expect(data).to eq(payload.byteslice(i * 2000, 2000))
      expect(ObjectSpace.memsize_of(data)).to be < 4096
      expect(ObjectSpace.memsize_of(data)).to be >= 2000
    end
  end

  it "compresses with the requested level" do
    payload = "abcdefgh" * 64
    [[Zlib::NO_COMPRESSION, true], [Zlib::DEFAULT_COMPRESSION, false]].each do |level, plain|
      pipe = ZlibSpecPipe.new
      transport = described_class.new(pipe, level: level)
      transport.write(payload)
      transport.flush
      expect(pipe.output.include?(payload)).to be(plain)
      expect(Zlib::Inflate.new.inflate(pipe.output)).to eq(payload)
    end
  end

  it "reads data from an independent deflater as it arrives, one compressed byte at a time" do
    stream = deflate_messages("first message", "second")
    transport = described_class.new(ZlibSpecPipe.new(stream, chunk_size: 1))

    expect(transport.read_all(13)).to eq("first message")
    expect(transport.read_byte).to eq("s".ord)
    expect(transport.read_all(5)).to eq("econd")
    expect_transport_error(Thrift::TransportException::END_OF_FILE) { transport.read(1) }
  end

  it "reports the end of the input after the peer finishes its stream, without reading further" do
    pipe = ZlibSpecPipe.new(deflate_messages("done", finish: true) + "trailing")
    transport = described_class.new(pipe)

    expect(transport.read_all(4)).to eq("done")
    expect(pipe).not_to receive(:read)
    expect_transport_error(Thrift::TransportException::END_OF_FILE) { transport.read(1) }
  end

  it "reports input that is not a zlib stream as a transport error" do
    no_dictionary = Zlib::Deflate.new.tap { |deflater| deflater.set_dictionary("dictionary") }
    dictionary_stream = no_dictionary.deflate("payload", Zlib::SYNC_FLUSH)

    ["not zlib at all", dictionary_stream].each do |input|
      transport = described_class.new(ZlibSpecPipe.new(input))
      expect_transport_error(Thrift::TransportException::UNKNOWN) { transport.read(1) }
    end
  end

  [
    ["BinaryProtocol", Thrift::BinaryProtocol],
    ["CompactProtocol", Thrift::CompactProtocol],
    ["JsonProtocol", Thrift::JsonProtocol],
  ].tap do |protocols|
    protocols << ["BinaryProtocolAccelerated", Thrift::BinaryProtocolAccelerated] if defined?(Thrift::BinaryProtocolAccelerated)
  end.each do |name, protocol_class|
    it "round-trips #{name} messages" do
      pipe = ZlibSpecPipe.new
      writer = protocol_class.new(described_class.new(pipe))
      %w[one two].each_with_index do |greeting, seqid|
        writer.write_message_begin("greet", Thrift::MessageTypes::CALL, seqid)
        SpecNamespace::Hello.new(greeting: greeting).write(writer)
        writer.write_message_end
        writer.trans.flush
      end

      reader = protocol_class.new(described_class.new(ZlibSpecPipe.new(pipe.output, chunk_size: 7)))
      %w[one two].each_with_index do |greeting, seqid|
        expect(reader.read_message_begin).to eq(["greet", Thrift::MessageTypes::CALL, seqid])
        hello = SpecNamespace::Hello.new
        hello.read(reader)
        reader.read_message_end
        expect(hello.greeting).to eq(greeting)
      end
    end
  end

  describe "decompressed size limit" do
    it "defaults to the HeaderTransport limit" do
      expect(described_class.new(ZlibSpecPipe.new).max_decompressed_size).to eq(16_384_000)
      expect(described_class::DEFAULT_MAX_DECOMPRESSED_SIZE).to eq(Thrift::HeaderTransport::DEFAULT_MAX_DECOMPRESSED_SIZE)
    end

    it "allows a message of exactly the limit and refuses one byte more" do
      payload = "x" * 1000
      exact = described_class.new(ZlibSpecPipe.new(deflate_messages(payload)), max_decompressed_size: 1000)
      expect(exact.read_all(1000)).to eq(payload)

      over = described_class.new(ZlibSpecPipe.new(deflate_messages(payload + "y")), max_decompressed_size: 1000)
      expect(over.read_all(1000)).to eq(payload)
      expect_transport_error(Thrift::TransportException::SIZE_LIMIT) { over.read(1) }
    end

    [Thrift::BinaryProtocol, Thrift::CompactProtocol, Thrift::JsonProtocol, Thrift::HeaderProtocol].tap do |protocols|
      protocols << Thrift::BinaryProtocolAccelerated if defined?(Thrift::BinaryProtocolAccelerated)
    end.each do |protocol_class|
      it "counts each #{protocol_class.name.split("::").last} oneway message separately, even when both arrive in one read" do
        pipe = ZlibSpecPipe.new
        writer = protocol_class.new(described_class.new(pipe))
        2.times do |seqid|
          writer.write_message_begin("greet", Thrift::MessageTypes::ONEWAY, seqid)
          SpecNamespace::Hello.new(greeting: "x" * 700).write(writer)
          writer.write_message_end
          writer.trans.flush
        end
        message_size = Zlib::Inflate.new.inflate(pipe.output).bytesize / 2
        expect(message_size).to be_between(701, 1000)

        reader = protocol_class.new(described_class.new(ZlibSpecPipe.new(pipe.output), max_decompressed_size: 1000))
        2.times do |seqid|
          expect(reader.read_message_begin).to eq(["greet", Thrift::MessageTypes::ONEWAY, seqid])
          SpecNamespace::Hello.new.read(reader)
          reader.read_message_end
        end

        unbounded_reads = described_class.new(ZlibSpecPipe.new(pipe.output), max_decompressed_size: 1000)
        expect_transport_error(Thrift::TransportException::SIZE_LIMIT) { unbounded_reads.read_all(message_size * 2) }
      end
    end

    [Thrift::BinaryProtocol, Thrift::CompactProtocol].each do |protocol_class|
      it "counts each #{protocol_class.name.split("::").last} oneway message separately through a HeaderTransport" do
        pipe = ZlibSpecPipe.new
        writer = protocol_class.new(Thrift::HeaderTransport.new(described_class.new(pipe)))
        2.times do |seqid|
          writer.write_message_begin("greet", Thrift::MessageTypes::ONEWAY, seqid)
          SpecNamespace::Hello.new(greeting: "x" * 700).write(writer)
          writer.write_message_end
          writer.trans.flush
        end

        transport = Thrift::HeaderTransport.new(described_class.new(ZlibSpecPipe.new(pipe.output), max_decompressed_size: 1000))
        reader = protocol_class.new(transport)
        2.times do |seqid|
          expect(reader.read_message_begin).to eq(["greet", Thrift::MessageTypes::ONEWAY, seqid])
          SpecNamespace::Hello.new.read(reader)
          reader.read_message_end
        end
      end
    end

    it "starts a new count after each flush" do
      pipe = ZlibSpecPipe.new(deflate_messages("a" * 800, "b" * 800))
      transport = described_class.new(pipe, max_decompressed_size: 1000)

      expect(transport.read_all(800)).to eq("a" * 800)
      transport.flush
      expect(transport.read_all(800)).to eq("b" * 800)
    end
  end

  it "closes the underlying transport without writing, and starts new streams when reopened" do
    pipe = ZlibSpecPipe.new
    transport = described_class.new(pipe)
    transport.write("discarded")
    transport.close

    expect(pipe).not_to be_open
    expect(transport).not_to be_open
    expect(pipe.output).to be_empty

    transport.open
    transport.write("fresh")
    transport.flush
    expect(Zlib::Inflate.new.inflate(pipe.output)).to eq("fresh")
  end

  it "validates its options" do
    [0, -1, 1.5, nil, "1"].each do |size|
      expect { described_class.new(ZlibSpecPipe.new, max_decompressed_size: size) }
        .to raise_error(ArgumentError, "max_decompressed_size must be a positive Integer")
      expect { Thrift::ZlibTransportFactory.new(max_decompressed_size: size) }
        .to raise_error(ArgumentError, "max_decompressed_size must be a positive Integer")
    end
    [-2, 10, 1.0, nil].each do |level|
      expect { described_class.new(ZlibSpecPipe.new, level: level) }
        .to raise_error(ArgumentError, "level must be an Integer from -1 to 9")
      expect { Thrift::ZlibTransportFactory.new(level: level) }
        .to raise_error(ArgumentError, "level must be an Integer from -1 to 9")
    end
  end

  it "provides a reasonable to_s" do
    expect(described_class.new(Thrift::Socket.new("localhost", 9090)).to_s).to eq("zlib(socket(localhost:9090))")
  end

  it "exchanges several flushed messages over a real socket in both directions" do
    server_socket = Thrift::ServerSocket.new("127.0.0.1", 0)
    server_socket.listen
    port = server_socket.handle.addr[1]
    server_thread = Thread.new do
      server = described_class.new(server_socket.accept)
      3.times do |i|
        request = server.read_all(6 + i.to_s.size)
        server.write("reply #{request}")
        server.flush
      end
      server.close
    end
    server_thread.report_on_exception = false

    client = described_class.new(Thrift::Socket.new("127.0.0.1", port, 2))
    client.open
    Timeout.timeout(5) do
      3.times do |i|
        client.write("call #{i}!")
        client.flush
        expect(client.read_all(13)).to eq("reply call #{i}!")
      end
    end
    expect(server_thread.join(2)).to eq(server_thread)
  ensure
    client&.close
    server_socket&.close
    server_thread&.kill
  end

  describe Thrift::ZlibTransportFactory do
    it "wraps transports with its options" do
      pipe = ZlibSpecPipe.new
      transport = described_class.new(level: Zlib::NO_COMPRESSION, max_decompressed_size: 12).get_transport(pipe)

      expect(transport).to be_a(Thrift::ZlibTransport)
      expect(transport.max_decompressed_size).to eq(12)
      transport.write("plain text")
      transport.flush
      expect(pipe.output).to include("plain text")
    end

    it "uses the transport defaults" do
      transport = described_class.new.get_transport(ZlibSpecPipe.new)
      expect(transport.max_decompressed_size).to eq(Thrift::ZlibTransport::DEFAULT_MAX_DECOMPRESSED_SIZE)
    end

    it "provides a reasonable to_s" do
      expect(described_class.new.to_s).to eq("zlib")
    end
  end
end
