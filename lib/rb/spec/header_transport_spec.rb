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
require_relative "support/header_protocol_helper"

describe "HeaderTransport" do
  include HeaderProtocolHelper

  describe Thrift::HeaderClientType do
    it "should define client type constants" do
      expect(Thrift::HeaderClientType::HEADERS).to eq(0x00)
      expect(Thrift::HeaderClientType::FRAMED_BINARY).to eq(0x01)
      expect(Thrift::HeaderClientType::UNFRAMED_BINARY).to eq(0x02)
      expect(Thrift::HeaderClientType::FRAMED_COMPACT).to eq(0x03)
      expect(Thrift::HeaderClientType::UNFRAMED_COMPACT).to eq(0x04)
    end
  end

  describe Thrift::HeaderSubprotocolID do
    it "should define protocol ID constants" do
      expect(Thrift::HeaderSubprotocolID::BINARY).to eq(0x00)
      expect(Thrift::HeaderSubprotocolID::COMPACT).to eq(0x02)
    end
  end

  describe "default frame size limit" do
    # MAX_FRAME_SIZE is the protocol's hard ceiling -- the largest value the
    # length field can express. Defaulting to it means a four-byte header can
    # ask for a gigabyte, which is not a limit so much as the absence of one.
    it "does not default the maximum frame size to the hard ceiling" do
      trans = Thrift::HeaderTransport.new(Thrift::MemoryBufferTransport.new)

      expect(trans.max_frame_size).to be < Thrift::HeaderTransport::MAX_FRAME_SIZE
      expect(trans.max_frame_size).to eq(16_384_000)
    end

    it "still lets a caller raise it up to the hard ceiling" do
      trans = Thrift::HeaderTransport.new(Thrift::MemoryBufferTransport.new)
      trans.set_max_frame_size(Thrift::HeaderTransport::MAX_FRAME_SIZE)

      expect(trans.max_frame_size).to eq(Thrift::HeaderTransport::MAX_FRAME_SIZE)
    end
  end

  describe Thrift::HeaderTransformID do
    it "should define transform ID constants" do
      expect(Thrift::HeaderTransformID::ZLIB).to eq(0x01)
    end
  end

  describe Thrift::HeaderTransport do
    def header_frame(payload, headers = {})
      buffer = Thrift::MemoryBufferTransport.new
      writer = Thrift::HeaderTransport.new(buffer)
      headers.each { |key, value| writer.set_header(key, value) }
      writer.write(payload)
      writer.flush
      buffer.read(buffer.available)
    end

    def binary_message
      [Thrift::BinaryProtocol::VERSION_1 | Thrift::MessageTypes::CALL].pack("N")
    end

    def compact_message
      [0x82, 0x21, 0, 0].pack("C*")
    end

    def framed(message)
      [message.bytesize].pack("N") + message
    end

    def write_call(protocol, name)
      protocol.write_message_begin(name, Thrift::MessageTypes::CALL, 1)
      protocol.write_struct_begin("Args")
      protocol.write_field_stop
      protocol.write_struct_end
      protocol.write_message_end
    end

    def unframed_message(protocol_class, name = "legacy_unframed")
      buffer = Thrift::MemoryBufferTransport.new
      write_call(protocol_class.new(buffer), name)
      buffer.read(buffer.available)
    end

    def read_unframed_message(protocol)
      name = protocol.read_message_begin.first
      protocol.skip(Thrift::Types::STRUCT)
      protocol.read_message_end
      name
    end

    before(:each) do
      @underlying = Thrift::MemoryBufferTransport.new
      @trans = Thrift::HeaderTransport.new(@underlying)
    end

    it "should provide a to_s that describes the encapsulation" do
      expect(@trans.to_s).to eq("header(memory)")
    end

    it "should pass through open?/open/close" do
      mock_transport = double("Transport")
      expect(mock_transport).to receive(:open?).and_return(true)
      expect(mock_transport).to receive(:open).and_return(nil)
      expect(mock_transport).to receive(:close).and_return(nil)

      trans = Thrift::HeaderTransport.new(mock_transport)
      expect(trans.open?).to be true
      trans.open
      trans.close
    end

    describe "header management" do
      it "should allow setting and getting headers" do
        @trans.set_header("key1", "value1")
        @trans.set_header("key2", "value2")
        # Headers aren't read until we receive data, so write and read back
        expect(@trans.get_headers).to eq({})
      end

      it "should clear headers" do
        @trans.set_header("key1", "value1")
        @trans.clear_headers
        # Write and flush to verify headers were cleared
        @trans.write("test")
        @trans.flush
      end

      it "should add transforms" do
        expect { @trans.add_transform(Thrift::HeaderTransformID::ZLIB) }.not_to raise_error
      end

      it "should reject unknown transforms" do
        expect { @trans.add_transform(999) }.to raise_error(Thrift::TransportException)
      end
    end

    describe "setters" do
      it "accepts sequence ids in the signed int32 range only" do
        [-(2**31), (2**31) - 1].each do |sequence_id|
          @trans.sequence_id = sequence_id
          expect(@trans.sequence_id).to eq(sequence_id)
        end

        [-(2**31) - 1, 2**31].each do |sequence_id|
          expect { @trans.sequence_id = sequence_id }.to raise_error(RangeError, "sequence_id must be a signed int32")
        end
        expect(@trans.sequence_id).to eq((2**31) - 1)
      end

      it "accepts only the Binary and Compact protocol ids" do
        @trans.protocol_id = Thrift::HeaderSubprotocolID::BINARY
        expect(@trans.protocol_id).to eq(Thrift::HeaderSubprotocolID::BINARY)

        expect { @trans.protocol_id = 1 }.to raise_error(ArgumentError, "Unknown protocol ID: 1")
        expect(@trans.protocol_id).to eq(Thrift::HeaderSubprotocolID::BINARY)
      end

      it "rejects a max frame size outside 1..MAX_FRAME_SIZE" do
        @trans.set_max_frame_size(1)
        expect(@trans.max_frame_size).to eq(1)

        [0, -1, Thrift::HeaderTransport::MAX_FRAME_SIZE + 1].each do |size|
          expect { @trans.set_max_frame_size(size) }.to raise_error(ArgumentError, /max_frame_size must be > 0/)
        end
        expect(@trans.max_frame_size).to eq(1)
      end
    end

    describe "write and flush" do
      it "should buffer writes" do
        @trans.write("hello")
        @trans.write(" world")
        expect(@underlying.available).to eq(0)
      end

      it "should write nothing when flushing an empty buffer" do
        @trans.set_header("key", "value")
        @trans.flush

        expect(@underlying.available).to eq(0)
      end

      it "should write Header format on flush" do
        @trans.write("test payload")
        @trans.flush

        # Read back the frame
        data = @underlying.read(@underlying.available)

        # Should have frame length (4 bytes) + header + payload
        expect(data.bytesize).to be > 16

        # First 4 bytes are frame length
        frame_size = data[0, 4].unpack1("N")
        expect(frame_size).to eq(data.bytesize - 4)

        # Next 2 bytes should be header magic
        magic = data[4, 2].unpack1("n")
        expect(magic).to eq(Thrift::HeaderTransport::HEADER_MAGIC)
      end

      it "should include headers in frame" do
        @trans.set_header("test-key", "test-value")
        @trans.write("payload")
        @trans.flush

        # Read back and verify it's larger due to headers
        data = @underlying.read(@underlying.available)
        expect(data.bytesize).to be > 30 # Should include header key-value
      end

      it "should write the configured sequence id into the frame header" do
        @trans.sequence_id = 456
        @trans.write("payload")
        @trans.flush

        data = @underlying.read(@underlying.available)
        expect(data[8, 4].unpack1("N")).to eq(456)
      end

      it "should apply ZLIB transform" do
        @trans.add_transform(Thrift::HeaderTransformID::ZLIB)
        original_payload = "a" * 1000 # Compressible data
        @trans.write(original_payload)
        @trans.flush

        data = @underlying.read(@underlying.available)
        # Compressed frame should be smaller than uncompressed
        expect(data.bytesize).to be < original_payload.bytesize
      end
    end

    describe "frame size limits" do
      it "should enforce the limit against the complete Header frame" do
        {
          5 => 19,
          6 => 20,
        }.each do |payload_size, declared_size|
          underlying = Thrift::MemoryBufferTransport.new
          trans = Thrift::HeaderTransport.new(underlying)
          trans.set_max_frame_size(20)
          trans.write("x" * payload_size)
          trans.flush

          frame = underlying.read(underlying.available)
          expect(frame.unpack1("N")).to eq(declared_size)

          reader = Thrift::HeaderTransport.new(Thrift::MemoryBufferTransport.new(frame))
          reader.set_max_frame_size(20)
          expect(reader.read(payload_size)).to eq("x" * payload_size)
        end

        @trans.set_max_frame_size(20)
        @trans.write("x" * 7)
        expect { @trans.flush }.to raise_error(
          Thrift::TransportException,
          "Frame size 21 exceeds maximum 20",
        )
        expect(@underlying.available).to eq(0)
      end

      it "should include metadata and padding in the emitted frame limit" do
        headers = {"a" => "one", "longer-key" => "two"}
        reference_buffer = Thrift::MemoryBufferTransport.new
        reference = Thrift::HeaderTransport.new(reference_buffer)
        headers.each { |key, value| reference.set_header(key, value) }
        reference.write("payload")
        reference.flush
        frame = reference_buffer.read(reference_buffer.available)
        declared_size = frame.unpack1("N")

        accepted_buffer = Thrift::MemoryBufferTransport.new
        accepted = Thrift::HeaderTransport.new(accepted_buffer)
        accepted.set_max_frame_size(declared_size)
        headers.each { |key, value| accepted.set_header(key, value) }
        accepted.write("payload")
        expect { accepted.flush }.not_to raise_error

        rejected_buffer = Thrift::MemoryBufferTransport.new
        rejected = Thrift::HeaderTransport.new(rejected_buffer)
        rejected.set_max_frame_size(declared_size - 1)
        headers.each { |key, value| rejected.set_header(key, value) }
        rejected.write("payload")
        expect { rejected.flush }.to raise_error(
          Thrift::TransportException,
          "Frame size #{declared_size} exceeds maximum #{declared_size - 1}",
        )

        rejected.set_max_frame_size(declared_size)
        rejected.write("payload")
        rejected.flush
        retry_frame = rejected_buffer.read(rejected_buffer.available)
        reader = Thrift::HeaderTransport.new(Thrift::MemoryBufferTransport.new(retry_frame))
        expect(reader.read(7)).to eq("payload")
        expect(reader.get_headers).to eq(headers)
      end

      it "should enforce the limit after applying transforms" do
        payload = "a" * 1_000
        reference_buffer = Thrift::MemoryBufferTransport.new
        reference = Thrift::HeaderTransport.new(reference_buffer)
        reference.add_transform(Thrift::HeaderTransformID::ZLIB)
        reference.write(payload)
        reference.flush
        frame = reference_buffer.read(reference_buffer.available)
        declared_size = frame.unpack1("N")
        expect(declared_size).to be < payload.bytesize

        accepted_buffer = Thrift::MemoryBufferTransport.new
        accepted = Thrift::HeaderTransport.new(accepted_buffer)
        accepted.add_transform(Thrift::HeaderTransformID::ZLIB)
        accepted.set_max_frame_size(declared_size)
        accepted.write(payload)
        expect { accepted.flush }.not_to raise_error

        accepted_frame = accepted_buffer.read(accepted_buffer.available)
        reader = Thrift::HeaderTransport.new(Thrift::MemoryBufferTransport.new(accepted_frame))
        reader.set_max_frame_size(declared_size)
        expect(reader.read(payload.bytesize)).to eq(payload)
      end

      it "should reject Header frames larger than max frame size" do
        @trans.set_max_frame_size(4)
        @trans.write("12345")
        expect { @trans.flush }.to raise_error(Thrift::TransportException, "Frame size 19 exceeds maximum 4")
      end

      it "should reject received frames larger than max frame size" do
        payload = binary_message + ("x" * 17)
        read_trans = Thrift::HeaderTransport.new(Thrift::MemoryBufferTransport.new(framed(payload)))
        read_trans.set_max_frame_size(20)

        expect { read_trans.read(1) }.to raise_error(Thrift::TransportException, "Frame size 21 exceeds maximum 20")
      end

      {
        "binary" => Thrift::BinaryProtocol,
        "compact" => Thrift::CompactProtocol,
      }.each do |protocol_name, protocol_class|
        it "enforces max frame size for unframed #{protocol_name} messages" do
          payload = unframed_message(protocol_class)

          exact_limit = Thrift::HeaderTransport.new(Thrift::MemoryBufferTransport.new(payload))
          exact_limit.set_max_frame_size(payload.bytesize)
          expect(read_unframed_message(Thrift::HeaderProtocol.new(exact_limit))).to eq("legacy_unframed")

          over_limit = Thrift::HeaderTransport.new(Thrift::MemoryBufferTransport.new(payload))
          over_limit.set_max_frame_size(payload.bytesize - 1)
          protocol = Thrift::HeaderProtocol.new(over_limit)
          expect { read_unframed_message(protocol) }.to raise_error(
            Thrift::TransportException,
            "Unframed message size exceeds maximum #{payload.bytesize - 1}",
          ) do |error|
            expect(error.type).to eq(Thrift::TransportException::SIZE_LIMIT)
          end
        end
      end

      [nil, ""].each do |eof|
        it "raises END_OF_FILE when an unframed read returns #{eof.inspect}" do
          data = StringIO.new(binary_message)
          input = Object.new
          input.define_singleton_method(:read) { |size| data.read(size) || eof }
          transport = Thrift::HeaderTransport.new(Thrift::IOStreamTransport.new(input, StringIO.new))

          expect(transport.read(4)).to eq binary_message
          expect { transport.read(1) }.to raise_error(Thrift::TransportException) do |error|
            expect(error.type).to eq Thrift::TransportException::END_OF_FILE
          end
        end
      end

      it "rejects an unframed protocol signature larger than the configured limit" do
        payload = unframed_message(Thrift::BinaryProtocol)
        read_trans = Thrift::HeaderTransport.new(Thrift::MemoryBufferTransport.new(payload))
        read_trans.set_max_frame_size(3)

        expect { read_trans.read(1) }.to raise_error(
          Thrift::TransportException,
          "Unframed message size exceeds maximum 3",
        ) do |error|
          expect(error.type).to eq(Thrift::TransportException::SIZE_LIMIT)
        end
      end

      it "counts bytes actually returned by partial unframed reads" do
        payload = unframed_message(Thrift::BinaryProtocol)
        chunked_transport = Class.new(Thrift::BaseTransport) do
          def initialize(data)
            @data = data.dup
          end

          def read(size)
            @data.slice!(0, [size, 2].min)
          end
        end
        read_trans = Thrift::HeaderTransport.new(chunked_transport.new(payload))
        read_trans.set_max_frame_size(payload.bytesize)

        expect(read_unframed_message(Thrift::HeaderProtocol.new(read_trans))).to eq("legacy_unframed")
      end

      it "returns partial unframed data up to the configured limit" do
        payload = unframed_message(Thrift::BinaryProtocol)
        chunked_transport = Class.new(Thrift::BaseTransport) do
          def initialize(data)
            @data = data.dup
          end

          def read(size)
            @data.slice!(0, [size, 1].min)
          end
        end
        read_trans = Thrift::HeaderTransport.new(chunked_transport.new(payload))
        read_trans.set_max_frame_size(5)

        expect(read_trans.read(payload.bytesize)).to eq(payload.byteslice(0, 5))
        expect { read_trans.read(1) }.to raise_error(Thrift::TransportException) do |error|
          expect(error.type).to eq(Thrift::TransportException::SIZE_LIMIT)
        end
      end

      it "returns the unframed protocol signature at the configured limit" do
        payload = unframed_message(Thrift::BinaryProtocol)
        read_trans = Thrift::HeaderTransport.new(Thrift::MemoryBufferTransport.new(payload))
        read_trans.set_max_frame_size(4)

        expect(read_trans.read(payload.bytesize)).to eq(payload.byteslice(0, 4))
        expect { read_trans.read(1) }.to raise_error(Thrift::TransportException) do |error|
          expect(error.type).to eq(Thrift::TransportException::SIZE_LIMIT)
        end
      end

      protocol_pairs = {
        "binary" => [Thrift::BinaryProtocol, Thrift::BinaryProtocol],
        "compact" => [Thrift::CompactProtocol, Thrift::CompactProtocol],
      }
      if defined?(Thrift::BinaryProtocolAccelerated)
        protocol_pairs["accelerated binary"] = [
          Thrift::BinaryProtocol,
          Thrift::BinaryProtocolAccelerated,
        ]
      end

      protocol_pairs.each do |protocol_name, (writer_class, reader_class)|
        it "resets the unframed size budget between #{protocol_name} messages" do
          first = unframed_message(writer_class, "first")
          second = unframed_message(writer_class, "second")
          read_trans = Thrift::HeaderTransport.new(
            Thrift::MemoryBufferTransport.new(first + second),
          )
          read_trans.set_max_frame_size([first.bytesize, second.bytesize].max)
          expect(read_trans).to receive(:message_boundaries?).once.and_return(true)
          protocol = reader_class.new(read_trans)

          expect(read_unframed_message(protocol)).to eq("first")
          expect(read_unframed_message(protocol)).to eq("second")
        end
      end
    end

    describe "replies to legacy clients" do
      def serve_request(protocol_class, is_framed)
        request = unframed_message(protocol_class, "request")
        wire = Thrift::MemoryBufferTransport.new(is_framed ? framed(request) : request)
        server = Thrift::HeaderProtocol.new(wire)
        expect(read_unframed_message(server)).to eq("request")
        [wire, server]
      end

      {
        "framed binary" => [Thrift::BinaryProtocol, true],
        "unframed binary" => [Thrift::BinaryProtocol, false],
        "framed compact" => [Thrift::CompactProtocol, true],
        "unframed compact" => [Thrift::CompactProtocol, false],
      }.each do |client_name, (protocol_class, is_framed)|
        it "answers a #{client_name} client in its own format" do
          wire, server = serve_request(protocol_class, is_framed)

          write_call(server, "reply")
          server.trans.flush

          reply = unframed_message(protocol_class, "reply")
          expect(wire.read(wire.available)).to eq(is_framed ? framed(reply) : reply)
        end

        it "refuses a #{client_name} reply larger than max frame size" do
          wire, server = serve_request(protocol_class, is_framed)
          reply_size = unframed_message(protocol_class, "reply").bytesize
          server.trans.set_max_frame_size(reply_size - 1)

          write_call(server, "reply")
          expect { server.trans.flush }.to raise_error(
            Thrift::TransportException,
            "Frame size #{reply_size} exceeds maximum #{reply_size - 1}",
          )
          expect(wire.available).to eq(0)
        end
      end
    end

    describe "decompressed size limits" do
      it "should accept a valid max_decompressed_size" do
        expect { @trans.set_max_decompressed_size(1024) }.not_to raise_error
        expect { @trans.set_max_decompressed_size(Thrift::HeaderTransport::MAX_FRAME_SIZE) }.not_to raise_error
      end

      it "should reject invalid max_decompressed_size" do
        expect { @trans.set_max_decompressed_size(0) }.to raise_error(ArgumentError)
        expect { @trans.set_max_decompressed_size(-1) }.to raise_error(ArgumentError)
        expect { @trans.set_max_decompressed_size(Thrift::HeaderTransport::MAX_FRAME_SIZE + 1) }.to raise_error(ArgumentError)
      end

      it "should decompress ZLIB payload up to the limit" do
        write_buf = Thrift::MemoryBufferTransport.new
        writer = Thrift::HeaderTransport.new(write_buf)
        writer.add_transform(Thrift::HeaderTransformID::ZLIB)
        writer.write("A" * 1_000)
        writer.flush
        written_data = write_buf.read(write_buf.available)

        read_trans = Thrift::HeaderTransport.new(Thrift::MemoryBufferTransport.new(written_data))
        read_trans.set_max_decompressed_size(1_000)
        expect(read_trans.read(1_000)).to eq("A" * 1_000)

        read_trans = Thrift::HeaderTransport.new(Thrift::MemoryBufferTransport.new(written_data))
        read_trans.set_max_decompressed_size(999)
        expect { read_trans.read(1) }.to raise_error(Thrift::TransportException) do |e|
          expect(e.type).to eq(Thrift::TransportException::SIZE_LIMIT)
        end
      end

      {
        "invalid" => "not-zlib",
        "truncated" => Zlib::Deflate.deflate("valid payload")[0...-1],
        "preset dictionary" => Zlib::Deflate.new.tap { |d| d.set_dictionary("dictionary") }.deflate("valid payload", Zlib::FINISH),
      }.each do |failure_type, payload|
        it "adapts #{failure_type} ZLIB payloads to the transport exception boundary" do
          header_data = [
            Thrift::HeaderSubprotocolID::BINARY,
            1,
            Thrift::HeaderTransformID::ZLIB,
          ].pack("C*")
          frame = build_header_frame(header_data, payload)
          read_trans = Thrift::HeaderTransport.new(Thrift::MemoryBufferTransport.new(frame))

          expect { read_trans.read(1) }.to raise_error(
            Thrift::TransportException,
            "Invalid ZLIB payload",
          ) do |error|
            expect(error.type).to eq(Thrift::TransportException::UNKNOWN)
          end
        end
      end

      it "should raise SIZE_LIMIT TransportException when decompressed output exceeds the limit" do
        write_buf = Thrift::MemoryBufferTransport.new
        writer = Thrift::HeaderTransport.new(write_buf)
        writer.add_transform(Thrift::HeaderTransformID::ZLIB)
        writer.write("A" * 10_000)
        writer.flush

        written_data = write_buf.read(write_buf.available)
        read_trans = Thrift::HeaderTransport.new(Thrift::MemoryBufferTransport.new(written_data))
        read_trans.set_max_decompressed_size(100)

        expect { read_trans.read(1) }.to raise_error(Thrift::TransportException) do |e|
          expect(e.type).to eq(Thrift::TransportException::SIZE_LIMIT)
          expect(e.message).to match(/limit/)
        end
      end

      it "should stream oversized ZLIB output before enforcing the limit" do
        write_buf = Thrift::MemoryBufferTransport.new
        writer = Thrift::HeaderTransport.new(write_buf)
        writer.add_transform(Thrift::HeaderTransformID::ZLIB)
        writer.write("A" * 8_000_000)
        writer.flush

        written_data = write_buf.read(write_buf.available)
        read_trans = Thrift::HeaderTransport.new(Thrift::MemoryBufferTransport.new(written_data))
        read_trans.set_max_decompressed_size(100)

        expect(Zlib::Inflate).to receive(:new).and_wrap_original do |new, *args|
          inflater = new.call(*args)
          expect(inflater).to receive(:inflate).and_wrap_original do |inflate, compressed, &block|
            expect(block).not_to be_nil
            inflate.call(compressed, &block)
          end
          inflater
        end

        expect { read_trans.read(1) }.to raise_error(Thrift::TransportException) do |e|
          expect(e.type).to eq(Thrift::TransportException::SIZE_LIMIT)
        end
      end
    end

    describe "transform count limit" do
      # Builds a HEADERS frame that lists +n_layers+ ZLIB transforms and carries
      # +inner+ deflated once per layer.
      def nested_zlib_frame(n_layers, inner)
        payload = inner.b
        n_layers.times { payload = Zlib::Deflate.deflate(payload) }

        header = Thrift::Bytes.empty_byte_buffer
        header << varint32(Thrift::HeaderSubprotocolID::BINARY)
        header << varint32(n_layers)
        n_layers.times { header << varint32(Thrift::HeaderTransformID::ZLIB) }
        build_header_frame(header, payload)
      end

      # Counts how many times +read_trans+ inflates a transform layer.
      def count_layers(read_trans)
        layers = 0
        original = Thrift::HeaderTransport.instance_method(:bounded_inflate)
        read_trans.define_singleton_method(:bounded_inflate) do |compressed|
          layers += 1
          original.bind_call(self, compressed)
        end
        -> { layers }
      end

      it "round-trips a single ZLIB layer" do
        inner = "payload-" * 128
        frame = nested_zlib_frame(1, inner)
        read_trans = Thrift::HeaderTransport.new(Thrift::MemoryBufferTransport.new(frame))
        layers = count_layers(read_trans)

        expect(read_trans.read(inner.bytesize)).to eq(inner)
        expect(layers.call).to eq(1)
      end

      it "refuses a frame that lists more than one transform" do
        inner = "payload-" * 128
        n_layers = 1_500
        frame = nested_zlib_frame(n_layers, inner)
        read_trans = Thrift::HeaderTransport.new(Thrift::MemoryBufferTransport.new(frame))
        layers = count_layers(read_trans)

        expect { read_trans.read(1) }.to raise_error(Thrift::TransportException) do |error|
          expect(error.type).to eq(Thrift::TransportException::SIZE_LIMIT)
          expect(error.message).to match(/transform/)
        end
        expect(layers.call).to eq(0)
      end
    end

    describe "read and frame detection" do
      it "should detect Header format" do
        # Write a Header frame
        @trans.write("test data")
        @trans.flush

        # Reset for reading
        written_data = @underlying.read(@underlying.available)
        read_transport = Thrift::MemoryBufferTransport.new(written_data)
        read_trans = Thrift::HeaderTransport.new(read_transport)

        result = read_trans.read(9)
        expect(result).to eq("test data")
      end

      it "should detect framed binary protocol" do
        # Create a framed binary message
        payload = [Thrift::BinaryProtocol::VERSION_1 | Thrift::MessageTypes::CALL].pack("N")
        payload << "test"
        frame = [payload.bytesize].pack("N") + payload

        read_transport = Thrift::MemoryBufferTransport.new(frame)
        read_trans = Thrift::HeaderTransport.new(read_transport)

        result = read_trans.read(payload.bytesize)
        expect(result).to eq(payload)
      end

      it "should detect unframed binary protocol" do
        # Create an unframed binary message (version word first)
        message = [Thrift::BinaryProtocol::VERSION_1 | Thrift::MessageTypes::CALL].pack("N")
        message << "test"

        read_transport = Thrift::MemoryBufferTransport.new(message)
        read_trans = Thrift::HeaderTransport.new(read_transport)

        result = read_trans.read(message.bytesize)
        expect(result).to eq(message)
      end

      {
        "unframed binary" => [:binary_message, false, Thrift::HeaderSubprotocolID::COMPACT, Thrift::HeaderSubprotocolID::BINARY],
        "unframed compact" => [:compact_message, false, Thrift::HeaderSubprotocolID::BINARY, Thrift::HeaderSubprotocolID::COMPACT],
        "framed binary" => [:binary_message, true, Thrift::HeaderSubprotocolID::COMPACT, Thrift::HeaderSubprotocolID::BINARY],
        "framed compact" => [:compact_message, true, Thrift::HeaderSubprotocolID::BINARY, Thrift::HeaderSubprotocolID::COMPACT],
      }.each do |legacy_name, (legacy_message, is_framed, default_protocol, detected_protocol)|
        it "switches the protocol id to the one a #{legacy_name} client uses" do
          message = public_send(legacy_message)
          bytes = is_framed ? framed(message) : message
          read_trans = Thrift::HeaderTransport.new(Thrift::MemoryBufferTransport.new(bytes), nil, default_protocol)

          expect(read_trans.read(4)).to eq(message)
          expect(read_trans.protocol_id).to eq(detected_protocol)
        end
      end

      it "requires both the compact protocol id and version to detect framed compact" do
        ["\x82\x02\x00\x00".b, "\x00\x01\x00\x00".b].each do |signature|
          read_trans = Thrift::HeaderTransport.new(Thrift::MemoryBufferTransport.new(framed(signature)))

          expect { read_trans.read(4) }.to raise_error(
            Thrift::TransportException,
            "Could not detect client transport type",
          )
        end
      end

      it "should read headers from Header frame" do
        # Write with headers
        @trans.set_header("request-id", "12345")
        @trans.write("payload")
        @trans.flush

        # Read back
        written_data = @underlying.read(@underlying.available)
        read_transport = Thrift::MemoryBufferTransport.new(written_data)
        read_trans = Thrift::HeaderTransport.new(read_transport)

        read_trans.read(7)
        headers = read_trans.get_headers
        expect(headers["request-id"]).to eq("12345")
      end

      {
        "framed binary" => [:binary_message, true],
        "unframed binary" => [:binary_message, false],
        "framed compact" => [:compact_message, true],
        "unframed compact" => [:compact_message, false],
      }.each do |legacy_name, (legacy_message, is_framed)|
        it "does not carry Header metadata through a #{legacy_name} protocol switch" do
          legacy_payload = public_send(legacy_message)
          bytes = header_frame("A", "request-id" => "first")
          bytes << (is_framed ? framed(legacy_payload) : legacy_payload)
          bytes << header_frame("B", "request-id" => "second")
          read_trans = Thrift::HeaderTransport.new(Thrift::MemoryBufferTransport.new(bytes))

          expect(read_trans.read(1)).to eq("A")
          expect(read_trans.get_headers).to eq("request-id" => "first")

          read_trans.reset_protocol
          expect(read_trans.read(4)).to eq(legacy_payload)
          expect(read_trans.get_headers).to eq({})

          read_trans.reset_protocol
          expect(read_trans.read(1)).to eq("B")
          expect(read_trans.get_headers).to eq("request-id" => "second")
        end
      end

      it "keeps metadata empty across multiple legacy frames" do
        bytes = header_frame("A", "request-id" => "first")
        bytes << framed(binary_message)
        bytes << framed(binary_message)
        read_trans = Thrift::HeaderTransport.new(Thrift::MemoryBufferTransport.new(bytes))

        expect(read_trans.read(1)).to eq("A")
        expect(read_trans.get_headers).to eq("request-id" => "first")

        2.times do
          read_trans.reset_protocol
          expect(read_trans.read(4)).to eq(binary_message)
          expect(read_trans.get_headers).to eq({})
        end
      end

      it "clears metadata before reporting a malformed following frame" do
        malformed_frame = [4].pack("N") + "nope"
        bytes = header_frame("A", "request-id" => "first") + malformed_frame
        read_trans = Thrift::HeaderTransport.new(Thrift::MemoryBufferTransport.new(bytes))

        expect(read_trans.read(1)).to eq("A")
        expect(read_trans.get_headers).to eq("request-id" => "first")

        expect { read_trans.reset_protocol }.to raise_error(
          Thrift::TransportException,
          "Could not detect client transport type",
        )
        expect(read_trans.get_headers).to eq({})
      end

      it "should decode signed sequence ids from Header frames" do
        [-2147483648, 2147483647].each do |sequence_id|
          @trans.sequence_id = sequence_id
          @trans.write("payload")
          @trans.flush

          written_data = @underlying.read(@underlying.available)
          read_transport = Thrift::MemoryBufferTransport.new(written_data)
          read_trans = Thrift::HeaderTransport.new(read_transport)

          expect(read_trans.read(7)).to eq("payload")
          expect(read_trans.sequence_id).to eq(sequence_id)
        end
      end

      it "should decompress ZLIB payload" do
        # Write with ZLIB
        @trans.add_transform(Thrift::HeaderTransformID::ZLIB)
        original = "hello world this is a test"
        @trans.write(original)
        @trans.flush

        # Read back
        written_data = @underlying.read(@underlying.available)
        read_transport = Thrift::MemoryBufferTransport.new(written_data)
        read_trans = Thrift::HeaderTransport.new(read_transport)

        result = read_trans.read(original.bytesize)
        expect(result).to eq(original)
      end
    end

    describe "header parsing protections" do
      it "rejects frame sizes shorter than a protocol signature" do
        (0..3).each do |frame_size|
          frame = [frame_size].pack("N") + ("\x00" * frame_size)
          read_trans = Thrift::HeaderTransport.new(Thrift::MemoryBufferTransport.new(frame))

          expect { read_trans.read(1) }.to raise_error(
            Thrift::TransportException,
            "Frame size #{frame_size} is too small",
          ) do |error|
            expect(error.type).to eq(Thrift::TransportException::UNKNOWN)
          end
        end
      end

      it "reports EOF when the frame size is fragmented" do
        (0..3).each do |available_size|
          read_trans = Thrift::HeaderTransport.new(
            Thrift::MemoryBufferTransport.new("\x00" * available_size),
          )

          expect { read_trans.read(1) }.to raise_error(
            Thrift::TransportException,
            "Unexpected EOF reading frame size",
          ) do |error|
            expect(error.type).to eq(Thrift::TransportException::END_OF_FILE)
          end
        end
      end

      it "reports EOF when the declared frame is fragmented" do
        frame = [4].pack("N") + "\x80\x01\x00".b
        read_trans = Thrift::HeaderTransport.new(Thrift::MemoryBufferTransport.new(frame))

        expect { read_trans.read(1) }.to raise_error(
          Thrift::TransportException,
          "Unexpected EOF reading frame",
        ) do |error|
          expect(error.type).to eq(Thrift::TransportException::END_OF_FILE)
        end
      end

      it "accepts a four-byte framed binary protocol signature" do
        payload = [Thrift::BinaryProtocol::VERSION_1 | Thrift::MessageTypes::CALL].pack("N")
        read_trans = Thrift::HeaderTransport.new(Thrift::MemoryBufferTransport.new([payload.bytesize].pack("N") + payload))

        expect(read_trans.read(payload.bytesize)).to eq(payload)
      end

      it "should reject unreasonable header sizes" do
        frame = build_header_frame("", Thrift::Bytes.empty_byte_buffer, header_words: 16_384)
        read_transport = Thrift::MemoryBufferTransport.new(frame)
        read_trans = Thrift::HeaderTransport.new(read_transport)

        expect { read_trans.read(1) }.to raise_error(Thrift::TransportException, /Header size is unreasonable/)
      end

      it "should reject header frames that are too small" do
        frame = Thrift::Bytes.empty_byte_buffer
        frame << [9].pack("N")
        frame << [Thrift::HeaderTransport::HEADER_MAGIC].pack("n")
        frame << [0].pack("n")
        frame << [0].pack("N")
        frame << [0].pack("n")
        read_transport = Thrift::MemoryBufferTransport.new(frame)
        read_trans = Thrift::HeaderTransport.new(read_transport)

        expect { read_trans.read(1) }.to raise_error(Thrift::TransportException, /frame is too small/)
      end

      it "should reject headers that extend past the frame" do
        frame = build_header_frame("", Thrift::Bytes.empty_byte_buffer, header_words: 2)
        read_trans = Thrift::HeaderTransport.new(Thrift::MemoryBufferTransport.new(frame))

        expect { read_trans.read(1) }.to raise_error(Thrift::TransportException, "Header size exceeds frame size") do |error|
          expect(error.type).to eq(Thrift::TransportException::UNKNOWN)
        end
      end

      it "should reject unknown transform ids" do
        header_data = varint32(Thrift::HeaderSubprotocolID::BINARY) + varint32(1) + varint32(2)
        read_trans = Thrift::HeaderTransport.new(Thrift::MemoryBufferTransport.new(build_header_frame(header_data, "x")))

        expect { read_trans.read(1) }.to raise_error(Thrift::TransportException, "Unknown transform: 2")
      end

      it "should skip the rest of the headers after an unknown info type" do
        header_data = +""
        header_data << varint32(Thrift::HeaderSubprotocolID::BINARY)
        header_data << varint32(0)
        header_data << varint32(2)
        # Read as KEY_VALUE, these bytes would be the header "k" => "v".
        header_data << varint32(Thrift::HeaderInfoType::KEY_VALUE)
        header_data << varint32(1) << varint32(1) << "k" << varint32(1) << "v"
        read_trans = Thrift::HeaderTransport.new(Thrift::MemoryBufferTransport.new(build_header_frame(header_data, "x")))

        expect(read_trans.read(1)).to eq("x")
        expect(read_trans.get_headers).to eq({})
      end

      it "should reject varints that cross header boundary" do
        header_data = [0x80, 0x80, 0x80, 0x80].pack("C*")
        frame = build_header_frame(header_data)
        read_transport = Thrift::MemoryBufferTransport.new(frame)
        read_trans = Thrift::HeaderTransport.new(read_transport)

        expect { read_trans.read(1) }.to raise_error(Thrift::TransportException, /header boundary/)
      end

      it "should reject varints longer than uint32" do
        header_data = "\x80".b * 65_532
        frame = build_header_frame(header_data)
        read_transport = Thrift::MemoryBufferTransport.new(frame)
        read_trans = Thrift::HeaderTransport.new(read_transport)

        expect { read_trans.read(1) }.to raise_error(Thrift::TransportException, /over 5 bytes/)
      end

      it "should reject uint32 varints with an overflowing fifth byte" do
        header_data = (([0x80] * 4) + [0x10]).pack("C*")
        frame = build_header_frame(header_data)
        read_transport = Thrift::MemoryBufferTransport.new(frame)
        read_trans = Thrift::HeaderTransport.new(read_transport)

        expect { read_trans.read(1) }.to raise_error(Thrift::TransportException, /overflows uint32/)
      end

      it "should accept uint32 varints with a valid fifth byte" do
        header_data = (([0x80] * 4) + [0x0f, 0]).pack("C*")
        frame = build_header_frame(header_data)
        read_transport = Thrift::MemoryBufferTransport.new(frame)
        read_trans = Thrift::HeaderTransport.new(read_transport)

        expect(read_trans.read(1)).to eq(Thrift::Bytes.empty_byte_buffer)
        expect(read_trans.protocol_id).to eq(0xf0000000)
      end

      it "should reject strings that exceed header boundary" do
        header_data = +""
        header_data << varint32(Thrift::HeaderSubprotocolID::BINARY)
        header_data << varint32(0)
        header_data << varint32(Thrift::HeaderInfoType::KEY_VALUE)
        header_data << varint32(1)
        header_data << varint32(10)
        header_data << "a"

        frame = build_header_frame(header_data)
        read_transport = Thrift::MemoryBufferTransport.new(frame)
        read_trans = Thrift::HeaderTransport.new(read_transport)

        expect { read_trans.read(1) }.to raise_error(Thrift::TransportException, /Info header length exceeds header size/)
      end
    end

    describe "round-trip" do
      it "should handle complete write-read cycle" do
        # Write
        @trans.set_header("trace-id", "abc123")
        @trans.write("hello world")
        @trans.flush

        # Read
        written_data = @underlying.read(@underlying.available)
        read_transport = Thrift::MemoryBufferTransport.new(written_data)
        read_trans = Thrift::HeaderTransport.new(read_transport)

        result = read_trans.read(11)
        expect(result).to eq("hello world")
        expect(read_trans.get_headers["trace-id"]).to eq("abc123")
      end

      it "should handle multiple headers" do
        @trans.set_header("header1", "value1")
        @trans.set_header("header2", "value2")
        @trans.set_header("header3", "value3")
        @trans.write("data")
        @trans.flush

        written_data = @underlying.read(@underlying.available)
        read_transport = Thrift::MemoryBufferTransport.new(written_data)
        read_trans = Thrift::HeaderTransport.new(read_transport)

        read_trans.read(4)
        headers = read_trans.get_headers
        expect(headers["header1"]).to eq("value1")
        expect(headers["header2"]).to eq("value2")
        expect(headers["header3"]).to eq("value3")
      end

      it "should handle empty header values" do
        @trans.set_header("empty", "")
        @trans.write("data")
        @trans.flush

        read_trans = Thrift::HeaderTransport.new(Thrift::MemoryBufferTransport.new(@underlying.read(@underlying.available)))
        expect(read_trans.read(4)).to eq("data")
        expect(read_trans.get_headers).to eq("empty" => "")
      end

      it "should handle ZLIB compression round-trip" do
        @trans.add_transform(Thrift::HeaderTransformID::ZLIB)
        @trans.set_header("compressed", "true")
        original = "x" * 500
        @trans.write(original)
        @trans.flush

        written_data = @underlying.read(@underlying.available)
        read_transport = Thrift::MemoryBufferTransport.new(written_data)
        read_trans = Thrift::HeaderTransport.new(read_transport)

        result = read_trans.read(500)
        expect(result).to eq(original)
        expect(read_trans.get_headers["compressed"]).to eq("true")
      end
    end

    describe "client type restrictions" do
      it "should reject disallowed client types" do
        # Only allow HEADERS
        allowed = [Thrift::HeaderClientType::HEADERS]

        # Create framed binary message
        payload = [Thrift::BinaryProtocol::VERSION_1 | Thrift::MessageTypes::CALL].pack("N")
        frame = [payload.bytesize].pack("N") + payload

        read_transport = Thrift::MemoryBufferTransport.new(frame)
        read_trans = Thrift::HeaderTransport.new(read_transport, allowed)

        expect { read_trans.read(4) }.to raise_error(Thrift::TransportException, "Client type 1 not allowed by server")
      end

      it "should reject Header clients when they are not allowed" do
        read_trans = Thrift::HeaderTransport.new(
          Thrift::MemoryBufferTransport.new(header_frame("payload")),
          [Thrift::HeaderClientType::FRAMED_BINARY],
        )

        expect { read_trans.read(7) }.to raise_error(Thrift::TransportException, "Client type 0 not allowed by server")
      end
    end
  end

  describe Thrift::HeaderTransportFactory do
    it "should wrap transport in HeaderTransport" do
      mock_transport = double("Transport")
      factory = Thrift::HeaderTransportFactory.new
      result = factory.get_transport(mock_transport)
      expect(result).to be_a(Thrift::HeaderTransport)
    end

    it "should provide a reasonable to_s" do
      expect(Thrift::HeaderTransportFactory.new.to_s).to eq("header")
    end

    it "should pass allowed_client_types to transport" do
      allowed = [Thrift::HeaderClientType::HEADERS]
      factory = Thrift::HeaderTransportFactory.new(allowed)
      message = [Thrift::BinaryProtocol::VERSION_1 | Thrift::MessageTypes::CALL].pack("N")

      result = factory.get_transport(Thrift::MemoryBufferTransport.new([message.bytesize].pack("N") + message))

      expect(result).to be_a(Thrift::HeaderTransport)
      expect { result.read(4) }.to raise_error(Thrift::TransportException, "Client type 1 not allowed by server")
    end
  end

  describe "varint encoding" do
    it "encodes a negative value as a canonical uint32 varint and round-trips" do
      require "stringio"
      require "timeout"
      trans = Thrift::HeaderTransport.new(Thrift::MemoryBufferTransport.new)
      io = StringIO.new("".b)
      # A negative argument must not spin the encoder: it is encoded as its low
      # 32 bits, which is the same byte sequence 0xFFFFFFFF produces and which
      # read_varint32 accepts. The timeout guards against the non-terminating loop.
      Timeout.timeout(5) { trans.send(:write_varint32, io, -1) }
      expect(io.string.bytes).to eq([0xFF, 0xFF, 0xFF, 0xFF, 0x0F])

      io.rewind
      expect(trans.send(:read_varint32, io)).to eq(0xFFFFFFFF)
    end
  end

  context "input lifetime" do
    it "releases compressed and plain payloads without consuming the next frame or reply metadata" do
      wire = Thrift::MemoryBufferTransport.new
      writer = Thrift::HeaderTransport.new(wire)
      writer.sequence_id = 42
      writer.set_header("name", "value")
      writer.write("x" * 32_768)
      writer.flush
      writer.add_transform(Thrift::HeaderTransformID::ZLIB)
      writer.sequence_id = 43
      writer.set_header("second", "frame")
      writer.write("y" * 32_768)
      writer.flush

      reader = Thrift::HeaderTransport.new(wire)
      expect(reader.read_all(32_768)).to eq("x" * 32_768)
      expect(reader.instance_variable_get(:@read_buffer).string).to be_empty
      expect(reader.get_headers).to eq("name" => "value")
      expect(reader.sequence_id).to eq(42)
      expect(wire.available).to be > 0
      reader.reset_protocol
      expect(reader.sequence_id).to eq(43)
      expect(reader.read_all(32_768)).to eq("y" * 32_768)
      expect(reader.instance_variable_get(:@read_buffer).string).to be_empty
      expect(reader.get_headers).to eq("second" => "frame")
    end

    it "reads unsigned bytes across frame boundaries while preserving reply metadata" do
      wire = Thrift::MemoryBufferTransport.new
      writer = Thrift::HeaderTransport.new(wire)
      writer.sequence_id = 42
      writer.set_header("name", "first")
      writer.write("\x00\x80\xff".b)
      writer.flush
      writer.sequence_id = 43
      writer.set_header("name", "second")
      writer.write("\x81".b)
      writer.flush

      reader = Thrift::HeaderTransport.new(wire)
      expect(Array.new(3) { reader.read_byte }).to eq([0, 128, 255])
      expect(reader.instance_variable_get(:@read_buffer).string).to be_empty
      expect(reader.get_headers).to eq("name" => "first")
      expect(reader.sequence_id).to eq(42)
      expect(reader.read_byte).to eq(129)
      expect(reader.instance_variable_get(:@read_buffer).string).to be_empty
      expect(reader.get_headers).to eq("name" => "second")
      expect(reader.sequence_id).to eq(43)
    end
  end
end
