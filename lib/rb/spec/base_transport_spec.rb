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
require "weakref"
require "timeout"

describe "BaseTransport" do
  describe Thrift::TransportException do
    it "should make type accessible" do
      exc = Thrift::TransportException.new(Thrift::TransportException::ALREADY_OPEN, "msg")
      expect(exc.type).to eq(Thrift::TransportException::ALREADY_OPEN)
      expect(exc.message).to eq("msg")
    end

    {
      Thrift::TransportException::UNKNOWN => Thrift::TransportException::Unknown,
      Thrift::TransportException::NOT_OPEN => Thrift::TransportException::NotOpen,
      Thrift::TransportException::ALREADY_OPEN => Thrift::TransportException::AlreadyOpen,
      Thrift::TransportException::TIMED_OUT => Thrift::TransportException::TimedOut,
      Thrift::TransportException::END_OF_FILE => Thrift::TransportException::EndOfFile,
      Thrift::TransportException::NEGATIVE_SIZE => Thrift::TransportException::NegativeSize,
      Thrift::TransportException::SIZE_LIMIT => Thrift::TransportException::SizeLimit,
    }.each do |type, klass|
      it "should return #{klass} for type #{type}" do
        exc = Thrift::TransportException.new(type, "msg")
        expect(exc).to be_a(klass)
        expect(exc).to be_a(Thrift::TransportException)
        expect(exc.type).to eq(type)
        expect(exc.message).to eq("msg")
      end

      it "should let #{klass} be built from a message alone" do
        exc = klass.new("msg")
        expect(exc.type).to eq(type)
        expect(exc.message).to eq("msg")
        expect(klass.new.type).to eq(type)
        expect(klass.new(nil, "msg").message).to eq("msg")
      end
    end

    it "should use the Unknown subclass for a lone message" do
      expect(Thrift::TransportException.new("msg")).to be_an_instance_of(Thrift::TransportException::Unknown)
      expect { raise Thrift::TransportException, "msg" }.to raise_error(Thrift::TransportException::Unknown, "msg")
      expect { raise Thrift::TransportException }.to raise_error(Thrift::TransportException::Unknown)
      expect { raise Thrift::TransportException::NotOpen, "msg" }.to raise_error(Thrift::TransportException::NotOpen, "msg")
    end

    it "should pass the arguments of a custom subclass on" do
      custom = Class.new(Thrift::TransportException) do
        attr_reader :host

        def initialize(type, message, host:)
          super(type, message)
          @host = host
        end
      end

      expect { raise custom.new(Thrift::TransportException::TIMED_OUT, "msg", host: "h") }.to raise_error(custom, "msg") do |e|
        expect(e.type).to eq(Thrift::TransportException::TIMED_OUT)
        expect(e.host).to eq("h")
      end
    end

    it "should keep a plain TransportException for unregistered types" do
      exc = Thrift::TransportException.new(42, "msg")
      expect(exc.class).to eq(Thrift::TransportException)
      expect(exc.type).to eq(42)
    end

    it "should default to the Unknown subclass" do
      expect(Thrift::TransportException.new).to be_a(Thrift::TransportException::Unknown)
    end

    it "should be rescuable by specific class and by the base class" do
      expect {
        begin
          raise Thrift::TransportException.new(Thrift::TransportException::NOT_OPEN, "closed")
        rescue Thrift::TransportException::TimedOut
          raise "wrong class rescued"
        end
      }.to raise_error(Thrift::TransportException::NotOpen)

      rescued = begin
        raise Thrift::TransportException.new(Thrift::TransportException::NOT_OPEN, "closed")
      rescue Thrift::TransportException::NotOpen => e
        e
      end
      expect(rescued.type).to eq(Thrift::TransportException::NOT_OPEN)
    end
  end

  describe Thrift::BaseTransport do
    it "should read the specified size" do
      transport = Thrift::BaseTransport.new
      expect(transport).to receive(:read).with(40).ordered.and_return("10 letters")
      expect(transport).to receive(:read).with(30).ordered.and_return("fifteen letters")
      expect(transport).to receive(:read).with(15).ordered.and_return("more characters")
      expect(transport.read_all(40)).to eq("10 lettersfifteen lettersmore characters")
    end

    it "should coerce reads to binary encoding" do
      transport = Thrift::BaseTransport.new
      expect(transport).to receive(:read).with(3).and_return(+"abc")

      buf = transport.read_all(3)

      expect(buf).to eq("abc")
      expect(buf.encoding).to eq(Encoding::BINARY)
    end

    it "treats an empty initial read as end of file without retrying" do
      transport = Thrift::BaseTransport.new
      expect(transport).to receive(:read).with(3).once.and_return(+"")

      expect { transport.read_all(3) }.to raise_error(Thrift::TransportException, "No more data available") do |error|
        expect(error.type).to eq(Thrift::TransportException::END_OF_FILE)
      end
    end

    it "treats an empty read after partial progress as end of file without retrying" do
      transport = Thrift::BaseTransport.new
      expect(transport).to receive(:read).with(4).ordered.and_return(+"ab")
      expect(transport).to receive(:read).with(2).ordered.once.and_return(+"")

      expect { transport.read_all(4) }.to raise_error(Thrift::TransportException, "No more data available") do |error|
        expect(error.type).to eq(Thrift::TransportException::END_OF_FILE)
      end
    end

    it "treats a nil read as end of file" do
      transport = Thrift::BaseTransport.new
      expect(transport).to receive(:read).with(1).once.and_return(nil)

      expect { transport.read_all(1) }.to raise_error(Thrift::TransportException, "No more data available") do |error|
        expect(error.type).to eq(Thrift::TransportException::END_OF_FILE)
      end
    end

    it "allows repeated short reads while every read makes progress" do
      transport = Thrift::BaseTransport.new
      expect(transport).to receive(:read).with(4).ordered.and_return("a")
      expect(transport).to receive(:read).with(3).ordered.and_return("b")
      expect(transport).to receive(:read).with(2).ordered.and_return("c")
      expect(transport).to receive(:read).with(1).ordered.and_return("d")

      expect(transport.read_all(4)).to eq("abcd")
    end

    it "allows a frozen binary string as the first short read" do
      transport = Thrift::BaseTransport.new
      expect(transport).to receive(:read).with(4).ordered.and_return("ab".b.freeze)
      expect(transport).to receive(:read).with(2).ordered.and_return("cd")

      expect(transport.read_all(4)).to eq("abcd")
    end

    it "returns an empty binary string for a zero-size read without reading" do
      transport = Thrift::BaseTransport.new
      expect(transport).not_to receive(:read)

      result = transport.read_all(0)

      expect(result).to eq("")
      expect(result.encoding).to eq(Encoding::BINARY)
    end

    it "should reject negative read sizes" do
      transport = Thrift::BaseTransport.new
      expect(transport).not_to receive(:read)

      expect { transport.read_all(-1) }.to raise_error(Thrift::TransportException, "Negative size") do |e|
        expect(e.type).to eq(Thrift::TransportException::NEGATIVE_SIZE)
      end
    end

    it "should stub out the rest of the methods" do
      # can't test for stubbiness, so just make sure they're defined
      [:open?, :open, :close, :read, :write, :flush].each do |sym|
        expect(Thrift::BaseTransport.method_defined?(sym)).to be_truthy
      end
    end

    it "should send << to the subclass's write and return the transport" do
      transport_class = Class.new(Thrift::BaseTransport) do
        attr_reader :written

        def write(buf)
          (@written ||= []) << buf
        end
      end
      transport = transport_class.new

      expect(transport << "one" << "two").to equal(transport)
      expect(transport.written).to eq(["one", "two"])
    end

    it "should provide a reasonable to_s" do
      expect(Thrift::BaseTransport.new.to_s).to eq("base")
    end
  end

  describe Thrift::BaseServerTransport do
    it "should stub out its methods" do
      [:listen, :accept, :close].each do |sym|
        expect(Thrift::BaseServerTransport.method_defined?(sym)).to be_truthy
      end
    end
  end

  describe Thrift::BaseTransportFactory do
    it "should return the transport it's given" do
      transport = double("Transport")
      expect(Thrift::BaseTransportFactory.new.get_transport(transport)).to eql(transport)
    end

    it "should provide a reasonable to_s" do
      expect(Thrift::BaseTransportFactory.new.to_s).to eq("base")
    end
  end

  describe Thrift::BufferedTransport do
    it "should provide a to_s that describes the encapsulation" do
      trans = double("Transport")
      expect(trans).to receive(:to_s).and_return("mock")
      expect(Thrift::BufferedTransport.new(trans).to_s).to eq("buffered(mock)")
    end

    it "should pass through everything but write/flush/read" do
      trans = double("Transport")
      expect(trans).to receive(:open?).ordered.and_return("+ open?")
      expect(trans).to receive(:open).ordered.and_return("+ open")
      expect(trans).to receive(:flush).ordered # from the close
      expect(trans).to receive(:close).ordered.and_return("+ close")
      btrans = Thrift::BufferedTransport.new(trans)
      expect(btrans.open?).to eq("+ open?")
      expect(btrans.open).to eq("+ open")
      expect(btrans.close).to eq("+ close")
    end

    it "should buffer reads in chunks of #{Thrift::BufferedTransport::DEFAULT_BUFFER}" do
      trans = double("Transport")
      expect(trans).to receive(:read).with(Thrift::BufferedTransport::DEFAULT_BUFFER).and_return("lorum ipsum dolor emet")
      btrans = Thrift::BufferedTransport.new(trans)
      expect(btrans.read(6)).to eq("lorum ")
      expect(btrans.read(6)).to eq("ipsum ")
      expect(btrans.read(6)).to eq("dolor ")
      expect(btrans.read(6)).to eq("emet")
    end

    [(2**31) - 1, 2**31].each do |size|
      it "should return the rest of the buffer when asked for #{size} bytes" do
        btrans = Thrift::BufferedTransport.new(double("Transport", read: "abcd"))
        expect(btrans.read(1)).to eq("a")

        data = btrans.read(size)
        # Check the size first: a string with the wrong size can be too large to print.
        expect(data.bytesize).to eq(3)
        expect(data).to eq("bcd")
      end

      it "should return what one refill brings when asked for #{size} bytes" do
        btrans = Thrift::BufferedTransport.new(double("Transport", read: "abcd"))

        data = btrans.read(size)
        expect(data.bytesize).to eq(4)
        expect(data).to eq("abcd")
      end
    end

    it "should buffer writes and send them on flush" do
      trans = double("Transport")
      btrans = Thrift::BufferedTransport.new(trans)
      btrans.write("one/")
      btrans.write("two/")
      btrans.write("three/")
      expect(trans).to receive(:write).with("one/two/three/").ordered
      expect(trans).to receive(:flush).ordered
      btrans.flush
    end

    it "should only send buffered data once" do
      trans = double("Transport")
      btrans = Thrift::BufferedTransport.new(trans)
      btrans.write("one/")
      btrans.write("two/")
      btrans.write("three/")
      expect(trans).to receive(:write).with("one/two/three/")
      allow(trans).to receive(:flush)
      btrans.flush
      # Nothing to flush with no data
      btrans.flush
    end

    it "should flush on close" do
      trans = double("Transport")
      expect(trans).to receive(:close)
      btrans = Thrift::BufferedTransport.new(trans)
      expect(btrans).to receive(:flush)
      btrans.close
    end

    it "should not write to socket if there's no data" do
      trans = double("Transport")
      expect(trans).to receive(:flush)
      btrans = Thrift::BufferedTransport.new(trans)
      btrans.flush
    end

    it "should buffer data appended with <<" do
      trans = double("Transport")
      btrans = Thrift::BufferedTransport.new(trans)
      btrans << "one/"
      btrans << "two/"
      expect(trans).to receive(:write).with("one/two/").ordered
      expect(trans).to receive(:flush).ordered
      btrans.flush
    end
  end

  describe Thrift::BufferedTransportFactory do
    it "should wrap the given transport in a BufferedTransport" do
      trans = double("Transport")
      btrans = double("BufferedTransport")
      expect(Thrift::BufferedTransport).to receive(:new).with(trans, write_buffer_size: nil).and_return(btrans)
      expect(Thrift::BufferedTransportFactory.new.get_transport(trans)).to eq(btrans)
    end

    it "should provide a reasonable to_s" do
      expect(Thrift::BufferedTransportFactory.new.to_s).to eq("buffered")
    end
  end

  describe Thrift::FramedTransport do
    before(:each) do
      @trans = double("Transport")
    end

    it "should provide a to_s that describes the encapsulation" do
      trans = double("Transport")
      expect(trans).to receive(:to_s).and_return("mock")
      expect(Thrift::FramedTransport.new(trans).to_s).to eq("framed(mock)")
    end

    it "should pass through open?/open/close" do
      ftrans = Thrift::FramedTransport.new(@trans)
      expect(@trans).to receive(:open?).ordered.and_return("+ open?")
      expect(@trans).to receive(:open).ordered.and_return("+ open")
      expect(@trans).to receive(:close).ordered.and_return("+ close")
      expect(ftrans.open?).to eq("+ open?")
      expect(ftrans.open).to eq("+ open")
      expect(ftrans.close).to eq("+ close")
    end

    it "should pass through read when read is turned off" do
      ftrans = Thrift::FramedTransport.new(@trans, false, true)
      expect(@trans).to receive(:read).with(17).ordered.and_return("+ read")
      expect(ftrans.read(17)).to eq("+ read")
    end

    it "should pass through write/flush when write is turned off" do
      ftrans = Thrift::FramedTransport.new(@trans, true, false)
      expect(@trans).to receive(:write).with("foo").ordered.and_return("+ write")
      expect(@trans).to receive(:flush).ordered.and_return("+ flush")
      expect(ftrans.write("foo")).to eq("+ write")
      expect(ftrans.flush).to eq("+ flush")
    end

    it "should return a full frame if asked for >= the frame's length" do
      frame = "this is a frame"
      expect(@trans).to receive(:read_all).with(4).and_return("\000\000\000\017")
      expect(@trans).to receive(:read_all).with(frame.length).and_return(frame)
      expect(Thrift::FramedTransport.new(@trans).read(frame.length + 10)).to eq(frame)
    end

    it "should return slices of the frame when asked for < the frame's length" do
      frame = "this is a frame"
      expect(@trans).to receive(:read_all).with(4).and_return("\000\000\000\017")
      expect(@trans).to receive(:read_all).with(frame.length).and_return(frame)
      ftrans = Thrift::FramedTransport.new(@trans)
      expect(ftrans.read(4)).to eq("this")
      expect(ftrans.read(4)).to eq(" is ")
      expect(ftrans.read(16)).to eq("a frame")
    end

    [(2**31) - 1, 2**31].each do |size|
      it "should return the rest of the frame when asked for #{size} bytes" do
        ftrans = Thrift::FramedTransport.new(Thrift::MemoryBufferTransport.new([4].pack("N") + "abcd"))
        expect(ftrans.read(1)).to eq("a")

        data = ftrans.read(size)
        # Check the size first: a string with the wrong size can be too large to print.
        expect(data.bytesize).to eq(3)
        expect(data).to eq("bcd")
      end
    end

    it "should return nothing if asked for <= 0" do
      expect(Thrift::FramedTransport.new(@trans).read(-2)).to eq("")
    end

    {
      "read" => proc { |transport| transport.read(1) },
      "read_byte" => proc { |transport| transport.read_byte },
      "read_into_buffer" => proc { |transport| transport.read_into_buffer("\0".b, 1) },
    }.each do |operation, read|
      it "rejects a zero-length frame through #{operation}" do
        transport = Thrift::MemoryBufferTransport.new([0].pack("N"))
        framed_transport = Thrift::FramedTransport.new(transport)

        expect { read.call(framed_transport) }.to raise_error(Thrift::TransportException) do |error|
          expect(error.type).to eq(Thrift::TransportException::END_OF_FILE)
          expect(error.message).to eq("Cannot read from a zero-length frame")
        end
      end
    end

    describe "frame size limit" do
      it "refuses a frame larger than the maximum without reading it" do
        # The double is strict: read_all with anything but 4 fails the example,
        # so this asserts the declared size is never handed to the transport.
        expect(@trans).to receive(:read_all).with(4).and_return([0x7FFFFFFF].pack("N"))

        ftrans = Thrift::FramedTransport.new(@trans)

        expect { ftrans.read(1) }.to raise_error(Thrift::TransportException) do |error|
          expect(error.type).to eq(Thrift::TransportException::UNKNOWN)
          expect(error.message).to match(/exceeds maximum/)
        end
      end

      it "defaults the maximum to the value the other bindings use" do
        expect(Thrift::FramedTransport::DEFAULT_MAX_FRAME_SIZE).to eq(16_384_000)
      end

      it "refuses a frame one byte over the configured maximum" do
        expect(@trans).to receive(:read_all).with(4).and_return([33].pack("N"))

        ftrans = Thrift::FramedTransport.new(@trans, true, true, max_frame_size: 32)

        expect { ftrans.read(1) }.to raise_error(Thrift::TransportException)
      end

      it "accepts a frame exactly at the configured maximum" do
        frame = "x" * 32
        expect(@trans).to receive(:read_all).with(4).and_return([32].pack("N"))
        expect(@trans).to receive(:read_all).with(32).and_return(frame)

        ftrans = Thrift::FramedTransport.new(@trans, true, true, max_frame_size: 32)

        expect(ftrans.read(32)).to eq(frame)
      end

      it "rejects a maximum that is not usable" do
        # Matching the message matters: without the keyword argument these
        # raise ArgumentError anyway, for having too many arguments, and the
        # example would pass without testing anything.
        expect { Thrift::FramedTransport.new(@trans, true, true, max_frame_size: 0) }
          .to raise_error(ArgumentError, /max_frame_size/)
        expect { Thrift::FramedTransport.new(@trans, true, true, max_frame_size: 0x40000000) }
          .to raise_error(ArgumentError, /max_frame_size/)
      end

      it "still round-trips whatever this binding writes" do
        payload = "a round trip" * 1000

        buffer = Thrift::MemoryBufferTransport.new
        writer = Thrift::FramedTransport.new(buffer)
        writer.write(payload)
        writer.flush

        reader = Thrift::FramedTransport.new(Thrift::MemoryBufferTransport.new(buffer.read(buffer.available)))
        expect(reader.read(payload.bytesize)).to eq(payload)
      end
    end

    it "should pull a new frame when the first is exhausted" do
      frame = "this is a frame"
      frame2 = "yet another frame"
      expect(@trans).to receive(:read_all).with(4).and_return("\000\000\000\017", "\000\000\000\021")
      expect(@trans).to receive(:read_all).with(frame.length).and_return(frame)
      expect(@trans).to receive(:read_all).with(frame2.length).and_return(frame2)
      ftrans = Thrift::FramedTransport.new(@trans)
      expect(ftrans.read(4)).to eq("this")
      expect(ftrans.read(8)).to eq(" is a fr")
      expect(ftrans.read(6)).to eq("ame")
      expect(ftrans.read(4)).to eq("yet ")
      expect(ftrans.read(16)).to eq("another frame")
    end

    it "should buffer writes" do
      ftrans = Thrift::FramedTransport.new(@trans)
      expect(@trans).not_to receive(:write)
      ftrans.write("foo")
      ftrans.write("bar")
      ftrans.write("this is a frame")
    end

    it "should write slices of the buffer" do
      ftrans = Thrift::FramedTransport.new(@trans)
      ftrans.write("foobar", 3)
      ftrans.write("barfoo", 1)
      allow(@trans).to receive(:flush)
      expect(@trans).to receive(:write).with("\000\000\000\004foob")
      ftrans.flush
    end

    it "should flush frames with a 4-byte header" do
      ftrans = Thrift::FramedTransport.new(@trans)
      expect(@trans).to receive(:write).with("\000\000\000\035one/two/three/this is a frame").ordered
      expect(@trans).to receive(:flush).ordered
      ftrans.write("one/")
      ftrans.write("two/")
      ftrans.write("three/")
      ftrans.write("this is a frame")
      ftrans.flush
    end

    it "should not flush the same buffered data twice" do
      ftrans = Thrift::FramedTransport.new(@trans)
      expect(@trans).to receive(:write).with("\000\000\000\007foo/bar")
      allow(@trans).to receive(:flush)
      ftrans.write("foo")
      ftrans.write("/bar")
      ftrans.flush
      expect(@trans).to receive(:write).with("\000\000\000\000")
      ftrans.flush
    end

    it "should frame data appended with <<" do
      ftrans = Thrift::FramedTransport.new(@trans)
      expect(@trans).to receive(:write).with("\000\000\000\010one/two/").ordered
      expect(@trans).to receive(:flush).ordered
      ftrans << "one/"
      ftrans << "two/"
      ftrans.flush
    end
  end

  describe Thrift::FramedTransportFactory do
    it "should wrap the given transport in a FramedTransport" do
      trans = double("Transport")
      expect(Thrift::FramedTransport).to receive(:new).with(trans)
      Thrift::FramedTransportFactory.new.get_transport(trans)
    end

    it "should provide a reasonable to_s" do
      expect(Thrift::FramedTransportFactory.new.to_s).to eq("framed")
    end
  end

  describe Thrift::MemoryBufferTransport do
    before(:each) do
      @buffer = Thrift::MemoryBufferTransport.new
    end

    it "should provide a reasonable to_s" do
      expect(@buffer.to_s).to eq("memory")
    end

    describe "inspect_buffer" do
      it "preserves every unpadded lowercase byte spelling at every cursor position" do
        bytes = (0..255).to_a
        input = bytes.pack("C*")
        spellings = bytes.map { |byte| byte.to_s(16) }

        (0..bytes.length).each do |position|
          @buffer.reset_buffer(input)
          @buffer.read(position)
          expected = position == bytes.length ? [] : spellings.dup
          expected.insert(position, ">") if position < bytes.length

          output = @buffer.inspect_buffer
          expect(output).to eq(expected.join(" "))
          expect(output.encoding).to eq(position.zero? ? Encoding::BINARY : Encoding::US_ASCII)
          expect(output).not_to be_frozen
          expect(@buffer.available).to eq(bytes.length - position)
          expect(@buffer.read(@buffer.available)).to eq(input.byteslice(position..-1))
        end
      end

      it "returns a mutable empty ASCII string for empty and reset buffers" do
        2.times do
          output = @buffer.inspect_buffer
          expect(output).to eq("")
          expect(output.encoding).to eq(Encoding::US_ASCII)
          expect(output).not_to be_frozen
          @buffer.write("abc")
          @buffer.reset_buffer
        end
      end

      it "preserves the cursor after partial reads, exhaustion, writes and resets" do
        @buffer.write([0, 15, 16, 255].pack("C*"))
        expect(@buffer.inspect_buffer).to eq("> 0 f 10 ff")
        @buffer.read_byte
        expect(@buffer.inspect_buffer).to eq("0 > f 10 ff")
        @buffer.read(3)
        expect(@buffer.inspect_buffer).to eq("")
        @buffer.write([128].pack("C"))
        expect(@buffer.inspect_buffer).to eq("> 80")
        @buffer.reset_buffer([1].pack("C"))
        expect(@buffer.inspect_buffer).to eq("> 1")
      end

      it "inspects the entire remaining storage after read compaction" do
        @buffer.write(("x" * Thrift::MemoryBufferTransport::GARBAGE_BUFFER_SIZE) + [0, 255].pack("C*"))
        @buffer.read(Thrift::MemoryBufferTransport::GARBAGE_BUFFER_SIZE)

        expect(@buffer.inspect_buffer).to eq("> 0 ff")
        expect(@buffer.read(2)).to eq([0, 255].pack("C*"))
        expect(@buffer.inspect_buffer).to eq("")
      end

      it "keeps dumps independent across calls and subclasses without consuming input" do
        transport = Class.new(Thrift::MemoryBufferTransport).new("a" * 256)
        first = transport.inspect_buffer
        first.replace("changed")

        expect(transport.inspect_buffer).to eq("> " + (["61"] * 256).join(" "))
        expect(transport.available).to eq(256)
      end
    end

    it "should privately own a buffer passed on input" do
      source = +"this is a test"
      @buffer = Thrift::MemoryBufferTransport.new(source)

      expect(source.encoding).to eq(Encoding::UTF_8)
      source.replace("caller changed")
      @buffer.write("!")

      expect(source).to eq("caller changed")
      expect(@buffer.read(@buffer.available)).to eq("this is a test!".b)
    end

    it "should allow writes and resets after receiving a frozen buffer" do
      @buffer = Thrift::MemoryBufferTransport.new("abc".b.freeze)

      @buffer.write("d")
      expect(@buffer.read(4)).to eq("abcd")

      @buffer.reset_buffer("xy")
      expect(@buffer.read(2)).to eq("xy")
    end

    it "appends the bytes returned by to_str" do
      @buffer.write("x")
      @buffer.write(Struct.new(:to_str).new("abc".b))
      expect(@buffer.read(@buffer.available)).to eq("xabc".b)
    end

    [:sym, "\xff0".b.to_sym, 123].each do |value|
      it "raises TypeError for #{value.inspect} without writing" do
        expect { @buffer.write(value) }.to raise_error(TypeError, "no implicit conversion of #{value.class} into String")
        expect(@buffer.available).to eq(0)
      end
    end

    it "should always remain open" do
      expect(@buffer).to be_open
      @buffer.close
      expect(@buffer).to be_open
    end

    it "should respond to peek and available" do
      @buffer.write "some data"
      expect(@buffer.peek).to be_truthy
      expect(@buffer.available).to eq(9)
      @buffer.read(4)
      expect(@buffer.peek).to be_truthy
      expect(@buffer.available).to eq(5)
      @buffer.read(5)
      expect(@buffer.peek).to be_falsey
      expect(@buffer.available).to eq(0)
    end

    it "should be able to reset the buffer" do
      @buffer.write "test data"
      @buffer.reset_buffer("foobar")
      expect(@buffer.available).to eq(6)
      expect(@buffer.read(@buffer.available)).to eq("foobar")
      @buffer.reset_buffer
      expect(@buffer.available).to eq(0)
    end

    it "should copy the given string when resetting the buffer" do
      s = "this is a test"
      @buffer.reset_buffer(s)
      expect(@buffer.available).to eq(14)
      @buffer.read(10)
      expect(@buffer.available).to eq(4)
      expect(s).to eq("this is a test")
    end

    it "should return from read what was given in write" do
      @buffer.write "test data"
      expect(@buffer.read(4)).to eq("test")
      expect(@buffer.read(@buffer.available)).to eq(" data")
      @buffer.write "foo"
      @buffer.write " bar"
      expect(@buffer.read(@buffer.available)).to eq("foo bar")
    end

    it "should return from read what was appended with <<" do
      @buffer << "foo"
      @buffer << " bar"
      expect(@buffer.available).to eq(7)
      expect(@buffer.read(7)).to eq("foo bar")
    end

    it "should force mutable write buffers into binary in place" do
      s = "abc \u20AC".encode("UTF-8")
      @buffer.write(s)
      expect(s.encoding).to eq(Encoding::BINARY)
      expect(@buffer.read(@buffer.available)).to eq("abc \u20AC".encode("UTF-8").b)
    end

    it "should not mutate frozen write buffers while forcing binary encoding" do
      s = "abc \u20AC".encode("UTF-8").freeze
      @buffer.write(s)
      expect(s.encoding).to eq(Encoding::UTF_8)
      expect(s).to be_frozen
      expect(@buffer.read(@buffer.available)).to eq("abc \u20AC".encode("UTF-8").b)
    end

    {
      read: ->(buffer) { buffer.read(5) },
      read_all: ->(buffer) { buffer.read_all(5) },
      read_byte: ->(buffer) { 5.times { buffer.read_byte } },
      read_into_buffer: ->(buffer) { buffer.read_into_buffer("\0".b * 5, 5) },
    }.each do |operation, read|
      it "raises END_OF_FILE from #{operation} when there isn't enough data in the buffer" do
        ["", "1234"].each do |data|
          @buffer.reset_buffer(data)
          expect { read.call(@buffer) }.to raise_error(Thrift::TransportException, /Not enough bytes remain/) do |error|
            expect(error.type).to eq(Thrift::TransportException::END_OF_FILE)
          end
        end
      end
    end

    it "should reject negative read sizes without consuming input" do
      @buffer.reset_buffer("abc")

      expect { @buffer.read(-1) }.to raise_error(Thrift::TransportException, "Negative size") do |error|
        expect(error.type).to eq(Thrift::TransportException::NEGATIVE_SIZE)
      end
      expect(@buffer.available).to eq(3)
    end

    it "should handle maximum read sizes without overflowing" do
      @buffer.reset_buffer("abcd")

      expect(@buffer.read(1)).to eq("a")
      expect { @buffer.read(2**31) }.to raise_error(Thrift::TransportException)
      expect(@buffer.available).to eq(0)
    end

    it "should return unsigned byte values" do
      [0x00, 0x7f, 0x80, 0xff].each do |byte|
        @buffer.reset_buffer([byte].pack("C"))
        expect(@buffer.read_byte).to eq(byte)
      end
    end

    it "should consume bytes copied before the destination is exhausted" do
      destination = +"x"
      @buffer.reset_buffer("ab")

      expect { @buffer.read_into_buffer(destination, 2) }.to raise_error(IndexError, "index 1 out of string")
      expect(destination).to eq("a")
      expect(@buffer.available).to eq(1)
    end

    it "should consume bytes copied before input is exhausted" do
      destination = +"xx"
      @buffer.reset_buffer("a")

      expect { @buffer.read_into_buffer(destination, 2) }.to raise_error(Thrift::TransportException)
      expect(destination).to eq("ax")
      expect(@buffer.available).to eq(0)
    end

    it "should not mutate or consume input when reading into a frozen buffer" do
      ["xy", ("x" * 100).freeze].each do |destination|
        @buffer.reset_buffer("ab")

        expect { @buffer.read_into_buffer(destination, 2) }.to raise_error(FrozenError)
        expect(destination).to eq(destination.length == 2 ? "xy" : "x" * 100)
        expect(@buffer.available).to eq(2)
      end
    end

    it "should allow a zero-length read into a frozen buffer" do
      destination = "x"
      @buffer.reset_buffer("a")

      expect(@buffer.read_into_buffer(destination, 0)).to eq(0)
      expect(destination).to eq("x")
      expect(@buffer.available).to eq(1)
    end

    it "should report EOF before modifying a frozen destination" do
      destination = "xx"
      @buffer.reset_buffer("")

      expect { @buffer.read_into_buffer(destination, 1) }.to raise_error(Thrift::TransportException)
      expect(destination).to eq("xx")
    end

    it "should not mutate strings sharing the destination storage" do
      original = "x" * 256
      destination = original.byteslice(1, 128)
      @buffer.reset_buffer("ab")

      expect(@buffer.read_into_buffer(destination, 2)).to eq(2)
      expect(destination).to eq("ab" + ("x" * 126))
      expect(original).to eq("x" * 256)
    end

    it "should reject negative read_all sizes" do
      expect { @buffer.read_all(-1) }.to raise_error(Thrift::TransportException, "Negative size") do |e|
        expect(e.type).to eq(Thrift::TransportException::NEGATIVE_SIZE)
      end
    end

    it "should handle oversized read_all sizes without overflowing" do
      @buffer.reset_buffer("x")

      expect { @buffer.read_all(3_397_380_576) }.to raise_error(Thrift::TransportException)
    end

    {
      read: ->(transport, size) { transport.read(size) },
      read_all: ->(transport, size) { transport.read_all(size) },
      read_byte: ->(transport, size) { Array.new(size) { transport.read_byte }.pack("C*") },
      read_into_buffer: ->(transport, size) do
        destination = "\0".b * size
        transport.read_into_buffer(destination, size)
        destination
      end,
    }.each do |operation, consume|
      it "releases exhausted storage through #{operation}, including a shared suffix" do
        @buffer.reset_buffer(("a" * 65_536) + ("z" * 1024))
        @buffer.read(65_536)
        consume.call(@buffer, 1024)

        expect(@buffer.available).to eq(0)
        expect(@buffer.instance_variable_get(:@buf)).to be_empty
        expect { @buffer.read_byte }.to raise_error(Thrift::TransportException)
        expect(@buffer.read(0)).to eq("")
        @buffer.write("new")
        expect(@buffer.read_all(3)).to eq("new")
      end

      it "preserves a rolling backlog through #{operation}" do
        backlog = 65_536
        chunk = "b" * 4096
        @buffer.reset_buffer("a" * backlog)
        expected = ("a" * backlog) + (chunk * 40)
        40.times do |iteration|
          @buffer.write(chunk)
          expect(consume.call(@buffer, chunk.bytesize)).to eq(expected.slice!(0, chunk.bytesize))
          expect(@buffer.available).to eq(backlog)
          expected_index = ((iteration + 1) * chunk.bytesize) % backlog
          expect(@buffer.instance_variable_get(:@index)).to eq(expected_index)
        end

        expect(@buffer.read_all(backlog)).to eq("b" * backlog)
      end

      it "releases exhausted storage after resetting a partially read buffer through #{operation}" do
        @buffer.reset_buffer("x" * 65_536)
        expect(consume.call(@buffer, 1)).to eq("x")
        @buffer.reset_buffer("abc")

        expect(consume.call(@buffer, 3)).to eq("abc")
        expect(@buffer.available).to eq(0)
        expect(@buffer.instance_variable_get(:@buf)).to be_empty
        @buffer.write("new")
        expect(@buffer.read_all(3)).to eq("new")
      end

      it "preserves a caller-owned shared suffix through #{operation}" do
        source = ("x" * 65_536).byteslice(-1024, 1024).freeze
        @buffer = Thrift::MemoryBufferTransport.new(source)
        consume.call(@buffer, 1024)

        expect(source).to eq("x" * 1024)
        expect(@buffer.available).to eq(0)
        @buffer.write("new")
        expect(@buffer.read_all(3)).to eq("new")
      end
    end

    it "preserves a small unread suffix across compaction and subsequent writes" do
      @buffer.reset_buffer(("a" * 65_536) + ("z" * 1024))
      expect(@buffer.read(65_536)).to eq("a" * 65_536)
      expect(StringStorage.shared?(@buffer.instance_variable_get(:@buf))).to be(false)
      @buffer.write("tail")

      expect(@buffer.available).to eq(1028)
      expect(@buffer.read_all(1028)).to eq(("z" * 1024) + "tail")
    end

    it "preserves returned strings and caller input across compaction, exhaustion and reset" do
      source = (("\xff" * 32_768) + ("z" * 8192)).b.freeze
      @buffer.reset_buffer(source)
      first = @buffer.read(32_768)
      @buffer.write("tail")
      last = @buffer.read_all(@buffer.available)
      @buffer.reset_buffer("replacement")
      @buffer.write("!")

      expect(first).to eq("\xff".b * 32_768)
      expect(last).to eq(("z" * 8192) + "tail")
      first.setbyte(0, 0)
      expect(source.getbyte(0)).to eq(255)
      expect(@buffer.read_all(@buffer.available)).to eq("replacement!")
    end

    it "releases storage after a partial read exhausts input" do
      @buffer.reset_buffer("abc")
      expect { @buffer.read(4) }.to raise_error(Thrift::TransportException)
      expect(@buffer.instance_variable_get(:@buf)).to be_empty

      @buffer.reset_buffer("abc")
      destination = +"xxxx"
      expect { @buffer.read_into_buffer(destination, 4) }.to raise_error(Thrift::TransportException)
      expect(destination).to eq("abcx")
      expect(@buffer.instance_variable_get(:@buf)).to be_empty
    end
  end

  describe Thrift::IOStreamTransport do
    before(:each) do
      @input = double("Input", closed?: false)
      @output = double("Output", closed?: false)
      @trans = Thrift::IOStreamTransport.new(@input, @output)
    end

    it "should provide a reasonable to_s" do
      expect(@input).to receive(:to_s).and_return("mock_input")
      expect(@output).to receive(:to_s).and_return("mock_output")
      expect(@trans.to_s).to eq("iostream(input=mock_input,output=mock_output)")
    end

    it "should be open as long as both input or output are open" do
      expect(@trans).to be_open
      allow(@input).to receive(:closed?).and_return(true)
      expect(@trans).to be_open
      allow(@input).to receive(:closed?).and_return(false)
      allow(@output).to receive(:closed?).and_return(true)
      expect(@trans).to be_open
      allow(@input).to receive(:closed?).and_return(true)
      expect(@trans).not_to be_open
    end

    it "should pass through read/write to input/output" do
      expect(@input).to receive(:read).with(17).and_return("+ read")
      expect(@output).to receive(:write).with("foobar").and_return("+ write")
      expect(@trans.read(17)).to eq("+ read")
      expect(@trans.write("foobar")).to eq("+ write")
    end

    it "asks the input for at most READ_CHUNK_SIZE bytes even when more is requested" do
      expect(@input).to receive(:read).with(Thrift::BaseTransport::READ_CHUNK_SIZE).and_return("+ read")
      expect(@trans.read(16_384_000)).to eq("+ read")
    end

    it "should close both input and output when closed" do
      expect(@input).to receive(:close)
      expect(@output).to receive(:close)
      @trans.close
    end

    it "asks an input with readpartial for at most READ_CHUNK_SIZE bytes" do
      partial_input = double("PartialInput", closed?: false)
      expect(partial_input).to receive(:readpartial).with(Thrift::BaseTransport::READ_CHUNK_SIZE).and_return("ab")
      expect(Thrift::IOStreamTransport.new(partial_input, @output).read(16_384_000)).to eq("ab")
    end

    it "should return what is available after a full chunk, asking for a chunk at a time" do
      chunk = Thrift::BaseTransport::READ_CHUNK_SIZE
      message = Random.new(42).bytes((chunk * 3) + 7)
      input = StringIO.new(message)
      asked = []
      %i[readpartial read_nonblock].each do |name|
        allow(input).to(receive(name).and_wrap_original do |m, size, *rest, **kw|
          asked << size
          m.call(size, *rest, **kw)
        end)
      end

      expect(Thrift::IOStreamTransport.new(input, @output).read(message.bytesize + 100)).to eq(message)
      expect(asked.max).to eq(chunk)
    end

    it "should keep reading an input without readpartial up to the requested size" do
      chunk = Thrift::BaseTransport::READ_CHUNK_SIZE
      expect(@input).to receive(:read).with(chunk).ordered.and_return(+"a" * chunk)
      expect(@input).to receive(:read).with(chunk, an_instance_of(String)).ordered.and_return(+"b" * 5)
      expect(@input).to receive(:read).with(chunk - 5, an_instance_of(String)).ordered.and_return(nil)
      expect(@trans.read(chunk * 2)).to eq(("a" * chunk) + "bbbbb")
    end

    context "over a pipe whose writer stays open" do
      before(:each) do
        @reader, @writer = IO.pipe
        @trans = Thrift::IOStreamTransport.new(@reader, StringIO.new)
      end

      after(:each) do
        @reader.close unless @reader.closed?
        @writer.close unless @writer.closed?
      end

      it "returns the bytes that have arrived instead of waiting for the requested size" do
        @writer.write("hello")
        expect(Timeout.timeout(2) { @trans.read(4096) }).to eq("hello")
      end

      it "lets a buffered transport read a message shorter than its read size" do
        @writer.write("hello")
        buffered = Thrift::BufferedTransport.new(@trans)
        expect(Timeout.timeout(2) { buffered.read_all(5) }).to eq("hello")
      end

      it "assembles a message larger than READ_CHUNK_SIZE across reads" do
        payload = "x" * ((Thrift::BaseTransport::READ_CHUNK_SIZE * 2) + 5)
        @writer.write(payload)
        expect(Timeout.timeout(2) { @trans.read_all(payload.bytesize) }).to eq(payload)
      end

      it "returns nil once the writer closes, as IO#read does" do
        @writer.write("ab")
        @writer.close
        expect(@trans.read(4096)).to eq("ab")
        expect(@trans.read(4096)).to be_nil
      end
    end
  end

  context "input lifetime" do
    def input_transport(kind, payload)
      case kind
      when :buffered
        Thrift::BufferedTransport.new(Thrift::MemoryBufferTransport.new(payload))
      when :framed
        Thrift::FramedTransport.new(Thrift::MemoryBufferTransport.new([payload.bytesize].pack("N") + payload))
      when :header
        wire = Thrift::MemoryBufferTransport.new
        writer = Thrift::HeaderTransport.new(wire)
        writer.set_header("name", "value")
        writer.write(payload)
        writer.flush
        Thrift::HeaderTransport.new(wire)
      when :http
        transport = Thrift::HTTPClientTransport.new("http://localhost/")
        transport.instance_variable_set(:@inbuf, StringIO.new(payload))
        transport.instance_variable_set(:@response_code, 200)
        transport
      end
    end

    def input_storage(transport)
      if transport.is_a?(Thrift::HeaderTransport)
        transport.instance_variable_get(:@read_buffer).string
      elsif transport.is_a?(Thrift::HTTPClientTransport)
        transport.instance_variable_get(:@inbuf).string
      else
        transport.instance_variable_get(:@rbuf)
      end
    end

    # Walks the objects that root references, without following classes and
    # modules into the rest of the heap.
    def reachable_from?(root, target)
      require "objspace"
      seen = {}.compare_by_identity
      pending = [root]
      until pending.empty?
        object = pending.pop
        return true if object.equal?(target)
        next if seen.key?(object) || object.is_a?(Module)
        seen[object] = true
        pending.concat(ObjectSpace.reachable_objects_from(object) || [])
      end
      false
    end

    [:buffered, :framed, :header, :http].each do |kind|
      size = kind == :buffered ? 4096 : 32_768
      [:read, :read_all, :read_byte, :read_into_buffer].each do |operation|
        it "releases exhausted #{kind} storage after #{operation} while idle", skip_jruby: "GC.start does not promise to collect unreachable objects on JRuby" do
          transport, reference = Thread.new do
            transport = input_transport(kind, "x".b * size)
            # Leave one byte for each public read entry point to consume.
            expect(transport.read_all(size - 1)).to eq("x" * (size - 1))
            reference = WeakRef.new(input_storage(transport))
            case operation
            when :read, :read_all
              expect(transport.public_send(operation, 1)).to eq("x")
            when :read_byte
              expect(transport.read_byte).to eq(120)
            when :read_into_buffer
              output = "\0".b
              expect(transport.read_into_buffer(output, 1)).to eq(1)
              expect(output).to eq("x")
            end
            [transport, reference]
          end.value

          GC.start
          expect(input_storage(transport)).to be_empty
          expect(reference.weakref_alive?).to be_falsey
          transport.close
          GC.start
          expect(reference.weakref_alive?).to be_falsey
        end
      end

      it "keeps returned #{kind} data valid after exhaustion and close" do
        transport = input_transport(kind, "x".b * size)
        output = transport.read_all(size)
        transport.close
        GC.start
        expect(output).to eq("x" * size)
        expect(output.encoding).to eq(Encoding::BINARY)
      end

      it "preserves unread #{kind} input across close and a failed destination write" do
        transport = input_transport(kind, "x".b * size)
        expect(transport.read_all(size - 1)).to eq("x" * (size - 1))
        expect { transport.read_into_buffer("".b, 1) }.to raise_error(IndexError)
        transport.close
        # Buffered/Framed copy before advancing the cursor; the base implementation
        # used by Header/HTTP consumes before copying into the destination.
        if [:buffered, :framed].include?(kind)
          expect(transport.read(1)).to eq("x")
        end
        expect(input_storage(transport)).to be_empty
      end

      it "releases consumed #{kind} input when a subsequent read fails", skip_jruby: "JRuby has no ObjectSpace.reachable_objects_from" do
        transport = input_transport(kind, "x".b * size)
        transport.read_all(1)
        storage = input_storage(transport)
        transport.read_all(size - 1)
        expect { transport.read_all(1) }.to raise_error(Thrift::TransportException)
        expect(input_storage(transport)).to be_empty
        expect(reachable_from?(transport, storage)).to be(false)
      end

      unless kind == :http
        it "preserves unread #{kind} input when the underlying close fails" do
          transport = input_transport(kind, "x".b * size)
          source = transport.instance_variable_get(:@transport)
          allow(source).to receive(:close).and_raise(IOError, "close failed")
          expect(transport.read(1)).to eq("x")
          expect { transport.close }.to raise_error(IOError, "close failed")
          expect(transport.read_all(size - 1)).to eq("x" * (size - 1))
          expect(input_storage(transport)).to be_empty
        end
      end

      it "preserves unsigned #{kind} bytes across mixed reads and releases the last byte" do
        transport = input_transport(kind, "\x00\x80\xff".b + ("x" * (size - 4)) + "z")

        expect(transport.read_byte).to eq(0)
        expect(transport.read_byte).to eq(128)
        expect(transport.read(1)).to eq("\xff".b)
        expect(transport.read_all(size - 4)).to eq("x" * (size - 4))
        expect(transport.read_byte).to eq(122)
        expect(input_storage(transport)).to be_empty
        expect { transport.read_byte }.to raise_error(Thrift::TransportException)
      end
    end

    [Thrift::FramedTransport, Thrift::HeaderTransport].each do |transport_class|
      it "round trips Binary payloads over TCP using #{transport_class}" do
        listener = TCPServer.new("127.0.0.1", 0)
        server = Thread.new do
          peer = listener.accept
          begin
            transport = transport_class.new(Thrift::IOStreamTransport.new(peer, peer))
            transport.protocol_id = Thrift::HeaderSubprotocolID::BINARY if transport.is_a?(Thrift::HeaderTransport)
            protocol = Thrift::BinaryProtocol.new(transport)
            value = protocol.read_binary
            expect(input_storage(transport)).to be_empty
            protocol.write_binary(value.reverse)
            transport.flush
          ensure
            peer.close
          end
        end
        socket = nil
        Timeout.timeout(10) do
          socket = Thrift::Socket.new("127.0.0.1", listener.addr[1])
          socket.open
          client = transport_class.new(socket)
          client.protocol_id = Thrift::HeaderSubprotocolID::BINARY if client.is_a?(Thrift::HeaderTransport)
          protocol = Thrift::BinaryProtocol.new(client)
          protocol.write_binary("xyz" * 32_768)
          client.flush
          expect(protocol.read_binary).to eq("zyx" * 32_768)
          expect(input_storage(client)).to be_empty
          server.value
        end
      ensure
        socket.close if socket
        listener.close if listener
        server.kill.join if server && server.alive?
      end
    end

    [:buffered, :framed].each do |kind|
      it "preserves #{kind} unread bytes when read_into_buffer fails after crossing a refill" do
        source = Thrift::MemoryBufferTransport.new(("x".b * 4096) + ("y".b * 4096))
        if kind == :framed
          source = Thrift::MemoryBufferTransport.new([4096].pack("N") + ("x".b * 4096) + [2].pack("N") + "yz")
        end
        transport = (kind == :buffered ? Thrift::BufferedTransport : Thrift::FramedTransport).new(source)
        expect { transport.read_into_buffer("\0".b * 4096, 4097) }.to raise_error(IndexError)
        expect(transport.read_all(kind == :buffered ? 4096 : 2)).to eq(kind == :buffered ? "y" * 4096 : "yz")
        expect(input_storage(transport)).to be_empty
      end
    end

    [["frame header", "\0"], ["frame payload", [3].pack("N") + "c"]].each do |stage, truncated|
      it "releases the consumed frame when the next #{stage} read fails" do
        source = Thrift::MemoryBufferTransport.new([2].pack("N") + "ab" + truncated)
        transport = Thrift::FramedTransport.new(source)
        output = "\0".b * 3

        expect { transport.read_into_buffer(output, 3) }.to raise_error(Thrift::TransportException)
        expect(output).to eq("ab\0")
        expect(input_storage(transport)).to be_empty

        source.reset_buffer([2].pack("N") + "de")
        expect(transport.read_all(2)).to eq("de")
        expect(input_storage(transport)).to be_empty
      end
    end
  end
end
