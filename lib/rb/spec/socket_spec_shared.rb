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

# Expects the including group to define +listener+ (a listening ::TCPServer or
# ::UNIXServer), +transport+ (an unopened client transport connecting to it),
# and +accept_peer+ (the server side of the transport's first connection).
shared_examples_for "a socket rejecting duplicate opens" do
  it "should reject a second open without connecting again or orphaning the live connection" do
    transport.open
    peer = accept_peer
    first_handle = transport.handle

    expect { transport.open }.to raise_error(Thrift::TransportException, "Socket already open") do |error|
      expect(error.type).to eq(Thrift::TransportException::ALREADY_OPEN)
    end
    expect(transport.handle).to equal(first_handle)
    expect(IO.select([listener], nil, nil, 0)).to be_nil

    transport.close
    expect(first_handle).to be_closed
    expect(peer.read).to eq("")
  ensure
    transport.close
    first_handle.close unless first_handle.nil? || first_handle.closed?
    peer&.close
    listener.close
  end
end

shared_examples_for "a socket" do
  # Other threads may call IO.select too, so the examples replace only the calls
  # that wait for @handle.
  before(:each) do
    allow(IO).to receive(:select).and_call_original
  end

  it "should open a socket" do
    expect(@socket.open).to eq(@handle)
  end

  it "should be open whenever it has a handle" do
    expect(@socket).not_to be_open
    @socket.open
    expect(@socket).to be_open
    @socket.handle = nil
    expect(@socket).not_to be_open
    @socket.handle = @handle
    @socket.close
    expect(@socket).not_to be_open
  end

  it "should not be open when another thread closes it while open? runs" do
    @socket.open
    # Another thread closes the socket right after open? has seen a handle.
    allow(@handle).to receive(:nil?) do
      allow(@handle).to receive(:closed?).and_return(true)
      @socket.handle = nil
      false
    end
    expect(@socket).not_to be_open
  end

  it "should write data to the handle" do
    @socket.open
    expect(@handle).to receive(:write).with("foobar")
    @socket.write("foobar")
    expect(@handle).to receive(:write).with("fail").and_raise(StandardError)
    expect { @socket.write("fail") }.to raise_error(Thrift::TransportException) { |e| expect(e.type).to eq(Thrift::TransportException::NOT_OPEN) }
  end

  it "should raise an error when it cannot read from the handle" do
    @socket.open
    expect(@handle).to receive(:readpartial).with(17).and_raise(StandardError)
    expect { @socket.read(17) }.to raise_error(Thrift::TransportException) { |e| expect(e.type).to eq(Thrift::TransportException::NOT_OPEN) }
  end

  it "should return the data read when reading from the handle works" do
    @socket.open
    expect(@handle).to receive(:readpartial).with(17).and_return("test data")
    expect(@socket.read(17)).to eq("test data")
  end

  it "asks the handle for at most READ_CHUNK_SIZE bytes even when more is requested" do
    @socket.open
    expect(@handle).to receive(:readpartial).with(Thrift::BaseTransport::READ_CHUNK_SIZE).and_return("abc")
    expect(@socket.read(16_384_000)).to eq("abc")
  end

  it "asks the handle for at most READ_CHUNK_SIZE bytes with a timeout even when more is requested" do
    @socket.timeout = 3
    @socket.open
    expect(@handle).to receive(:read_nonblock).with(Thrift::BaseTransport::READ_CHUNK_SIZE).and_return("abc")
    expect(@socket.read(16_384_000)).to eq("abc")
  end

  it "should declare itself as closed when it has an error" do
    @socket.open
    expect(@handle).to receive(:write).with("fail").and_raise(StandardError)
    expect(@socket).to be_open
    expect { @socket.write("fail") }.to raise_error(Thrift::TransportException) { |e| expect(e.type).to eq(Thrift::TransportException::NOT_OPEN) }
    expect(@socket).not_to be_open
  end

  it "should raise an error when the stream is closed" do
    @socket.open
    allow(@handle).to receive(:closed?).and_return(true)
    expect(@socket).not_to be_open
    expect { @socket.write("fail") }.to raise_error(Thrift::TransportException, "closed stream") { |e| expect(e.type).to eq(Thrift::TransportException::NOT_OPEN) }
    expect { @socket.read(10) }.to raise_error(Thrift::TransportException, "closed stream") { |e| expect(e.type).to eq(Thrift::TransportException::NOT_OPEN) }
    expect { @socket.read_nonblock(10) }.to raise_error(Thrift::TransportException, "closed stream") { |e| expect(e.type).to eq(Thrift::TransportException::NOT_OPEN) }
  end

  it "should close and raise a TransportException when a nonblocking read fails" do
    @socket.open
    expect(@handle).to receive(:read_nonblock).with(17, nil, exception: false).and_raise(StandardError, "read failed")
    expect { @socket.read_nonblock(17) }.to raise_error(Thrift::TransportException, "read failed") { |e| expect(e.type).to eq(Thrift::TransportException::NOT_OPEN) }
    expect(@socket).not_to be_open
  end

  it "should support the timeout accessor for read" do
    @socket.timeout = 3
    @socket.open
    expect(@handle).to receive(:read_nonblock).with(17).and_raise(IO::EAGAINWaitReadable)
    expect(IO).to receive(:select).with([@handle], nil, nil, (a_value > 0).and(a_value <= 3)).and_return([[@handle], [], []])
    expect(@handle).to receive(:read_nonblock).with(17).and_return("test data")
    expect(@socket.read(17)).to eq("test data")
  end

  it "should support the timeout accessor for write" do
    @socket.timeout = 3
    @socket.open
    write_calls = 0
    expect(@handle).to receive(:write_nonblock).exactly(3).times do |chunk|
      write_calls += 1
      case write_calls
      when 1
        expect(chunk).to eq("test data")
        raise IO::EAGAINWaitWritable
      when 2
        expect(chunk).to eq("test data")
        4
      when 3
        expect(chunk).to eq(" data")
        5
      end
    end
    expect(IO).to receive(:select).with(nil, [@handle], nil, (a_value > 0).and(a_value <= 3)).and_return([[], [@handle], []])
    expect(@socket.write("test data")).to eq(9)
  end

  it "should raise an error when read times out" do
    @socket.timeout = 0.5
    @socket.open
    expect(@handle).to receive(:read_nonblock).with(17).and_raise(IO::EAGAINWaitReadable)
    expect(IO).to(receive(:select).with([@handle], nil, nil, (a_value > 0).and(a_value <= 0.5)).once do
      sleep(0.6)
      nil
    end)
    expect { @socket.read(17) }.to raise_error(Thrift::TransportException) { |e| expect(e.type).to eq(Thrift::TransportException::TIMED_OUT) }
  end

  it "should raise an error when write times out" do
    @socket.timeout = 0.5
    @socket.open
    expect(@handle).to receive(:write_nonblock).with("test data").and_raise(IO::EAGAINWaitWritable)
    expect(IO).to(receive(:select).with(nil, [@handle], nil, (a_value > 0).and(a_value <= 0.5)).once do
      sleep(0.6)
      nil
    end)
    expect { @socket.write("test data") }.to raise_error(Thrift::TransportException) { |e| expect(e.type).to eq(Thrift::TransportException::TIMED_OUT) }
  end

  it "should close after a read timeout follows partial progress" do
    @socket.open
    @socket.timeout = 1

    expect(Process).to receive(:clock_gettime).with(Process::CLOCK_MONOTONIC).and_return(100.0, 100.0, 101.0)
    expect(@handle).to receive(:read_nonblock).with(4).ordered.and_return("A")
    expect(@handle).to receive(:read_nonblock).with(3).ordered.and_raise(IO::EAGAINWaitReadable)
    expect(@handle).to receive(:close).once

    expect { @socket.read_all(4) }.to raise_error(
      Thrift::TransportException,
      /Timed out reading 3 bytes/,
    ) { |error|
      expect(error.type).to eq(Thrift::TransportException::TIMED_OUT)
    }
    expect(@socket.handle).to be_nil
    expect(@socket).not_to be_open
    expect { @socket.read(1) }.to raise_error(Thrift::TransportException, "closed stream") { |error|
      expect(error.type).to eq(Thrift::TransportException::NOT_OPEN)
    }
  end

  it "should close after a write timeout follows partial progress" do
    @socket.open
    @socket.timeout = 1

    expect(Process).to receive(:clock_gettime).with(Process::CLOCK_MONOTONIC).and_return(100.0, 101.0)
    expect(@handle).to receive(:write_nonblock).with("test data").ordered.and_return(1)
    expect(@handle).to receive(:write_nonblock).with("est data").ordered.and_raise(IO::EAGAINWaitWritable)
    expect(@handle).to receive(:close).once

    expect { @socket.write("test data") }.to raise_error(
      Thrift::TransportException,
      /Timed out writing 9 bytes/,
    ) { |error|
      expect(error.type).to eq(Thrift::TransportException::TIMED_OUT)
    }
    expect(@socket.handle).to be_nil
    expect(@socket).not_to be_open
    expect { @socket.write("retry") }.to raise_error(Thrift::TransportException, "closed stream") { |error|
      expect(error.type).to eq(Thrift::TransportException::NOT_OPEN)
    }
  end

  it "should read buffered SSL data without waiting on the raw socket again" do
    @socket.timeout = 1
    @socket.open

    expect(@handle).to receive(:read_nonblock).with(4).ordered.and_raise(IO::EAGAINWaitReadable)
    expect(IO).to receive(:select).with([@handle], nil, nil, (a_value > 0).and(a_value <= 1)).once.ordered.and_return([[@handle], [], []])
    expect(@handle).to receive(:read_nonblock).with(4).ordered.and_return("ABCD")
    expect(@handle).to receive(:read_nonblock).with(5).ordered.and_return("12345")

    expect(@socket.read(4)).to eq("ABCD")
    expect(@socket.read(5)).to eq("12345")
  end

  it "should read without timeout using the blocking path" do
    @socket.timeout = nil
    @socket.open

    expect(IO).not_to receive(:select).with([@handle], any_args)
    expect(IO).not_to receive(:select).with(anything, [@handle], any_args)
    expect(@handle).not_to receive(:read_nonblock)
    expect(@handle).to receive(:readpartial).with(4).ordered.and_return("ABCD")
    expect(@handle).to receive(:readpartial).with(5).ordered.and_return("12345")

    expect(@socket.read(4)).to eq("ABCD")
    expect(@socket.read(5)).to eq("12345")
  end

  it "should take what else has arrived after a full chunk, a chunk at a time" do
    chunk = Thrift::Socket::READ_CHUNK_SIZE
    @socket.timeout = nil
    @socket.open
    expect(@handle).to receive(:readpartial).with(chunk).and_return(+"a" * chunk)
    expect(@handle).to receive(:read_nonblock).with(chunk, an_instance_of(String), exception: false).ordered.and_return(+"b" * chunk)
    expect(@handle).to receive(:read_nonblock).with(chunk, an_instance_of(String), exception: false).ordered.and_return(+"c" * 5)
    expect(@handle).to receive(:read_nonblock).with(chunk, an_instance_of(String), exception: false).ordered.and_return(:wait_readable)
    expect(@socket.read(chunk * 4)).to eq(("a" * chunk) + ("b" * chunk) + "ccccc")
  end

  it "should ask the handle for at most READ_CHUNK_SIZE bytes on a nonblocking read" do
    @socket.open
    expect(@handle).to receive(:read_nonblock).with(Thrift::Socket::READ_CHUNK_SIZE, nil, exception: false).and_return("ab")
    expect(@socket.read_nonblock(16_384_000)).to eq("ab")
  end

  it "should read into the buffer given to a nonblocking read" do
    @socket.open
    buffer = +"earlier bytes"
    expect(@handle).to receive(:read_nonblock).with(17, buffer, exception: false) { buffer.replace("test data") }
    expect(@socket.read_nonblock(17, buffer)).to equal(buffer)
    expect(buffer).to eq("test data")
  end
end
