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
require File.expand_path("#{File.dirname(__FILE__)}/socket_spec_shared")

describe "Thrift::ServerSocket" do
  describe Thrift::ServerSocket do
    before(:each) do
      @socket = Thrift::ServerSocket.new(1234)
    end

    it "should create a handle when calling listen" do
      expect(TCPServer).to receive(:new).with(nil, 1234)
      @socket.listen
    end

    it "should accept an optional host argument" do
      @socket = Thrift::ServerSocket.new("localhost", 1234)
      expect(TCPServer).to receive(:new).with("localhost", 1234)
      @socket.listen
    end

    it "should create a Thrift::Socket to wrap accepted sockets" do
      handle = double("TCPServer")
      expect(TCPServer).to receive(:new).with(nil, 1234).and_return(handle)
      @socket.listen
      sock = double("sock")
      expect(sock).to receive(:setsockopt).with(Socket::IPPROTO_TCP, Socket::TCP_NODELAY, 1)
      expect(handle).to receive(:accept_nonblock).with(exception: false).and_return(sock)
      trans = double("Socket")
      expect(Thrift::Socket).to receive(:new).and_return(trans)
      expect(trans).to receive(:timeout=).with(Thrift::BaseServerTransport::DEFAULT_CLIENT_TIMEOUT)
      expect(trans).to receive(:handle=).with(sock)
      expect(@socket.accept).to eq(trans)
    end

    it "should accept a socket when TCP_NODELAY cannot be set" do
      handle = double("TCPServer")
      allow(TCPServer).to receive(:new).with(nil, 1234).and_return(handle)
      @socket.listen
      sock = double("sock")
      # macOS rejects setsockopt with EINVAL once the peer has reset the connection.
      expect(sock).to receive(:setsockopt).with(Socket::IPPROTO_TCP, Socket::TCP_NODELAY, 1).and_raise(Errno::EINVAL)
      allow(handle).to receive(:accept_nonblock).with(exception: false).and_return(sock)

      transport = @socket.accept

      expect(transport).to be_a(Thrift::Socket)
      expect(transport.handle).to equal(sock)
    end

    it "should default accepted sockets to a finite client timeout" do
      expect(@socket.client_timeout).to eq(5)
    end

    it "should accept a custom client timeout" do
      @socket = Thrift::ServerSocket.new(1234, client_timeout: 2.5)
      expect(@socket.client_timeout).to eq(2.5)
    end

    it "should allow blocking accepted sockets with nil or zero client timeout" do
      expect(Thrift::ServerSocket.new(1234, client_timeout: nil).client_timeout).to be_nil
      expect(Thrift::ServerSocket.new(1234, client_timeout: 0).client_timeout).to eq(0)
    end

    it "should use the accepted socket timeout for writes" do
      handle = double("TCPServer")
      allow(TCPServer).to receive(:new).with(nil, 1234).and_return(handle)
      @socket.listen

      sock = double("sock", closed?: false)
      allow(sock).to receive(:setsockopt)
      allow(handle).to receive(:accept_nonblock).with(exception: false).and_return(sock)

      transport = @socket.accept
      expect(transport.timeout).to eq(Thrift::BaseServerTransport::DEFAULT_CLIENT_TIMEOUT)

      expect(sock).to receive(:write_nonblock).with("test data").and_raise(IO::EAGAINWaitWritable)
      expect(sock).to receive(:close)
      expect(Process).to receive(:clock_gettime).with(Process::CLOCK_MONOTONIC).and_return(100.0, 100.0, 105.1)
      allow(IO).to receive(:select).and_call_original
      expect(IO).to receive(:select).with(nil, [sock], nil, 5.0).and_return(nil)

      expect { transport.write("test data") }.to raise_error(Thrift::TransportException) do |e|
        expect(e.type).to eq(Thrift::TransportException::TIMED_OUT)
      end
      expect(transport).not_to be_open
    end

    it "should close the handle when closed" do
      handle = double("TCPServer", closed?: false)
      expect(TCPServer).to receive(:new).with(nil, 1234).and_return(handle)
      @socket.listen
      expect(handle).to receive(:close)
      @socket.close
    end

    it "should raise IOError from accept once another thread closes it" do
      server = Thrift::ServerSocket.new("127.0.0.1", 0)
      server.listen
      waiting = Queue.new
      allow(server.handle).to receive(:wait_readable).and_wrap_original do |wait, *args|
        waiting << true
        wait.call(*args)
      end
      accept_thread = Thread.new do
        server.accept
      rescue IOError => e
        e
      end
      Timeout.timeout(2) do
        waiting.pop
        Thread.pass until accept_thread.status == "sleep"
      end

      server.close

      expect(accept_thread.join(2)).not_to be_nil
      expect(accept_thread.value).to be_a(IOError)
    ensure
      server&.close
      accept_thread&.kill&.join
    end

    it "should return nil when accepting if there is no handle" do
      expect(@socket.accept).to be_nil
    end

    it "should return true for closed? when appropriate" do
      handle = double("TCPServer", closed?: false)
      allow(TCPServer).to receive(:new).and_return(handle)
      @socket.listen
      expect(@socket).not_to be_closed
      allow(handle).to receive(:close)
      @socket.close
      expect(@socket).to be_closed
      @socket.listen
      expect(@socket).not_to be_closed
      allow(handle).to receive(:closed?).and_return(true)
      expect(@socket).to be_closed
    end

    # Another thread closes the socket right after the caller has seen a handle.
    def close_on_first_nil_check(handle)
      allow(handle).to receive(:nil?) do
        allow(handle).to receive(:nil?).and_return(false)
        allow(handle).to receive(:closed?).and_return(true)
        @socket.close
        false
      end
    end

    it "should be closed when another thread closes it while closed? runs" do
      handle = double("TCPServer", closed?: false, close: nil)
      allow(TCPServer).to receive(:new).and_return(handle)
      @socket.listen
      close_on_first_nil_check(handle)
      expect(@socket).to be_closed
    end

    it "should close once when another thread closes it while close runs" do
      handle = double("TCPServer", closed?: false)
      allow(TCPServer).to receive(:new).and_return(handle)
      @socket.listen
      close_on_first_nil_check(handle)
      expect(handle).not_to receive(:close)
      @socket.close
      expect(@socket).to be_closed
    end

    it "should provide a reasonable to_s" do
      expect(@socket.to_s).to eq("socket(:1234)")
    end
  end
end
