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
require "fileutils"
require "timeout"
require "tmpdir"
require File.expand_path("#{File.dirname(__FILE__)}/socket_spec_shared")

describe "UNIXSocket" do
  describe Thrift::UNIXSocket do
    before(:each) do
      @path = "/tmp/thrift_spec_socket"
      @socket = Thrift::UNIXSocket.new(@path)
      @handle = double("Handle", closed?: false)
      allow(@handle).to receive(:close)
      allow(::UNIXSocket).to receive(:new).and_return(@handle)
    end

    it_should_behave_like "a socket"

    it "should raise a TransportException when it cannot open a socket" do
      expect(::UNIXSocket).to receive(:new).and_raise(StandardError)
      expect { @socket.open }.to raise_error(Thrift::TransportException) { |e| expect(e.type).to eq(Thrift::TransportException::NOT_OPEN) }
    end

    it "should accept an optional timeout" do
      allow(::UNIXSocket).to receive(:new)
      expect(Thrift::UNIXSocket.new(@path, 5).timeout).to eq(5)
    end

    it "should provide a reasonable to_s" do
      allow(::UNIXSocket).to receive(:new)
      expect(Thrift::UNIXSocket.new(@path).to_s).to eq("domain(#{@path})")
    end
  end

  describe "with a live connection" do
    before(:each) do
      @dir = Dir.mktmpdir("thrift_unix_spec")
    end

    after(:each) do
      FileUtils.remove_entry(@dir)
    end

    let(:listener) { ::UNIXServer.new(File.join(@dir, "server.sock")) }
    let(:transport) { Thrift::UNIXSocket.new(listener.path, 1) }

    def accept_peer
      listener.accept
    end

    it_should_behave_like "a socket rejecting duplicate opens"
  end

  describe Thrift::UNIXServerSocket do
    before(:each) do
      @path = "/tmp/thrift_spec_socket"
      @socket = Thrift::UNIXServerSocket.new(@path)
    end

    it "should create a handle when calling listen" do
      expect(UNIXServer).to receive(:new).with(@path)
      @socket.listen
    end

    it "should create a Thrift::UNIXSocket to wrap accepted sockets" do
      handle = double("UNIXServer")
      expect(UNIXServer).to receive(:new).with(@path).and_return(handle)
      @socket.listen
      sock = double("sock")
      expect(handle).to receive(:accept_nonblock).with(exception: false).and_return(sock)
      trans = double("UNIXSocket")
      expect(Thrift::UNIXSocket).to receive(:new).and_return(trans)
      expect(trans).to receive(:timeout=).with(Thrift::BaseServerTransport::DEFAULT_CLIENT_TIMEOUT)
      expect(trans).to receive(:handle=).with(sock)
      expect(@socket.accept).to eq(trans)
    end

    it "should default accepted sockets to a finite client timeout" do
      expect(@socket.client_timeout).to eq(5)
    end

    it "should accept a custom client timeout" do
      @socket = Thrift::UNIXServerSocket.new(@path, client_timeout: 2.5)
      expect(@socket.client_timeout).to eq(2.5)
    end

    it "should allow blocking accepted sockets with nil or zero client timeout" do
      expect(Thrift::UNIXServerSocket.new(@path, client_timeout: nil).client_timeout).to be_nil
      expect(Thrift::UNIXServerSocket.new(@path, client_timeout: 0).client_timeout).to eq(0)
    end

    it "should close the handle when closed" do
      handle = double("UNIXServer", closed?: false)
      expect(UNIXServer).to receive(:new).with(@path).and_return(handle)
      @socket.listen
      expect(handle).to receive(:close)
      allow(File).to receive(:delete)
      @socket.close
    end

    it "should delete the socket when closed" do
      handle = double("UNIXServer", closed?: false)
      expect(UNIXServer).to receive(:new).with(@path).and_return(handle)
      @socket.listen
      allow(handle).to receive(:close)
      expect(File).to receive(:delete).with(@path)
      @socket.close
    end

    it "should raise IOError from accept once another thread closes it" do
      dir = Dir.mktmpdir("thrift_unix_spec")
      server = Thrift::UNIXServerSocket.new(File.join(dir, "server.sock"))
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
      FileUtils.remove_entry(dir) if dir
    end

    it "should return nil when accepting if there is no handle" do
      expect(@socket.accept).to be_nil
    end

    it "should return true for closed? when appropriate" do
      handle = double("UNIXServer", closed?: false)
      allow(UNIXServer).to receive(:new).and_return(handle)
      allow(File).to receive(:delete)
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

    it "should be closed when another thread closes it while closed? runs" do
      handle = double("UNIXServer", closed?: false, close: nil)
      allow(UNIXServer).to receive(:new).and_return(handle)
      allow(File).to receive(:delete)
      @socket.listen
      # Another thread closes the socket right after closed? has seen a handle.
      allow(handle).to receive(:nil?) do
        allow(handle).to receive(:closed?).and_return(true)
        @socket.close
        false
      end
      expect(@socket).to be_closed
    end

    it "should provide a reasonable to_s" do
      expect(@socket.to_s).to eq("domain(#{@path})")
    end

    context "with a real socket file" do
      before(:each) do
        @dir = Dir.mktmpdir("thrift_unix_spec")
        @path = File.join(@dir, "server.sock")
        @socket = Thrift::UNIXServerSocket.new(@path)
      end

      after(:each) do
        @socket.close
        FileUtils.remove_entry(@dir)
      end

      it "should raise IOError from to_io unless listening" do
        expect { @socket.to_io }.to raise_error(IOError, "closed stream")
        @socket.listen
        expect(@socket.to_io).to equal(@socket.handle)
        @socket.close
        expect { @socket.to_io }.to raise_error(IOError, "closed stream")
        expect { IO.select([@socket], nil, nil, 0) }.to raise_error(IOError)
      end

      it "should let a NonblockingServer shut down cleanly" do
        server = Thrift::NonblockingServer.new(
          double("processor"), @socket, Thrift::FramedTransportFactory.new, nil, 1, Logger.new(IO::NULL),
        )
        selecting = Queue.new
        allow(server).to receive(:select).and_wrap_original do |original, *args|
          selecting << true
          original.call(*args)
        end

        serve_thread = Thread.new { server.serve }
        serve_thread.report_on_exception = false
        Timeout.timeout(5) { selecting.pop }
        server.shutdown

        expect(serve_thread.join(5)).to equal(serve_thread)
        expect { serve_thread.value }.not_to raise_error
        expect(File.exist?(@path)).to be false
      end
    end
  end
end
