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
require "weakref"
require "zlib"

describe "Thrift::HTTPClientTransport" do
  DEFAULT_HEADERS = {"Content-Type" => "application/x-thrift"}.freeze

  # Expects one POST on http and answers it with a response whose body
  # arrives in chunks, as Net::HTTP#read_body yields it.
  def expect_post(http, path, body, headers = DEFAULT_HEADERS, code: "200", chunks: [])
    response = instance_double(Net::HTTPResponse, code: code, content_length: nil)
    allow(response).to receive(:[]).with("content-encoding").and_return(nil)
    allow(response).to receive(:read_body) { |&block| chunks.each(&block) }
    expect(http).to receive(:request) do |request, &block|
      expect(request).to be_a(Net::HTTP::Post)
      expect(request.path).to eq(path)
      expect(request.body).to(body.is_a?(String) ? eq(body) : body)
      expected = headers.to_h { |key, value| [key.downcase, [value]] }
      expect(request.to_hash.slice(*expected.keys)).to eq(expected)
      block.call(response)
      response
    end
    response
  end

  # Answers one request on a local socket with the raw response and returns
  # the listener and a thread whose value is the request headers. With hold,
  # the server keeps the connection open until the client closes it. With tls,
  # it serves HTTPS with the certificate in test/keys.
  def serve_once(response, hold: false, tls: false)
    listener = TCPServer.new("127.0.0.1", 0)
    if tls
      context = OpenSSL::SSL::SSLContext.new
      context.cert = OpenSSL::X509::Certificate.new(File.read(File.join(ssl_keys_dir, "server.crt")))
      context.key = OpenSSL::PKey::RSA.new(File.read(File.join(ssl_keys_dir, "server.key")))
    end
    server = Thread.new do
      socket = listener.accept
      begin
        if tls
          socket = OpenSSL::SSL::SSLSocket.new(socket, context)
          socket.sync_close = true
          socket.accept
        end
        socket.gets
        headers = {}
        while (line = socket.gets) && line != "\r\n"
          key, value = line.split(":", 2)
          headers[key.downcase] = value.strip
        end
        socket.read(headers.fetch("content-length", "0").to_i)
        socket.write(response)
        socket.read if hold
        headers
      ensure
        socket.close
      end
    end
    [listener, server]
  end

  def ssl_keys_dir
    File.expand_path("../../../test/keys", __dir__)
  end

  describe Thrift::HTTPClientTransport do
    before(:each) do
      @client = Thrift::HTTPClientTransport.new("http://my.domain.com/path/to/service?param=value")
    end

    it "should provide a reasonable to_s" do
      expect(@client.to_s).to eq("http(my.domain.com:80/path/to/service)")
    end

    it "should include the root path in its endpoint label" do
      client = Thrift::HTTPClientTransport.new("http://my.domain.com")

      expect(client.to_s).to eq("http(my.domain.com:80/)")
    end

    it "should distinguish an IPv6 host from its port" do
      client = Thrift::HTTPClientTransport.new("https://[2001:db8::1]:8443/path/to/service")

      expect(client.to_s).to eq("https([2001:db8::1]:8443/path/to/service)")
    end

    it "should post to an IPv6 literal host" do
      begin
        listener = TCPServer.new("::1", 0)
      rescue SystemCallError => e
        skip "IPv6 loopback is unavailable: #{e.message}"
      end
      server = Thread.new do
        socket = listener.accept
        begin
          request_line = socket.gets
          content_length = 0
          while (line = socket.gets) != "\r\n"
            key, value = line.split(":", 2)
            content_length = value.to_i if key.casecmp?("content-length")
          end
          body = socket.read(content_length)
          socket.write("HTTP/1.1 200 OK\r\nContent-Length: 2\r\nConnection: close\r\n\r\nok")
          [request_line, body]
        ensure
          socket.close
        end
      end

      Timeout.timeout(10) do
        client = Thrift::HTTPClientTransport.new("http://[::1]:#{listener.addr[1]}/thrift")
        client.write("request")
        client.flush

        expect(client.read(2)).to eq("ok")
        expect(server.value).to eq(["POST /thrift HTTP/1.1\r\n", "request"])
      end
    ensure
      server.kill.join if server && server.alive?
      listener.close if listener
    end

    it "should not include userinfo in its endpoint label" do
      client = Thrift::HTTPClientTransport.new("https://user:secret@my.domain.com/path/to/service?token=secret")

      expect(client.to_s).to eq("https(my.domain.com:443/path/to/service)")
      expect(client.to_s).not_to include("user", "secret", "token")
    end

    it "should always be open" do
      expect(@client).to be_open
      @client.close
      expect(@client).to be_open
    end

    it "should post via HTTP and return the results" do
      @client.write "a test"
      @client.write " frame"
      expect(Net::HTTP).to receive(:new).with("my.domain.com", 80) do
        double("Net::HTTP").tap do |http|
          expect(http).to receive(:use_ssl=).with(false)
          expect_post(http, "/path/to/service?param=value", "a test frame", chunks: ["da", "ta"])
        end
      end
      @client.flush
      expect(@client.read(10)).to eq("data")
    end

    it "should report successful HTTP responses without a Thrift payload when read" do
      {"204" => nil, "200" => ""}.each do |status, body|
        client = Thrift::HTTPClientTransport.new("http://my.domain.com/service")
        client.write("request")
        http = instance_double(Net::HTTP)
        expect(Net::HTTP).to receive(:new).with("my.domain.com", 80).and_return(http)
        expect(http).to receive(:use_ssl=).with(false)
        expect_post(http, "/service", "request", code: status, chunks: [body].compact)

        expect { client.flush }.not_to raise_error
        expect { client.read_all(1) }.to raise_error(Thrift::TransportException) do |error|
          expect(error.type).to eq(Thrift::TransportException::END_OF_FILE)
          expect(error.message).to eq("Thrift::HTTPClientTransport reached EOF reading response from http(my.domain.com:80/service), HTTP status code #{status}")
        end
      end
    end

    it "should allow oneway calls with successful empty HTTP responses" do
      {"200" => "", "204" => nil}.each do |status, body|
        transport = Thrift::HTTPClientTransport.new("http://my.domain.com/service")
        client = SpecNamespace::NonblockingService::Client.new(Thrift::BinaryProtocol.new(transport))
        http = instance_double(Net::HTTP)
        expect(Net::HTTP).to receive(:new).with("my.domain.com", 80).and_return(http)
        expect(http).to receive(:use_ssl=).with(false)
        expect_post(http, "/service", be_a(String), code: status, chunks: [body].compact)

        expect { client.shutdown }.not_to raise_error
      end
    end

    it "should include a safe endpoint and status in empty response errors" do
      client = Thrift::HTTPClientTransport.new("https://user:secret@my.domain.com/service?token=secret")
      client.write("request")
      http = instance_double(Net::HTTP)

      expect(Net::HTTP).to receive(:new).with("my.domain.com", 443).and_return(http)
      expect(http).to receive(:use_ssl=).with(true)
      expect(http).to receive(:verify_mode=).with(OpenSSL::SSL::VERIFY_PEER)
      expect_post(http, "/service?token=secret", "request", code: "204")

      expect { client.flush }.not_to raise_error
      expect { client.read_all(1) }.to raise_error(Thrift::TransportException) do |error|
        expect(error.message).to eq("Thrift::HTTPClientTransport reached EOF reading response from https(my.domain.com:443/service), HTTP status code 204")
      end
    end

    it "should send custom headers if defined" do
      @client.write "test"
      custom_headers = {"Cookie" => "Foo"}
      headers = DEFAULT_HEADERS.merge(custom_headers)

      @client.add_headers(custom_headers)
      expect(Net::HTTP).to receive(:new).with("my.domain.com", 80) do
        double("Net::HTTP").tap do |http|
          expect(http).to receive(:use_ssl=).with(false)
          expect_post(http, "/path/to/service?param=value", "test", headers, chunks: ["data"])
        end
      end
      @client.flush
    end

    it "should reset the outbuf on HTTP failures" do
      @client.write "test"

      expect(Net::HTTP).to receive(:new).with("my.domain.com", 80) do
        double("Net::HTTP").tap do |http|
          expect(http).to receive(:use_ssl=).with(false)
          expect(http).to receive(:request).with(kind_of(Net::HTTP::Post)) { raise Net::ReadTimeout }
        end
      end

      expect { @client.flush }.to raise_error(Net::ReadTimeout)
      expect(@client.instance_variable_get(:@outbuf)).to eq(Thrift::Bytes.empty_byte_buffer)
    end

    it "should raise TransportError on HTTP failures" do
      @client.write "test"

      expect(Net::HTTP).to receive(:new).with("my.domain.com", 80) do
        double("Net::HTTP").tap do |http|
          expect(http).to receive(:use_ssl=).with(false)
          response = expect_post(http, "/path/to/service?param=value", "test", code: "503", chunks: ["error page"])
          expect(response).not_to receive(:read_body)
        end
      end

      expect { @client.flush }.to raise_error(Thrift::TransportException)
    end

    it "should omit URL secrets from HTTP failure messages" do
      client = Thrift::HTTPClientTransport.new("https://user:secret@my.domain.com/path/to/service?token=secret")
      client.write "test"
      http = double("Net::HTTP")

      expect(Net::HTTP).to receive(:new).with("my.domain.com", 443).and_return(http)
      expect(http).to receive(:use_ssl=).with(true)
      expect(http).to receive(:verify_mode=).with(OpenSSL::SSL::VERIFY_PEER)
      expect_post(http, "/path/to/service?token=secret", "test", code: "503")

      expect { client.flush }.to raise_error(Thrift::TransportException) do |error|
        expect(error.message).to include("https(my.domain.com:443/path/to/service)")
        expect(error.message).not_to include("user", "secret", "token")
      end
    end
  end

  describe "ssl enabled" do
    before(:each) do
      @service_path = "/path/to/service?param=value"
      @server_uri = "https://my.domain.com"
    end

    it "should use SSL for https" do
      client = Thrift::HTTPClientTransport.new("#{@server_uri}#{@service_path}")

      client.write "test"

      expect(Net::HTTP).to receive(:new).with("my.domain.com", 443) do
        double("Net::HTTP").tap do |http|
          expect(http).to receive(:use_ssl=).with(true)
          expect(http).to receive(:verify_mode=).with(OpenSSL::SSL::VERIFY_PEER)
          expect_post(http, @service_path, "test", chunks: ["data"])
        end
      end
      client.flush
      expect(client.read(4)).to eq("data")
    end

    it "should set SSL verify mode when specified" do
      client = Thrift::HTTPClientTransport.new("#{@server_uri}#{@service_path}", {ssl_verify_mode: OpenSSL::SSL::VERIFY_NONE})

      client.write "test"
      expect(Net::HTTP).to receive(:new).with("my.domain.com", 443) do
        double("Net::HTTP").tap do |http|
          expect(http).to receive(:use_ssl=).with(true)
          expect(http).to receive(:verify_mode=).with(OpenSSL::SSL::VERIFY_NONE)
          expect_post(http, @service_path, "test", chunks: ["data"])
        end
      end
      client.flush
      expect(client.read(4)).to eq("data")
    end

    it "should set the SSL CA file when specified" do
      client = Thrift::HTTPClientTransport.new("#{@server_uri}#{@service_path}", {ssl_ca_file: "/path/to/ca.pem"})

      client.write "test"
      expect(Net::HTTP).to receive(:new).with("my.domain.com", 443) do
        double("Net::HTTP").tap do |http|
          expect(http).to receive(:use_ssl=).with(true)
          expect(http).to receive(:verify_mode=).with(OpenSSL::SSL::VERIFY_PEER)
          expect(http).to receive(:ca_file=).with("/path/to/ca.pem")
          expect_post(http, @service_path, "test", chunks: ["data"])
        end
      end
      client.flush
      expect(client.read(4)).to eq("data")
    end
  end

  context "response size and encoding" do
    def post(url, **opts)
      transport = Thrift::HTTPClientTransport.new(url, opts)
      transport.write("request")
      transport.flush
      transport
    end

    it "accepts a response of exactly max_response_size bytes" do
      listener, server = serve_once("HTTP/1.1 200 OK\r\nConnection: close\r\n\r\n#{"x" * 1024}")
      Timeout.timeout(10) do
        transport = post("http://127.0.0.1:#{listener.addr[1]}/", max_response_size: 1024)

        expect(transport.read_all(1024)).to eq("x" * 1024)
        server.value
      end
    ensure
      server.kill.join if server && server.alive?
      listener.close if listener
    end

    it "raises once a response without Content-Length passes max_response_size" do
      listener, server = serve_once("HTTP/1.1 200 OK\r\nConnection: close\r\n\r\n#{"x" * 1025}")
      Timeout.timeout(10) do
        transport = Thrift::HTTPClientTransport.new("http://127.0.0.1:#{listener.addr[1]}/", max_response_size: 1024)
        transport.write("request")

        expect { transport.flush }.to raise_error(Thrift::TransportException, "HTTP response larger than the maximum (1024)") do |error|
          expect(error.type).to eq(Thrift::TransportException::SIZE_LIMIT)
        end
        expect(transport.instance_variable_get(:@outbuf)).to be_empty
        expect { transport.read(1) }.to raise_error(Thrift::TransportException) do |error|
          expect(error.type).to eq(Thrift::TransportException::END_OF_FILE)
        end
      end
    ensure
      server.kill.join if server && server.alive?
      listener.close if listener
    end

    it "counts every chunk of a response toward max_response_size" do
      chunk = "x" * 600
      listener, server = serve_once("HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\nConnection: close\r\n\r\n" \
                                    "258\r\n#{chunk}\r\n258\r\n#{chunk}\r\n0\r\n\r\n")
      Timeout.timeout(10) do
        transport = Thrift::HTTPClientTransport.new("http://127.0.0.1:#{listener.addr[1]}/", max_response_size: 1024)
        transport.write("request")

        expect { transport.flush }.to raise_error(Thrift::TransportException, "HTTP response larger than the maximum (1024)") do |error|
          expect(error.type).to eq(Thrift::TransportException::SIZE_LIMIT)
        end
      end
    ensure
      server.kill.join if server && server.alive?
      listener.close if listener
    end

    it "raises promptly when a chunked response passes max_response_size in the middle of a chunk" do
      [false, true].each do |tls|
        # The chunk declares 4096 bytes, but the server sends 1025 and holds the connection.
        listener, server = serve_once("HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\n\r\n1000\r\n#{"x" * 1025}", hold: true, tls: tls)
        begin
          Timeout.timeout(5) do
            url = "#{tls ? "https" : "http"}://127.0.0.1:#{listener.addr[1]}/"
            transport = Thrift::HTTPClientTransport.new(url, max_response_size: 1024, ssl_ca_file: File.join(ssl_keys_dir, "server.crt"))
            transport.write("request")

            expect { transport.flush }.to raise_error(Thrift::TransportException, "HTTP response larger than the maximum (1024)") do |error|
              expect(error.type).to eq(Thrift::TransportException::SIZE_LIMIT)
            end
            server.value
          end
        ensure
          server.kill.join if server.alive?
          listener.close
        end
      end
    end

    it "raises before reading a body whose Content-Length passes max_response_size" do
      # The server sends no body and holds the connection: only the declared length can trigger the error.
      listener, server = serve_once("HTTP/1.1 200 OK\r\nContent-Length: 16384001\r\n\r\n", hold: true)
      Timeout.timeout(10) do
        transport = Thrift::HTTPClientTransport.new("http://127.0.0.1:#{listener.addr[1]}/")
        transport.write("request")

        expect { transport.flush }.to raise_error(Thrift::TransportException, "HTTP response larger than the maximum (16384000)") do |error|
          expect(error.type).to eq(Thrift::TransportException::SIZE_LIMIT)
        end
        server.value
      end
    ensure
      server.kill.join if server && server.alive?
      listener.close if listener
    end

    def expect_size_limit(transport, limit = 1024)
      expect { transport.flush }.to raise_error(Thrift::TransportException, "HTTP response larger than the maximum (#{limit})") do |error|
        expect(error.type).to eq(Thrift::TransportException::SIZE_LIMIT)
      end
    end

    it "decodes gzip, x-gzip and deflate responses and counts their decoded bytes toward max_response_size" do
      # Random bytes do not compress, so each body on the wire is larger than the limit.
      body = Random.new(1).bytes(1024)
      {"gzip" => Zlib.gzip(body), "x-gzip" => Zlib.gzip(body), "deflate" => Zlib::Deflate.deflate(body)}.each do |encoding, encoded|
        listener, server = serve_once("HTTP/1.1 200 OK\r\nContent-Encoding: #{encoding}\r\nContent-Length: #{encoded.bytesize}\r\n" \
                                      "Connection: close\r\n\r\n#{encoded}")
        begin
          Timeout.timeout(10) do
            transport = post("http://127.0.0.1:#{listener.addr[1]}/", max_response_size: 1024)

            expect(encoded.bytesize).to be > 1024
            expect(server.value["accept-encoding"]).to include("gzip")
            expect(transport.read_all(1024)).to eq(body)
          end
        ensure
          server.kill.join if server.alive?
          listener.close
        end
      end
    end

    it "counts the bytes received when Net::HTTP would not decode the response" do
      gzip = Zlib.gzip(Random.new(1).bytes(1024))
      [
        [{"Accept-Encoding" => "gzip"}, "200 OK", ""],
        [{}, "206 Partial Content", "Content-Range: bytes 0-#{gzip.bytesize - 1}/#{gzip.bytesize}\r\n"],
      ].each do |headers, status, range|
        [gzip.bytesize, gzip.bytesize - 1].each do |limit|
          listener, server = serve_once("HTTP/1.1 #{status}\r\nContent-Encoding: gzip\r\n#{range}Connection: close\r\n\r\n#{gzip}")
          begin
            Timeout.timeout(10) do
              transport = Thrift::HTTPClientTransport.new("http://127.0.0.1:#{listener.addr[1]}/", max_response_size: limit)
              transport.add_headers(headers)
              transport.write("request")

              if limit == gzip.bytesize
                transport.flush
                expect(transport.read_all(gzip.bytesize)).to eq(gzip.b)
              else
                expect_size_limit(transport, limit)
              end
            end
          ensure
            server.kill.join if server.alive?
            listener.close
          end
        end
      end
    end

    it "raises promptly once a gzip response decodes past max_response_size" do
      big = Zlib.gzip("\0" * 1_000_000)
      small = Zlib.gzip("x" * 1025)
      # Each chunk declares a whole gzip body, but the server holds the connection before the stream
      # ends: after half of a large stream, or after a stream that decodes to 1025 bytes but lacks
      # its 8-byte trailer, which zlib needs before it hands over such a small amount of output.
      [[big, big[0, big.bytesize / 2]], [small, small[0...-8]]].each do |whole, sent|
        response = "HTTP/1.1 200 OK\r\nContent-Encoding: gzip\r\nTransfer-Encoding: chunked\r\n\r\n#{whole.bytesize.to_s(16)}\r\n#{sent}"
        listener, server = serve_once(response, hold: true)
        begin
          Timeout.timeout(5) do
            transport = Thrift::HTTPClientTransport.new("http://127.0.0.1:#{listener.addr[1]}/", max_response_size: 1024)
            transport.write("request")

            expect_size_limit(transport)
            server.value
          end
        ensure
          server.kill.join if server.alive?
          listener.close
        end
      end
    end

    it "counts bytes after the end of a gzip stream toward max_response_size" do
      gzip = Zlib.gzip("data")
      [1020, 1021].each do |extra|
        [
          "Content-Length: #{gzip.bytesize + extra}\r\n\r\n#{gzip}#{"x" * extra}",
          "Transfer-Encoding: chunked\r\n\r\n#{gzip.bytesize.to_s(16)}\r\n#{gzip}\r\n#{extra.to_s(16)}\r\n#{"x" * extra}\r\n0\r\n\r\n",
        ].each do |rest|
          listener, server = serve_once("HTTP/1.1 200 OK\r\nContent-Encoding: gzip\r\nConnection: close\r\n#{rest}")
          begin
            Timeout.timeout(10) do
              transport = Thrift::HTTPClientTransport.new("http://127.0.0.1:#{listener.addr[1]}/", max_response_size: 1024)
              transport.write("request")

              if extra == 1020
                transport.flush
                expect(transport.read_all(4)).to eq("data")
                expect { transport.read(1) }.to raise_error(Thrift::TransportException)
              else
                expect_size_limit(transport)
              end
            end
          ensure
            server.kill.join if server.alive?
            listener.close
          end
        end
      end
    end

    it "returns a binary body when Net::HTTP is configured to set a response body encoding" do
      skip "Net::HTTP.default_configuration is unavailable" unless Net::HTTP.respond_to?(:default_configuration=)
      previous = Net::HTTP.default_configuration
      Net::HTTP.default_configuration = {response_body_encoding: Encoding::UTF_8}
      listener, server = serve_once("HTTP/1.1 200 OK\r\nContent-Length: 2\r\nConnection: close\r\n\r\nok")
      Timeout.timeout(10) do
        transport = post("http://127.0.0.1:#{listener.addr[1]}/")

        expect(transport.read_all(2)).to eq("ok".b)
      end
    ensure
      Net::HTTP.default_configuration = previous if Net::HTTP.respond_to?(:default_configuration=)
      server.kill.join if server && server.alive?
      listener.close if listener
    end

    it "rejects a max_response_size that is not a positive Integer" do
      [0, -1, 1.5, nil, "1024"].each do |size|
        expect { Thrift::HTTPClientTransport.new("http://localhost/", max_response_size: size) }
          .to raise_error(ArgumentError, /max_response_size/)
      end
    end
  end

  context "input lifetime" do
    it "releases real responses while idle and preserves unread data after a failed request", skip_jruby: "GC.start does not promise to collect unreachable objects on JRuby" do
      listener = TCPServer.new("127.0.0.1", 0)
      server = Thread.new do
        [200, 503, 200].each_with_index do |status, index|
          socket = listener.accept
          begin
            socket.gets
            headers = {}
            while (line = socket.gets) != "\r\n"
              key, value = line.split(":", 2)
              headers[key.downcase] = value.strip
            end
            socket.read(headers.fetch("content-length", "0").to_i)
            size = index == 0 ? 32_768 : 4
            socket.write("HTTP/1.1 #{status} Result\r\nContent-Length: #{size}\r\nConnection: close\r\n\r\n")
            if index == 0
              8.times { socket.write("x" * 4096) }
            else
              socket.write("next")
            end
          ensure
            socket.close
          end
        end
      end

      client_thread = nil
      Timeout.timeout(10) do
        # Discard request/response stack roots before checking transport ownership.
        client_thread = Thread.new do
          transport = Thrift::HTTPClientTransport.new("http://127.0.0.1:#{listener.addr[1]}/")
          transport.write("request")
          transport.flush
          expect(transport.read(1)).to eq("x")
          reference = WeakRef.new(transport.instance_variable_get(:@inbuf).string)
          transport.close
          transport.write("request")
          expect { transport.flush }.to raise_error(Thrift::TransportException, /HTTP status code 503/)
          7.times { expect(transport.read(4096)).to eq("x" * 4096) }
          expect(transport.read(4095)).to eq("x" * 4095)
          [transport, reference]
        end
        transport, reference = client_thread.value
        GC.start
        expect(transport.instance_variable_get(:@inbuf).string).to be_empty
        expect(reference.weakref_alive?).to be_falsey
        expect(transport.read(0)).to eq("")
        expect { transport.read(1) }.to raise_error(Thrift::TransportException, /HTTP status code 200/)
        transport.write("request")
        transport.flush
        expect(transport.read_all(4)).to eq("next")
        transport.close
        expect(transport.instance_variable_get(:@inbuf).string).to be_empty
        server.value
      end
    ensure
      client_thread.kill.join if client_thread && client_thread.alive?
      server.kill.join if server && server.alive?
      listener.close if listener
    end

    it "preserves response status when a byte read reaches EOF" do
      transport = Thrift::HTTPClientTransport.new("http://localhost/")
      transport.instance_variable_set(:@inbuf, StringIO.new("\xff".b))
      transport.instance_variable_set(:@response_code, 206)

      expect(transport.read_byte).to eq(255)
      expect(transport.instance_variable_get(:@inbuf).string).to be_empty
      expect { transport.read_byte }.to raise_error(Thrift::TransportException, /HTTP status code 206/) do |error|
        expect(error.type).to eq(Thrift::TransportException::END_OF_FILE)
      end
    end

    it "reports EOF when reading before any response" do
      transport = Thrift::HTTPClientTransport.new("http://localhost/")

      [-> { transport.read(1) }, -> { transport.read_byte }, -> { transport.read_all(4) }].each do |read|
        expect(&read).to raise_error(Thrift::TransportException) do |error|
          expect(error.type).to eq(Thrift::TransportException::END_OF_FILE)
        end
      end
    end
  end
end
