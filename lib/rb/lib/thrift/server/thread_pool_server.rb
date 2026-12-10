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

require "thread"

module Thrift
  class ThreadPoolServer < BaseServer
    def initialize(processor, server_transport, transport_factory = nil, protocol_factory = nil, num = 20, logger: nil)
      super(processor, server_transport, transport_factory, protocol_factory, logger: logger)
      @thread_q = SizedQueue.new(num)
      @exception_q = Queue.new
      @running = false
    end

    ## exceptions that happen in worker threads will be relayed here and
    ## must be caught. 'retry' can be used to continue. (threads will
    ## continue to run while the exception is being handled.) errors from
    ## closing a client connection are logged instead, and a client that
    ## goes away before it is accepted is skipped, as under serve. returns
    ## nil once serve returns after the server transport is closed.
    def rescuable_serve
      unless @running
        # Set before the server starts, so that its workers relay their exceptions.
        @running = true
        Thread.new do
          Thread.current.name = "thrift.server"
          serve
          # Tells the caller that serve has returned.
          @exception_q.push(nil)
        end
      end
      error = @exception_q.pop
      raise error if error

      @running = false
      nil
    end

    ## an error while serving one client is logged and closes only that
    ## client's connection. any other exception in a worker thread is logged
    ## and causes that thread to die and another to be spawned in its place.
    ## (under rescuable_serve, such exceptions are relayed instead of logged.)
    ## an error from closing a client connection is logged in both modes and
    ## does not end the worker. a client that resets the connection or fails
    ## the TLS handshake before it is accepted is skipped in both modes.
    ## once the server transport is closed, no worker is started in place
    ## of one that ends, and serve returns after the running workers end.
    def serve
      @server_transport.listen
      next_worker_id = 0
      accepting = true

      begin
        loop do
          @thread_q.push(:token)
          break unless accepting

          Thread.new(next_worker_id) do |worker_id|
            Thread.current.name = "thrift.pool.#{worker_id}"
            accept_clients do |client|
              trans = @transport_factory.get_transport(client)
              prot = @protocol_factory.get_protocol(trans)
              begin
                loop do
                  @processor.process(prot, prot)
                end
              rescue Thrift::TransportException, Thrift::ProtocolException
              rescue => e
                # rescuable_serve relays the exception to its caller.
                raise if @running

                # Under serve, as in SimpleServer: log the error, close this
                # connection, and keep accepting clients.
                @logger.error("Error while serving a client connection: #{e.inspect}")
              ensure
                begin
                  trans.close
                rescue Thrift::TransportException => e
                  # Closing can fail to flush a reply to a client that has gone away.
                  @logger.debug("Error while closing a client connection: #{e.inspect}")
                rescue => e
                  @logger.error("Error while closing a client connection: #{e.inspect}")
                end
              end
            end
          rescue => e
            if e.is_a?(IOError) && @server_transport.closed?
              # accept raises IOError once the server transport is closed.
              accepting = false
            elsif @running
              # Only rescuable_serve reads the queue; under serve it would only grow.
              @exception_q.push(e)
            else
              @logger.error("Error in thread pool worker: #{e.inspect}")
            end
          ensure
            @thread_q.pop # thread died!
          end
          next_worker_id += 1
        end
        # This loop holds one token; each running worker gives its token
        # back as it ends. Once all are back, no worker is left.
        (@thread_q.max - 1).times { @thread_q.push(:token) }
        @thread_q.clear
        nil
      ensure
        @server_transport.close
      end
    end

    def to_s
      "threadpool(#{super})"
    end
  end
end
