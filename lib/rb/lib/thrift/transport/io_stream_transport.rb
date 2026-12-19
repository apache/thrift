# encoding: ascii-8bit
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

# Very very simple implementation of wrapping two objects, one with a #read
# method and one with a #write method, into a transport for thrift.
#
# Assumes both objects are open, remain open, don't require flushing, etc.
#
module Thrift
  class IOStreamTransport < BaseTransport
    def initialize(input, output)
      @input = input
      @output = output
      # IO#read waits for sz bytes or the end of the input, which on a pipe or
      # socket can be never. readpartial returns what has arrived instead.
      @partial_reads = input.respond_to?(:readpartial)
    end

    def open?; not @input.closed? or not @output.closed? end

    # Returns up to sz bytes, or nil at the end of the input, as IO#read does.
    def read(sz)
      # Ask for at most one chunk; read_all calls read again for the remainder.
      want = [sz, READ_CHUNK_SIZE].min
      return @input.read(want) unless @partial_reads

      begin
        @input.readpartial(want)
      rescue EOFError
        nil
      end
    end

    def write(buf); @output.write(Bytes.force_binary_encoding(buf)) end

    def close
      @input.close
      @output.close
    end

    def to_io; @input end # we're assuming this is used in a IO.select for reading

    def to_s
      "iostream(input=#{@input},output=#{@output})"
    end
  end
end
