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

require "spec_helper"

describe Thrift::MultiplexedProtocol do
  it "keeps its configured service name when formatted for diagnostics" do
    transport = Thrift::MemoryBufferTransport.new
    protocol = Thrift::MultiplexedProtocol.new(Thrift::BinaryProtocol.new(transport), "Calculator")

    expect(protocol.to_s).to eq("multiplexed(binary(memory))")
    expect(protocol.to_s).to eq("multiplexed(binary(memory))")

    protocol.write_message_begin("add", Thrift::MessageTypes::CALL, 7)

    name, type, seqid = Thrift::BinaryProtocol.new(transport).read_message_begin
    expect([name, type, seqid]).to eq(["Calculator:add", Thrift::MessageTypes::CALL, 7])
  end

  {
    Thrift::MessageTypes::ONEWAY => "Calculator:add",
    Thrift::MessageTypes::REPLY => "add",
    Thrift::MessageTypes::EXCEPTION => "add",
  }.each do |type, written_name|
    it "writes the name of a message of type #{type} as #{written_name}" do
      transport = Thrift::MemoryBufferTransport.new
      Thrift::MultiplexedProtocol.new(Thrift::BinaryProtocol.new(transport), "Calculator").write_message_begin("add", type, 8)

      expect(Thrift::BinaryProtocol.new(transport).read_message_begin).to eq([written_name, type, 8])
    end
  end
end
