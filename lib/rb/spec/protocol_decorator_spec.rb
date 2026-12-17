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

describe Thrift::ProtocolDecorator do
  let(:decorator_class) do
    Class.new(Thrift::BaseProtocol) do
      include Thrift::ProtocolDecorator
    end
  end

  forwarded_methods = %i[
    trans
    write_message_begin write_message_end write_struct_begin write_struct_end
    write_field_begin write_field_end write_field_stop write_map_begin write_map_end
    write_list_begin write_list_end write_set_begin write_set_end
    write_bool write_byte write_i16 write_i32 write_i64 write_double write_string write_binary write_uuid
    read_message_begin read_message_end read_struct_begin read_struct_end
    read_field_begin read_field_end read_map_begin read_map_end
    read_list_begin read_list_end read_set_begin read_set_end
    read_bool read_byte read_i16 read_i32 read_i64 read_double read_string read_binary read_uuid
    skip_string
  ]
  forwarded_methods.each do |method|
    it "forwards #{method} with its arguments and returns the decorated protocol's result" do
      args = Array.new(decorator_class.instance_method(method).arity) { |i| :"arg#{i}" }
      result = Object.new
      protocol = double("Protocol")
      expect(protocol).to receive(method).with(*(args.empty? ? [no_args] : args)).and_return(result)

      expect(decorator_class.new(protocol).public_send(method, *args)).to equal(result)
    end
  end

  it "forwards skipped strings to the decorated protocol" do
    protocol = double("Protocol")
    decorator = decorator_class.new(protocol)

    expect(protocol).to receive(:skip_string)
    decorator.skip(Thrift::Types::STRING)
  end

  it "writes the bytes of the decorated JsonProtocol and reads them back" do
    value = SpecNamespace::NestedDefaults.new(
      nested_list: [[4, 5], []],
      nested_map: {"k" => ["a", "b"]},
      nested_set: Set[[9], [8, 7]],
      child: SpecNamespace::Hello.new(greeting: "hi"),
      text: "text",
      scalar: -3,
      data: "\x00\xFF".b,
      token: "ffeeddcc-bbaa-9988-7766-554433221100",
    )
    plain = Thrift::MemoryBufferTransport.new
    value.write(Thrift::JsonProtocol.new(plain))
    decorated = Thrift::MemoryBufferTransport.new
    value.write(decorator_class.new(Thrift::JsonProtocol.new(decorated)))
    bytes = decorated.read(decorated.available)
    expect(bytes).to eq(plain.read(plain.available))

    copy = SpecNamespace::NestedDefaults.new
    copy.read(decorator_class.new(Thrift::JsonProtocol.new(Thrift::MemoryBufferTransport.new(bytes))))
    expect(copy).to eq(value)
  end
end
