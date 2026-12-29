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
require "thrift_spec_constants"

describe "Union" do
  describe Thrift::Union do
    it "reads a union whose field names are symbols" do
      union_class = Class.new(Thrift::Union) do
        include Thrift::Struct_Union

        const_set(:FIELDS, {1 => {type: Thrift::Types::I32, name: :count}})
        def struct_fields; self.class::FIELDS; end
        def validate; end
      end
      payload = "\x08\x00\x01\x00\x00\x00\x05\x00".b

      union = Thrift::Deserializer.new.deserialize(union_class.new, payload)

      expect(union.get_set_field).to eq(:count)
      expect(union.get_value).to eq(5)
    end

    it "converts the field name with to_sym when reading a union" do
      union_class = Class.new(Thrift::Union) do
        include Thrift::Struct_Union

        const_set(:FIELDS, {1 => {type: Thrift::Types::I32, name: 7}})
        def struct_fields; self.class::FIELDS; end
        def validate; end
      end
      payload = "\x08\x00\x01\x00\x00\x00\x05\x00".b

      expect { Thrift::Deserializer.new.deserialize(union_class.new, payload) }.to raise_error(NoMethodError, /to_sym/)
    end

    it "should return nil value in unset union" do
      union = SpecNamespace::My_union.new
      expect(union.get_set_field).to eq(nil)
      expect(union.get_value).to eq(nil)
    end

    it "should preserve legacy behavior for a false selector" do
      union = SpecNamespace::My_union.new(false)
      expect(union.get_set_field).to be false
      expect(union.get_value).to be_nil
    end

    [true, false].each do |type_checking|
      context "with type checking #{type_checking}" do
        before { Thrift.type_checking = type_checking }

        {
          "a String selector and value" => ["integer32", 25],
          "a Hash with a String key" => [{"integer32" => 25}],
        }.each do |form, arguments|
          it "should normalize String field names supplied as #{form}" do
            union = SpecNamespace::My_union.new(*arguments)
            other_union = SpecNamespace::My_union.new(integer32: 25)

            expect(union.get_set_field).to eq(:integer32)
            expect(union.integer32).to eq(25)
            expect(union.integer32?).to be true
            expect(union.some_characters?).to be false
            expect(union).to eq(other_union)
            expect(union.hash).to eq(other_union.hash)
            expect(union <=> other_union).to eq(0)
          end
        end
      end
    end

    {
      "constant" => -> { SpecNamespace::UNION_CONSTANT },
      "field default" => -> { SpecNamespace::StructWithUnionDefault.new.union_field },
    }.each do |source, build_union|
      it "should expose the selected field of a generated union #{source}" do
        union = build_union.call
        expect(union.get_set_field).to eq(:string_field)
        expect(union.string_field).to eq("default union value")
        expect(union.string_field?).to be true
        expect(union).to eq(SpecNamespace::TestUnion.new(string_field: "default union value"))
      end

      [Thrift::BinaryProtocol, Thrift::CompactProtocol, Thrift::JsonProtocol].each do |protocol_class|
        it "should preserve a generated union #{source} through #{protocol_class}" do
          union = build_union.call
          protocol = protocol_class.new(Thrift::MemoryBufferTransport.new)
          union.write(protocol)
          result = SpecNamespace::TestUnion.new
          result.read(protocol)

          expect(result.string_field).to eq("default union value")
          expect(result).to eq(union)
          expect(result.hash).to eq(union.hash)
        end
      end
    end

    it "should set a field and be accessible through get_value and the named field accessor" do
      union = SpecNamespace::My_union.new
      union.integer32 = 25
      expect(union.get_set_field).to eq(:integer32)
      expect(union.get_value).to eq(25)
      expect(union.integer32).to eq(25)
    end

    it "should work correctly when instantiated with static field constructors" do
      union = SpecNamespace::My_union.integer32(5)
      expect(union.get_set_field).to eq(:integer32)
      expect(union.integer32).to eq(5)
    end

    it "should raise for wrong set field" do
      union = SpecNamespace::My_union.new
      union.integer32 = 25
      expect { union.some_characters }.to raise_error(RuntimeError, "some_characters is not union's set field.")
    end

    it "should raise for wrong set field when hash initialized and type checking is off" do
      Thrift.type_checking = false
      union = SpecNamespace::My_union.new({incorrect_field: :incorrect})
      expect { Thrift::Serializer.new.serialize(union) }.to raise_error(Thrift::ProtocolException, "set_field is not valid for this union!") { |error|
        expect(error.type).to eq(Thrift::ProtocolException::INVALID_DATA)
      }
    end

    it "rejects a Hash with more than one field in the constructor" do
      expect { SpecNamespace::My_union.new(integer32: 25, some_characters: "blah!") }.to raise_error(StandardError, "SpecNamespace::My_union cannot be instantiated with more than one field!")
    end

    it "rejects an unknown field name in the constructor" do
      expect { SpecNamespace::My_union.new(:not_a_field, 25) }.to raise_error(StandardError, "SpecNamespace::My_union does not contain a field named not_a_field!")
    end

    it "rejects a field name with a nil value in the constructor" do
      expect { SpecNamespace::My_union.new(:integer32, nil) }.to raise_error(StandardError, "Union SpecNamespace::My_union cannot be instantiated with setfield and nil value!")
    end

    it "rejects a value without a field name in the constructor" do
      expect { SpecNamespace::My_union.new(nil, 25) }.to raise_error(StandardError, "Value provided, but no name!")
    end

    it "rejects a value of the wrong type in the constructor" do
      expect { SpecNamespace::My_union.new(:integer32, "25") }.to raise_error(Thrift::TypeError)
    end

    it "rejects a value of the wrong type in a field setter" do
      union = SpecNamespace::My_union.new(:integer32, 25)

      expect { union.integer32 = "25" }.to raise_error(Thrift::TypeError)
      expect(union.get_value).to eq(25)
    end

    it "validates before writing" do
      transport = Thrift::MemoryBufferTransport.new

      expect { SpecNamespace::My_union.new.write(Thrift::BinaryProtocol.new(transport)) }.to raise_error(Thrift::ProtocolException, "Union fields are not set.")
      expect(transport.available).to eq(0)
    end

    [Thrift::BinaryProtocol, Thrift::CompactProtocol].each do |protocol_class|
      it "rejects a payload with two fields through #{protocol_class}" do
        transport = Thrift::MemoryBufferTransport.new
        protocol = protocol_class.new(transport)
        protocol.write_struct_begin("My_union")
        protocol.write_field_begin("integer32", Thrift::Types::I32, 4)
        protocol.write_i32(25)
        protocol.write_field_end
        protocol.write_field_begin("some_characters", Thrift::Types::STRING, 7)
        protocol.write_string("blah!")
        protocol.write_field_end
        protocol.write_field_stop
        protocol.write_struct_end

        expect { SpecNamespace::My_union.new.read(protocol_class.new(transport)) }.to raise_error(Thrift::ProtocolException) { |error|
          expect(error.type).to eq(Thrift::ProtocolException::INVALID_DATA)
        }
      end
    end

    it "should not be equal to nil" do
      union = SpecNamespace::My_union.new
      expect(union).not_to eq(nil)
    end

    it "should not be equal with an empty String" do
      union = SpecNamespace::My_union.new
      expect(union).not_to eq("")
    end

    it "should not equate two different unions, i32 vs. string" do
      union = SpecNamespace::My_union.new(:integer32, 25)
      other_union = SpecNamespace::My_union.new(:some_characters, "blah!")
      expect(union).not_to eq(other_union)
    end

    it "matches a union that holds Float::NAN by eql?, not by ==" do
      union = SpecNamespace::My_union.new(:double_precision, Float::NAN)
      same_union = SpecNamespace::My_union.new(:double_precision, Float::NAN)

      expect(union).to eql(same_union)
      expect(union.hash).to eq(same_union.hash)
      expect(union == same_union).to be(false)
      expect(Set.new([union, same_union]).size).to eq(1)
      expect(union).not_to eql(SpecNamespace::My_union.new(:double_precision, 1.5))
    end

    it "should properly reset setfield and setvalue" do
      union = SpecNamespace::My_union.new(:integer32, 25)
      expect(union.get_set_field).to eq(:integer32)
      union.some_characters = "blah!"
      expect(union.get_set_field).to eq(:some_characters)
      expect(union.get_value).to eq("blah!")
      expect { union.integer32 }.to raise_error(RuntimeError, "integer32 is not union's set field.")
    end

    it "should not equate two different unions with different values" do
      union = SpecNamespace::My_union.new(:integer32, 25)
      other_union = SpecNamespace::My_union.new(:integer32, 400)
      expect(union).not_to eq(other_union)
    end

    it "should not equate two different unions with different fields" do
      union = SpecNamespace::My_union.new(:integer32, 25)
      other_union = SpecNamespace::My_union.new(:other_i32, 25)
      expect(union).not_to eq(other_union)
    end

    it "should equate two unions with the same UUID value" do
      union = SpecNamespace::My_union.new(:unique_id, "550e8400-e29b-41d4-a716-446655440000")
      other_union = SpecNamespace::My_union.new(:unique_id, "550e8400-e29b-41d4-a716-446655440000")
      expect(union).to eq(other_union)
    end

    it "should not equate two unions with different UUID values" do
      union = SpecNamespace::My_union.new(:unique_id, "550e8400-e29b-41d4-a716-446655440000")
      other_union = SpecNamespace::My_union.new(:unique_id, "6ba7b810-9dad-11d1-80b4-00c04fd430c8")
      expect(union).not_to eq(other_union)
    end

    it "should not equate UUID union with different field type" do
      union = SpecNamespace::My_union.new(:unique_id, "550e8400-e29b-41d4-a716-446655440000")
      other_union = SpecNamespace::My_union.new(:some_characters, "550e8400-e29b-41d4-a716-446655440000")
      expect(union).not_to eq(other_union)
    end

    it "should inspect properly" do
      union = SpecNamespace::My_union.new(:integer32, 25)
      expect(union.inspect).to eq("<SpecNamespace::My_union integer32: 25>")
    end

    it "should not allow setting with instance_variable_set" do
      union = SpecNamespace::My_union.new(:integer32, 27)
      union.instance_variable_set(:@some_characters, "hallo!")
      expect(union.get_set_field).to eq(:integer32)
      expect(union.get_value).to eq(27)
      expect { union.some_characters }.to raise_error(RuntimeError, "some_characters is not union's set field.")
    end

    it "should serialize to binary correctly" do
      trans = Thrift::MemoryBufferTransport.new
      proto = Thrift::BinaryProtocol.new(trans)

      union = SpecNamespace::My_union.new(:integer32, 25)
      union.write(proto)

      other_union = SpecNamespace::My_union.new(:integer32, 25)
      other_union.read(proto)
      expect(other_union).to eq(union)
    end

    it "should serialize to json correctly" do
      trans = Thrift::MemoryBufferTransport.new
      proto = Thrift::JsonProtocol.new(trans)

      union = SpecNamespace::My_union.new(:integer32, 25)
      union.write(proto)

      other_union = SpecNamespace::My_union.new(:integer32, 25)
      other_union.read(proto)
      expect(other_union).to eq(union)
    end

    [Thrift::BinaryProtocol, Thrift::CompactProtocol, Thrift::JsonProtocol].each do |protocol_class|
      it "should round-trip a binary field through #{protocol_class}" do
        bin = "\xff\x00\x80".b
        protocol = protocol_class.new(Thrift::MemoryBufferTransport.new)
        SpecNamespace::TestUnion.new(binary_field: bin).write(protocol)
        result = SpecNamespace::TestUnion.new
        result.read(protocol)

        expect(result.binary_field).to eq(bin)
        expect(result.binary_field.encoding).to eq(Encoding::BINARY)
      end
    end

    it "should write a binary field to json as base64" do
      trans = Thrift::MemoryBufferTransport.new
      SpecNamespace::TestUnion.new(binary_field: "abc".b).write(Thrift::JsonProtocol.new(trans))
      expect(trans.read(trans.available)).to eq('{"5":{"str":"YWJj"}}')
    end

    it "should raise when validating unset union" do
      union = SpecNamespace::My_union.new
      expect { union.validate }.to raise_error(Thrift::ProtocolInvalidData, "Union fields are not set.") { |error|
        expect(error.type).to eq(Thrift::ProtocolException::INVALID_DATA)
      }

      other_union = SpecNamespace::My_union.new(:integer32, 1)
      expect { other_union.validate }.not_to raise_error
    end

    it "keeps an enum value the IDL does not define when reading and writing" do
      bytes = "\x08\x00\x04\x00\x00\x00\x07\x00".b
      union = SpecNamespace::TestUnion.new
      Thrift::Deserializer.new.deserialize(union, bytes)

      expect(union.get_set_field).to eq(:enum_field)
      expect(union.get_value).to eq(7)
      expect(Thrift::Serializer.new.serialize(union)).to eq(bytes)
    end

    it "should properly serialize and match structs with a union" do
      union = SpecNamespace::My_union.new(:integer32, 26)
      swu = SpecNamespace::Struct_with_union.new(fun_union: union)

      trans = Thrift::MemoryBufferTransport.new
      proto = Thrift::CompactProtocol.new(trans)

      swu.write(proto)

      other_union = SpecNamespace::My_union.new(:some_characters, "hello there")
      swu2 = SpecNamespace::Struct_with_union.new(fun_union: other_union)

      expect(swu2).not_to eq(swu)

      swu2.read(proto)
      expect(swu2).to eq(swu)
    end

    it "should support old style constructor" do
      union = SpecNamespace::My_union.new(integer32: 26)
      expect(union.get_set_field).to eq(:integer32)
      expect(union.get_value).to eq(26)
    end

    it "should not throw an error when inspected and unset" do
      expect { SpecNamespace::TestUnion.new.inspect }.not_to raise_error
    end

    it "should print enum value name when inspected" do
      expect(SpecNamespace::My_union.new(some_enum: SpecNamespace::SomeEnum::ONE).inspect).to eq("<SpecNamespace::My_union some_enum: ONE (0)>")

      expect(SpecNamespace::My_union.new(my_map: {SpecNamespace::SomeEnum::ONE => [SpecNamespace::SomeEnum::TWO]}).inspect).to eq("<SpecNamespace::My_union my_map: {ONE (0): [TWO (1)]}>")
    end

    it "should offer field? methods" do
      expect(SpecNamespace::My_union.new.some_enum?).to be_falsey
      expect(SpecNamespace::My_union.new(some_enum: SpecNamespace::SomeEnum::ONE).some_enum?).to be_truthy
      expect(SpecNamespace::My_union.new(im_true: false).im_true?).to be_truthy
      expect(SpecNamespace::My_union.new(im_true: true).im_true?).to be_truthy
    end

    it "should pretty print binary fields" do
      expect(SpecNamespace::TestUnion.new(binary_field: "\001\002\003").inspect).to eq("<SpecNamespace::TestUnion binary_field: 010203>")
    end

    it "should be comparable" do
      relationships = [
        [0,   -1, -1, -1, -1, -1],
        [1,   0,  -1, -1, -1, -1],
        [1,   1,  0,  -1, -1, -1],
        [1,   1,  1,  0,  -1, -1],
        [1,   1,  1,  1,  0,  -1],
        [1,   1,  1,  1,  1,  0],
      ]

      objs = [
        SpecNamespace::TestUnion.new(:string_field, "blah"),
        SpecNamespace::TestUnion.new(:string_field, "blahblah"),
        SpecNamespace::TestUnion.new(:i32_field, 1),
        SpecNamespace::TestUnion.new(:uuid_field, "550e8400-e29b-41d4-a716-446655440000"),
        SpecNamespace::TestUnion.new(:uuid_field, "6ba7b810-9dad-11d1-80b4-00c04fd430c8"),
        SpecNamespace::TestUnion.new,
      ]

      objs.size.times do |y|
        objs.size.times do |x|
          # puts "#{objs[y].inspect} <=> #{objs[x].inspect} should == #{relationships[y][x]}"
          expect(objs[y] <=> objs[x]).to eq(relationships[y][x])
        end
      end
    end

    it "should handle UUID as union value" do
      union = SpecNamespace::My_union.new
      union.unique_id = "ffffffff-ffff-ffff-ffff-ffffffffffff"

      trans = Thrift::MemoryBufferTransport.new
      prot = Thrift::CompactProtocol.new(trans)

      union.write(prot)

      result = SpecNamespace::My_union.new
      result.read(prot)

      expect(result.unique_id).to eq("ffffffff-ffff-ffff-ffff-ffffffffffff")
      expect(result.get_set_field).to eq(:unique_id)
    end

    it "should normalize UUID case in union" do
      union = SpecNamespace::My_union.new
      union.unique_id = "550E8400-E29B-41D4-A716-446655440000"

      trans = Thrift::MemoryBufferTransport.new
      prot = Thrift::BinaryProtocol.new(trans)

      union.write(prot)

      result = SpecNamespace::My_union.new
      result.read(prot)

      expect(result.unique_id).to eq("550e8400-e29b-41d4-a716-446655440000")
    end
  end
end
