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

require "set"
require "thrift/struct_union"

module Thrift
  module Struct
    def initialize(d = {}, &block)
      # get a copy of the default values to work on, removing defaults in favor of arguments
      fields_with_defaults = fields_with_default_values.dup

      # check if the defaults is empty, or if there are no parameters for this
      # instantiation, and if so, don't bother overriding defaults.
      unless fields_with_defaults.empty? || d.empty?
        d.each_key do |name|
          fields_with_defaults.delete(name.to_s)
        end
      end

      # assign all the user-specified arguments
      unless d.empty?
        d.each do |name, value|
          unless name_to_id(name.to_s)
            raise Exception, "Unknown key given to #{self.class}.new: #{name}"
          end
          Thrift.check_type(value, struct_fields[name_to_id(name.to_s)], name) if Thrift.type_checking
          instance_variable_set("@#{name}", value)
        end
      end

      # assign all the default values
      unless fields_with_defaults.empty?
        fields_with_defaults.each do |name, default_value|
          instance_variable_set("@#{name}", Struct.copy_default_value(default_value))
        end
      end

      yield self if block
    end

    def fields_with_default_values
      fields_with_default_values = self.class.instance_variable_get(:@fields_with_default_values)
      unless fields_with_default_values
        fields_with_default_values = {}
        struct_fields.each do |fid, field_def|
          unless field_def[:default].nil?
            fields_with_default_values[field_def[:name]] = field_def[:default]
          end
        end
        self.class.instance_variable_set(:@fields_with_default_values, fields_with_default_values)
      end
      fields_with_default_values
    end

    def inspect(skip_optional_nulls = true)
      fields = []
      each_field do |fid, field_info|
        name = field_info[:name]
        value = instance_variable_get("@#{name}")
        unless skip_optional_nulls && field_info[:optional] && value.nil?
          fields << "#{name}:#{inspect_field(value, field_info)}"
        end
      end
      "<#{self.class} #{fields.join(", ")}>"
    end

    def read(iprot, remaining_depth = DEFAULT_RECURSION_DEPTH)
      raise ProtocolException.new(ProtocolException::DEPTH_LIMIT, "Maximum recursion depth exceeded") if remaining_depth <= 0
      unless instance_variables.empty?
        unread_fields = struct_fields.dup
        raise FrozenError, "can't modify frozen #{self.class}" if frozen? && !unread_fields.empty?
      end

      begin
        iprot.read_struct_begin
        loop do
          _, ftype, fid = iprot.read_field_begin
          break if (ftype == Types::STOP)
          unread_fields&.delete(fid) if handle_message(iprot, fid, ftype, remaining_depth)
          iprot.read_field_end
        end
        iprot.read_struct_end
      ensure
        # Reset omitted fields even after a failed read into a reused object.
        unread_fields&.each_value do |field|
          instance_variable_set("@#{field[:name]}", Struct.copy_default_value(field[:default]))
        end
      end
      validate
    end

    def write(oprot, remaining_depth = DEFAULT_RECURSION_DEPTH)
      raise ProtocolException.new(ProtocolException::DEPTH_LIMIT, "Maximum recursion depth exceeded") if remaining_depth <= 0
      validate
      oprot.write_struct_begin(self.class.name)
      each_field do |fid, field_info|
        name = field_info[:name]
        type = field_info[:type]
        value = instance_variable_get("@#{name}")
        unless value.nil?
          if is_container? type
            oprot.write_field_begin(name, type, fid)
            write_container(oprot, value, field_info, remaining_depth)
            oprot.write_field_end
          elsif type == Types::STRUCT
            oprot.write_field(field_info, fid, value, remaining_depth)
          else
            oprot.write_field(field_info, fid, value)
          end
        end
      end
      oprot.write_field_stop
      oprot.write_struct_end
    end

    def ==(other)
      return false unless other.instance_of?(self.class)
      each_field do |fid, field_info|
        name = field_info[:name]
        return false unless other.respond_to?(name) && send(name) == other.send(name)
      end
      true
    end

    # Hash and Set match keys with eql?. Each field is compared with eql? after an identity check, because the
    # readers store every NaN as Float::NAN and Float::NAN.eql?(Float::NAN) is false: a struct with a NaN field
    # then matches an equal one as a set element or map key. == keeps comparing the fields with ==.
    def eql?(other)
      return false unless self.class == other.class
      each_field do |fid, field_info|
        name = field_info[:name]
        mine = send(name)
        theirs = other.send(name)
        return false unless mine.equal?(theirs) || mine.eql?(theirs)
      end
      true
    end

    # This implementation of hash() is inspired by Apache's Java HashCodeBuilder class.
    def hash
      total = 17
      each_field do |fid, field_info|
        name = field_info[:name]
        value = send(name)
        total = ((total * 37) + value.hash) & 0xffffffff
      end
      total
    end

    def differences(other)
      diffs = []
      unless other.is_a?(self.class)
        diffs << "Different class!"
      else
        each_field do |fid, field_info|
          name = field_info[:name]
          diffs << "#{name} differs!" unless instance_variable_get("@#{name}") == other.instance_variable_get("@#{name}")
        end
      end
      diffs
    end

    def self.field_accessor(klass, field_info)
      field_name_sym = field_info[:name].to_sym
      klass.send :attr_reader, field_name_sym
      klass.send :define_method, "#{field_info[:name]}=" do |value|
        Thrift.check_type(value, field_info, field_info[:name]) if Thrift.type_checking
        instance_variable_set("@#{field_name_sym}", value)
      end
    end

    def self.generate_accessors(klass)
      klass::FIELDS.values.each do |field_info|
        field_accessor(klass, field_info)
        qmark_isset_method(klass, field_info)
      end
    end

    def self.qmark_isset_method(klass, field_info)
      klass.send :define_method, "#{field_info[:name]}?" do
        !send(field_info[:name].to_sym).nil?
      end
    end

    def <=>(other)
      if self.class == other.class
        each_field do |fid, field_info|
          v1 = send(field_info[:name])
          v1_set = !v1.nil?
          v2 = other.send(field_info[:name])
          v2_set = !v2.nil?
          if v1_set && !v2_set
            return -1
          elsif !v1_set && v2_set
            return 1
          elsif v1_set && v2_set
            cmp = v1 <=> v2
            if cmp != 0
              return cmp
            end
          end
        end
        0
      else
        self.class <=> other.class
      end
    end

    # Copy generated Thrift defaults, not arbitrary Ruby object graphs.
    # Container subclasses and custom Hash behavior are not preserved;
    # unrecognized objects are retained.
    def self.copy_default_value(value)
      case value
      when Numeric
        value
      when String
        value.dup
      when Array
        value.map { |element| copy_default_value(element) }
      when Hash
        value.each_with_object({}) do |(key, element), copy|
          copy[copy_default_value(key)] = copy_default_value(element)
        end
      when Set
        value.each_with_object(Set.new) { |element, copy| copy.add(copy_default_value(element)) }
      when Struct, Union
        copy = value.dup
        if value.is_a?(Union)
          copy.instance_variable_set(:@setfield, copy_default_value(value.get_set_field))
          copy.instance_variable_set(:@value, copy_default_value(value.get_value))
        else
          value.struct_fields.each_value do |field_info|
            ivar = "@#{field_info[:name]}"
            copy.instance_variable_set(ivar, copy_default_value(value.instance_variable_get(ivar)))
          end
        end
        copy
      else
        value
      end
    end

    protected

    def self.append_features(mod)
      if mod.ancestors.include? ::Exception
        mod.send :class_variable_set, :'@@__thrift_struct_real_initialize', mod.instance_method(:initialize)
        super
        # set up our custom initializer so `raise Xception, 'message'` works
        mod.send :define_method, :struct_initialize, mod.instance_method(:initialize)
        mod.send :define_method, :initialize, mod.instance_method(:exception_initialize)
      else
        super
      end
    end

    def exception_initialize(*args, &block)
      if args.size == 1 and args.first.is_a? Hash
        # looks like it's a regular Struct initialize
        method(:struct_initialize).call(args.first)
      else
        # call the Struct initializer first with no args
        # this will set our field default values
        method(:struct_initialize).call
        # now give it to the exception
        self.class.send(:class_variable_get, :'@@__thrift_struct_real_initialize').bind_call(self, *args, &block) if args.size > 0
        # self.class.instance_method(:initialize).bind(self).call(*args, &block)
      end
    end

    def handle_message(iprot, fid, ftype, remaining_depth)
      field = struct_fields[fid]
      if field and field[:type] == ftype
        value = read_field(iprot, field, remaining_depth)
        instance_variable_set("@#{field[:name]}", value)
        # A received field can legitimately result in false or nil.
        true
      else
        iprot.skip(ftype)
        false
      end
    end
  end
end
