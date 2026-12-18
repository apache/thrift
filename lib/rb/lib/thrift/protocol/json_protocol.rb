# encoding: UTF-8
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

module Thrift
  class LookaheadReader
    def initialize(trans)
      @trans = trans
      @hasData = false
      @data = nil
    end

    def byte_reads?
      @trans.respond_to?(:read_byte)
    end

    def read_byte
      if @hasData
        read.getbyte(0)
      else
        @trans.read_byte
      end
    end

    def read
      if @hasData
        @hasData = false
      else
        @data = @trans.read(1)
      end

      if @data.nil? || @data.empty?
        raise TransportException.new(TransportException::END_OF_FILE, "No more data available")
      end
      @data
    end

    def peek
      if !@hasData
        @data = @trans.read(1)
      end
      @hasData = true
      @data
    end
  end

  #
  # Class to serve as base JSON context and as base class for other context
  # implementations
  #
  class JSONContext
    @@kJSONElemSeparator = ","
    #
    # Write context data to the trans. Default is to do nothing.
    #
    def write(trans)
    end

    #
    # Read context data from the trans. Default is to do nothing.
    #
    def read(reader)
    end

    #
    # Return true if numbers need to be escaped as strings in this context.
    # Default behavior is to return false.
    #
    def escapeNum
      false
    end
  end

  # Context class for object member key-value pairs
  class JSONPairContext < JSONContext
    @@kJSONPairSeparator = ":"

    def initialize
      @first = true
      @colon = true
    end

    def write(trans)
      if @first
        @first = false
        @colon = true
      else
        trans.write(@colon ? @@kJSONPairSeparator : @@kJSONElemSeparator)
        @colon = !@colon
      end
    end

    def read(reader)
      if @first
        @first = false
        @colon = true
      else
        ch = (@colon ? @@kJSONPairSeparator : @@kJSONElemSeparator)
        @colon = !@colon
        JsonProtocol::read_syntax_char(reader, ch)
      end
    end

    # Numbers must be turned into strings if they are the key part of a pair
    def escapeNum
      @colon
    end
  end

  # Context class for lists
  class JSONListContext < JSONContext
    def initialize
      @first = true
    end

    def write(trans)
      if @first
        @first = false
      else
        trans.write(@@kJSONElemSeparator)
      end
    end

    def read(reader)
      if @first
        @first = false
      else
        JsonProtocol::read_syntax_char(reader, @@kJSONElemSeparator)
      end
    end
  end

  class JsonProtocol < BaseProtocol
    # Handling for characters below 0x30: 0 uses "\u00xx", 1 is literal,
    # and a String is the suffix of a backslash escape.
    JSON_CHAR_TABLE = [
      # 0 1 2 3 4 5 6 7 8 9 A B C D E F
      0, 0, 0, 0, 0, 0, 0, 0, "b", "t", "n", 0, "f", "r", 0, 0, # 0
      0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, # 1
      1, 1, '"', 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, # 2
    ].freeze
    private_constant :JSON_CHAR_TABLE

    # Characters and decoded values share the same order.
    # JSON permits the optional solidus escape "\/"; see RFC 8259, section 7.
    JSON_ESCAPE_CHARS = "\"\\/bfnrt"
    JSON_ESCAPE_VALUES = ["\"", "\\", "/", "\b", "\f", "\n", "\r", "\t"].map { |ch| ch.b.freeze }.freeze
    private_constant :JSON_ESCAPE_CHARS, :JSON_ESCAPE_VALUES

    BYTE_MIN = -(2**7)
    BYTE_MAX = (2**7) - 1
    I16_MIN = -(2**15)
    I16_MAX = (2**15) - 1
    I32_MIN = -(2**31)
    I32_MAX = (2**31) - 1
    I64_MIN = -(2**63)
    I64_MAX = (2**63) - 1
    JSON_INTEGER = /\A-?(?:0|[1-9][0-9]*)\z/
    # The length of the longest i64, -9223372036854775808.
    MAX_JSON_INTEGER_LENGTH = 20
    JSON_NUMBER = /\A-?(?:0|[1-9][0-9]*)(?:\.[0-9]+)?(?:[eE][+-]?[0-9]+)?\z/

    attr_reader :max_string_size

    @@kJSONObjectStart = "{"
    @@kJSONObjectEnd = "}"
    @@kJSONArrayStart = "["
    @@kJSONArrayEnd = "]"
    @@kJSONNewline = '\n'
    @@kJSONBackslash = "\\"
    @@kJSONStringDelimiter = '"'

    @@kThriftVersion1 = 1

    @@kThriftNan = "NaN"
    @@kThriftInfinity = "Infinity"
    @@kThriftNegativeInfinity = "-Infinity"

    def initialize(trans, max_string_size: DEFAULT_MAX_STRING_SIZE)
      BaseProtocol.validate_max_string_size(max_string_size)
      super(trans)
      @max_string_size = max_string_size
      @context = JSONContext.new
      @contexts = Array.new
      @reader = LookaheadReader.new(trans)
      @reset_message_size = trans.respond_to?(:message_boundaries?) && trans.message_boundaries?
    end

    def get_type_name_for_type_id(id)
      case id
      when Types::BOOL
        "tf"
      when Types::BYTE
        "i8"
      when Types::I16
        "i16"
      when Types::I32
        "i32"
      when Types::I64
        "i64"
      when Types::DOUBLE
        "dbl"
      when Types::STRING
        "str"
      when Types::STRUCT
        "rec"
      when Types::MAP
        "map"
      when Types::SET
        "set"
      when Types::LIST
        "lst"
      when Types::UUID
        "uid"
      else
        raise ProtocolException.new(ProtocolException::INVALID_DATA, "Unknown type id: #{id}")
      end
    end

    def get_type_id_for_type_name(name)
      case name
      when "tf" then Types::BOOL
      when "i8" then Types::BYTE
      when "i16" then Types::I16
      when "i32" then Types::I32
      when "i64" then Types::I64
      when "dbl" then Types::DOUBLE
      when "str" then Types::STRING
      when "rec" then Types::STRUCT
      when "map" then Types::MAP
      when "set" then Types::SET
      when "lst" then Types::LIST
      when "uid" then Types::UUID
      else
        raise ProtocolException.new(ProtocolException::INVALID_DATA, "Unknown type name: #{name.inspect}")
      end
    end

    # Static helper functions

    # Read 1 character from the trans and verify that it is the expected character ch.
    # Throw a protocol exception if it is not.
    def self.read_syntax_char(reader, ch)
      ch2 = reader.read
      if (ch2 != ch)
        raise ProtocolException.new(ProtocolException::INVALID_DATA, "Expected '#{ch}' got '#{ch2}'.")
      end
    end

    # Return true if the character ch is in [-+0-9.Ee]; false otherwise
    def is_json_numeric(ch)
      case ch
      when "+", "-", ".", "0".."9", "E", "e"
        true
      else
        false
      end
    end

    def push_context(context)
      @contexts.push(@context)
      @context = context
    end

    def pop_context
      @context = @contexts.pop
    end

    # Write the character ch as a JSON escape sequence ("\u00xx")
    def write_json_escape_char(ch)
      trans.write('\\u')
      ch_value = ch.getbyte(0)
      trans.write(ch_value.to_s(16).rjust(4, "0"))
    end

    # Write the character ch as part of a JSON string, escaping as appropriate.
    def write_json_char(ch)
      ch_value = ch.getbyte(0)
      if (ch_value >= 0x30)
        if (ch == @@kJSONBackslash) # Only special character >= 0x30 is '\'
          trans.write(@@kJSONBackslash)
          trans.write(@@kJSONBackslash)
        else
          trans.write(ch)
        end
      else
        outCh = JSON_CHAR_TABLE[ch_value]
        # Check if regular character, backslash escaped, or JSON escaped
        if outCh.kind_of? String
          trans.write(@@kJSONBackslash)
          trans.write(outCh)
        elsif outCh == 1
          trans.write(ch)
        else
          write_json_escape_char(ch)
        end
      end
    end

    # Write out the contents of the string str as a JSON string, escaping characters as appropriate.
    def write_json_string(str)
      str = normalize_json_string(str)
      @context.write(trans)
      trans.write(@@kJSONStringDelimiter)
      str.each_char do |ch|
        write_json_char(ch)
      end
      trans.write(@@kJSONStringDelimiter)
    end

    # Write out the contents of the string as JSON string, base64-encoding
    # the string's contents, and escaping as appropriate
    def write_json_base64(str)
      @context.write(trans)
      trans.write(@@kJSONStringDelimiter)
      trans.write([str].pack("m0"))
      trans.write(@@kJSONStringDelimiter)
    end

    # Convert the given integer type to a JSON number, or a string
    # if the context requires it (eg: key in a map pair).
    def write_json_integer(num)
      @context.write(trans)
      escapeNum = @context.escapeNum
      if escapeNum
        trans.write(@@kJSONStringDelimiter)
      end
      trans.write(num.to_s)
      if escapeNum
        trans.write(@@kJSONStringDelimiter)
      end
    end

    # Convert the given double to a JSON string, which is either the number,
    # "NaN" or "Infinity" or "-Infinity".
    def write_json_double(num)
      # Accept any Numeric, as Binary and Compact do through pack("G")
      raise ::TypeError, "can't convert #{num.class} into Float" unless num.is_a?(Numeric)
      num = Float(num)

      @context.write(trans)
      # Normalize output of thrift::to_string for NaNs and Infinities
      special = false
      if num.nan?
        special = true
        val = @@kThriftNan
      elsif num.infinite?
        special = true
        val = @@kThriftInfinity
        if (num < 0.0)
          val = @@kThriftNegativeInfinity
        end
      else
        val = num.to_s
      end

      escapeNum = special || @context.escapeNum
      if escapeNum
        trans.write(@@kJSONStringDelimiter)
      end
      trans.write(val)
      if escapeNum
        trans.write(@@kJSONStringDelimiter)
      end
    end

    def write_json_object_start
      @context.write(trans)
      trans.write(@@kJSONObjectStart)
      push_context(JSONPairContext.new)
    end

    def write_json_object_end
      pop_context
      trans.write(@@kJSONObjectEnd)
    end

    def write_json_array_start
      @context.write(trans)
      trans.write(@@kJSONArrayStart)
      push_context(JSONListContext.new)
    end

    def write_json_array_end
      pop_context
      trans.write(@@kJSONArrayEnd)
    end

    def write_message_begin(name, type, seqid)
      raise ::TypeError, "integer argument expected" unless type.is_a?(Integer)
      raise RangeError if type < BYTE_MIN || type > BYTE_MAX
      raise ::TypeError, "integer argument expected" unless seqid.is_a?(Integer)
      raise RangeError if seqid < I32_MIN || seqid > I32_MAX

      write_json_array_start
      write_json_integer(@@kThriftVersion1)
      write_json_string(name)
      write_json_integer(type)
      write_json_integer(seqid)
    end

    def write_message_end
      write_json_array_end
    end

    def write_struct_begin(name)
      write_json_object_start
    end

    def write_struct_end
      write_json_object_end
    end

    def write_field_begin(name, type, id)
      raise ::TypeError, "integer argument expected" unless id.is_a?(Integer)
      raise RangeError if id < I16_MIN || id > I16_MAX

      write_json_integer(id)
      write_json_object_start
      write_json_string(get_type_name_for_type_id(type))
    end

    def write_field_end
      write_json_object_end
    end

    def write_field_stop; nil; end

    def write_map_begin(ktype, vtype, size)
      raise ::TypeError, "integer argument expected" unless size.is_a?(Integer)
      raise RangeError if size < 0 || size > I32_MAX

      write_json_array_start
      write_json_string(get_type_name_for_type_id(ktype))
      write_json_string(get_type_name_for_type_id(vtype))
      write_json_integer(size)
      write_json_object_start
    end

    def write_map_end
      write_json_object_end
      write_json_array_end
    end

    def write_list_begin(etype, size)
      raise ::TypeError, "integer argument expected" unless size.is_a?(Integer)
      raise RangeError if size < 0 || size > I32_MAX

      write_json_array_start
      write_json_string(get_type_name_for_type_id(etype))
      write_json_integer(size)
    end

    def write_list_end
      write_json_array_end
    end

    def write_set_begin(etype, size)
      raise ::TypeError, "integer argument expected" unless size.is_a?(Integer)
      raise RangeError if size < 0 || size > I32_MAX

      write_json_array_start
      write_json_string(get_type_name_for_type_id(etype))
      write_json_integer(size)
    end

    def write_set_end
      write_json_array_end
    end

    def write_bool(bool)
      write_json_integer(bool ? 1 : 0)
    end

    def write_byte(byte)
      raise ::TypeError, "integer argument expected" unless byte.is_a?(Integer)
      raise RangeError if byte < BYTE_MIN || byte > BYTE_MAX
      write_json_integer(byte)
    end

    def write_i16(i16)
      raise ::TypeError, "integer argument expected" unless i16.is_a?(Integer)
      raise RangeError if i16 < I16_MIN || i16 > I16_MAX
      write_json_integer(i16)
    end

    def write_i32(i32)
      raise ::TypeError, "integer argument expected" unless i32.is_a?(Integer)
      raise RangeError if i32 < I32_MIN || i32 > I32_MAX
      write_json_integer(i32)
    end

    def write_i64(i64)
      raise ::TypeError, "integer argument expected" unless i64.is_a?(Integer)
      raise RangeError if i64 < I64_MIN || i64 > I64_MAX
      write_json_integer(i64)
    end

    def write_double(dub)
      write_json_double(dub)
    end

    def write_string(str)
      write_json_string(str)
    end

    def write_binary(str)
      write_json_base64(str)
    end

    def write_uuid(uuid)
      UUID.validate_uuid!(uuid)
      write_json_string(uuid.downcase)
    end

    ##
    # Reading functions
    ##

    # Reads 1 byte and verifies that it matches ch.
    def read_json_syntax_char(ch)
      JsonProtocol::read_syntax_char(@reader, ch)
    end

    def read_json_escape_char
      code_unit = read_unicode_code_unit

      if code_unit.between?(0xD800, 0xDBFF)
        slash = @reader.read
        marker = @reader.read
        invalid_unicode!("Unpaired UTF-16 high surrogate") unless slash == "\\" && marker == "u"

        low_surrogate = read_unicode_code_unit
        invalid_unicode!("Unpaired UTF-16 high surrogate") unless low_surrogate.between?(0xDC00, 0xDFFF)
        codepoint = 0x10000 + ((code_unit - 0xD800) << 10) + (low_surrogate - 0xDC00)
        [codepoint].pack("U")
      elsif code_unit.between?(0xDC00, 0xDFFF)
        invalid_unicode!("Unpaired UTF-16 low surrogate")
      else
        [code_unit].pack("U")
      end
    rescue TransportException => e
      raise unless e.type == TransportException::END_OF_FILE

      invalid_unicode!("Incomplete Unicode escape")
    end

    # Decodes a JSON string, including unescaping, and returns the string via str
    def read_json_string(skipContext = false)
      if !skipContext
        @context.read(@reader)
      end
      read_json_syntax_char(@@kJSONStringDelimiter)
      str = Bytes.empty_byte_buffer
      ch = @reader.read
      return decode_json_string(str) if ch == @@kJSONStringDelimiter

      # nil: unchecked, false: unavailable, true: enabled.
      byte_reads = nil
      delimiter = @@kJSONStringDelimiter
      backslash = @@kJSONBackslash
      while true
        if (ch == backslash)
          ch = @reader.read
          if (ch == "u")
            ch = Bytes.force_binary_encoding(read_json_escape_char)
          else
            pos = JSON_ESCAPE_CHARS.index(ch)
            if pos.nil? # not found
              raise ProtocolException.new(ProtocolException::INVALID_DATA, "Expected control char, got '#{ch}'.")
            end
            ch = JSON_ESCAPE_VALUES[pos]
          end
        elsif (byte_reads ? ch : ch.getbyte(0)) < 0x20
          raise ProtocolException.new(ProtocolException::INVALID_DATA, "Unescaped control character in JSON string")
        elsif !byte_reads
          ch = Bytes.force_binary_encoding(ch)
        end
        str << ch
        size = str.bytesize
        check_string_size(size)
        # Avoid byte-read setup for tiny strings; select once per value.
        if byte_reads.nil? && size >= 16
          byte_reads = @reader.is_a?(LookaheadReader) && @reader.byte_reads?
          if byte_reads
            delimiter = @@kJSONStringDelimiter.getbyte(0)
            backslash = @@kJSONBackslash.getbyte(0)
          end
        end
        ch = byte_reads ? @reader.read_byte : @reader.read
        break if ch == delimiter
      end
      decode_json_string(str)
    end

    # Reads a block of base64 characters, decoding it, and returns via str
    def read_json_base64
      str = read_json_string
      m = str.length % 4
      if m != 0
        # Add missing padding
        (4 - m).times do
          str += "="
        end
      end
      begin
        str.unpack1("m0")
      rescue ArgumentError
        raise ProtocolException.new(ProtocolException::INVALID_DATA, "Invalid Base64 data")
      end
    end

    # Reads a sequence of characters, stopping at the first one that is not
    # a valid JSON numeric character. With max_length, raises instead of
    # reading more than max_length characters.
    def read_json_numeric_chars(max_length = nil)
      str = String.new(encoding: Encoding::UTF_8)
      while true
        ch = @reader.peek
        if !is_json_numeric(ch)
          break
        end
        if max_length && str.bytesize >= max_length
          raise ProtocolException.new(ProtocolException::INVALID_DATA, "Numeric value is longer than #{max_length} characters")
        end
        ch = @reader.read
        str << ch
        check_string_size(str.bytesize)
      end
      str
    end

    # Reads a sequence of characters and assembles them into a number,
    # returning them via num
    def read_json_integer
      @context.read(@reader)
      if @context.escapeNum
        read_json_syntax_char(@@kJSONStringDelimiter)
      end
      str = read_json_numeric_chars(MAX_JSON_INTEGER_LENGTH)

      invalid_number!(str) unless JSON_INTEGER.match?(str)
      num = Integer(str)

      if @context.escapeNum
        read_json_syntax_char(@@kJSONStringDelimiter)
      end

      num
    end

    # Reads a JSON number or string and interprets it as a double.
    def read_json_double
      @context.read(@reader)
      num = 0
      if (@reader.peek == @@kJSONStringDelimiter)
        str = read_json_string(true)
        # Check for NaN, Infinity and -Infinity
        if (str == @@kThriftNan)
          num = (+1.0 / 0.0) / (+1.0 / 0.0)
        elsif (str == @@kThriftInfinity)
          num = +1.0 / 0.0
        elsif (str == @@kThriftNegativeInfinity)
          num = -1.0 / 0.0
        else
          if !@context.escapeNum
            # Raise exception -- we should not be in a string in this case
            raise ProtocolException.new(ProtocolException::INVALID_DATA, "Numeric data unexpectedly quoted")
          end
          invalid_number!(str) unless JSON_NUMBER.match?(str)
          num = Float(str)
        end
      else
        if @context.escapeNum
          # This will throw - we should have had a quote if escapeNum == true
          read_json_syntax_char(@@kJSONStringDelimiter)
        end
        str = read_json_numeric_chars
        invalid_number!(str) unless JSON_NUMBER.match?(str)
        num = Float(str)
      end
      num
    end

    def read_json_object_start
      @context.read(@reader)
      read_json_syntax_char(@@kJSONObjectStart)
      push_context(JSONPairContext.new)
      nil
    end

    def read_json_object_end
      read_json_syntax_char(@@kJSONObjectEnd)
      pop_context
      nil
    end

    def read_json_array_start
      @context.read(@reader)
      read_json_syntax_char(@@kJSONArrayStart)
      push_context(JSONListContext.new)
      nil
    end

    def read_json_array_end
      read_json_syntax_char(@@kJSONArrayEnd)
      pop_context
      nil
    end

    def read_message_begin
      trans.reset_message_size if @reset_message_size
      read_json_array_start
      version = read_json_integer
      if (version != @@kThriftVersion1)
        raise ProtocolException.new(ProtocolException::BAD_VERSION, "Message contained bad version.")
      end
      name = read_json_string
      message_type = read_byte
      seqid = read_i32
      [name, message_type, seqid]
    end

    def read_message_end
      read_json_array_end
      nil
    end

    def read_struct_begin
      read_json_object_start
      nil
    end

    def read_struct_end
      read_json_object_end
      nil
    end

    def read_field_begin
      # Check if we hit the end of the list
      ch = @reader.peek
      if (ch == @@kJSONObjectEnd)
        field_type = Types::STOP
      else
        field_id = read_i16
        read_json_object_start
        field_type = get_type_id_for_type_name(read_json_string)
      end
      [nil, field_type, field_id]
    end

    def read_field_end
      read_json_object_end
    end

    def read_map_begin
      read_json_array_start
      key_type = get_type_id_for_type_name(read_json_string)
      val_type = get_type_id_for_type_name(read_json_string)
      size = read_json_integer
      validate_container_size(size)
      read_json_object_start
      [key_type, val_type, size]
    end

    def read_map_end
      read_json_object_end
      read_json_array_end
    end

    def read_list_begin
      read_json_array_start
      type = get_type_id_for_type_name(read_json_string)
      size = read_json_integer
      validate_container_size(size)
      [type, size]
    end

    def read_list_end
      read_json_array_end
    end

    def read_set_begin
      read_json_array_start
      type = get_type_id_for_type_name(read_json_string)
      size = read_json_integer
      validate_container_size(size)
      [type, size]
    end

    def read_set_end
      read_json_array_end
    end

    def read_bool
      read_json_integer != 0
    end

    def read_byte
      value = read_json_integer
      if value < BYTE_MIN || value > BYTE_MAX
        raise ProtocolException.new(ProtocolException::INVALID_DATA, "Integer value #{value} is outside the Thrift type range")
      end
      value
    end

    def read_i16
      value = read_json_integer
      if value < I16_MIN || value > I16_MAX
        raise ProtocolException.new(ProtocolException::INVALID_DATA, "Integer value #{value} is outside the Thrift type range")
      end
      value
    end

    def read_i32
      value = read_json_integer
      if value < I32_MIN || value > I32_MAX
        raise ProtocolException.new(ProtocolException::INVALID_DATA, "Integer value #{value} is outside the Thrift type range")
      end
      value
    end

    def read_i64
      value = read_json_integer
      if value < I64_MIN || value > I64_MAX
        raise ProtocolException.new(ProtocolException::INVALID_DATA, "Integer value #{value} is outside the Thrift type range")
      end
      value
    end

    def read_double
      read_json_double
    end

    def read_string
      read_json_string
    end

    def read_binary
      read_json_base64
    end

    def skip_string
      read_string
    end

    def read_uuid
      uuid = read_json_string
      UUID.validate_uuid!(uuid)
      uuid.tap(&:downcase!)
    end

    def to_s
      "json(#{super})"
    end

    private

    def normalize_json_string(str)
      utf8 = if str.encoding == Encoding::UTF_8
        str
      elsif str.encoding == Encoding::BINARY
        str.ascii_only? ? str : str.dup.force_encoding(Encoding::UTF_8)
      else
        str.encode(Encoding::UTF_8)
      end
      invalid_unicode!("Invalid UTF-8 string") unless utf8.valid_encoding?
      utf8
    rescue EncodingError
      invalid_unicode!("Invalid UTF-8 string")
    end

    def decode_json_string(bytes)
      bytes.force_encoding(Encoding::UTF_8)
      invalid_unicode!("Invalid UTF-8 string") unless bytes.valid_encoding?
      bytes
    end

    def read_unicode_code_unit
      hex = Bytes.empty_byte_buffer
      4.times { hex << @reader.read }
      invalid_unicode!("Invalid Unicode escape") unless hex.match?(/\A[0-9a-fA-F]{4}\z/)
      hex.to_i(16)
    rescue TransportException => e
      raise unless e.type == TransportException::END_OF_FILE

      invalid_unicode!("Incomplete Unicode escape")
    end

    def invalid_unicode!(message)
      raise ProtocolException.new(ProtocolException::INVALID_DATA, message)
    end

    def invalid_number!(value)
      raise ProtocolException.new(
        ProtocolException::INVALID_DATA,
        "Expected numeric value; got \"#{value}\"",
      )
    end
  end

  class JsonProtocolFactory < BaseProtocolFactory
    def initialize(max_string_size: BaseProtocol::DEFAULT_MAX_STRING_SIZE)
      @max_string_size = max_string_size
    end

    def get_protocol(trans)
      Thrift::JsonProtocol.new(trans, max_string_size: @max_string_size)
    end

    def to_s
      "json"
    end
  end
end
