/*
 * Licensed to the Apache Software Foundation (ASF) under one
 * or more contributor license agreements. See the NOTICE file
 * distributed with this work for additional information
 * regarding copyright ownership. The ASF licenses this file
 * to you under the Apache License, Version 2.0 (the
 * "License"); you may not use this file except in compliance
 * with the License. You may obtain a copy of the License at
 *
 *   http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing,
 * software distributed under the License is distributed on an
 * "AS IS" BASIS, WITHOUT WARRANTIES OR CONDITIONS OF ANY
 * KIND, either express or implied. See the License for the
 * specific language governing permissions and limitations
 * under the License.
 */

include "payload.thrift"


// Types with names that the generated code uses, or could use, for itself.
struct Allocator { 1: string text }
struct TType { 1: i32 number }
struct InitArgs { 1: string text }
struct Shape { 1: optional string Shape }
struct T { 1: optional Allocator t }
enum writer { self = 1, result = 2, type = 3 }
typedef i32 value
exception TProtocol { 1: string message }
const i32 t = 5
const list<i32> result = [1]

struct UsesTypes {
  1: Allocator a
  2: optional TType b
  3: InitArgs c
  4: T d
  5: writer e = writer.result
  6: value f
  7: payload.Included included
}

struct Plain {
  1: i32 allocator
  2: i32 args
  3: i32 call_args
  4: i32 clone
  5: i32 deinit
  6: i32 dup
  7: i32 eql
  8: i32 err
  9: i32 field_id
  10: i32 field_ident
  11: i32 fieldId
  12: i32 fieldType
  13: i32 fld_var
  14: i32 format
  15: i32 gen
  16: i32 get
  17: i32 handler
  18: i32 hash
  19: i32 hasher
  20: i32 i_prot
  21: i32 iProt
  22: i32 init
  23: i32 initDefault
  24: i32 input_protocol
  25: i32 interface
  26: i32 message_ident
  27: i32 o_prot
  28: i32 oProt
  29: i32 other
  30: i32 output_protocol
  31: i32 payload
  32: i32 process
  33: i32 ptr
  34: i32 ptr_info
  35: i32 readFromProtocol
  36: i32 realSelf
  37: i32 received_field_count
  38: i32 remote_error
  39: i32 res
  40: i32 result
  41: i32 ret
  42: i32 retval
  43: i32 sequence_number
  44: i32 sequenceNumber
  45: i32 std
  46: i32 structIdent
  47: i32 temp_struct
  48: i32 thrift
  49: i32 val
  50: i32 value
  51: i32 writer
  52: i32 writeToProtocol
  53: i32 self
  54: i32 e
  55: i32 ex
  56: i32 eVal
  57: i32 f
  58: i32 r
  59: i32 v
  60: i32 type
  61: i32 u8
  62: i32 IsSet
  63: i32 InitArgs
  64: i32 __isset
  65: i32 _unknown
  66: i32 TApplicationException
  67: i32 Allocator
  68: i32 TType
  69: i32 increment_sequence_number
  70: i32 payload_
  71: i32 Shape
  72: i32 ping
  73: i32 otherShape
  74: i32 read_v
}

struct Optional {
  1: optional string allocator
  2: optional string args
  3: optional string call_args
  4: optional string clone
  5: optional string deinit
  6: optional string dup
  7: optional string eql
  8: optional string err
  9: optional string field_id
  10: optional string field_ident
  11: optional string fieldId
  12: optional string fieldType
  13: optional string fld_var
  14: optional string format
  15: optional string gen
  16: optional string get
  17: optional string handler
  18: optional string hash
  19: optional string hasher
  20: optional string i_prot
  21: optional string iProt
  22: optional string init
  23: optional string initDefault
  24: optional string input_protocol
  25: optional string interface
  26: optional string message_ident
  27: optional string o_prot
  28: optional string oProt
  29: optional string other
  30: optional string output_protocol
  31: optional string payload
  32: optional string process
  33: optional string ptr
  34: optional string ptr_info
  35: optional string readFromProtocol
  36: optional string realSelf
  37: optional string received_field_count
  38: optional string remote_error
  39: optional string res
  40: optional string result
  41: optional string ret
  42: optional string retval
  43: optional string sequence_number
  44: optional string sequenceNumber
  45: optional string std
  46: optional string structIdent
  47: optional string temp_struct
  48: optional string thrift
  49: optional string val
  50: optional string value
  51: optional string writer
  52: optional string writeToProtocol
  53: optional string self
  54: optional string e
  55: optional string ex
  56: optional string eVal
  57: optional string f
  58: optional string r
  59: optional string v
  60: optional string type
  61: optional string u8
  62: optional string IsSet
  63: optional string InitArgs
  64: optional string __isset
  65: optional string _unknown
  66: optional string TApplicationException
  67: optional string Allocator
  68: optional string TType
  69: optional string increment_sequence_number
  70: optional string payload_
  71: optional string Shape
  72: optional string ping
  73: optional string otherShape
  74: optional string read_v
}

union Choice {
  1: string allocator
  2: string args
  3: string call_args
  4: string clone
  5: string deinit
  6: string dup
  7: string eql
  8: string err
  9: string field_id
  10: string field_ident
  11: string fieldId
  12: string fieldType
  13: string fld_var
  14: string format
  15: string gen
  16: string get
  17: string handler
  18: string hash
  19: string hasher
  20: string i_prot
  21: string iProt
  22: string init
  23: string initDefault
  24: string input_protocol
  25: string interface
  26: string message_ident
  27: string o_prot
  28: string oProt
  29: string other
  30: string output_protocol
  31: string payload
  32: string process
  33: string ptr
  34: string ptr_info
  35: string readFromProtocol
  36: string realSelf
  37: string received_field_count
  38: string remote_error
  39: string res
  40: string result
  41: string ret
  42: string retval
  43: string sequence_number
  44: string sequenceNumber
  45: string std
  46: string structIdent
  47: string temp_struct
  48: string thrift
  49: string val
  50: string value
  51: string writer
  52: string writeToProtocol
  53: string self
  54: string e
  55: string ex
  56: string eVal
  57: string f
  58: string r
  59: string v
  60: string type
  61: string u8
  62: string IsSet
  63: string InitArgs
  64: string __isset
  65: string _unknown
  66: string TApplicationException
  67: string Allocator
  68: string TType
  69: string increment_sequence_number
  70: string payload_
  71: string Shape
  72: string ping
  73: string otherShape
  74: string read_v
}

service Clashes {
  i32 all(
    1: i32 allocator
  2: i32 args
  3: i32 call_args
  4: i32 clone
  5: i32 deinit
  6: i32 dup
  7: i32 eql
  8: i32 err
  9: i32 field_id
  10: i32 field_ident
  11: i32 fieldId
  12: i32 fieldType
  13: i32 fld_var
  14: i32 format
  15: i32 gen
  16: i32 get
  17: i32 handler
  18: i32 hash
  19: i32 hasher
  20: i32 i_prot
  21: i32 iProt
  22: i32 init
  23: i32 initDefault
  24: i32 input_protocol
  25: i32 interface
  26: i32 message_ident
  27: i32 o_prot
  28: i32 oProt
  29: i32 other
  30: i32 output_protocol
  31: i32 payload
  32: i32 process
  33: i32 ptr
  34: i32 ptr_info
  35: i32 readFromProtocol
  36: i32 realSelf
  37: i32 received_field_count
  38: i32 remote_error
  39: i32 res
  40: i32 result
  41: i32 ret
  42: i32 retval
  43: i32 sequence_number
  44: i32 sequenceNumber
  45: i32 std
  46: i32 structIdent
  47: i32 temp_struct
  48: i32 thrift
  49: i32 val
  50: i32 value
  51: i32 writer
  52: i32 writeToProtocol
  53: i32 self
  54: i32 e
  55: i32 ex
  56: i32 eVal
  57: i32 f
  58: i32 r
  59: i32 v
  60: i32 type
  61: i32 u8
  62: i32 IsSet
  63: i32 InitArgs
  64: i32 __isset
  65: i32 _unknown
  66: i32 TApplicationException
  67: i32 Allocator
  68: i32 TType
  69: i32 increment_sequence_number
  70: i32 payload_
  71: i32 Shape
  72: i32 ping
  73: i32 otherShape
  74: i32 read_v
  )
  i32 ping(1: i32 ping)
  i32 same_as_method(1: i32 all, 2: i32 ping)
  Shape Shape(1: Shape Shape)
  void allocator(1: string allocator) throws (1: TProtocol allocator)
  void args(1: string args) throws (1: TProtocol args)
  void call_args(1: string call_args) throws (1: TProtocol call_args)
  void clone(1: string clone) throws (1: TProtocol clone)
  void deinit(1: string deinit) throws (1: TProtocol deinit)
  void dup(1: string dup) throws (1: TProtocol dup)
  void eql(1: string eql) throws (1: TProtocol eql)
  void err(1: string err) throws (1: TProtocol err)
  void field_id(1: string field_id) throws (1: TProtocol field_id)
  void field_ident(1: string field_ident) throws (1: TProtocol field_ident)
  void fieldId(1: string fieldId) throws (1: TProtocol fieldId)
  void fieldType(1: string fieldType) throws (1: TProtocol fieldType)
  void fld_var(1: string fld_var) throws (1: TProtocol fld_var)
  void format(1: string format) throws (1: TProtocol format)
  void gen(1: string gen) throws (1: TProtocol gen)
  void get(1: string get) throws (1: TProtocol get)
  void handler(1: string handler) throws (1: TProtocol handler)
  void hash(1: string hash) throws (1: TProtocol hash)
  void hasher(1: string hasher) throws (1: TProtocol hasher)
  void i_prot(1: string i_prot) throws (1: TProtocol i_prot)
  void iProt(1: string iProt) throws (1: TProtocol iProt)
  void init(1: string init) throws (1: TProtocol init)
  void initDefault(1: string initDefault) throws (1: TProtocol initDefault)
  void input_protocol(1: string input_protocol) throws (1: TProtocol input_protocol)
  void interface(1: string interface) throws (1: TProtocol interface)
  void message_ident(1: string message_ident) throws (1: TProtocol message_ident)
  void o_prot(1: string o_prot) throws (1: TProtocol o_prot)
  void oProt(1: string oProt) throws (1: TProtocol oProt)
  void other(1: string other) throws (1: TProtocol other)
  void output_protocol(1: string output_protocol) throws (1: TProtocol output_protocol)
  void payload(1: string payload) throws (1: TProtocol payload)
  void process(1: string process) throws (1: TProtocol process)
  void ptr(1: string ptr) throws (1: TProtocol ptr)
  void ptr_info(1: string ptr_info) throws (1: TProtocol ptr_info)
  void readFromProtocol(1: string readFromProtocol) throws (1: TProtocol readFromProtocol)
  void realSelf(1: string realSelf) throws (1: TProtocol realSelf)
  void received_field_count(1: string received_field_count) throws (1: TProtocol received_field_count)
  void remote_error(1: string remote_error) throws (1: TProtocol remote_error)
  void res(1: string res) throws (1: TProtocol res)
  void result(1: string result) throws (1: TProtocol result)
  void ret(1: string ret) throws (1: TProtocol ret)
  void retval(1: string retval) throws (1: TProtocol retval)
  void sequence_number(1: string sequence_number) throws (1: TProtocol sequence_number)
  void sequenceNumber(1: string sequenceNumber) throws (1: TProtocol sequenceNumber)
  void std(1: string std) throws (1: TProtocol std)
  void structIdent(1: string structIdent) throws (1: TProtocol structIdent)
  void temp_struct(1: string temp_struct) throws (1: TProtocol temp_struct)
  void thrift(1: string thrift) throws (1: TProtocol thrift)
  void val(1: string val) throws (1: TProtocol val)
  void value(1: string value) throws (1: TProtocol value)
  void writer(1: string writer) throws (1: TProtocol writer)
  void writeToProtocol(1: string writeToProtocol) throws (1: TProtocol writeToProtocol)
  void self(1: string self) throws (1: TProtocol self)
  void e(1: string e) throws (1: TProtocol e)
  void ex(1: string ex) throws (1: TProtocol ex)
  void eVal(1: string eVal) throws (1: TProtocol eVal)
  void f(1: string f) throws (1: TProtocol f)
  void r(1: string r) throws (1: TProtocol r)
  void v(1: string v) throws (1: TProtocol v)
  void type(1: string type) throws (1: TProtocol type)
  void u8(1: string u8) throws (1: TProtocol u8)
  void IsSet(1: string IsSet) throws (1: TProtocol IsSet)
  void InitArgs(1: string InitArgs) throws (1: TProtocol InitArgs)
  void __isset(1: string __isset) throws (1: TProtocol __isset)
  void _unknown(1: string _unknown) throws (1: TProtocol _unknown)
  void TApplicationException(1: string TApplicationException) throws (1: TProtocol TApplicationException)
  void Allocator(1: string Allocator) throws (1: TProtocol Allocator)
  void TType(1: string TType) throws (1: TProtocol TType)
  void increment_sequence_number(1: string increment_sequence_number) throws (1: TProtocol increment_sequence_number)
  void payload_(1: string payload_) throws (1: TProtocol payload_)
  void otherShape(1: string otherShape) throws (1: TProtocol otherShape)
  void read_v(1: string read_v) throws (1: TProtocol read_v)
}

// Names that differ only in case or underscores, or clash with each other once one is escaped.
struct Siblings {
  1: i32 clone
  2: i32 clone_
  3: i32 clone__
  4: optional string error
  5: optional string error_
  6: i32 _
  7: i32 __
  8: i32 __isset
  9: i32 __allocator_
}

enum SiblingValues { type = 1, type_ = 2, type__ = 3 }

struct Data { 1: string text }
struct CallsHandler { 1: string text }
struct CallsPingArgs { 1: string text }
struct TCallsClient { 1: string text }
struct ConstLists { 1: string text }
struct field_value { 1: optional string field_value }
struct payload { 1: string text }
struct thrift { 1: string thrift }
struct __args { 1: optional string __args }
struct retval { 1: optional string retval }
struct read_value { 1: optional string read_value }

const list<i32> lists = [1, 2]
const i32 some_number = 1
const i32 someNumber = 2

service Calls {
  Data ping(1: Data ping, 2: i32 ping_, 3: i32 result, 4: i32 Data)
  i32 pingFn(1: i32 pingFn)
  i32 getUser(1: i32 payload_)
  i32 get_user(1: i32 self)
  Shape Shape(1: Shape Shape) throws (1: TProtocol TApplicationException, 2: TProtocol _unknown)
  oneway void init(1: i32 init)
}

service MoreCalls extends Calls {
  payload.Included more(1: payload.Included ping)
}
