/**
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

#include <ruby.h>
#include <constants.h>
#include <bytes.h>
#include <macros.h>

ID buf_ivar_id;
ID index_ivar_id;

ID slice_method_id;

int GARBAGE_BUFFER_SIZE;
static VALUE transport_exception_class;
static VALUE transport_negative_size;
static VALUE transport_end_of_file;
static ID new_method_id;

#define GET_BUF(self) rb_ivar_get(self, buf_ivar_id)

VALUE rb_thrift_memory_buffer_write(VALUE self, VALUE str);
VALUE rb_thrift_memory_buffer_read(VALUE self, VALUE length_value);
VALUE rb_thrift_memory_buffer_read_all(VALUE self, VALUE length_value);
VALUE rb_thrift_memory_buffer_read_byte(VALUE self);
VALUE rb_thrift_memory_buffer_read_into_buffer(VALUE self, VALUE buffer_value, VALUE size_value);

static void compact_buffer(VALUE self, VALUE buf, long index) {
  long remaining = RSTRING_LEN(buf) - index;
  if (remaining == 0) {
    /* Drop exhausted storage, including shared suffixes of larger strings. */
    rb_ivar_set(self, buf_ivar_id, rb_str_new(NULL, 0));
    index = 0;
  } else if (index >= GARBAGE_BUFFER_SIZE && index >= remaining) {
    /* Bound copying by bytes consumed and detach the unread suffix now. */
    rb_ivar_set(self, buf_ivar_id, rb_str_new(RSTRING_PTR(buf) + index, remaining));
    index = 0;
  }
  rb_ivar_set(self, index_ivar_id, LONG2NUM(index));
  RB_GC_GUARD(buf);
}

VALUE rb_thrift_memory_buffer_write(VALUE self, VALUE str) {
  VALUE buf = GET_BUF(self);
  str = force_binary_encoding(str);
  rb_str_buf_cat(buf, RSTRING_PTR(str), RSTRING_LEN(str));
  RB_GC_GUARD(str);
  return Qnil;
}

VALUE rb_thrift_memory_buffer_read(VALUE self, VALUE length_value) {
  long long length = NUM2LL(length_value);

  if (RB_UNLIKELY(length < 0)) {
    rb_exc_raise(rb_funcall(transport_exception_class, new_method_id, 2, transport_negative_size, rb_str_new2("Negative size")));
  }

  VALUE index_value = rb_ivar_get(self, index_ivar_id);
  long index = NUM2LONG(index_value);

  VALUE buf = GET_BUF(self);
  VALUE data = rb_funcall(buf, slice_method_id, 2, index_value, length_value);

  if (length > RSTRING_LEN(buf) - index) {
    index = RSTRING_LEN(buf);
  } else {
    index += (long)length;
  }
  compact_buffer(self, buf, index);

  if (RSTRING_LEN(data) < length) {
    rb_exc_raise(rb_funcall(transport_exception_class, new_method_id, 2, transport_end_of_file, rb_str_new2("Not enough bytes remain in memory buffer")));
  }

  return data;
}

VALUE rb_thrift_memory_buffer_read_all(VALUE self, VALUE length_value) {
  long long length = NUM2LL(length_value);

  if (RB_UNLIKELY(length < 0)) {
    rb_exc_raise(rb_funcall(transport_exception_class, new_method_id, 2, transport_negative_size, rb_str_new2("Negative size")));
  }

  VALUE index_value = rb_ivar_get(self, index_ivar_id);
  long index = NUM2LONG(index_value);
  VALUE buf = GET_BUF(self);

  if (RB_UNLIKELY(length > RSTRING_LEN(buf) - index)) {
    rb_exc_raise(rb_funcall(transport_exception_class, new_method_id, 2, transport_end_of_file, rb_str_new2("Not enough bytes remain in memory buffer")));
  }

  VALUE data = rb_str_subseq(buf, index, (long)length);

  index += (long)length;
  compact_buffer(self, buf, index);

  return data;
}

VALUE rb_thrift_memory_buffer_read_byte(VALUE self) {
  VALUE index_value = rb_ivar_get(self, index_ivar_id);
  long index = NUM2LONG(index_value);

  VALUE buf = GET_BUF(self);
  if (index >= RSTRING_LEN(buf)) {
    rb_exc_raise(rb_funcall(transport_exception_class, new_method_id, 2, transport_end_of_file, rb_str_new2("Not enough bytes remain in memory buffer")));
  }
  unsigned char byte = (unsigned char)RSTRING_PTR(buf)[index++];

  compact_buffer(self, buf, index);

  return INT2FIX(byte);
}

VALUE rb_thrift_memory_buffer_read_into_buffer(VALUE self, VALUE buffer_value, VALUE size_value) {
  int i = 0;
  int size = FIX2INT(size_value);
  long index;
  VALUE buf = GET_BUF(self);

  index = NUM2LONG(rb_ivar_get(self, index_ivar_id));
  if (size > 0) {
    if (index >= RSTRING_LEN(buf)) {
      compact_buffer(self, buf, index);
      rb_exc_raise(rb_funcall(transport_exception_class, new_method_id, 2, transport_end_of_file, rb_str_new2("Not enough bytes remain in memory buffer")));
    }
    StringValue(buffer_value);
    if (RSTRING_LEN(buffer_value) == 0) {
      rb_ivar_set(self, index_ivar_id, LONG2NUM(index));
      rb_raise(rb_eIndexError, "index 0 out of string");
    }
    rb_str_modify(buffer_value);
  }

  while (i < size) {
    if (index >= RSTRING_LEN(buf)) {
      compact_buffer(self, buf, index);
      rb_exc_raise(rb_funcall(transport_exception_class, new_method_id, 2, transport_end_of_file, rb_str_new2("Not enough bytes remain in memory buffer")));
    }
    if (i >= RSTRING_LEN(buffer_value)) {
      compact_buffer(self, buf, index);
      rb_raise(rb_eIndexError, "index %d out of string", i);
    }
    char byte = RSTRING_PTR(buf)[index++];
    ((char*)RSTRING_PTR(buffer_value))[i] = byte;
    i++;
  }

  compact_buffer(self, buf, index);

  return INT2FIX(i);
}

void Init_memory_buffer(void) {
  VALUE thrift_memory_buffer_class = rb_const_get(thrift_module, rb_intern("MemoryBufferTransport"));
  rb_define_method(thrift_memory_buffer_class, "write", rb_thrift_memory_buffer_write, 1);
  rb_define_method(thrift_memory_buffer_class, "read", rb_thrift_memory_buffer_read, 1);
  rb_define_method(thrift_memory_buffer_class, "read_all", rb_thrift_memory_buffer_read_all, 1);
  rb_define_method(thrift_memory_buffer_class, "read_byte", rb_thrift_memory_buffer_read_byte, 0);
  rb_define_method(thrift_memory_buffer_class, "read_into_buffer", rb_thrift_memory_buffer_read_into_buffer, 2);

  buf_ivar_id = rb_intern("@buf");
  index_ivar_id = rb_intern("@index");

  slice_method_id = rb_intern("slice");
  new_method_id = rb_intern("new");

  GARBAGE_BUFFER_SIZE = FIX2INT(rb_const_get(thrift_memory_buffer_class, rb_intern("GARBAGE_BUFFER_SIZE")));
  transport_exception_class = rb_const_get(thrift_module, rb_intern("TransportException"));
  transport_negative_size = rb_const_get(transport_exception_class, rb_intern("NEGATIVE_SIZE"));
  rb_global_variable(&transport_exception_class);
  rb_global_variable(&transport_negative_size);
  transport_end_of_file = rb_const_get(transport_exception_class, rb_intern("END_OF_FILE"));
  rb_global_variable(&transport_end_of_file);
}
