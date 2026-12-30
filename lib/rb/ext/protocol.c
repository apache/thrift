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

#include <ruby.h>
#include <constants.h>
#include <protocol.h>

VALUE protocol_invalid_data;
VALUE protocol_negative_size;
VALUE protocol_size_limit_exceeded;
VALUE protocol_bad_version;
VALUE protocol_depth_limit_exceeded;

void Init_protocol(void) {
  protocol_invalid_data = rb_const_get(thrift_module, rb_intern("ProtocolInvalidData"));
  rb_global_variable(&protocol_invalid_data);
  protocol_negative_size = rb_const_get(thrift_module, rb_intern("ProtocolNegativeSize"));
  rb_global_variable(&protocol_negative_size);
  protocol_size_limit_exceeded = rb_const_get(thrift_module, rb_intern("ProtocolSizeLimitExceeded"));
  rb_global_variable(&protocol_size_limit_exceeded);
  protocol_bad_version = rb_const_get(thrift_module, rb_intern("ProtocolBadVersion"));
  rb_global_variable(&protocol_bad_version);
  protocol_depth_limit_exceeded = rb_const_get(thrift_module, rb_intern("ProtocolDepthLimitExceeded"));
  rb_global_variable(&protocol_depth_limit_exceeded);
}
