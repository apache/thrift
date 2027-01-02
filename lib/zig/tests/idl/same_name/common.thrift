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

include "x/common.thrift"
include "y/common.thrift"
include "other.thrift"

const common.FromY TEXT = {"text": "constant"}

struct Holder {
  1: common.FromX x
  2: common.FromY y
  3: other.Other nested
  4: common.Color color = common.Color.RED
}

service RootService extends common.XService {
  common.FromY getY()
}
