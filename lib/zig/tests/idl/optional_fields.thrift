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


struct Inner {
  1: string text
  2: i32 number
}

union Choice {
  1: string text
  2: i32 number
}

exception Failure {
  1: string message
}

typedef Inner InnerAlias
typedef list<string> Names

struct Optionals {
  1: optional Inner inner
  2: optional InnerAlias aliased
  3: optional Choice choice
  4: optional Failure failure
  5: optional list<i32> numbers
  6: optional list<Inner> inners
  7: optional set<string> tags
  8: optional map<string, Inner> by_name
  9: optional Names names
  10: optional string text
  11: optional Inner with_default = {"text": "default", "number": 1}
}

struct Keyed {
  1: set<Inner> inner_set
  2: map<Inner, Inner> inner_map
}

struct Plain {
  1: i32 number
}

// Neither this struct nor its field needs an allocator
struct OnlyOptionalStruct {
  1: optional Plain plain
}
