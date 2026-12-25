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

// Types whose `Default` is generated even though they have required fields

enum Mode {
  First = 3,
  Second = 7,
}

// Mixes the naming styles of IDL enum values, and repeats a value
enum Action {
  OpenFile = 1,
  SUCCESS = 2,
  closeAll = 3,
  Done = 2,
}

enum Nothing {
}

typedef i32 Count

struct Inner {
  1: required string name
  2: optional i32 x
}

union Choice {
  1: string a
  2: i32 b
}

struct Envelope {
  1: required Mode mode
  2: required string requestId
  3: required Count count = 5
  4: required list<string> tags = ["a", "b"]
  5: required Inner inner
  6: Inner launch
  7: optional i64 timestamp
  8: i32 retries = 9
  9: required double ratio = 1.5
  10: required binary blob
  11: required map<i32, string> names
  12: required set<Mode> modes
}

// No Default: a union has no natural default value
struct WithUnion {
  1: required Choice choice
  2: optional i32 x
}

struct HoldsWithUnion {
  1: required WithUnion inner
}

exception Problem {
  1: required Mode mode
  2: string message
}

// IDL default values that need more than printing the literal as it was written
const double WHOLE = 2
const double PI = 3.141592653589793
const string QUOTED = "say \"hi\"\t\\ done\n"
const binary NON_ASCII = "é😀 \"\\\t"

struct Literals {
  1: required double whole = 2
  2: required list<double> wholes = [1, -2]
  3: required map<string, double> ratios = {"x": 3}
  4: required double pi = 3.141592653589793
  5: required double tiny = 1.5e-300
  6: required double huge = 1.7976931348623157e308
  7: required double tenth = 0.1
  8: required string quoted = "say \"hi\"\t\\ done\r\n"
  9: required binary blob = "x\"y\\"
  10: required list<string> words = ["a\"b", "c\\d"]
}

// A typedef that comes before its enum holds the enum in a Box
typedef Later LaterRef

enum Later {
  Early = 1,
  Late = 2,
}

const LaterRef NEXT = Later.Late
const list<LaterRef> QUEUE = [Later.Early, Later.Late]

struct Scheduled {
  1: required LaterRef when = Later.Late
  2: required LaterRef unset
  3: required list<LaterRef> history = [Later.Early]
}

// IDL default values of fields that are not required, which are Options
struct Unrequired {
  1: i32 plain = 5
  2: optional i32 opt = 6
  3: required i32 req = 7
  4: optional double ratio = 0.1
  5: optional string name = "a\"b"
  6: optional list<i32> sizes = [1, 2]
  7: optional LaterRef later = Later.Late
  8: optional Mode mode = Mode.Second
  9: optional i32 none
  10: double pi = 3.141592653589793
}
