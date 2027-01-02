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


const double INT_DOUBLE = 3
const double NEGATIVE_INT_DOUBLE = -7
const double NEGATIVE_ZERO_DOUBLE = -0.0
const double PI = 3.14159265358979
const double SUM = 0.30000000000000004
const double SMALL = 1.5e-20
const double LARGE = 1.7976931348623157e308
const double INFINITE = 1e400
const double NEGATIVE_INFINITE = -1e400
const list<double> DOUBLES = [1, 2.123456789]

enum Color {
  RED = 1
  BLUE = 2
}

struct Inner {
  1: string a = "x"
  2: i32 n = 3
  3: string plain
  4: double ratio = 1
  5: Color color = Color.RED
  6: list<i32> numbers
}

typedef Inner InnerAlias

struct Middle {
  1: Inner inner
  2: i32 n
}

struct Point {
  1: i32 x = 1
  2: i32 y = 2
}

exception Failure {
  1: string message = "none"
}

union Choice {
  1: string text
  2: i32 number
  3: Point point
}

union Scalar {
  1: i32 number
  2: double ratio
}

const Choice TEXT_CHOICE = {"text": "hello"}
const Scalar SCALAR = {"ratio": 2}

struct Doubles {
  1: double from_int = 1
  2: double pi = 3.14159265358979
  3: double small = 1.5e-20
  4: optional double maybe = 5
  5: double infinite = 1e400
}

struct Outer {
  1: Inner custom = {"a": "custom", "n": 9, "color": Color.BLUE, "numbers": [4, 5]}
  2: InnerAlias aliased = {"plain": "p"}
  3: Middle nested = {"inner": {"n": 11}}
  4: Point point = {"y": 20}
  5: Failure failure = {"message": "boom"}
  6: Choice text = {"text": "t"}
  7: Choice nested_choice = {"point": {"x": 8}}
  8: Inner untouched
}

struct ScalarHolder {
  1: Scalar scalar = {"number": 6}
}
