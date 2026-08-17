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


struct Point {
  1: i32 x = 1
  2: i32 y
}

typedef Point PointAlias

// `&` on fields that are not recursive
struct Requiredness {
  1: required Point & required_point
  2: Point & plain_point
  3: optional PointAlias & optional_point
  4: Point & defaulted_point = {"y": 5}
  5: required Point & required_defaulted_point = {"x": 6}
}

const Requiredness CONSTANT = {"required_point": {"x": 7}, "optional_point": {"y": 8}}

// Always holds an Inner, which ends the recursion
struct Outer {
  1: required Inner & inner
}

struct Inner {
  1: string name
  2: optional Outer & again
}

struct Owned {
  1: optional Owner owner
}

struct Owner {
  1: required Owned & owned
}

union Expression {
  1: i32 number
  2: Expression & negated
  3: Pair pair
}

struct Pair {
  1: Expression & left
  2: Expression & right
}

// The default value of a union member is not used, so it does not make the cycle endless
struct Holder {
  1: required Defaulted & defaulted
}

union Defaulted {
  1: i32 number
  2: Holder & holder = {}
}

const Expression NEGATED = {"negated": {"number": 3}}

enum Color {
  RED = 1
  BLUE = 2
}

typedef list<AnyType> AnyTypes

// References work for all types, not only for those that can be recursive
struct AnyType {
  1: bool & flag
  2: i32 & number
  3: double & ratio
  4: string & text
  5: binary & data
  6: uuid & id
  7: Color & color
  8: AnyTypes & items
  9: set<string> & tags
  10: map<string, AnyType> & named
}

struct AnyRequired {
  1: required i32 & number
  2: required string & text
  3: required uuid & id
  4: required Color & color
  5: required list<i32> & numbers
  6: required map<i32, string> & names
}

struct AnyDefaulted {
  1: i32 & number = 3
  2: string & text = "text"
  3: Color & color = Color.BLUE
  4: list<i32> & numbers = [1, 2]
  5: required double & ratio = 1.5
}

const AnyType ANY = {"number": 4, "text": "constant", "tags": ["a"], "color": Color.RED}

union AnyUnion {
  1: i32 & number
  2: string & text
  3: list<AnyUnion> & items
}

const AnyUnion NUMBER = {"number": 5}

// `&` has no effect on parameters
service References {
  Pair swap(1: Pair & pair, 2: i32 & count)
}
