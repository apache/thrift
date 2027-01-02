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


enum Color {
  RED = 1
  BLUE = 2
}

struct Inner {
  1: string text = "inner"
  2: i32 number
}

union Choice {
  1: string text
  2: i32 number
}

typedef list<i32> Numbers

const i32 SEVEN = 7
const list<i32> EMPTY = []

struct Defaults {
  1: list<i32> numbers = [1, 2]
  2: set<string> tags = ["a", "b", "a"]
  3: map<string, i32> by_name = {"one": 1, "two": 2}
  4: optional list<string> maybe = ["x"]
  5: Numbers aliased = [3]
  6: list<Inner> inners = [{"text": "custom", "number": 4}, {"number": 5}]
  7: map<Color, list<double>> nested = {Color.RED: [1, 2.5], Color.BLUE: []}
  8: list<Choice> choices = [{"text": "c"}, {"number": 6}]
  9: list<i32> from_const = [SEVEN, 8]
  10: list<i32> empty_list = []
  11: set<i32> empty_set = []
  12: map<i32, i32> empty_map = {}
  13: list<i32> without
}

struct Numeric {
  1: list<i32> numbers = [1, 2]
  2: set<i32> number_set = [3, 4]
  3: map<i32, i32> number_map = {5: 6, 7: 8}
  4: string text = "text"
}

service DefaultsService {
  void take(1: list<i32> numbers = [9])
}
