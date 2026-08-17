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

// Values that hold containers, used as set elements and map keys.
struct Key {
  1: list<i32> numbers
  2: set<string> tags
  3: map<string, list<i32>> groups
  4: optional list<double> maybe
}

union Choice {
  1: list<i32> numbers
  2: set<i32> unique
}

struct Holder {
  1: set<Key> keys
  2: map<Key, i32> by_key
  3: map<Choice, i32> by_choice
  4: set<list<i32>> lists
  5: map<set<i32>, i32> by_set
  6: set<map<i32, i32>> maps
}
