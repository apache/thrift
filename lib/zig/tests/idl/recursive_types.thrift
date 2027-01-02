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


// Types that contain themselves through a container.
struct Tree {
  1: i32 item
  2: list<Tree> children
  3: map<string, Tree> named
}

struct Nested {
  1: i32 item
  2: set<Nested> members
  3: map<Nested, i32> weights
}

union Expression {
  1: i32 number
  2: list<Expression> sum
}

exception Failure {
  1: string message
  2: list<Failure> causes
}

// Mutual recursion, by value in one direction
struct Folder {
  1: string name
  2: list<Entry> entries
}

struct Entry {
  1: optional Folder folder
}

// Not recursive: Leaf is reached in several ways, which must not be mistaken for a cycle.
struct Leaf {
  1: string text
}

struct Branch {
  1: Leaf leaf
}

struct Shared {
  1: Branch left
  2: Branch right
  3: Leaf leaf
}
