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

enum Color { RED = 1, BLUE = 2 }

struct Empty {}

union Choice {
  1: string text
  2: double ratio
  3: Empty empty
}

exception Failure {
  1: double code
}

struct Everything {
  1: bool flag
  2: i64 number
  3: double ratio
  4: string text
  5: uuid id
  6: Color color
  7: Empty empty
  8: Choice choice
  9: list<double> ratios
  10: map<Color, Choice> choices
  11: set<Color> colors
  12: Failure failure
}

struct Optionals {
  1: optional i32 number
  2: optional double ratio
  3: optional string text
  4: optional Color color
  5: optional Empty empty
  6: optional Choice choice
  7: optional list<Color> colors
}
