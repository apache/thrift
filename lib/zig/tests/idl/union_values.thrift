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
}

union Value {
  1: string text
  2: i32 number
  3: Inner inner
}

/** Holds no memory. */
union Scalar {
  1: i32 number
  2: bool flag
}

struct Containers {
  1: list<Value> value_list
  2: set<Value> value_set
  3: map<string, Value> by_name
  4: map<Value, Value> by_value
  5: list<list<Value>> nested
  6: list<Scalar> scalars
  7: map<Scalar, Scalar> by_scalar
  8: optional list<Value> maybe
}

service UnionService {
  Value getValue(1: Value value)
  Scalar getScalar(1: Scalar value)
  list<Value> getValues(1: list<Value> values)
}
