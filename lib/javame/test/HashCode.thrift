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

// Types used by TestStructHashCode: structs that a reader uses as map keys, so that the generated equals()
// and hashCode() are exercised as the readers use them. (A set of structs is left out: the copy constructor
// generated for it does not compile.)

struct HashPoint {
  1: double x
}

struct HashBlob {
  1: binary data
  2: i32 id
}

struct HashHolder {
  1: map<HashPoint, i32> weights
  2: map<HashBlob, i32> blobs
}
