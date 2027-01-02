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


// The literals below hold raw control characters: 0x01 and 0x7f.
const string SEPARATED = "abc"
const binary SEPARATED_BYTES = "abc"
const string PRINTABLE = "tab\tnewline\nquote\"backslash\\ é"

struct Defaults {
  1: string text = "abc"
  2: binary data = "abc"
}

// The doc comments below hold raw control characters: tab, 0x07, 0x7f and a carriage return.
/**
 * name	meaning
 * belldeletereturnend
 */
enum Documented {
  /** first	value  */
  A = 1
  /** second	name  */
  B = 1
}

/** struct	doc  */
struct DocumentedStruct {
  /** field	doc  */
  1: Documented value
}

/** union	doc  */
union DocumentedUnion {
  /** member	doc  */
  1: Documented value
}

/** exception	doc  */
exception DocumentedException {
  /** field	doc  */
  1: Documented value
}

/** service	doc  */
service DocumentedService {
  /** function	doc  */
  void ping()
}

/** typedef	doc  */
typedef i32 DocumentedTypedef

/** constant	doc  */
const i32 DOCUMENTED = 1
