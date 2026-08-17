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

// Several names can have the same value.
enum Status {
  ACTIVE = 1
  INACTIVE = 2
  /** The old name of ACTIVE. */
  ENABLED = 1
  error = 2
  LAST
}

enum Negative { MINUS_ONE = -1, ALSO_MINUS_ONE = -1, ZERO, ALSO_ZERO = 0 }

const Status CURRENT = Status.ENABLED
const map<Status, string> LABELS = {Status.ENABLED: "on", Status.error: "off"}

struct Account {
  1: Status status = Status.ENABLED
  2: optional Status previous = Status.error
  3: Status unset
}

// The second names are constants inside the Zig enum, next to the imports and the enum itself.
enum Clash { FIRST = 1, Clash = 1, self = 1, std = 1, thrift = 1, OTHER = 2 }

const list<Clash> CLASHES = [Clash.Clash, Clash.self, Clash.std, Clash.thrift]

struct ClashHolder {
  1: Clash own = Clash.Clash
  2: Clash library = Clash.thrift
  3: Clash other
}
