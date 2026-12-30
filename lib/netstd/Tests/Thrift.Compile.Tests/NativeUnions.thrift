// Licensed to the Apache Software Foundation (ASF) under one
// or more contributor license agreements. See the NOTICE file
// distributed with this work for additional information
// regarding copyright ownership. The ASF licenses this file
// to you under the Apache License, Version 2.0 (the
// "License"); you may not use this file except in compliance
// with the License. You may obtain a copy of the License at
//
//   http://www.apache.org/licenses/LICENSE-2.0
//
// Unless required by applicable law or agreed to in writing,
// software distributed under the License is distributed on an
// "AS IS" BASIS, WITHOUT WARRANTIES OR CONDITIONS OF ANY
// KIND, either express or implied. See the License for the
// specific language governing permissions and limitations
// under the License.

namespace netstd NativeUnions

struct Created {1:i64 id}
struct Deleted {1:i64 id}
union Event {1:Created created,2:Deleted deleted} (netstd.native_union="typed")
union LegacyEvent {1:Created created,2:Deleted deleted} (netstd.native_union="legacy")
union PlainEvent {1:Created created,2:Deleted deleted} (netstd.native_union="struct")
union Identifier {1:string email,17:string username,42:i64 id} (netstd.native_union="tagged")
union Nested {1:Event choice,2:Identifier identifier} (netstd.native_union="typed")
union LegacyOuter {1:Event choice,2:string text,3:Identifier identifier} (netstd.native_union="legacy")
union NativeWithLegacy {1:LegacyOuter legacy,2:string text} (netstd.native_union="typed")
union TaggedWithLegacy {1:LegacyOuter legacy,2:string text} (netstd.native_union="tagged")
union Collection {1:list<Event> events,2:map<string,Identifier> identifiers,3:binary bytes} (netstd.native_union="typed")
struct Envelope {
  1:optional Event event
  2:list<Event> events
  3:map<string,Identifier> identifiers
  4:required Event requiredEvent
  5:Event initial = {"created":{"id":42}}
}
const Event initialEvent = {"created":{"id":42}}
const Identifier initialIdentifier = {"username":"alice"}
const list<Event> initialEvents = [{"deleted":{"id":7}}]
const Nested initialNested = {"choice":{"created":{"id":42}}}
const NativeWithLegacy initialLegacy = {"legacy":{"choice":{"created":{"id":42}}}}
const TaggedWithLegacy initialTaggedLegacy = {"legacy":{"text":"hi"}}
const list<NativeWithLegacy> legacyValues = [{"legacy":{"text":"nested"}}]
service Events {
  Event echo(1:Event event)
  Identifier identify(1:Identifier identifier)
}

union LegacyIdentifier {1:string email,17:string username,42:i64 id} (netstd.native_union="legacy")
union PlainIdentifier {1:string email,17:string username,42:i64 id} (netstd.native_union="struct")
union TaggedEvent {1:Created created,2:Deleted deleted} (netstd.native_union="tagged")
struct StrictPayload {1:required i64 id}
union StrictEvent {1:StrictPayload payload} (netstd.native_union="typed")
union StrictTaggedEvent {1:StrictPayload payload} (netstd.native_union="tagged")
union Numbers {1:i16 small,7:i32 medium,42:i64 large,90:double real} (netstd.native_union="typed")
const Numbers smallNumber = {"small":0}
const Numbers mediumNumber = {"medium":0}
const Numbers largeNumber = {"large":0}
const Numbers realNumber = {"real":0}
const Envelope initialEnvelope = {"requiredEvent":{"deleted":{"id":7}}}
const map<string,Identifier> initialIdentifiers = {"user":{"id":0}}

struct UnionKeys {
  1:set<Event> events
  2:map<Event,string> eventNames
  3:set<Identifier> identifiers
  4:map<Identifier,string> identifierNames
}
union MutablePayloads {
  1:list<Created> items
  2:set<string> names
  3:map<string,Created> byName
  4:binary bytes
} (netstd.native_union="tagged")

// Same field IDs and payloads, with renamed and reordered declarations.
union EventRenamed {2:Deleted removed,1:Created added} (netstd.native_union="typed")
union IdentifierRenamed {42:i64 number,17:string login,1:string address} (netstd.native_union="tagged")
union EventExtended {2:Deleted removed,1:Created added,29:string message} (netstd.native_union="typed")
union IdentifierExtended {42:i64 number,17:string login,1:string address,99:bool active} (netstd.native_union="tagged")

union TaggedNested {1:Event choice,2:Identifier identifier} (netstd.native_union="tagged")
union PlainOuter {1:Event choice,2:Identifier identifier} (netstd.native_union="struct")
enum Status { READY=1, DONE=2 }
union Scalars {
  1:bool flag
  7:i8 octet
  19:i16 small
  31:i32 medium
  42:i64 large
  59:double real
  73:string text
  89:uuid guid
  97:Status status
} (netstd.native_union="typed")
