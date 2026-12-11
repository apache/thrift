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

using System;
using System.Collections.Generic;
using System.Threading;
using System.Threading.Tasks;
using Microsoft.VisualStudio.TestTools.UnitTesting;
using NativeUnions;
using Thrift.Protocol;
using Thrift.Protocol.Entities;
using Thrift.Transport.Client;

namespace Thrift.Tests.DataModel
{
    [TestClass]
    public class NativeUnionTests
    {
        private static TProtocol Protocol(string kind, TMemoryBufferTransport transport) => kind switch
        {
            "binary" => new TBinaryProtocol(transport),
            "compact" => new TCompactProtocol(transport),
            "json" => new TJsonProtocol(transport),
            _ => throw new ArgumentException(kind),
        };

        private static async Task<byte[]> Write(string kind, Func<TProtocol, Task> writer)
        {
            using var transport = new TMemoryBufferTransport(new TConfiguration());
            using var protocol = Protocol(kind, transport);
            await writer(protocol);
            return transport.GetBuffer();
        }

        private static async Task<T> Read<T>(string kind, byte[] bytes, Func<TProtocol, Task<T>> reader)
        {
            using var transport = new TMemoryBufferTransport(bytes, new TConfiguration());
            using var protocol = Protocol(kind, transport);
            return await reader(protocol);
        }

        private static async Task<T> ReadStruct<T>(TProtocol protocol) where T : TBase, new()
        {
            var value = new T();
            await value.ReadAsync(protocol, CancellationToken.None);
            return value;
        }

        [TestMethod]
        public void ConversionsPatternsConstantsAndNulls()
        {
            Event value = new Created { Id = 42 };
            var id = value switch { Created c => c.Id, Deleted d => d.Id };
            Assert.AreEqual(42L, id);
            Assert.AreEqual((short)1, value.FieldId);
            Assert.ThrowsExactly<ArgumentNullException>(() => new Event((Created)null!));
            Assert.ThrowsExactly<ArgumentNullException>(() => new Event((Deleted)null!));
            Assert.ThrowsExactly<ArgumentNullException>(() => new Identifier.Username(null!));
            Assert.ThrowsExactly<ArgumentNullException>(() => new Collection((List<Event>)null!));
            Assert.ThrowsExactly<ArgumentNullException>(() => new Collection((byte[])null!));
            Assert.ThrowsExactly<ArgumentNullException>(() => new MutablePayloads.Items(null!));
            Assert.ThrowsExactly<ArgumentNullException>(() => new Identifier((Identifier.Email)null!));
            Assert.ThrowsExactly<ArgumentNullException>(() => new Identifier.Email(null!));
            Assert.AreEqual(value, NativeUnionsConstants.initialEvent);
            Assert.AreEqual(value, ((LegacyOuter)NativeUnionsConstants.initialLegacy.Value).As_choice);
            Assert.AreEqual("hi", ((TaggedWithLegacy.Legacy)NativeUnionsConstants.initialTaggedLegacy.Value).Data.As_text);
            Assert.AreEqual("nested", ((LegacyOuter)NativeUnionsConstants.legacyValues[0].Value).As_text);
            Assert.AreEqual((short)2, NativeUnionsConstants.initialEvents[0].FieldId);
            Assert.IsTrue(NativeUnionsConstants.initialNested is Event);
            Identifier identifier = new Identifier.Username("alice");
            var text = identifier switch
            {
                Identifier.Email email => email.Data,
                Identifier.Username username => username.Data,
                Identifier.Id number => number.Data.ToString(),
            };
            Assert.AreEqual("alice", text);
            Assert.AreEqual(identifier, NativeUnionsConstants.initialIdentifier);
            Assert.AreNotEqual(identifier, new Identifier(new Identifier.Email("alice")));
            Assert.AreEqual(identifier.GetHashCode(), identifier.DeepCopy().GetHashCode());
            Assert.AreEqual(value, new Envelope().Initial);
            var copy = value.DeepCopy();
            Assert.AreEqual(value, copy);
            Assert.AreEqual(value.GetHashCode(), copy.GetHashCode());
            Assert.AreNotSame(value.Value, copy.Value);
            ((Created)copy.Value).Id = 7;
            Assert.AreEqual(42L, ((Created)value.Value).Id);
        }

        [TestMethod]
        [DataRow("binary")]
        [DataRow("compact")]
        [DataRow("json")]
        public async Task ProtocolCompatibilityAndGeneratedReaders(string kind)
        {
            var legacy = new LegacyEvent.created(new Created { Id = 42 });
            var bytes = await Write(kind, p => legacy.WriteAsync(p, CancellationToken.None));
            var native = await Read(kind, bytes, p => Event.ReadAsync(p, CancellationToken.None));
            var nativeBytes = await Write(kind, p => native.WriteAsync(p, CancellationToken.None));
            CollectionAssert.AreEqual(bytes, nativeBytes);
            var restored = await Read(kind, nativeBytes, p => LegacyEvent.ReadAsync(p, CancellationToken.None));
            Assert.AreEqual(legacy, restored);
            var plain = await Read(kind, nativeBytes, ReadStruct<PlainEvent>);
            Assert.AreEqual(42L, plain.Created!.Id);

            Identifier identifier = new Identifier.Email("alice");
            var envelope = new Envelope(native)
            {
                Event = native,
                Events = new List<Event> { native },
                Identifiers = new Dictionary<string, Identifier> { ["one"] = identifier },
            };
            bytes = await Write(kind, p => envelope.WriteAsync(p, CancellationToken.None));
            var decoded = await Read(kind, bytes, ReadStruct<Envelope>);
            Assert.AreEqual(native, decoded.Event);
            Assert.AreEqual(native, decoded.RequiredEvent);
            Assert.AreEqual(native, decoded.Events![0]);
            Assert.AreEqual(identifier, decoded.Identifiers!["one"]);
            Assert.AreEqual(envelope, decoded.DeepCopy());

            var outer = new LegacyOuter.choice(native);
            bytes = await Write(kind, p => outer.WriteAsync(p, CancellationToken.None));
            var outerCopy = await Read(kind, bytes, p => LegacyOuter.ReadAsync(p, CancellationToken.None));
            Assert.AreEqual(native, outerCopy.DeepCopy().As_choice);

            var args = new Events.InternalStructs.echo_args { Event = native };
            bytes = await Write(kind, p => args.WriteAsync(p, CancellationToken.None));
            Assert.AreEqual(native, (await Read(kind, bytes, ReadStruct<Events.InternalStructs.echo_args>)).Event);
            var result = new Events.InternalStructs.echo_result { Success = native };
            bytes = await Write(kind, p => result.WriteAsync(p, CancellationToken.None));
            Assert.AreEqual(native, (await Read(kind, bytes, ReadStruct<Events.InternalStructs.echo_result>)).Success);

            Collection collection = new List<Event> { native };
            var deepCopy = collection.DeepCopy();
            Assert.AreNotSame(collection.Value, deepCopy.Value);
            Assert.AreNotSame(((List<Event>)collection.Value)[0], ((List<Event>)deepCopy.Value)[0]);
            bytes = await Write(kind, p => collection.WriteAsync(p, CancellationToken.None));
            var collectionCopy = await Read(kind, bytes, p => Collection.ReadAsync(p, CancellationToken.None));
            Assert.AreEqual(native, ((List<Event>)collectionCopy.Value)[0]);
        }

        private static Event[] EventCases() => new Event[]
        {
            new Created { Id = 0 }, new Created { Id = 42 },
            new Deleted { Id = 0 }, new Deleted { Id = -7 },
        };

        private static Identifier[] IdentifierCases() => new Identifier[]
        {
            new Identifier.Email(""), new Identifier.Email("почта 📬"),
            new Identifier.Username(""), new Identifier.Username("用户"),
            new Identifier.Id(0), new Identifier.Id(long.MaxValue),
        };

        [TestMethod]
        [DataRow("binary")]
        [DataRow("compact")]
        [DataRow("json")]
        public async Task EveryCaseIsCompatibleWithLegacyAndStruct(string kind)
        {
            foreach (var value in EventCases())
            {
                LegacyEvent legacy = value switch
                {
                    Created c => new LegacyEvent.created(c),
                    Deleted d => new LegacyEvent.deleted(d),
                };
                var bytes = await Write(kind, p => legacy.WriteAsync(p, CancellationToken.None));
                Assert.AreEqual(value, await Read(kind, bytes, p => Event.ReadAsync(p, CancellationToken.None)));
                var nativeBytes = await Write(kind, p => value.WriteAsync(p, CancellationToken.None));
                CollectionAssert.AreEqual(bytes, nativeBytes);
                Assert.AreEqual(legacy, await Read(kind, nativeBytes, p => LegacyEvent.ReadAsync(p, CancellationToken.None)));
                var plain = await Read(kind, nativeBytes, ReadStruct<PlainEvent>);
                CollectionAssert.AreEqual(nativeBytes, await Write(kind, p => plain.WriteAsync(p, CancellationToken.None)));
            }
            foreach (var value in IdentifierCases())
            {
                LegacyIdentifier legacy = value switch
                {
                    Identifier.Email e => new LegacyIdentifier.email(e.Data),
                    Identifier.Username u => new LegacyIdentifier.username(u.Data),
                    Identifier.Id n => new LegacyIdentifier.id(n.Data),
                };
                var bytes = await Write(kind, p => legacy.WriteAsync(p, CancellationToken.None));
                Assert.AreEqual(value, await Read(kind, bytes, p => Identifier.ReadAsync(p, CancellationToken.None)));
                var nativeBytes = await Write(kind, p => value.WriteAsync(p, CancellationToken.None));
                CollectionAssert.AreEqual(bytes, nativeBytes);
                Assert.AreEqual(legacy, await Read(kind, nativeBytes, p => LegacyIdentifier.ReadAsync(p, CancellationToken.None)));
                var plain = await Read(kind, nativeBytes, ReadStruct<PlainIdentifier>);
                CollectionAssert.AreEqual(nativeBytes, await Write(kind, p => plain.WriteAsync(p, CancellationToken.None)));
            }
        }

        [TestMethod]
        [DataRow("binary")]
        [DataRow("compact")]
        [DataRow("json")]
        public async Task OptionalFieldsContainersAndMixedNesting(string kind)
        {
            var events = EventCases();
            var identifiers = IdentifierCases();
            var envelope = new Envelope(events[0]) { Events = new List<Event>(), Identifiers = new() };
            var bytes = await Write(kind, p => envelope.WriteAsync(p, CancellationToken.None));
            var decoded = await Read(kind, bytes, ReadStruct<Envelope>);
            Assert.IsNull(decoded.Event);
            Assert.HasCount(0, decoded.Events!);
            Assert.HasCount(0, decoded.Identifiers!);
            envelope.Events.AddRange(events);
            for (int i = 0; i < identifiers.Length; ++i) envelope.Identifiers.Add(i.ToString(), identifiers[i]);
            bytes = await Write(kind, p => envelope.WriteAsync(p, CancellationToken.None));
            decoded = await Read(kind, bytes, ReadStruct<Envelope>);
            CollectionAssert.AreEqual(events, decoded.Events!);
            CollectionAssert.AreEquivalent(envelope.Identifiers, decoded.Identifiers!);

            var keys = new UnionKeys
            {
                Events = new HashSet<Event>(events), EventNames = new(),
                Identifiers = new HashSet<Identifier>(identifiers), IdentifierNames = new(),
            };
            foreach (var value in events) keys.EventNames.Add(value, value.FieldId.ToString());
            foreach (var value in identifiers) keys.IdentifierNames.Add(value, value.FieldId.ToString());
            bytes = await Write(kind, p => keys.WriteAsync(p, CancellationToken.None));
            var decodedKeys = await Read(kind, bytes, ReadStruct<UnionKeys>);
            Assert.IsTrue(keys.Events.SetEquals(decodedKeys.Events!));
            Assert.IsTrue(keys.Identifiers.SetEquals(decodedKeys.Identifiers!));
            foreach (var value in events) Assert.AreEqual(keys.EventNames[value], decodedKeys.EventNames![value.DeepCopy()]);
            foreach (var value in identifiers) Assert.AreEqual(keys.IdentifierNames[value], decodedKeys.IdentifierNames![value.DeepCopy()]);

            foreach (var value in events)
            {
                Nested nested = value;
                bytes = await Write(kind, p => nested.WriteAsync(p, CancellationToken.None));
                Assert.AreEqual(nested, await Read(kind, bytes, p => Nested.ReadAsync(p, CancellationToken.None)));
                var legacy = new LegacyOuter.choice(value);
                NativeWithLegacy native = legacy;
                bytes = await Write(kind, p => native.WriteAsync(p, CancellationToken.None));
                Assert.AreEqual(native, await Read(kind, bytes, p => NativeWithLegacy.ReadAsync(p, CancellationToken.None)));
                TaggedWithLegacy tagged = new TaggedWithLegacy.Legacy(legacy);
                bytes = await Write(kind, p => tagged.WriteAsync(p, CancellationToken.None));
                Assert.AreEqual(tagged, await Read(kind, bytes, p => TaggedWithLegacy.ReadAsync(p, CancellationToken.None)));
            }
            foreach (var value in identifiers)
            {
                Nested nested = value;
                bytes = await Write(kind, p => nested.WriteAsync(p, CancellationToken.None));
                Assert.AreEqual(nested, await Read(kind, bytes, p => Nested.ReadAsync(p, CancellationToken.None)));
            }
            foreach (Collection value in new Collection[]
            {
                new List<Event>(), new List<Event>(events),
                new Dictionary<string, Identifier>(), envelope.Identifiers,
                Array.Empty<byte>(), new byte[] { 0, 127, 255 },
            })
            {
                bytes = await Write(kind, p => value.WriteAsync(p, CancellationToken.None));
                var restored = await Read(kind, bytes, p => Collection.ReadAsync(p, CancellationToken.None));
                Assert.AreEqual(value.FieldId, restored.FieldId);
                CollectionAssert.AreEqual(bytes, await Write(kind, p => restored.WriteAsync(p, CancellationToken.None)));
            }
        }

        [TestMethod]
        [DataRow("binary")]
        [DataRow("compact")]
        [DataRow("json")]
        public async Task ScalarAndTaggedContainerPayloadsRoundTrip(string kind)
        {
            foreach (Scalars value in new Scalars[]
            {
                false, true, (sbyte)-128, (short)0, (int)0, (long)0, 0.0, -1.5,
                "", "Unicode: привет 🌍", Guid.Empty, Guid.Parse("00112233-4455-6677-8899-aabbccddeeff"),
                Status.READY, Status.DONE,
            })
            {
                var bytes = await Write(kind, p => value.WriteAsync(p, CancellationToken.None));
                var decoded = await Read(kind, bytes, p => Scalars.ReadAsync(p, CancellationToken.None));
                Assert.AreEqual(value.FieldId, decoded.FieldId);
                Assert.AreEqual(value, decoded);
                Assert.AreEqual(value, value.DeepCopy());
                Assert.AreEqual(value.GetHashCode(), value.DeepCopy().GetHashCode());
            }
            foreach (MutablePayloads value in new MutablePayloads[]
            {
                new MutablePayloads.Items(new()), new MutablePayloads.Items(new() { new Created { Id = 0 } }),
                new MutablePayloads.Names(new()), new MutablePayloads.Names(new() { "", "Unicode: мир" }),
                new MutablePayloads.ByName(new()), new MutablePayloads.ByName(new() { ["key"] = new Created { Id = 42 } }),
                new MutablePayloads.Bytes(Array.Empty<byte>()), new MutablePayloads.Bytes(new byte[] { 0, 255 }),
            })
            {
                var bytes = await Write(kind, p => value.WriteAsync(p, CancellationToken.None));
                var decoded = await Read(kind, bytes, p => MutablePayloads.ReadAsync(p, CancellationToken.None));
                Assert.AreEqual(value.FieldId, decoded.FieldId);
                CollectionAssert.AreEqual(bytes, await Write(kind, p => decoded.WriteAsync(p, CancellationToken.None)));
                CollectionAssert.AreEqual(bytes, await Write(kind, p => value.DeepCopy().WriteAsync(p, CancellationToken.None)));
            }
        }

        [TestMethod]
        [DataRow("binary")]
        [DataRow("compact")]
        [DataRow("json")]
        public async Task TaggedAndStructOuterUnionsReadNativePayloads(string kind)
        {
            foreach (var value in EventCases())
            {
                TaggedNested tagged = new TaggedNested.Choice(value);
                var bytes = await Write(kind, p => tagged.WriteAsync(p, CancellationToken.None));
                Assert.AreEqual(tagged, await Read(kind, bytes, p => TaggedNested.ReadAsync(p, CancellationToken.None)));
                var plain = new PlainOuter { Choice = value };
                bytes = await Write(kind, p => plain.WriteAsync(p, CancellationToken.None));
                Assert.AreEqual(value, (await Read(kind, bytes, ReadStruct<PlainOuter>)).Choice);
            }
            foreach (var value in IdentifierCases())
            {
                TaggedNested tagged = new TaggedNested.Identifier(value);
                var bytes = await Write(kind, p => tagged.WriteAsync(p, CancellationToken.None));
                Assert.AreEqual(tagged, await Read(kind, bytes, p => TaggedNested.ReadAsync(p, CancellationToken.None)));
                var plain = new PlainOuter { Identifier = value };
                bytes = await Write(kind, p => plain.WriteAsync(p, CancellationToken.None));
                Assert.AreEqual(value, (await Read(kind, bytes, ReadStruct<PlainOuter>)).Identifier);
                var legacy = new LegacyOuter.identifier(value);
                bytes = await Write(kind, p => legacy.WriteAsync(p, CancellationToken.None));
                Assert.AreEqual(legacy, await Read(kind, bytes, p => LegacyOuter.ReadAsync(p, CancellationToken.None)));
            }
            NativeWithLegacy text = "";
            var textBytes = await Write(kind, p => text.WriteAsync(p, CancellationToken.None));
            Assert.AreEqual(text, await Read(kind, textBytes, p => NativeWithLegacy.ReadAsync(p, CancellationToken.None)));
            TaggedWithLegacy taggedText = new TaggedWithLegacy.Text("Unicode: мир");
            textBytes = await Write(kind, p => taggedText.WriteAsync(p, CancellationToken.None));
            Assert.AreEqual(taggedText, await Read(kind, textBytes, p => TaggedWithLegacy.ReadAsync(p, CancellationToken.None)));
        }

        [TestMethod]
        [DataRow("binary", false)]
        [DataRow("compact", false)]
        [DataRow("json", false)]
        [DataRow("binary", true)]
        [DataRow("compact", true)]
        [DataRow("json", true)]
        public async Task RejectsInvalidFieldCombinations(string kind, bool tagged)
        {
            foreach (var scenario in new[] { "empty", "unknown", "wrong", "repeated", "different", "known-unknown", "unknown-known" })
            {
                short[] ids = scenario switch
                {
                    "empty" => Array.Empty<short>(), "unknown" => new short[] { 99 },
                    "repeated" => new short[] { 1, 1 }, "different" => new short[] { 1, 2 },
                    "known-unknown" => new short[] { 1, 99 }, "unknown-known" => new short[] { 99, 1 },
                    _ => new short[] { 1 },
                };
                var bytes = await Write(kind, async p =>
                {
                    await p.WriteStructBeginAsync(new TStruct("Event"), CancellationToken.None);
                    foreach (short id in ids)
                    {
                        await p.WriteFieldBeginAsync(new TField("renamed", scenario == "wrong" ? TType.String : TType.Struct, id), CancellationToken.None);
                        if (scenario == "wrong") await p.WriteStringAsync("wrong payload", CancellationToken.None);
                        else await new Created { Id = 42 }.WriteAsync(p, CancellationToken.None);
                        await p.WriteFieldEndAsync(CancellationToken.None);
                    }
                    await p.WriteFieldStopAsync(CancellationToken.None);
                    await p.WriteStructEndAsync(CancellationToken.None);
                });
                if (tagged)
                    await Assert.ThrowsExactlyAsync<TProtocolException>(() => Read(kind, bytes, p => TaggedEvent.ReadAsync(p, CancellationToken.None)), scenario);
                else
                    await Assert.ThrowsExactlyAsync<TProtocolException>(() => Read(kind, bytes, p => Event.ReadAsync(p, CancellationToken.None)), scenario);
            }
        }

        [TestMethod]
        [DataRow("binary")]
        [DataRow("compact")]
        [DataRow("json")]
        public async Task RejectsTruncatedAndIncompletePayloads(string kind)
        {
            Event value = new Created { Id = 42 };
            var bytes = await Write(kind, p => value.WriteAsync(p, CancellationToken.None));
            foreach (int length in new[] { 0, bytes.Length / 2, bytes.Length - 1 })
            {
                var truncated = bytes[..length];
                await Assert.ThrowsAsync<Thrift.Transport.TTransportException>(() => Read(kind, truncated, p => Event.ReadAsync(p, CancellationToken.None)));
                await Assert.ThrowsAsync<Thrift.Transport.TTransportException>(() => Read(kind, truncated, p => TaggedEvent.ReadAsync(p, CancellationToken.None)));
            }
            bytes = await Write(kind, async p =>
            {
                await p.WriteStructBeginAsync(new TStruct("StrictEvent"), CancellationToken.None);
                await p.WriteFieldBeginAsync(new TField("payload", TType.Struct, 1), CancellationToken.None);
                await p.WriteStructBeginAsync(new TStruct("StrictPayload"), CancellationToken.None);
                await p.WriteFieldStopAsync(CancellationToken.None);
                await p.WriteStructEndAsync(CancellationToken.None);
                await p.WriteFieldEndAsync(CancellationToken.None);
                await p.WriteFieldStopAsync(CancellationToken.None);
                await p.WriteStructEndAsync(CancellationToken.None);
            });
            await Assert.ThrowsExactlyAsync<TProtocolException>(() => Read(kind, bytes, p => StrictEvent.ReadAsync(p, CancellationToken.None)));
            await Assert.ThrowsExactlyAsync<TProtocolException>(() => Read(kind, bytes, p => StrictTaggedEvent.ReadAsync(p, CancellationToken.None)));
        }

        [TestMethod]
        [DataRow("binary")]
        [DataRow("compact")]
        [DataRow("json")]
        public async Task SchemaEvolutionPreservesKnownCasesAndRejectsNewCases(string kind)
        {
            foreach (var value in EventCases())
            {
                var bytes = await Write(kind, p => value.WriteAsync(p, CancellationToken.None));
                var renamed = await Read(kind, bytes, p => EventRenamed.ReadAsync(p, CancellationToken.None));
                Assert.AreEqual(value.FieldId, renamed.FieldId);
                Assert.AreEqual(value.Value, renamed.Value);
                var renamedBytes = await Write(kind, p => renamed.WriteAsync(p, CancellationToken.None));
                Assert.AreEqual(value, await Read(kind, renamedBytes, p => Event.ReadAsync(p, CancellationToken.None)));
                var extended = await Read(kind, bytes, p => EventExtended.ReadAsync(p, CancellationToken.None));
                Assert.AreEqual(value, await Read(kind, await Write(kind, p => extended.WriteAsync(p, CancellationToken.None)), p => Event.ReadAsync(p, CancellationToken.None)));
            }
            foreach (var value in IdentifierCases())
            {
                var bytes = await Write(kind, p => value.WriteAsync(p, CancellationToken.None));
                var renamed = await Read(kind, bytes, p => IdentifierRenamed.ReadAsync(p, CancellationToken.None));
                var extended = await Read(kind, bytes, p => IdentifierExtended.ReadAsync(p, CancellationToken.None));
                Assert.AreEqual(value.FieldId, renamed.FieldId);
                Assert.AreEqual(value, await Read(kind, await Write(kind, p => renamed.WriteAsync(p, CancellationToken.None)), p => Identifier.ReadAsync(p, CancellationToken.None)));
                Assert.AreEqual(value, await Read(kind, await Write(kind, p => extended.WriteAsync(p, CancellationToken.None)), p => Identifier.ReadAsync(p, CancellationToken.None)));
            }
            EventExtended added = "new case";
            var newBytes = await Write(kind, p => added.WriteAsync(p, CancellationToken.None));
            await Assert.ThrowsExactlyAsync<TProtocolException>(() => Read(kind, newBytes, p => Event.ReadAsync(p, CancellationToken.None)));
            Assert.IsInstanceOfType<LegacyEvent.___undefined>(await Read(kind, newBytes, p => LegacyEvent.ReadAsync(p, CancellationToken.None)));
            IdentifierExtended extra = new IdentifierExtended.Active(true);
            newBytes = await Write(kind, p => extra.WriteAsync(p, CancellationToken.None));
            await Assert.ThrowsExactlyAsync<TProtocolException>(() => Read(kind, newBytes, p => Identifier.ReadAsync(p, CancellationToken.None)));
            Assert.IsInstanceOfType<LegacyIdentifier.___undefined>(await Read(kind, newBytes, p => LegacyIdentifier.ReadAsync(p, CancellationToken.None)));
        }

        private sealed class EchoHandler : Events.IAsync
        {
            public object? Received { get; private set; }
            public Task<Event> echo(Event? value, CancellationToken cancellationToken)
            {
                Received = value;
                return Task.FromResult(value!);
            }
            public Task<Identifier> identify(Identifier? value, CancellationToken cancellationToken)
            {
                Received = value;
                return Task.FromResult(value!);
            }
        }

        // Dispatch when the generated client flushes its request, before it reads the reply.
        private sealed class RpcTransport : TMemoryBufferTransport
        {
            private readonly string kind;
            private readonly Events.AsyncProcessor processor;
            private readonly TMemoryBufferTransport response;

            public RpcTransport(string kind, EchoHandler handler, TMemoryBufferTransport response)
                : base(new TConfiguration())
            {
                this.kind = kind;
                this.response = response;
                processor = new Events.AsyncProcessor(handler);
            }

            public override async Task FlushAsync(CancellationToken cancellationToken)
            {
                using var request = new TMemoryBufferTransport(GetBuffer(), new TConfiguration());
                using var input = Protocol(kind, request);
                var reply = await Write(kind, async output =>
                {
                    Assert.IsTrue(await processor.ProcessAsync(input, output, cancellationToken));
                });
                await response.WriteAsync(reply, 0, reply.Length, cancellationToken);
                response.Position = 0;
            }
        }

        [TestMethod]
        [DataRow("binary")]
        [DataRow("compact")]
        [DataRow("json")]
        public async Task GeneratedClientProcessorAndHandlerRoundTrip(string kind)
        {
            foreach (var value in EventCases())
            {
                var handler = new EchoHandler();
                using var response = new TMemoryBufferTransport(new TConfiguration());
                using var request = new RpcTransport(kind, handler, response);
                using var client = new Events.Client(Protocol(kind, response), Protocol(kind, request));
                Assert.AreEqual(value, await client.echo(value, CancellationToken.None));
                Assert.AreEqual(value, handler.Received);
                Assert.AreNotSame(value, handler.Received);
            }
            foreach (var value in IdentifierCases())
            {
                var handler = new EchoHandler();
                using var response = new TMemoryBufferTransport(new TConfiguration());
                using var request = new RpcTransport(kind, handler, response);
                using var client = new Events.Client(Protocol(kind, response), Protocol(kind, request));
                Assert.AreEqual(value, await client.identify(value, CancellationToken.None));
                Assert.AreEqual(value, handler.Received);
                Assert.AreNotSame(value, handler.Received);
            }
        }

        [TestMethod]
        public void NumericConstantsSelectTheDeclaredCase()
        {
            var values = new[] { NativeUnionsConstants.smallNumber, NativeUnionsConstants.mediumNumber,
                                 NativeUnionsConstants.largeNumber, NativeUnionsConstants.realNumber };
            short[] ids = { 1, 7, 42, 90 };
            Type[] types = { typeof(short), typeof(int), typeof(long), typeof(double) };
            for (int i = 0; i < values.Length; ++i)
            {
                Assert.AreEqual(ids[i], values[i].FieldId);
                Assert.AreEqual(types[i], values[i].Value.GetType());
                Assert.AreEqual(values[i], values[i].DeepCopy());
            }
            Assert.AreEqual((short)2, NativeUnionsConstants.initialEnvelope.RequiredEvent!.FieldId);
            Assert.AreEqual((short)42, NativeUnionsConstants.initialIdentifiers["user"].FieldId);
        }

        [TestMethod]
        public void EqualityAndHashCollectionsFollowPayloadSemantics()
        {
            foreach (var value in EventCases())
            {
                var second = value.DeepCopy();
                var third = second.DeepCopy();
                Assert.IsTrue(value.Equals(second) && second.Equals(value));
                Assert.IsTrue(second.Equals(third) && value.Equals(third));
                Assert.IsFalse(value.Equals(null));
                Assert.IsFalse(value.Equals(value.Value));
                Assert.AreEqual(value.GetHashCode(), second.GetHashCode());
                Assert.HasCount(1, new HashSet<Event> { value, second, third });
                Assert.AreEqual("found", new Dictionary<Event, string> { [value] = "found" }[third]);
            }
            Assert.AreNotEqual(new Event(new Created { Id = 1 }), new Event(new Created { Id = 2 }));
            Assert.AreNotEqual(new Event(new Created { Id = 1 }), new Event(new Deleted { Id = 1 }));
            foreach (var value in IdentifierCases())
            {
                var second = value.DeepCopy();
                var third = second.DeepCopy();
                Assert.IsTrue(value.Equals(second) && second.Equals(value));
                Assert.IsTrue(second.Equals(third) && value.Equals(third));
                Assert.IsFalse(value.Equals(null));
                Assert.IsFalse(value.Equals(value.Value));
                Assert.AreEqual(value.GetHashCode(), second.GetHashCode());
                Assert.HasCount(1, new HashSet<Identifier> { value, second, third });
                Assert.AreEqual("found", new Dictionary<Identifier, string> { [value] = "found" }[third]);
            }
            Assert.AreNotEqual(new Identifier(new Identifier.Email("a")), new Identifier(new Identifier.Email("b")));
            Assert.AreNotEqual(new Identifier(new Identifier.Email("a")), new Identifier(new Identifier.Username("a")));

            var items = new List<Event> { new Created { Id = 1 } };
            Collection original = items;
            var samePayload = new Collection(items);
            var copy = original.DeepCopy();
            Assert.AreEqual(original, samePayload);
            Assert.AreNotEqual(original, copy); // List<T>.Equals uses reference identity.
            CollectionAssert.AreEqual(items, (List<Event>)copy.Value);
            ((Created)items[0].Value).Id = 2;
            Assert.AreEqual(1L, ((Created)((List<Event>)copy.Value)[0].Value).Id);
            ((Created)((List<Event>)copy.Value)[0].Value).Id = 3;
            Assert.AreEqual(2L, ((Created)items[0].Value).Id);
            var identifiers = new Dictionary<string, Identifier> { ["user"] = new Identifier.Email("a") };
            Collection mapped = identifiers;
            var mapCopy = mapped.DeepCopy();
            Assert.AreNotEqual(mapped, mapCopy);
            identifiers["user"] = new Identifier.Email("b");
            Assert.AreEqual("a", ((Identifier.Email)((Dictionary<string, Identifier>)mapCopy.Value)["user"].Value).Data);
            ((Dictionary<string, Identifier>)mapCopy.Value).Clear();
            Assert.HasCount(1, identifiers);
            var bytes = new byte[] { 1, 2 };
            Collection binary = bytes;
            Assert.AreEqual(binary, new Collection(bytes));
            Assert.AreNotEqual(binary, binary.DeepCopy());
            CollectionAssert.AreEqual(bytes, (byte[])binary.DeepCopy().Value);
        }

        [TestMethod]
        public void ConstructorsRetainPayloadAndDeepCopySeparatesMutations()
        {
            var created = new Created { Id = 1 };
            Event value = created;
            created.Id = 2;
            Assert.AreSame(created, value.Value);
            Assert.AreEqual(2L, ((Created)value.Value).Id);
            var eventCopy = value.DeepCopy();
            created.Id = 3;
            Assert.AreEqual(2L, ((Created)eventCopy.Value).Id);
            ((Created)eventCopy.Value).Id = 4;
            Assert.AreEqual(3L, created.Id);

            var items = new List<Created> { created };
            MutablePayloads tagged = new MutablePayloads.Items(items);
            items.Add(new Created { Id = 5 });
            Assert.AreSame(items, ((MutablePayloads.Items)tagged.Value).Data);
            var copyItems = ((MutablePayloads.Items)tagged.DeepCopy().Value).Data;
            copyItems[0].Id = 6;
            Assert.AreEqual(3L, items[0].Id);
            items[1].Id = 7;
            Assert.AreEqual(5L, copyItems[1].Id);
            copyItems.Add(new Created());
            Assert.HasCount(2, items);

            var map = new Dictionary<string, Created> { ["first"] = created };
            tagged = new MutablePayloads.ByName(map);
            Assert.AreSame(map, ((MutablePayloads.ByName)tagged.Value).Data);
            var mapCopy = ((MutablePayloads.ByName)tagged.DeepCopy().Value).Data;
            mapCopy["first"].Id = 8;
            Assert.AreEqual(3L, map["first"].Id);
            map["first"].Id = 9;
            Assert.AreEqual(8L, mapCopy["first"].Id);
            mapCopy.Add("second", new Created());
            Assert.HasCount(1, map);

            var names = new HashSet<string> { "one" };
            tagged = new MutablePayloads.Names(names);
            Assert.AreSame(names, ((MutablePayloads.Names)tagged.Value).Data);
            var namesCopy = ((MutablePayloads.Names)tagged.DeepCopy().Value).Data;
            names.Add("two");
            namesCopy.Add("three");
            Assert.IsFalse(names.Contains("three"));
            Assert.IsFalse(namesCopy.Contains("two"));

            var bytes = new byte[] { 1, 2 };
            tagged = new MutablePayloads.Bytes(bytes);
            Assert.AreSame(bytes, ((MutablePayloads.Bytes)tagged.Value).Data);
            var bytesCopy = ((MutablePayloads.Bytes)tagged.DeepCopy().Value).Data;
            bytes[0] = 3;
            bytesCopy[1] = 4;
            Assert.AreEqual((byte)1, bytesCopy[0]);
            Assert.AreEqual((byte)2, bytes[1]);
        }
    }
}
