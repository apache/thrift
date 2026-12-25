// Licensed to the Apache Software Foundation(ASF) under one
// or more contributor license agreements.See the NOTICE file
// distributed with this work for additional information
// regarding copyright ownership.The ASF licenses this file
// to you under the Apache License, Version 2.0 (the
// "License"); you may not use this file except in compliance
// with the License. You may obtain a copy of the License at
//
//     http://www.apache.org/licenses/LICENSE-2.0
//
// Unless required by applicable law or agreed to in writing,
// software distributed under the License is distributed on an
// "AS IS" BASIS, WITHOUT WARRANTIES OR CONDITIONS OF ANY
// KIND, either express or implied. See the License for the
// specific language governing permissions and limitations
// under the License.

using System.Collections.Generic;
using System.Linq;
using System.Threading;
using System.Threading.Tasks;
using Microsoft.VisualStudio.TestTools.UnitTesting;
using Thrift.Transport;
using Thrift.Transport.Client;

namespace Thrift.Tests.Transports
{
    [TestClass]
    public class TBufferedTransportTests
    {
        [TestMethod]
        [DataRow(1024, 4, 1500, 1504)]
        [DataRow(65536, 4, 4096, 0)]
        [DataRow(16, 1, 16, 17)]
        [DataRow(1024, 0, 1024, 1024)]
        [DataRow(1024, 512, 1024, 1536)]
        [DataRow(1024, 512, 512, 0)]
        public async Task WriteAsync_PreservesBufferSize(int capacity, int prefix, int payload, int expectedWritten)
        {
            var inner = new TMemoryBufferTransport(new TConfiguration());
            using var transport = new TBufferedTransport(inner, capacity);
            var data = Enumerable.Range(0, prefix + payload).Select(i => (byte)i).ToArray();

            await transport.WriteAsync(data, 0, prefix, default);
            await transport.WriteAsync(data, prefix, payload, default);
            Assert.AreEqual(expectedWritten, inner.Length);

            await transport.FlushAsync(default);
            CollectionAssert.AreEqual(data, inner.GetBuffer());
        }

        [TestMethod]
        public async Task FlushAsync_PreservesBufferSizeAcrossWrites()
        {
            var inner = new TMemoryBufferTransport(new TConfiguration());
            using var transport = new TBufferedTransport(inner, 1024);
            for (int i = 0; i < 3; i++)
            {
                var written = inner.Length;
                await transport.WriteAsync(new byte[512], default);
                Assert.AreEqual(written, inner.Length);
                await transport.FlushAsync(default);
                Assert.AreEqual(written + 512, inner.Length);

                await transport.WriteAsync(new byte[1500], default);
                Assert.AreEqual(written + 512 + 1500, inner.Length);
            }
        }

        [TestMethod]
        [DataRow(1024)]
        [DataRow(65536)]
        public async Task ReadAsync_ShortReadsPreserveBufferSize(int capacity)
        {
            var data = Enumerable.Range(0, 12).Select(i => (byte)i).ToArray();
            var inner = new ShortReadTransport(data);
            using var transport = new TBufferedTransport(inner, capacity);
            var result = new byte[data.Length];

            for (int i = 0; i < result.Length; i++)
            {
                Assert.AreEqual(1, await transport.ReadAsync(result, i, 1, default));
            }

            CollectionAssert.AreEqual(data, result);
            CollectionAssert.AreEqual(new[] { capacity, capacity, capacity }, inner.Requests);
        }

        private sealed class ShortReadTransport : TMemoryBufferTransport
        {
            public List<int> Requests { get; } = new List<int>();

            public ShortReadTransport(byte[] data) : base(data, new TConfiguration())
            {
            }

            public override ValueTask<int> ReadAsync(byte[] buffer, int offset, int length, CancellationToken cancellationToken)
            {
                Requests.Add(length);
                return base.ReadAsync(buffer, offset, System.Math.Min(4, length), cancellationToken);
            }
        }
    }
}
