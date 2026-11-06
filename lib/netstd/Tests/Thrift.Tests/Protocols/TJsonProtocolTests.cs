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

using System;
using System.Collections.Generic;
using System.Text;
using System.Threading;
using System.Threading.Tasks;
using Microsoft.VisualStudio.TestTools.UnitTesting;
using Thrift.Protocol;
using Thrift.Protocol.Entities;
using Thrift.Transport;
using Thrift.Transport.Client;

namespace Thrift.Tests.Protocols
{
    // ReSharper disable once InconsistentNaming
    [TestClass]
    public class TJSONProtocolTests
    {
        [TestMethod]
        public void TJSONProtocol_Can_Create_Instance_Test()
        {
            var httpClientTransport = new THttpTransport( new Uri("http://localhost"), null, null, null);

            var result = new TJSONProtocolWrapper(httpClientTransport);

            Assert.IsNotNull(result);
            Assert.IsNotNull(result.WrappedContext);
            Assert.IsNotNull(result.WrappedReader);
            Assert.IsNotNull(result.Transport);
            Assert.IsTrue(result.WrappedRecursionDepth == 0);
            Assert.IsTrue(result.WrappedRecursionLimit == TConfiguration.DEFAULT_RECURSION_DEPTH);

            Assert.IsTrue(result.Transport.Equals(httpClientTransport));
            Assert.IsTrue(result.WrappedContext.GetType().Name.Equals("JSONBaseContext", StringComparison.OrdinalIgnoreCase));
            Assert.IsTrue(result.WrappedReader.GetType().Name.Equals("LookaheadReader", StringComparison.OrdinalIgnoreCase));
        }

        [TestMethod]
        public async Task TJSONProtocol_ReadString_Accepts_Uppercase_Hex_In_Unicode_Escape_Test()
        {
            // JSON allows either case of hex digits in \u escapes (RFC 8259, section 7)
            foreach (var (json, expected) in new[]
            {
                ("\"\\u00E9\"", "\u00e9"),
                ("\"\\u00e9\"", "\u00e9"),
                ("\"\\u00E9x\\uD83D\\uDE00\"", "\u00e9x\U0001F600")
            })
            {
                var stream = new System.IO.MemoryStream(Encoding.UTF8.GetBytes(json));
                var proto = new TJsonProtocol(new TStreamTransport(stream, null, new TConfiguration()));
                var result = await proto.ReadStringAsync(default);
                Assert.AreEqual(expected, result);
            }
        }

        private class TJSONProtocolWrapper(TTransport trans) : TJsonProtocol(trans)
        {
            public object WrappedContext => Context;
            public object WrappedReader => Reader;
            public int WrappedRecursionDepth => RecursionDepth;
            public int WrappedRecursionLimit => RecursionLimit;
        }
    }
}
