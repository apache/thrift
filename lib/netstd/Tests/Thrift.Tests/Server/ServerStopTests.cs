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
using System.Net;
using System.Net.Sockets;
using System.Threading;
using System.Threading.Tasks;
using Microsoft.Extensions.Logging.Abstractions;
using Microsoft.VisualStudio.TestTools.UnitTesting;
using NSubstitute;
using Thrift.Processor;
using Thrift.Protocol;
using Thrift.Server;
using Thrift.Transport;
using Thrift.Transport.Server;

namespace Thrift.Tests.Server
{
    // THRIFT-4500: Stop() has to end the handlers of clients that are connected but idle
    [TestClass]
    public class ServerStopTests
    {
        private const int TestTimeoutMs = 30000;
        private static readonly TimeSpan StopTimeout = TimeSpan.FromSeconds(10);

        private static TServerSocketTransport CreateServerTransport()
        {
            var listener = new TcpListener(IPAddress.Loopback, 0);
            return new TServerSocketTransport(listener, new TConfiguration());
        }

        private static async Task AssertStopEndsServerAndClosesIdleClientAsync(Func<TServerTransport, TServer> createServer)
        {
            var transport = CreateServerTransport();
            var server = createServer(transport);
            var accepted = new TaskCompletionSource<bool>(TaskCreationOptions.RunContinuationsAsynchronously);
            var events = Substitute.For<ITServerEventHandler>();
            events.CreateContextAsync(Arg.Any<TProtocol>(), Arg.Any<TProtocol>(), Arg.Any<CancellationToken>())
                .Returns(_ =>
                {
                    accepted.TrySetResult(true);
                    return Task.FromResult(new object());
                });
            server.SetEventHandler(events);
            var serveTask = server.ServeAsync(CancellationToken.None);

            using var client = new TcpClient();
            // ServeAsync binds the port on its first synchronous step, so GetPort() is valid here
            await client.ConnectAsync(IPAddress.Loopback, transport.GetPort());

            // A successful TCP connect alone does not mean a handler owns the client.
            Assert.AreSame(accepted.Task, await Task.WhenAny(accepted.Task, Task.Delay(StopTimeout)),
                "Server did not start a client handler");
            Assert.IsFalse(serveTask.IsCompleted, "ServeAsync ended before Stop()");

            server.Stop();

            var finished = await Task.WhenAny(serveTask, Task.Delay(StopTimeout));
            Assert.AreSame(serveTask, finished, "ServeAsync did not return after Stop() with an idle client connected");
            await serveTask;

            // the server side of the idle connection has to be closed as well
            var buffer = new byte[1];
            var read = client.GetStream().ReadAsync(buffer, 0, 1);
            var readFinished = await Task.WhenAny(read, Task.Delay(StopTimeout));
            Assert.AreSame(read, readFinished, "Idle client connection was not closed by Stop()");
            try
            {
                Assert.AreEqual(0, await read, "Client expected end of stream");
            }
            catch (System.IO.IOException)
            {
                // reset instead of an orderly close also means the connection is gone
            }
        }

        [TestMethod]
        [Timeout(TestTimeoutMs)]
        public async Task TSimpleAsyncServer_Stop_EndsServeWithIdleClient()
        {
            await AssertStopEndsServerAndClosesIdleClientAsync(transport =>
                new TSimpleAsyncServer(
                    Substitute.For<ITAsyncProcessor>(),
                    transport,
                    new TBinaryProtocol.Factory(),
                    new TBinaryProtocol.Factory(),
                    NullLoggerFactory.Instance));
        }

        [TestMethod]
        [Timeout(TestTimeoutMs)]
        public async Task TThreadPoolAsyncServer_Stop_ClosesIdleClient()
        {
            await AssertStopEndsServerAndClosesIdleClientAsync(transport =>
                new TThreadPoolAsyncServer(Substitute.For<ITAsyncProcessor>(), transport));
        }
    }
}
