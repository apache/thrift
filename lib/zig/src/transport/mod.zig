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

const interface = @import("interface.zig");
pub const TTransport = interface.TTransport;
pub const TServerTransport = interface.TServerTransport;
pub const TTransportFactory = interface.TTransportFactory;

const framedTransport = @import("framed_transport.zig");
pub const TFramedTransport = framedTransport.TFramedTransport;
pub const TFramedTransportFactory = framedTransport.TFramedTransportFactory;
pub const FramedTransportError = framedTransport.FramedTransportError;

const socket = @import("socket.zig");
pub const TSocket = socket.TSocket;

const server_socket = @import("server_socket.zig");
pub const TServerSocket = server_socket.TServerSocket;

pub const TTestingMemoryTransport = @import("../testing/memory_transport.zig").TTestingMemoryTransport;

test {
    _ = framedTransport;
    _ = server_socket;
}
