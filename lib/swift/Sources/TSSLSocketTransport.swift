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

import Foundation

#if os(Linux)
public class TSSLSocketTransport {
  init(hostname: String, port: UInt16) {
    assert(false, "Security not available in Linux, TSSLSocketTransport Unavailable for now")
  }
}
#else
/// TLS over TCP. It takes TLS 1.2 or later and a server whose certificate the system
/// trusts for the host name. A connection that fails is reported by the first read
/// or write.
public class TSSLSocketTransport: TStreamTransport {
  public init(hostname: String, port: UInt16) throws {
    let streams = TCFSocketTransport.openStreams(hostname: hostname, port: Int(port), secure: true)
    super.init(inputStream: streams?.input, outputStream: streams?.output)
    guard streams != nil else {
      throw TSSLSocketTransportError(error: .connect)
    }

    // Without a delegate, a read or a write waits forever once the connection fails.
    self.input?.delegate = self
    self.output?.delegate = self
  }

  public override func isOpen() -> Bool {
    switch output?.streamStatus {
    case .opening?, .open?, .writing?: return true
    default: return false
    }
  }
}

extension TSSLSocketTransport: StreamDelegate { }
#endif
