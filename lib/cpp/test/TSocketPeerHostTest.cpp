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

#include <thrift/thrift-config.h>

#include <boost/test/unit_test.hpp>
#include <thrift/transport/TSocket.h>

#if defined(__linux__)
#include <arpa/inet.h>
#include <dlfcn.h>
#include <netdb.h>
#include <netinet/in.h>
#include <sys/socket.h>

using apache::thrift::transport::TSocket;

namespace {
thread_local bool failReverseLookup = false;
thread_local int reverseLookups = 0;

struct ReverseLookupFailure {
  ReverseLookupFailure() {
    reverseLookups = 0;
    failReverseLookup = true;
  }
  ~ReverseLookupFailure() { failReverseLookup = false; }
};
} // namespace

extern "C" int getnameinfo(const sockaddr* addr,
                           socklen_t addrlen,
                           char* host,
                           socklen_t hostlen,
                           char* serv,
                           socklen_t servlen,
                           int flags) {
  using Fn = decltype(&getnameinfo);
  static Fn real = reinterpret_cast<Fn>(dlsym(RTLD_NEXT, "getnameinfo"));
  if (failReverseLookup && !(flags & NI_NUMERICHOST)) {
    ++reverseLookups;
    return EAI_AGAIN;
  }
  return real(addr, addrlen, host, hostlen, serv, servlen, flags);
}

BOOST_AUTO_TEST_SUITE(TSocketPeerHostTest)

BOOST_AUTO_TEST_CASE(test_peer_host_when_reverse_lookup_fails) {
  int fd = ::socket(AF_INET, SOCK_STREAM, 0);
  BOOST_REQUIRE(fd >= 0);
  TSocket socket(fd);

  sockaddr_in peer{};
  peer.sin_family = AF_INET;
  peer.sin_port = htons(9090);
  BOOST_REQUIRE_EQUAL(inet_pton(AF_INET, "192.0.2.1", &peer.sin_addr), 1);
  socket.setCachedAddress(reinterpret_cast<sockaddr*>(&peer), sizeof(peer));

  ReverseLookupFailure failure;
  BOOST_CHECK_EQUAL(socket.getPeerHost(), "192.0.2.1");
  BOOST_CHECK_EQUAL(reverseLookups, 1);
  BOOST_CHECK_EQUAL(socket.getPeerAddress(), "192.0.2.1");
}

BOOST_AUTO_TEST_SUITE_END()

#endif
