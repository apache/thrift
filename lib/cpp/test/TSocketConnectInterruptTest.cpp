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

// A signal that arrives while TSocket::open() waits for the connection must not
// fail the open. connect() or poll() returns EINTR, but the connection attempt
// carries on and completes on its own.
//
// The server listens with a backlog of one and does not accept, so the SYN of
// the connection under test is dropped and the kernel retransmits it. That keeps
// connect() blocked long enough to interrupt it. A helper thread then sends the
// signal, waits, and accepts, which lets the retransmitted SYN through.

#define BOOST_TEST_MODULE TSocketConnectInterruptTest
#include <boost/test/unit_test.hpp>

// How a full accept queue treats further connects differs between systems.
#if defined(__linux__)

#include <atomic>
#include <chrono>
#include <cstring>
#include <memory>
#include <thread>
#include <vector>

#include <arpa/inet.h>
#include <fcntl.h>
#include <netinet/in.h>
#include <pthread.h>
#include <signal.h>
#include <sys/socket.h>
#include <unistd.h>

#include <thrift/transport/TSocket.h>
#include <thrift/transport/TTransportException.h>

using apache::thrift::transport::TSocket;

namespace {

std::atomic<int> signalsSeen(0);

extern "C" void onSignal(int) {
  ++signalsSeen;
}

// A listening socket whose accept queue is full, so further connects hang.
class FullBacklog {
public:
  FullBacklog() {
    listener_ = ::socket(AF_INET, SOCK_STREAM, 0);
    BOOST_REQUIRE(listener_ >= 0);
    sockaddr_in addr;
    std::memset(&addr, 0, sizeof(addr));
    addr.sin_family = AF_INET;
    addr.sin_addr.s_addr = htonl(INADDR_LOOPBACK);
    BOOST_REQUIRE_EQUAL(::bind(listener_, reinterpret_cast<sockaddr*>(&addr), sizeof(addr)), 0);
    BOOST_REQUIRE_EQUAL(::listen(listener_, 1), 0);
    socklen_t len = sizeof(addr);
    BOOST_REQUIRE_EQUAL(::getsockname(listener_, reinterpret_cast<sockaddr*>(&addr), &len), 0);
    port_ = ntohs(addr.sin_port);

    // Non-blocking connects until the queue no longer completes them.
    for (int i = 0; i < 4; ++i) {
      int fd = ::socket(AF_INET, SOCK_STREAM, 0);
      BOOST_REQUIRE(fd >= 0);
      ::fcntl(fd, F_SETFL, ::fcntl(fd, F_GETFL, 0) | O_NONBLOCK);
      ::connect(fd, reinterpret_cast<sockaddr*>(&addr), sizeof(addr));
      fillers_.push_back(fd);
    }
    std::this_thread::sleep_for(std::chrono::milliseconds(200));
  }

  ~FullBacklog() {
    for (size_t i = 0; i < fillers_.size(); ++i) {
      ::close(fillers_[i]);
    }
    ::close(listener_);
  }

  int port() const { return port_; }

  // Accepts whatever is queued, and what arrives meanwhile, until told to stop.
  void drain(const std::atomic<bool>& stop) {
    ::fcntl(listener_, F_SETFL, ::fcntl(listener_, F_GETFL, 0) | O_NONBLOCK);
    auto end = std::chrono::steady_clock::now() + std::chrono::seconds(8);
    while (!stop && std::chrono::steady_clock::now() < end) {
      int fd = ::accept(listener_, nullptr, nullptr);
      if (fd >= 0) {
        accepted_.push_back(fd);
      } else {
        std::this_thread::sleep_for(std::chrono::milliseconds(20));
      }
    }
  }

  void closeAccepted() {
    for (size_t i = 0; i < accepted_.size(); ++i) {
      ::close(accepted_[i]);
    }
    accepted_.clear();
  }

private:
  int listener_;
  int port_;
  std::vector<int> fillers_;
  std::vector<int> accepted_;
};

void installHandlerWithoutRestart() {
  struct sigaction sa;
  std::memset(&sa, 0, sizeof(sa));
  sa.sa_handler = onSignal;
  sigemptyset(&sa.sa_mask);
  sa.sa_flags = 0; // no SA_RESTART: the blocked call must fail with EINTR
  BOOST_REQUIRE_EQUAL(::sigaction(SIGUSR1, &sa, nullptr), 0);
}

void openInterrupted(int connTimeoutMs) {
  installHandlerWithoutRestart();
  signalsSeen = 0;
  FullBacklog server;

  pthread_t target = pthread_self();
  std::atomic<bool> stop(false);
  std::thread helper([&]() {
    std::this_thread::sleep_for(std::chrono::milliseconds(300));
    pthread_kill(target, SIGUSR1);
    server.drain(stop);
  });

  TSocket socket("127.0.0.1", server.port());
  socket.setConnTimeout(connTimeoutMs);
  try {
    socket.open();
  } catch (...) {
    stop = true;
    helper.join();
    server.closeAccepted();
    throw;
  }
  stop = true;
  helper.join();
  server.closeAccepted();
  BOOST_CHECK(socket.isOpen());
  BOOST_CHECK_EQUAL(signalsSeen.load(), 1);
}

} // namespace

// Blocking connect(): the signal interrupts connect() itself.
BOOST_AUTO_TEST_CASE(test_open_survives_signal_in_blocking_connect) {
  BOOST_CHECK_NO_THROW(openInterrupted(0));
}

// Connect timeout set: connect() returns EINPROGRESS and poll() is interrupted.
BOOST_AUTO_TEST_CASE(test_open_survives_signal_in_connect_poll) {
  BOOST_CHECK_NO_THROW(openInterrupted(10000));
}

#else

BOOST_AUTO_TEST_CASE(test_skipped) {
  BOOST_CHECK(true);
}

#endif
