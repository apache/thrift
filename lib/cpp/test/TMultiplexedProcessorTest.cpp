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

// This binary replaces the global operator new to count allocations, which is
// why these cases are not part of UnitTests.

#define BOOST_TEST_MODULE TMultiplexedProcessorTest
#include <boost/test/unit_test.hpp>

#include <atomic>
#include <cstddef>
#include <cstdlib>
#include <memory>
#include <new>
#include <string>

#include <boost/config.hpp>

#include <thrift/Thrift.h>
#include <thrift/processor/TMultiplexedProcessor.h>
#include <thrift/protocol/TBinaryProtocol.h>
#include <thrift/transport/TBufferTransports.h>

namespace {
std::atomic<std::size_t> allocations(0);
}

// Not inlined, so that a compiler does not pair one of them with the malloc() or free() in another.
BOOST_NOINLINE void* operator new(std::size_t size) {
  ++allocations;
  if (void* p = std::malloc(size == 0 ? 1 : size)) {
    return p;
  }
  throw std::bad_alloc();
}

BOOST_NOINLINE void operator delete(void* p) noexcept {
  std::free(p);
}

BOOST_NOINLINE void operator delete(void* p, std::size_t) noexcept {
  std::free(p);
}

using apache::thrift::TException;
using apache::thrift::TMultiplexedProcessor;
using apache::thrift::protocol::TBinaryProtocol;
using apache::thrift::protocol::TProtocol;
using apache::thrift::protocol::T_CALL;
using apache::thrift::transport::TMemoryBuffer;

namespace {

// Sends a call with the given name and an empty argument struct, and returns
// how many allocations process() made before it rejected the message.
std::size_t allocationsToReject(const std::string& name) {
  std::shared_ptr<TMemoryBuffer> inBuffer(new TMemoryBuffer());
  std::shared_ptr<TProtocol> in(new TBinaryProtocol(inBuffer));
  in->writeMessageBegin(name, T_CALL, 1);
  in->writeFieldStop();
  in->writeMessageEnd();

  std::shared_ptr<TMemoryBuffer> outBuffer(new TMemoryBuffer());
  std::shared_ptr<TProtocol> out(new TBinaryProtocol(outBuffer));

  TMultiplexedProcessor processor;
  const std::size_t before = allocations;
  BOOST_CHECK_THROW(processor.process(in, out, nullptr), TException);
  return allocations - before;
}

} // namespace

BOOST_AUTO_TEST_CASE(name_with_many_separators_is_rejected_without_a_copy_per_piece) {
  // Each piece is longer than a small-string buffer, so a std::string that
  // holds one allocates.
  const std::string piece(64, 'a');
  const std::size_t pieces = 10000;
  std::string name;
  for (std::size_t i = 0; i < pieces; ++i) {
    name += piece;
    name += ':';
  }

  BOOST_CHECK_LT(allocationsToReject(name), pieces / 10);
}
