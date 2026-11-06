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

package org.apache.thrift.server;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.io.IOException;
import java.net.ServerSocket;
import java.util.List;
import java.util.concurrent.CopyOnWriteArrayList;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicBoolean;
import org.apache.thrift.TException;
import org.apache.thrift.TProcessor;
import org.apache.thrift.protocol.TBinaryProtocol;
import org.apache.thrift.protocol.TProtocol;
import org.apache.thrift.transport.TNonblockingServerSocket;
import org.apache.thrift.transport.TSaslClientTransport;
import org.apache.thrift.transport.TServerSocket;
import org.apache.thrift.transport.TSocket;
import org.apache.thrift.transport.TTransport;
import org.apache.thrift.transport.TTransportException;
import org.apache.thrift.transport.TestTSaslTransports;
import org.apache.thrift.transport.TestTSaslTransports.TestSaslCallbackHandler;
import org.apache.thrift.transport.layered.TFramedTransport;
import org.junit.jupiter.api.Test;
import thrift.test.ThriftTest;

/** Verifies that every server reports the end of a request to {@link TServerEventHandler}. */
public class TestServerEventHandlerProcessEvents {

  /** Records per-request callbacks and connection cleanup. */
  private static class RecordingHandler implements TServerEventHandler {
    final List<String> events = new CopyOnWriteArrayList<>();
    final List<Throwable> errors = new CopyOnWriteArrayList<>();

    @Override
    public void preServe() {}

    @Override
    public ServerContext createContext(TProtocol input, TProtocol output) {
      return new ServerContext() {
        @Override
        public <T> T unwrap(Class<T> iface) {
          throw new UnsupportedOperationException();
        }

        @Override
        public boolean isWrapperFor(Class<?> iface) {
          return false;
        }
      };
    }

    @Override
    public void deleteContext(ServerContext serverContext, TProtocol input, TProtocol output) {
      events.add("delete");
    }

    @Override
    public void processContext(ServerContext context, TTransport in, TTransport out) {
      events.add("pre");
    }

    @Override
    public void postProcess(ServerContext context, TTransport in, TTransport out) {
      events.add("post");
    }

    @Override
    public void errorProcess(
        ServerContext context, TTransport in, TTransport out, Throwable error) {
      events.add("error");
      errors.add(error);
    }

    boolean await(String event, int count) throws InterruptedException {
      long deadline = System.nanoTime() + TimeUnit.SECONDS.toNanos(10);
      while (System.nanoTime() < deadline) {
        if (events.stream().filter(event::equals).count() >= count) {
          return true;
        }
        Thread.sleep(20);
      }
      return false;
    }
  }

  private interface ServerFactory {
    TServer create(int port, TProcessor processor) throws Exception;
  }

  /** Wraps the client socket in the transport the server expects. */
  private interface ClientTransport {
    TTransport wrap(TTransport socket) throws Exception;
  }

  private static TProcessor throwing() {
    return (in, out) -> {
      throw new TException("boom");
    };
  }

  private static TProcessor throwingError() {
    return (in, out) -> {
      throw new StackOverflowError("boom");
    };
  }

  private static int freePort() throws IOException {
    try (ServerSocket s = new ServerSocket(0)) {
      return s.getLocalPort();
    }
  }

  private void run(ServerFactory factory, ClientTransport transport) throws Exception {
    // A successful call is followed by postProcess.
    RecordingHandler handler = new RecordingHandler();
    int port = freePort();
    TServer server =
        factory.create(port, new ThriftTest.Processor<>(new ServerTestBase.TestHandler()));
    server.setServerEventHandler(handler);
    Thread thread = new Thread(server::serve);
    thread.start();
    try {
      waitServing(server);
      try (TTransport client = open(port, transport)) {
        new ThriftTest.Client(new TBinaryProtocol(client)).testVoid();
        assertTrue(handler.await("post", 1), "postProcess not called: " + handler.events);
        assertEquals("pre", handler.events.get(0));
        assertEquals("post", handler.events.get(1));
        assertTrue(handler.errors.isEmpty(), "unexpected errors " + handler.errors);
      }
    } finally {
      server.stop();
      thread.join(10000);
    }

    // A processor that throws is reported to errorProcess, not to postProcess. That includes an
    // Error, which the servers survive as well.
    runFailure(factory, transport, throwing());
    runFailure(factory, transport, throwingError());

    runThrowingHandler(factory, transport);
  }

  /** What the callbacks throw costs neither the reply nor the server. */
  private void runThrowingHandler(ServerFactory factory, ClientTransport transport)
      throws Exception {
    RecordingHandler handler =
        new RecordingHandler() {
          @Override
          public void postProcess(ServerContext context, TTransport in, TTransport out) {
            super.postProcess(context, in, out);
            throw new AssertionError("from postProcess");
          }

          @Override
          public void errorProcess(
              ServerContext context, TTransport in, TTransport out, Throwable error) {
            super.errorProcess(context, in, out, error);
            throw new AssertionError("from errorProcess");
          }
        };
    TProcessor service = new ThriftTest.Processor<>(new ServerTestBase.TestHandler());
    AtomicBoolean fail = new AtomicBoolean();
    int port = freePort();
    TServer server =
        factory.create(
            port,
            (in, out) -> {
              if (fail.get()) {
                throw new TException("boom");
              }
              service.process(in, out);
            });
    server.setServerEventHandler(handler);
    Thread thread = new Thread(server::serve);
    thread.start();
    try {
      waitServing(server);
      try (TTransport client = open(port, transport)) {
        ThriftTest.Client calls = new ThriftTest.Client(new TBinaryProtocol(client));
        assertEquals("first", calls.testString("first"));
        assertEquals("second", calls.testString("second"));
      }
      assertTrue(handler.await("post", 2), "postProcess not called: " + handler.events);
      assertTrue(handler.errors.isEmpty(), "unexpected errors " + handler.errors);
      fail.set(true);
      for (int i = 1; i <= 2; i++) {
        try (TTransport client = open(port, transport)) {
          ThriftTest.Client calls = new ThriftTest.Client(new TBinaryProtocol(client));
          TTransportException closed =
              assertThrows(TTransportException.class, () -> calls.testString("fails"));
          assertNotEquals(TTransportException.TIMED_OUT, closed.getType(), "connection left open");
        }
        assertTrue(handler.await("error", i), "errorProcess not called: " + handler.events);
      }
    } finally {
      server.stop();
      thread.join(10000);
    }
  }

  private void runFailure(ServerFactory factory, ClientTransport transport, TProcessor processor)
      throws Exception {
    RecordingHandler handler = new RecordingHandler();
    int port = freePort();
    TServer server = factory.create(port, processor);
    server.setServerEventHandler(handler);
    Thread thread = new Thread(server::serve);
    thread.start();
    try {
      waitServing(server);
      try (TTransport client = open(port, transport)) {
        try {
          new ThriftTest.Client(new TBinaryProtocol(client)).testVoid();
        } catch (TException expected) {
          // The server drops the connection after the failure.
        }
        assertTrue(handler.await("error", 1), "errorProcess not called: " + handler.events);
        assertEquals("boom", handler.errors.get(0).getMessage());
        assertEquals(0, handler.events.stream().filter("post"::equals).count());
      }
    } finally {
      server.stop();
      thread.join(10000);
    }
  }

  private static void waitServing(TServer server) throws InterruptedException {
    for (int i = 0; i < 500 && !server.isServing(); i++) {
      Thread.sleep(20);
    }
    assertTrue(server.isServing(), "server did not start");
  }

  private static TTransport open(int port, ClientTransport transport) throws Exception {
    TTransport t = transport.wrap(new TSocket("localhost", port, 5000));
    t.open();
    return t;
  }

  private static TTransport sasl(TTransport socket) throws Exception {
    return new TSaslClientTransport(
        TestTSaslTransports.WRAPPED_MECHANISM,
        TestTSaslTransports.PRINCIPAL,
        TestTSaslTransports.SERVICE,
        TestTSaslTransports.HOST,
        TestTSaslTransports.WRAPPED_PROPS,
        new TestSaslCallbackHandler(TestTSaslTransports.PASSWORD),
        socket);
  }

  @Test
  public void testSimpleServer() throws Exception {
    run(
        (port, p) -> new TSimpleServer(new TServer.Args(new TServerSocket(port)).processor(p)),
        t -> t);
  }

  @Test
  public void testThreadPoolServer() throws Exception {
    run(
        (port, p) ->
            new TThreadPoolServer(new TThreadPoolServer.Args(new TServerSocket(port)).processor(p)),
        t -> t);
  }

  @Test
  public void testNonblockingServer() throws Exception {
    run(
        (port, p) ->
            new TNonblockingServer(
                new TNonblockingServer.Args(new TNonblockingServerSocket(port)).processor(p)),
        TFramedTransport::new);
  }

  @Test
  public void testHsHaServer() throws Exception {
    run(
        (port, p) ->
            new THsHaServer(new THsHaServer.Args(new TNonblockingServerSocket(port)).processor(p)),
        TFramedTransport::new);
  }

  @Test
  public void testThreadedSelectorServer() throws Exception {
    run(
        (port, p) ->
            new TThreadedSelectorServer(
                new TThreadedSelectorServer.Args(new TNonblockingServerSocket(port)).processor(p)),
        TFramedTransport::new);
  }

  @Test
  public void testSaslNonblockingServer() throws Exception {
    run(
        (port, p) ->
            new TSaslNonblockingServer(
                new TSaslNonblockingServer.Args(new TNonblockingServerSocket(port))
                    .processor(p)
                    .addSaslMechanism(
                        TestTSaslTransports.WRAPPED_MECHANISM,
                        TestTSaslTransports.SERVICE,
                        TestTSaslTransports.HOST,
                        TestTSaslTransports.WRAPPED_PROPS,
                        new TestSaslCallbackHandler(TestTSaslTransports.PASSWORD))),
        TestServerEventHandlerProcessEvents::sasl);
  }

  /** A client that makes one call and closes is routine: postProcess once, no errorProcess. */
  private void runCleanDisconnect(ServerFactory factory) throws Exception {
    RecordingHandler handler = new RecordingHandler();
    int port = freePort();
    TServer server =
        factory.create(port, new ThriftTest.Processor<>(new ServerTestBase.TestHandler()));
    server.setServerEventHandler(handler);
    Thread thread = new Thread(server::serve);
    thread.start();
    try {
      waitServing(server);
      try (TTransport client = open(port, t -> t)) {
        new ThriftTest.Client(new TBinaryProtocol(client)).testVoid();
      }
      // The second processContext is the one that sees the disconnect.
      assertTrue(handler.await("pre", 2), "disconnect not seen: " + handler.events);
      assertTrue(handler.await("delete", 1), "connection not cleaned up: " + handler.events);
      assertEquals(1, handler.events.stream().filter("post"::equals).count());
      assertEquals(0, handler.events.stream().filter("error"::equals).count());
    } finally {
      server.stop();
      thread.join(10000);
    }
  }

  @Test
  public void testSimpleServerCleanDisconnect() throws Exception {
    runCleanDisconnect(
        (port, p) -> new TSimpleServer(new TServer.Args(new TServerSocket(port)).processor(p)));
  }

  @Test
  public void testThreadPoolServerCleanDisconnect() throws Exception {
    runCleanDisconnect(
        (port, p) ->
            new TThreadPoolServer(
                new TThreadPoolServer.Args(new TServerSocket(port)).processor(p)));
  }
}
