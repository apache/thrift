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
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicReference;
import java.util.function.BooleanSupplier;
import org.apache.thrift.protocol.TBinaryProtocol;
import org.apache.thrift.transport.TServerSocket;
import org.apache.thrift.transport.TSocket;
import org.apache.thrift.transport.TTransportException;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.Timeout;
import thrift.test.ThriftTest;

/**
 * TSimpleServer serves one client after the other in the thread that calls serve(). An Error that a
 * handler throws gets past the processor, which catches Exception. It ends only that call: the
 * server closes the connection of the call and serves the next client.
 */
public class TestSimpleServerHandlerError {

  private static final String HOST = "localhost";
  private static final int TIMEOUT_MS = 5000;

  /** Throws the given Error for its first testVoid call. */
  private static class ErrorOnceHandler extends ServerTestBase.TestHandler {
    final AtomicInteger calls = new AtomicInteger();
    private final Error error;

    ErrorOnceHandler(Error error) {
      this.error = error;
    }

    @Override
    public void testVoid() {
      if (calls.incrementAndGet() == 1) {
        throw error;
      }
    }
  }

  private static boolean waitFor(BooleanSupplier condition) throws InterruptedException {
    long deadline = System.currentTimeMillis() + TIMEOUT_MS;
    while (!condition.getAsBoolean()) {
      if (System.currentTimeMillis() > deadline) {
        return false;
      }
      Thread.sleep(10);
    }
    return true;
  }

  private static void callTestVoid(int port) throws Exception {
    try (TSocket socket = new TSocket(HOST, port, TIMEOUT_MS)) {
      socket.open();
      new ThriftTest.Client(new TBinaryProtocol(socket)).testVoid();
    }
  }

  private static void assertServesNextClientAfter(Error error) throws Exception {
    ErrorOnceHandler handler = new ErrorOnceHandler(error);
    TServerSocket serverSocket = new TServerSocket(0);
    int port = serverSocket.getServerSocket().getLocalPort();
    TSimpleServer server =
        new TSimpleServer(
            new TServer.Args(serverSocket).processor(new ThriftTest.Processor<>(handler)));
    AtomicReference<Throwable> ended = new AtomicReference<>();
    Thread serving =
        new Thread(
            () -> {
              try {
                server.serve();
              } catch (Throwable t) {
                ended.set(t);
              }
            },
            "serve");
    serving.setDaemon(true);
    serving.start();
    try {
      assertTrue(waitFor(server::isServing), "the server starts");

      TTransportException failed =
          assertThrows(TTransportException.class, () -> callTestVoid(port));
      assertEquals(
          TTransportException.END_OF_FILE,
          failed.getType(),
          "the server closes the connection of the call: " + failed);
      assertNull(ended.get(), "serve() does not end");

      callTestVoid(port);
      assertEquals(2, handler.calls.get(), "the next client is served");
      assertTrue(server.isServing(), "the server is still serving");
    } finally {
      server.stop();
      serving.join(TIMEOUT_MS);
      serverSocket.close();
    }
  }

  @Test
  @Timeout(60)
  public void testServesNextClientAfterStackOverflowError() throws Exception {
    assertServesNextClientAfter(new StackOverflowError("thrown by the handler"));
  }

  @Test
  @Timeout(60)
  public void testServesNextClientAfterNoClassDefFoundError() throws Exception {
    assertServesNextClientAfter(new NoClassDefFoundError("thrown by the handler"));
  }
}
