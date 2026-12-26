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
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.io.DataInputStream;
import java.io.DataOutputStream;
import java.lang.reflect.Field;
import java.lang.reflect.Method;
import java.net.InetSocketAddress;
import java.net.Socket;
import java.util.Set;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import org.apache.thrift.TException;
import org.apache.thrift.TProcessor;
import org.apache.thrift.transport.TNonblockingServerSocket;
import org.junit.jupiter.api.Test;

/** Replacing the selector of a selector thread (THRIFT-5441) must keep connections working. */
public class TestThreadedSelectorServerRebuildSelector {

  private static final int ANSWER = 4242;
  private static final int TIMEOUT_MS = 5000;

  @Test
  public void testConnectionInvokingDuringRebuildIsAnswered() throws Exception {
    CountDownLatch invoking = new CountDownLatch(1);
    CountDownLatch release = new CountDownLatch(1);
    TProcessor processor =
        (in, out) -> {
          in.readByte();
          invoking.countDown();
          try {
            release.await(TIMEOUT_MS, TimeUnit.MILLISECONDS);
          } catch (InterruptedException e) {
            throw new TException(e);
          }
          out.writeI32(ANSWER);
          out.getTransport().flush();
        };
    TNonblockingServerSocket serverSocket =
        new TNonblockingServerSocket(
            new TNonblockingServerSocket.NonblockingAbstractServerSocketArgs().port(0));
    TThreadedSelectorServer server =
        new TThreadedSelectorServer(
            new TThreadedSelectorServer.Args(serverSocket).processor(processor));
    Thread serving = new Thread(server::serve);
    serving.start();
    try {
      long deadline = System.currentTimeMillis() + TIMEOUT_MS;
      while (!server.isServing() && System.currentTimeMillis() < deadline) {
        Thread.sleep(10);
      }
      assertTrue(server.isServing(), "server serving");

      try (Socket client = new Socket()) {
        client.connect(new InetSocketAddress("localhost", serverSocket.getPort()), TIMEOUT_MS);
        client.setSoTimeout(TIMEOUT_MS);
        DataOutputStream out = new DataOutputStream(client.getOutputStream());
        out.writeInt(1);
        out.writeByte(0);
        out.flush();

        // While the processor runs, the connection has no select interest.
        assertTrue(invoking.await(TIMEOUT_MS, TimeUnit.MILLISECONDS), "invocation started");
        rebuildSelectors(server);
        release.countDown();

        assertEquals(ANSWER, readAnswer(new DataInputStream(client.getInputStream())));
      }
    } finally {
      release.countDown();
      server.stop();
      serving.join(TIMEOUT_MS);
      assertFalse(serving.isAlive(), "server stopped");
    }
  }

  @SuppressWarnings("unchecked")
  private static void rebuildSelectors(TThreadedSelectorServer server) throws Exception {
    Field field = TThreadedSelectorServer.class.getDeclaredField("selectorThreads");
    field.setAccessible(true);
    for (Object selectorThread : (Set<Object>) field.get(server)) {
      Method rebuild = selectorThread.getClass().getDeclaredMethod("rebuildSelector");
      rebuild.setAccessible(true);
      rebuild.invoke(selectorThread);
    }
  }

  private static int readAnswer(DataInputStream in) throws Exception {
    in.readInt(); // frame size
    return in.readInt();
  }
}
