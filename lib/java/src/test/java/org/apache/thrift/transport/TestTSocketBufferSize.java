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

package org.apache.thrift.transport;

import static org.junit.jupiter.api.Assertions.assertArrayEquals;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;

import java.io.DataInputStream;
import java.io.IOException;
import java.io.InputStream;
import java.io.OutputStream;
import java.net.InetSocketAddress;
import java.net.ServerSocket;
import java.net.Socket;
import java.util.concurrent.atomic.AtomicInteger;
import org.apache.thrift.TConfiguration;
import org.junit.jupiter.api.Test;

public class TestTSocketBufferSize {

  /** Records the largest read request and the first write size the buffered streams issue. */
  private static final class SpySocket extends Socket {
    final AtomicInteger readRequest = new AtomicInteger();
    final AtomicInteger firstWrite = new AtomicInteger();

    @Override
    public InputStream getInputStream() throws IOException {
      InputStream in = super.getInputStream();
      return new InputStream() {
        @Override
        public int read() throws IOException {
          return in.read();
        }

        @Override
        public int read(byte[] b, int off, int len) throws IOException {
          readRequest.set(len);
          return in.read(b, off, len);
        }
      };
    }

    @Override
    public OutputStream getOutputStream() throws IOException {
      OutputStream out = super.getOutputStream();
      return new OutputStream() {
        @Override
        public void write(int b) throws IOException {
          firstWrite.compareAndSet(0, 1);
          out.write(b);
        }

        @Override
        public void write(byte[] b, int off, int len) throws IOException {
          firstWrite.compareAndSet(0, len);
          out.write(b, off, len);
        }
      };
    }
  }

  /** Connects a SpySocket to a local server, returns the accepted peer. */
  private static Socket connect(ServerSocket server, SpySocket spy) throws Exception {
    spy.connect(new InetSocketAddress("localhost", server.getLocalPort()));
    return server.accept();
  }

  /** Writes 200 bytes from the peer, reads one byte through the TSocket, returns the read size. */
  private static int readRequestSize(TSocket socket, SpySocket spy, Socket peer) throws Exception {
    peer.getOutputStream().write(new byte[200]);
    peer.getOutputStream().flush();
    socket.read(new byte[1], 0, 1);
    return spy.readRequest.get();
  }

  /** Checks that size - 1 bytes stay in the output buffer and that size bytes bypass it. */
  private static void assertWriteBufferSize(int size, TSocket socket, SpySocket spy)
      throws Exception {
    socket.write(new byte[size - 1]);
    assertEquals(0, spy.firstWrite.get());
    socket.flush();
    assertEquals(size - 1, spy.firstWrite.getAndSet(0));
    socket.write(new byte[size]);
    assertEquals(size, spy.firstWrite.get());
  }

  private static TConfiguration withBufferSize(int size) {
    return TConfiguration.custom().setStreamBufferSize(size).build();
  }

  @Test
  public void testDefaultBufferSizeIsUnchanged() throws Exception {
    assertEquals(8192, new TConfiguration().getStreamBufferSize());
    assertEquals(8192, TConfiguration.custom().build().getStreamBufferSize());
    try (ServerSocket server = new ServerSocket(0);
        SpySocket spy = new SpySocket();
        Socket peer = connect(server, spy);
        TSocket socket = new TSocket(spy)) {
      assertEquals(8192, readRequestSize(socket, spy, peer));
      assertWriteBufferSize(8192, socket, spy);
    }
  }

  @Test
  public void testNullConfigurationUsesDefault() throws Exception {
    try (ServerSocket server = new ServerSocket(0);
        SpySocket spy = new SpySocket();
        Socket peer = connect(server, spy);
        TSocket socket = new TSocket(null, spy)) {
      assertEquals(8192, readRequestSize(socket, spy, peer));
    }
  }

  @Test
  public void testCustomBufferSizeForExistingSocket() throws Exception {
    TConfiguration config = withBufferSize(64);
    try (ServerSocket server = new ServerSocket(0);
        SpySocket spy = new SpySocket();
        Socket peer = connect(server, spy);
        TSocket socket = new TSocket(config, spy)) {
      assertSame(config, socket.getConfiguration());
      assertEquals(64, readRequestSize(socket, spy, peer));
      assertWriteBufferSize(64, socket, spy);
    }
  }

  @Test
  public void testCustomBufferSizeAfterOpen() throws Exception {
    byte[] message = new byte[300];
    for (int i = 0; i < message.length; i++) {
      message[i] = (byte) i;
    }
    try (ServerSocket server = new ServerSocket(0);
        TSocket socket =
            new TSocket(withBufferSize(64), "localhost", server.getLocalPort(), 5000)) {
      socket.open();
      try (Socket peer = server.accept()) {
        // No flush: the message only arrives because it is larger than the output buffer.
        socket.write(message);
        peer.setSoTimeout(5000);
        byte[] received = new byte[message.length];
        new DataInputStream(peer.getInputStream()).readFully(received);
        assertArrayEquals(message, received);
      }
    }
  }

  @Test
  public void testRejectsNonPositiveBufferSize() {
    TConfiguration config = new TConfiguration();
    for (int size : new int[] {0, -1}) {
      assertThrows(IllegalArgumentException.class, () -> config.setStreamBufferSize(size));
      assertThrows(
          IllegalArgumentException.class, () -> TConfiguration.custom().setStreamBufferSize(size));
    }
    assertEquals(8192, config.getStreamBufferSize());
  }
}
