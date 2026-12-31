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
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertInstanceOf;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTimeoutPreemptively;
import static org.junit.jupiter.api.Assertions.assertTrue;

import com.sun.net.httpserver.HttpServer;
import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.io.InputStream;
import java.io.OutputStream;
import java.net.InetSocketAddress;
import java.nio.charset.StandardCharsets;
import java.time.Duration;
import java.util.Collections;
import java.util.List;
import java.util.concurrent.CopyOnWriteArrayList;
import java.util.concurrent.atomic.AtomicReference;
import java.util.zip.DeflaterOutputStream;
import java.util.zip.GZIPOutputStream;
import org.apache.hc.client5.http.HttpRoute;
import org.apache.hc.client5.http.config.RequestConfig;
import org.apache.hc.client5.http.cookie.StandardCookieSpec;
import org.apache.hc.client5.http.impl.classic.CloseableHttpClient;
import org.apache.hc.client5.http.impl.classic.HttpClients;
import org.apache.hc.client5.http.impl.io.PoolingHttpClientConnectionManager;
import org.apache.hc.client5.http.impl.io.PoolingHttpClientConnectionManagerBuilder;
import org.apache.hc.client5.http.io.ConnectionEndpoint;
import org.apache.hc.client5.http.protocol.HttpClientContext;
import org.apache.hc.core5.http.ConnectionRequestTimeoutException;
import org.apache.hc.core5.http.HttpHost;
import org.apache.hc.core5.util.TimeValue;
import org.apache.hc.core5.util.Timeout;
import org.apache.thrift.TConfiguration;
import org.apache.thrift.THttpClientResponseHandler;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;

public class TestTHttpClient {

  private static final byte[] REQUEST = "request".getBytes(StandardCharsets.US_ASCII);
  private static final byte[] REPLY = "reply".getBytes(StandardCharsets.US_ASCII);

  // client defaults that differ from RequestConfig.DEFAULT in most fields
  private static final RequestConfig CLIENT_DEFAULTS =
      RequestConfig.custom()
          .setCookieSpec(StandardCookieSpec.IGNORE)
          .setAuthenticationEnabled(false)
          .setTargetPreferredAuthSchemes(Collections.singletonList("Basic"))
          .setProxyPreferredAuthSchemes(Collections.singletonList("Basic"))
          .setConnectionRequestTimeout(Timeout.ofSeconds(7))
          .setResponseTimeout(Timeout.ofSeconds(9))
          .setConnectionKeepAlive(TimeValue.ofSeconds(11))
          .setContentCompressionEnabled(false)
          .setHardCancellationEnabled(false)
          .build();

  private final List<String> acceptEncodings = new CopyOnWriteArrayList<>();
  private final AtomicReference<RequestConfig> effective = new AtomicReference<>();
  private HttpServer server;

  @BeforeEach
  public void startServer() throws IOException {
    server = HttpServer.create(new InetSocketAddress("localhost", 0), 0);
    server.createContext(
        "/",
        exchange -> {
          try (InputStream body = exchange.getRequestBody()) {
            byte[] buffer = new byte[1024];
            while (body.read(buffer) != -1) {
              // drain the request
            }
          }
          String acceptEncoding = exchange.getRequestHeaders().getFirst("Accept-Encoding");
          acceptEncodings.add(acceptEncoding == null ? "" : acceptEncoding);
          exchange.sendResponseHeaders(200, REPLY.length);
          try (OutputStream body = exchange.getResponseBody()) {
            body.write(REPLY);
          }
        });
    // answers with as many bytes as the query string names, with or without a Content-Length
    for (String path : new String[] {"/sized", "/chunked"}) {
      server.createContext(
          path,
          exchange -> {
            try (InputStream body = exchange.getRequestBody()) {
              byte[] buffer = new byte[1024];
              while (body.read(buffer) != -1) {
                // drain the request
              }
            }
            byte[] reply = new byte[Integer.parseInt(exchange.getRequestURI().getQuery())];
            exchange.sendResponseHeaders(200, path.equals("/sized") ? reply.length : 0);
            try (OutputStream body = exchange.getResponseBody()) {
              body.write(reply);
            } catch (IOException e) {
              // the client is free to stop reading
            }
          });
    }
    // answer with a body that goes on for as long as the client reads it, plain or gzip, as a
    // reply or as a server error
    endless("/endless", 200, false);
    endless("/endless-gzip", 200, true);
    endless("/endless-error", 500, false);
    endless("/endless-error-gzip", 500, true);
    // answer with a gzip header and then empty stored deflate blocks, which decode to nothing, for
    // as long as the client reads them
    emptyBlocks("/empty-gzip", 200);
    emptyBlocks("/empty-gzip-error", 500);
    // answer with REPLY in the given content coding
    encoded("/gzip", "gzip", false);
    encoded("/deflate", "deflate", false);
    encoded("/compress", "compress", false);
    // answer with REPLY in gzip, followed by bytes for as long as the client reads them
    encoded("/gzip-then-endless", "gzip", true);
    encoded("/x-gzip", "x-gzip", false);
    encoded("/deflate-gzip", "deflate, identity, gzip", false);
    server.createContext(
        "/empty-gzip-reply",
        exchange -> {
          drainRequest(exchange);
          exchange.getResponseHeaders().add("Content-Encoding", "gzip");
          exchange.sendResponseHeaders(200, -1);
          exchange.close();
        });
    server.createContext(
        "/short-error",
        exchange -> {
          try (InputStream body = exchange.getRequestBody()) {
            byte[] buffer = new byte[1024];
            while (body.read(buffer) != -1) {
              // drain the request
            }
          }
          exchange.sendResponseHeaders(500, REPLY.length);
          try (OutputStream body = exchange.getResponseBody()) {
            body.write(REPLY);
          }
        });
    server.start();
  }

  private void endless(String path, int status, boolean gzip) {
    server.createContext(
        path,
        exchange -> {
          try (InputStream body = exchange.getRequestBody()) {
            byte[] buffer = new byte[1024];
            while (body.read(buffer) != -1) {
              // drain the request
            }
          }
          if (gzip) {
            exchange.getResponseHeaders().add("Content-Encoding", "gzip");
          }
          exchange.sendResponseHeaders(status, 0);
          byte[] block = new byte[8192];
          try (OutputStream body =
              gzip
                  ? new GZIPOutputStream(exchange.getResponseBody(), true)
                  : exchange.getResponseBody()) {
            while (!Thread.currentThread().isInterrupted()) {
              body.write(block);
              body.flush();
            }
          } catch (IOException e) {
            // the client stopped reading
          }
        });
  }

  private static void drainRequest(com.sun.net.httpserver.HttpExchange exchange)
      throws IOException {
    try (InputStream body = exchange.getRequestBody()) {
      byte[] buffer = new byte[1024];
      while (body.read(buffer) != -1) {
        // drain the request
      }
    }
  }

  private void emptyBlocks(String path, int status) {
    server.createContext(
        path,
        exchange -> {
          drainRequest(exchange);
          exchange.getResponseHeaders().add("Content-Encoding", "gzip");
          exchange.sendResponseHeaders(status, 0);
          // a stored block: BFINAL 0, BTYPE 00, then LEN 0 and NLEN 0xffff
          byte[] blocks = new byte[5 * 1024];
          for (int i = 0; i < blocks.length; i += 5) {
            blocks[i + 3] = (byte) 0xff;
            blocks[i + 4] = (byte) 0xff;
          }
          try (OutputStream body = exchange.getResponseBody()) {
            body.write(new byte[] {0x1f, (byte) 0x8b, 8, 0, 0, 0, 0, 0, 0, (byte) 0xff});
            while (!Thread.currentThread().isInterrupted()) {
              body.write(blocks);
              body.flush();
            }
          } catch (IOException e) {
            // the client stopped reading
          }
        });
  }

  private void encoded(String path, String coding, boolean endless) {
    server.createContext(
        path,
        exchange -> {
          drainRequest(exchange);
          String acceptEncoding = exchange.getRequestHeaders().getFirst("Accept-Encoding");
          acceptEncodings.add(acceptEncoding == null ? "" : acceptEncoding);
          byte[] content = REPLY;
          for (String c : coding.split(",")) {
            ByteArrayOutputStream encoded = new ByteArrayOutputStream();
            c = c.trim();
            if (c.equals("compress") || c.equals("identity")) {
              encoded.write(content);
            } else {
              try (OutputStream out =
                  c.endsWith("gzip")
                      ? new GZIPOutputStream(encoded)
                      : new DeflaterOutputStream(encoded)) {
                out.write(content);
              }
            }
            content = encoded.toByteArray();
          }
          ByteArrayOutputStream encoded = new ByteArrayOutputStream();
          encoded.write(content);
          exchange.getResponseHeaders().add("Content-Encoding", coding);
          exchange.sendResponseHeaders(200, endless ? 0 : encoded.size());
          try (OutputStream body = exchange.getResponseBody()) {
            body.write(encoded.toByteArray());
            byte[] block = new byte[8192];
            while (endless && !Thread.currentThread().isInterrupted()) {
              body.write(block);
              body.flush();
            }
          } catch (IOException e) {
            // the client stopped reading
          }
        });
  }

  @AfterEach
  public void stopServer() {
    server.stop(0);
  }

  private THttpClient transport(CloseableHttpClient client) throws TTransportException {
    return new THttpClient("http://localhost:" + server.getAddress().getPort() + "/", client);
  }

  private static byte[] roundTrip(THttpClient transport) throws TTransportException {
    transport.write(REQUEST);
    transport.flush();
    byte[] reply = new byte[REPLY.length];
    transport.readAll(reply, 0, reply.length);
    return reply;
  }

  private static CloseableHttpClient clientWithoutContentCompression() {
    return HttpClients.custom()
        .setDefaultRequestConfig(RequestConfig.custom().setContentCompressionEnabled(false).build())
        .build();
  }

  /** A client with CLIENT_DEFAULTS that records the request configuration in effect. */
  private CloseableHttpClient recordingClient() {
    return HttpClients.custom()
        .setDefaultRequestConfig(CLIENT_DEFAULTS)
        .addRequestInterceptorFirst(
            (request, entity, context) ->
                effective.set(HttpClientContext.adapt(context).getRequestConfig()))
        .build();
  }

  @Test
  public void testZlibCloseDoesNotSendAnotherRequest() throws Exception {
    try (CloseableHttpClient client = clientWithoutContentCompression();
        TZlibTransport zlib = new TZlibTransport(transport(client))) {
      zlib.write(REQUEST);
      zlib.flush();
    }
    assertEquals(1, acceptEncodings.size());
  }

  @Test
  public void testContentCompressionIsRequestedByDefault() throws Exception {
    try (CloseableHttpClient client = HttpClients.createDefault()) {
      assertArrayEquals(REPLY, roundTrip(transport(client)));
    }
    assertEquals(1, acceptEncodings.size());
    assertFalse(acceptEncodings.get(0).isEmpty());
  }

  @Test
  public void testDefaultRequestConfigOfClientIsUsed() throws Exception {
    try (CloseableHttpClient client = clientWithoutContentCompression()) {
      assertArrayEquals(REPLY, roundTrip(transport(client)));
    }
    assertEquals(Collections.singletonList(""), acceptEncodings);
  }

  @Test
  public void testDefaultRequestConfigOfClientIsUsedWithConnectTimeout() throws Exception {
    try (CloseableHttpClient client = clientWithoutContentCompression()) {
      THttpClient transport = transport(client);
      transport.setConnectTimeout(10000);
      assertArrayEquals(REPLY, roundTrip(transport));
    }
    assertEquals(Collections.singletonList(""), acceptEncodings);
  }

  @Test
  public void testRequestConfigInEffectIsTheClientDefault() throws Exception {
    try (CloseableHttpClient client = recordingClient()) {
      assertArrayEquals(REPLY, roundTrip(transport(client)));
    }
    // RequestConfig has no equals(); its toString() lists every field
    assertEquals(CLIENT_DEFAULTS.toString(), String.valueOf(effective.get()));
  }

  @Test
  public void testConnectTimeoutIsAddedToClientDefault() throws Exception {
    try (CloseableHttpClient client = recordingClient()) {
      THttpClient transport = transport(client);
      transport.setConnectTimeout(10000);
      assertArrayEquals(REPLY, roundTrip(transport));
    }
    RequestConfig expected =
        RequestConfig.copy(CLIENT_DEFAULTS)
            .setConnectionRequestTimeout(Timeout.ofMilliseconds(10000))
            .build();
    assertEquals(expected.toString(), String.valueOf(effective.get()));
  }

  @Test
  public void testConnectTimeoutIsAppliedWithMinimalHttpClient() throws Exception {
    PoolingHttpClientConnectionManager pool =
        PoolingHttpClientConnectionManagerBuilder.create()
            .setMaxConnTotal(1)
            .setMaxConnPerRoute(1)
            .build();
    try (CloseableHttpClient client = HttpClients.createMinimal(pool)) {
      HttpRoute route =
          new HttpRoute(new HttpHost("http", "localhost", server.getAddress().getPort()));
      // hold the only connection of the pool, so that the request has to wait for one
      ConnectionEndpoint held =
          pool.lease("held", route, Timeout.ofSeconds(5), null).get(Timeout.ofSeconds(5));
      try {
        THttpClient transport = transport(client);
        transport.setConnectTimeout(200);
        transport.write(REQUEST);
        assertTimeoutPreemptively(
            Duration.ofSeconds(5),
            () -> {
              TTransportException e = assertThrows(TTransportException.class, transport::flush);
              assertInstanceOf(ConnectionRequestTimeoutException.class, e.getCause());
            });
      } finally {
        pool.release(held, null, TimeValue.ZERO_MILLISECONDS);
      }
    }
  }

  private static final int MAX_MESSAGE_SIZE = 4096;

  private THttpClient boundedTransport(CloseableHttpClient client, String path, int replySize)
      throws TTransportException {
    TConfiguration config =
        new TConfiguration(
            MAX_MESSAGE_SIZE, MAX_MESSAGE_SIZE, TConfiguration.DEFAULT_RECURSION_DEPTH);
    String url = "http://localhost:" + server.getAddress().getPort() + path + "?" + replySize;
    return new THttpClient(config, url, client);
  }

  private void assertReplyIsRefused(String path) throws Exception {
    try (CloseableHttpClient client = clientWithoutContentCompression()) {
      THttpClient transport = boundedTransport(client, path, 16 * MAX_MESSAGE_SIZE);
      transport.write(REQUEST);
      TTransportException e = assertThrows(TTransportException.class, transport::flush);
      assertEquals(TTransportException.MESSAGE_SIZE_LIMIT, e.getType());
    }
  }

  @Test
  public void testReplyOverMaxMessageSizeIsRefused() throws Exception {
    assertReplyIsRefused("/sized");
  }

  @Test
  public void testReplyOverMaxMessageSizeWithoutContentLengthIsRefused() throws Exception {
    assertReplyIsRefused("/chunked");
  }

  @Test
  public void testReplyOverMaxMessageSizeIsNotReadToItsEnd() throws Exception {
    try (CloseableHttpClient client = clientWithoutContentCompression()) {
      THttpClient transport = boundedTransport(client, "/endless", 0);
      transport.write(REQUEST);
      TTransportException e =
          assertTimeoutPreemptively(
              Duration.ofSeconds(10),
              () -> assertThrows(TTransportException.class, transport::flush));
      assertEquals(TTransportException.MESSAGE_SIZE_LIMIT, e.getType());
    }
  }

  @Test
  public void testCompressedReplyOverMaxMessageSizeIsNotReadToItsEnd() throws Exception {
    try (CloseableHttpClient client = HttpClients.createDefault()) {
      THttpClient transport = boundedTransport(client, "/endless-gzip", 0);
      transport.write(REQUEST);
      TTransportException e =
          assertTimeoutPreemptively(
              Duration.ofSeconds(10),
              () -> assertThrows(TTransportException.class, transport::flush));
      assertEquals(TTransportException.MESSAGE_SIZE_LIMIT, e.getType());
    }
  }

  @Test
  public void testReplyAtMaxMessageSizeIsRead() throws Exception {
    for (String path : new String[] {"/sized", "/chunked"}) {
      try (CloseableHttpClient client = clientWithoutContentCompression()) {
        THttpClient transport = boundedTransport(client, path, MAX_MESSAGE_SIZE);
        transport.write(REQUEST);
        transport.flush();
        byte[] reply = new byte[MAX_MESSAGE_SIZE];
        assertEquals(MAX_MESSAGE_SIZE, transport.readAll(reply, 0, reply.length));
      }
    }
  }

  private static TTransportException flushFailsQuickly(THttpClient transport)
      throws TTransportException {
    transport.write(REQUEST);
    return assertTimeoutPreemptively(
        Duration.ofSeconds(10), () -> assertThrows(TTransportException.class, transport::flush));
  }

  @Test
  public void testErrorReplyIsNotReadToItsEnd() throws Exception {
    try (CloseableHttpClient client = clientWithoutContentCompression()) {
      TTransportException e = flushFailsQuickly(boundedTransport(client, "/endless-error", 0));
      assertEquals("HTTP Response code: 500", e.getCause().getMessage());
    }
  }

  @Test
  public void testCompressedErrorReplyIsNotReadToItsEnd() throws Exception {
    try (CloseableHttpClient client = HttpClients.createDefault()) {
      TTransportException e = flushFailsQuickly(boundedTransport(client, "/endless-error-gzip", 0));
      assertEquals("HTTP Response code: 500", e.getCause().getMessage());
    }
  }

  @Test
  public void testErrorRepliesLeaveNoConnectionLeased() throws Exception {
    PoolingHttpClientConnectionManager pool =
        PoolingHttpClientConnectionManagerBuilder.create()
            .setMaxConnTotal(1)
            .setMaxConnPerRoute(1)
            .build();
    try (CloseableHttpClient client = HttpClients.custom().setConnectionManager(pool).build()) {
      for (int i = 0; i < 3; i++) {
        flushFailsQuickly(boundedTransport(client, "/endless-error-gzip", 0));
      }
      assertEquals(0, pool.getTotalStats().getLeased());
      THttpClient transport = transport(client);
      assertTimeoutPreemptively(
          Duration.ofSeconds(10), () -> assertArrayEquals(REPLY, roundTrip(transport)));
    }
  }

  @Test
  public void testShortErrorReplyKeepsTheConnection() throws Exception {
    PoolingHttpClientConnectionManager pool =
        PoolingHttpClientConnectionManagerBuilder.create()
            .setMaxConnTotal(1)
            .setMaxConnPerRoute(1)
            .build();
    try (CloseableHttpClient client = HttpClients.custom().setConnectionManager(pool).build()) {
      TTransportException e = flushFailsQuickly(boundedTransport(client, "/short-error", 0));
      assertEquals("HTTP Response code: 500", e.getCause().getMessage());
      assertEquals(0, pool.getTotalStats().getLeased());
      assertEquals(1, pool.getTotalStats().getAvailable());
    }
  }

  private THttpClient pathTransport(CloseableHttpClient client, String path)
      throws TTransportException {
    return new THttpClient("http://localhost:" + server.getAddress().getPort() + path, client);
  }

  @Test
  public void testCompressedReplyOfEmptyBlocksIsRefused() throws Exception {
    try (CloseableHttpClient client = HttpClients.createDefault()) {
      TTransportException e = flushFailsQuickly(boundedTransport(client, "/empty-gzip", 0));
      assertEquals(TTransportException.MESSAGE_SIZE_LIMIT, e.getType());
    }
  }

  @Test
  public void testCompressedErrorReplyOfEmptyBlocksIsNotReadToItsEnd() throws Exception {
    try (CloseableHttpClient client = HttpClients.createDefault()) {
      TTransportException e = flushFailsQuickly(boundedTransport(client, "/empty-gzip-error", 0));
      assertEquals("HTTP Response code: 500", e.getCause().getMessage());
    }
  }

  @Test
  public void testEndlessBytesAfterCompressedReplyAreRefused() throws Exception {
    try (CloseableHttpClient client = HttpClients.createDefault()) {
      TTransportException e = flushFailsQuickly(boundedTransport(client, "/gzip-then-endless", 0));
      assertEquals(TTransportException.MESSAGE_SIZE_LIMIT, e.getType());
    }
  }

  @Test
  public void testCompressedRepliesAreDecoded() throws Exception {
    for (String path : new String[] {"/gzip", "/x-gzip", "/deflate", "/deflate-gzip"}) {
      try (CloseableHttpClient client = HttpClients.createDefault()) {
        assertArrayEquals(REPLY, roundTrip(pathTransport(client, path)), path);
      }
    }
    assertEquals(4, acceptEncodings.size());
    for (String acceptEncoding : acceptEncodings) {
      assertTrue(acceptEncoding.contains("gzip"), acceptEncoding);
      assertTrue(acceptEncoding.contains("deflate"), acceptEncoding);
    }
  }

  @Test
  public void testContentInOtherCodingIsPassedOn() throws Exception {
    try (CloseableHttpClient client = HttpClients.createDefault()) {
      assertArrayEquals(REPLY, roundTrip(pathTransport(client, "/compress")));
    }
  }

  @Test
  public void testAcceptEncodingOfCallerIsKept() throws Exception {
    try (CloseableHttpClient client = HttpClients.createDefault()) {
      THttpClient transport = pathTransport(client, "/gzip");
      transport.setCustomHeader("accept-encoding", "gzip");
      assertArrayEquals(REPLY, roundTrip(transport));
    }
    assertEquals(Collections.singletonList("gzip"), acceptEncodings);
  }

  @Test
  public void testContentCompressionOfClientIsTakenOver() throws Exception {
    RequestConfig defaults =
        RequestConfig.copy(CLIENT_DEFAULTS).setContentCompressionEnabled(true).build();
    try (CloseableHttpClient client =
        HttpClients.custom()
            .setDefaultRequestConfig(defaults)
            .addRequestInterceptorFirst(
                (request, entity, context) ->
                    effective.set(HttpClientContext.adapt(context).getRequestConfig()))
            .build()) {
      assertArrayEquals(REPLY, roundTrip(pathTransport(client, "/gzip")));
    }
    // the transport decodes the reply itself, with the client's defaults otherwise unchanged
    assertEquals(
        RequestConfig.copy(defaults).setContentCompressionEnabled(false).build().toString(),
        String.valueOf(effective.get()));
  }

  @Test
  public void testClientBuiltWithoutContentCompressionGetsDecodedReplies() throws Exception {
    // disableContentCompression() leaves content compression enabled in the default request
    // configuration, so the transport asks for compressed content and decodes it itself
    try (CloseableHttpClient client = HttpClients.custom().disableContentCompression().build()) {
      assertArrayEquals(REPLY, roundTrip(pathTransport(client, "/gzip")));
    }
    assertEquals(
        Collections.singletonList(THttpClientResponseHandler.ACCEPT_ENCODING), acceptEncodings);
  }

  @Test
  public void testEmptyCompressedReplyIsRead() throws Exception {
    try (CloseableHttpClient client = HttpClients.createDefault()) {
      THttpClient transport = pathTransport(client, "/empty-gzip-reply");
      transport.write(REQUEST);
      transport.flush();
      assertEquals(0, readAll(transport).length);
    }
  }

  private static byte[] readAll(THttpClient transport) {
    ByteArrayOutputStream out = new ByteArrayOutputStream();
    byte[] buffer = new byte[256];
    try {
      int n;
      while ((n = transport.read(buffer, 0, buffer.length)) > 0) {
        out.write(buffer, 0, n);
      }
    } catch (TTransportException e) {
      // no more data available
    }
    return out.toByteArray();
  }

  @Test
  public void testCompressedReplyKeepsTheConnection() throws Exception {
    PoolingHttpClientConnectionManager pool =
        PoolingHttpClientConnectionManagerBuilder.create()
            .setMaxConnTotal(1)
            .setMaxConnPerRoute(1)
            .build();
    try (CloseableHttpClient client = HttpClients.custom().setConnectionManager(pool).build()) {
      for (int i = 0; i < 3; i++) {
        assertArrayEquals(REPLY, roundTrip(pathTransport(client, "/gzip")));
      }
      assertEquals(0, pool.getTotalStats().getLeased());
      assertEquals(1, pool.getTotalStats().getAvailable());
    }
  }
}
