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

package org.apache.thrift;

import java.io.ByteArrayInputStream;
import java.io.ByteArrayOutputStream;
import java.io.FilterInputStream;
import java.io.IOException;
import java.io.InputStream;
import java.util.Locale;
import org.apache.hc.client5.http.entity.DeflateInputStreamFactory;
import org.apache.hc.client5.http.entity.GZIPInputStreamFactory;
import org.apache.hc.core5.http.ClassicHttpResponse;
import org.apache.hc.core5.http.HttpEntity;
import org.apache.hc.core5.http.HttpException;
import org.apache.hc.core5.http.HttpStatus;
import org.apache.hc.core5.http.io.EofSensorInputStream;
import org.apache.hc.core5.http.io.HttpClientResponseHandler;
import org.apache.thrift.transport.TTransportException;

public class THttpClientResponseHandler implements HttpClientResponseHandler<InputStream> {

  /**
   * The content codings a handler that decodes the content itself accepts, for the Accept-Encoding
   * header of the request.
   */
  public static final String ACCEPT_ENCODING = "gzip, x-gzip, deflate";

  private final long maxResponseSize;
  private final Runnable abortConnection;
  private final boolean decodeContent;

  /** Creates a handler that accepts responses up to the default maximum message size. */
  public THttpClientResponseHandler() {
    this(TConfiguration.DEFAULT_MAX_MESSAGE_SIZE);
  }

  /**
   * Creates a handler that accepts responses up to the given size.
   *
   * @param maxResponseSize the largest response body, in bytes after any content decoding, that is
   *     read into memory. A larger one fails with an {@link IOException} caused by a {@link
   *     TTransportException} of type {@link TTransportException#MESSAGE_SIZE_LIMIT}. Without an
   *     action to drop the connection with, a larger response whose content is decoded, such as one
   *     with Content-Encoding: gzip, is still read to its end when its stream is closed.
   */
  public THttpClientResponseHandler(long maxResponseSize) {
    this(maxResponseSize, null);
  }

  /**
   * Creates a handler that accepts responses up to the given size and drops the connection of a
   * larger one, whatever its status, with the given action.
   *
   * @param maxResponseSize the largest response body, in bytes after any content decoding, that is
   *     read into memory
   * @param abortConnection run when a response, or the body of a reply with a status other than
   *     200, is larger than the maximum, before its content stream is closed, so that the close
   *     does not read the rest of it; for example {@code HttpUriRequestBase::abort} of the request.
   *     May be null.
   */
  public THttpClientResponseHandler(long maxResponseSize, Runnable abortConnection) {
    this(maxResponseSize, abortConnection, false);
  }

  /**
   * Creates a handler that accepts responses up to the given size, drops the connection of a larger
   * one with the given action, and can decode the content of a response itself.
   *
   * <p>A handler that decodes the content itself expects a response the client has not decoded: the
   * request is sent with content compression disabled in its request configuration and with {@link
   * #ACCEPT_ENCODING} as its Accept-Encoding header. The handler then also limits the bytes it
   * reads of the encoded content, so that encoded content that decodes to little or nothing, such
   * as an endless run of empty deflate blocks, cannot keep it reading. A client that decodes the
   * content itself gives the handler only the decoded stream, whose read does not return while such
   * content keeps arriving.
   *
   * @param maxResponseSize the largest response body, in bytes after any content decoding, that is
   *     read into memory
   * @param abortConnection run when a response, or the body of a reply with a status other than
   *     200, is larger than the maximum, before its content stream is closed, so that the close
   *     does not read the rest of it; for example {@code HttpUriRequestBase::abort} of the request.
   *     May be null.
   * @param decodeContent whether the handler decodes gzip, x-gzip and deflate content itself
   */
  public THttpClientResponseHandler(
      long maxResponseSize, Runnable abortConnection, boolean decodeContent) {
    this.maxResponseSize = maxResponseSize;
    this.abortConnection = abortConnection;
    this.decodeContent = decodeContent;
  }

  @Override
  public InputStream handleResponse(ClassicHttpResponse response)
      throws HttpException, IOException {
    HttpEntity entity = response.getEntity();
    try (InputStream raw = entity.getContent()) {
      // the encoded content, limited when the handler decodes it
      InputStream is = decodeContent ? new EncodedContentLimit(raw, encodedLimit()) : raw;
      int responseCode = response.getCode();
      if (responseCode != HttpStatus.SC_OK) {
        // An error reply is read up to the maximum, so that a short one leaves the connection for
        // reuse; closing the stream of a longer one would read it to its end.
        if (!skipToEnd(is)) {
          dropConnection(raw);
        }
        throw new IOException("HTTP Response code: " + responseCode);
      }
      long contentLength = entity.getContentLength();
      byte[] readByteArray;
      if (decodeContent && contentLength != 0) {
        // content of length 0 is not decoded, as the client's own decoding does not decode it
        readByteArray = readDecoded(is, entity.getContentEncoding(), raw, contentLength);
      } else {
        readByteArray = contentLength > maxResponseSize ? null : readIntoByteArray(is);
      }
      if (readByteArray == null) {
        // Closing the stream reads the rest of the response, so the connection is dropped first.
        dropConnection(raw);
        throw new IOException(
            new TTransportException(
                TTransportException.MESSAGE_SIZE_LIMIT,
                "HTTP response larger than the maximum (" + maxResponseSize + ")"));
      }
      try {
        // Indicate we're done with the content.
        consume(entity);
      } catch (IOException ioe) {
        // We ignore this exception, it might only mean the server has no
        // keep-alive capability.
      }
      return new ByteArrayInputStream(readByteArray);
    }
  }

  /**
   * Decodes the encoded content and reads it into a byte array, then reads the encoded stream to
   * its end. The content codings are decoded in the reverse of the order in which the
   * Content-Encoding header lists them; a coding other than gzip, x-gzip, deflate and identity
   * stops the decoding, and the content is read as it is from there. The connection is dropped when
   * decoding fails.
   *
   * @param encoded the encoded content, limited by {@link EncodedContentLimit}
   * @param contentEncoding the content coding of the response, or null
   * @param raw the content stream of the response, for dropping the connection
   * @param contentLength the length of the encoded content, or a negative number when not known
   * @return the decoded content, or null when it, or the encoded content, is larger than the limit
   * @throws IOException when the content cannot be read or decoded
   */
  private byte[] readDecoded(
      InputStream encoded, String contentEncoding, InputStream raw, long contentLength)
      throws IOException {
    String[] codings = contentEncoding == null ? new String[0] : contentEncoding.split(",");
    InputStream decoded = encoded;
    try {
      boolean identity = true;
      for (int i = codings.length - 1; i >= 0; i--) {
        String coding = codings[i].trim().toLowerCase(Locale.ROOT);
        if (coding.equals("gzip") || coding.equals("x-gzip")) {
          decoded = GZIPInputStreamFactory.getInstance().create(decoded);
        } else if (coding.equals("deflate")) {
          decoded = DeflateInputStreamFactory.getInstance().create(decoded);
        } else if (coding.isEmpty() || coding.equals("identity")) {
          continue;
        } else {
          // passed on as it is, as the client's own decoding does by default
          break;
        }
        identity = false;
      }
      if (identity && contentLength > maxResponseSize) {
        return null;
      }
      byte[] content = readIntoByteArray(decoded);
      // bytes after the end of the decoded content are read, up to the limit, so that the
      // connection can be reused
      if (content != null && skipToEnd(encoded)) {
        return content;
      }
      dropConnection(raw);
      return null;
    } catch (EncodedContentLimit.Exceeded e) {
      dropConnection(raw);
      return null;
    } catch (IOException e) {
      dropConnection(raw);
      throw e;
    } finally {
      // Closing the decoders releases their inflaters. The content is at its end here, or the
      // connection is dropped, so closing them does not read on.
      if (decoded != encoded) {
        try {
          decoded.close();
        } catch (IOException e) {
          // the response is complete or refused already
        }
      }
    }
  }

  /**
   * The most bytes of encoded content that a handler decoding the content itself reads: the maximum
   * response size and room for the overhead of encoding content that does not compress.
   */
  private long encodedLimit() {
    long overhead = maxResponseSize / 1024 + 1024;
    return maxResponseSize > Long.MAX_VALUE - overhead
        ? Long.MAX_VALUE
        : maxResponseSize + overhead;
  }

  /**
   * Drops the connection of a response whose body is not read to its end, so that closing the
   * content stream does not read the rest of it. A decoding stream, such as the one for
   * Content-Encoding: gzip, hides the connection's stream, which only the request can abort then.
   */
  private void dropConnection(InputStream is) throws IOException {
    if (abortConnection != null) {
      abortConnection.run();
    }
    if (is instanceof EofSensorInputStream) {
      ((EofSensorInputStream) is).abort();
    }
  }

  /**
   * Reads and discards the rest of a stream, up to the maximum response size.
   *
   * @param is input stream
   * @return true when the stream ended within the maximum response size
   * @throws IOException when exception during read
   */
  private boolean skipToEnd(InputStream is) throws IOException {
    byte[] buf = new byte[1024];
    long total = 0;
    int len;
    try {
      while ((len = is.read(buf)) != -1) {
        total += len;
        if (total > maxResponseSize) {
          return false;
        }
      }
    } catch (EncodedContentLimit.Exceeded e) {
      return false;
    }
    return true;
  }

  /**
   * Read the responses into a byte array so we can release the connection early. This implies that
   * the whole content will have to be read in memory, and that momentarily we might use up twice
   * the memory (while the thrift struct is being read up the chain). Proceeding differently might
   * lead to exhaustion of connections and thus to app failure.
   *
   * @param is input stream
   * @return read bytes, or null when the response is larger than the maximum response size
   * @throws IOException when exception during read
   */
  private byte[] readIntoByteArray(InputStream is) throws IOException {
    ByteArrayOutputStream baos = new ByteArrayOutputStream();
    byte[] buf = new byte[1024];
    int len;
    do {
      len = is.read(buf);
      if (len > 0) {
        if (baos.size() + (long) len > maxResponseSize) {
          return null;
        }
        baos.write(buf, 0, len);
      }
    } while (-1 != len);
    return baos.toByteArray();
  }

  /**
   * copy from org.apache.http.util.EntityUtils#consume. Android has it's own httpcore that doesn't
   * have a consume.
   */
  private static void consume(final HttpEntity entity) throws IOException {
    if (entity == null) {
      return;
    }
    if (entity.isStreaming()) {
      InputStream instream = entity.getContent();
      if (instream != null) {
        instream.close();
      }
    }
  }

  /** Fails a read once more than the given number of bytes has been read. */
  private static final class EncodedContentLimit extends FilterInputStream {

    /** Thrown when the limit is exceeded. */
    static final class Exceeded extends IOException {
      private static final long serialVersionUID = 1L;

      Exceeded(long limit) {
        super("encoded HTTP response larger than " + limit + " bytes");
      }
    }

    private final long limit;
    private long count;

    EncodedContentLimit(InputStream in, long limit) {
      super(in);
      this.limit = limit;
    }

    private int counted(int n) throws Exceeded {
      if (n > 0) {
        count += n;
        if (count > limit) {
          throw new Exceeded(limit);
        }
      }
      return n;
    }

    @Override
    public int read() throws IOException {
      int b = super.read();
      if (b != -1) {
        counted(1);
      }
      return b;
    }

    @Override
    public int read(byte[] b, int off, int len) throws IOException {
      return counted(super.read(b, off, len));
    }

    @Override
    public long skip(long n) throws IOException {
      long skipped = super.skip(n);
      if (skipped > 0) {
        counted((int) Math.min(skipped, Integer.MAX_VALUE));
      }
      return skipped;
    }

    @Override
    public boolean markSupported() {
      return false;
    }
  }
}
