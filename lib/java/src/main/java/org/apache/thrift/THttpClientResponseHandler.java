package org.apache.thrift;

import java.io.ByteArrayInputStream;
import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.io.InputStream;
import org.apache.hc.core5.http.ClassicHttpResponse;
import org.apache.hc.core5.http.HttpEntity;
import org.apache.hc.core5.http.HttpException;
import org.apache.hc.core5.http.HttpStatus;
import org.apache.hc.core5.http.io.EofSensorInputStream;
import org.apache.hc.core5.http.io.HttpClientResponseHandler;
import org.apache.thrift.transport.TTransportException;

public class THttpClientResponseHandler implements HttpClientResponseHandler<InputStream> {

  private final long maxResponseSize;
  private final Runnable abortConnection;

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
    this.maxResponseSize = maxResponseSize;
    this.abortConnection = abortConnection;
  }

  @Override
  public InputStream handleResponse(ClassicHttpResponse response)
      throws HttpException, IOException {
    try (InputStream is = response.getEntity().getContent()) {
      int responseCode = response.getCode();
      if (responseCode != HttpStatus.SC_OK) {
        // An error reply is read up to the maximum, so that a short one leaves the connection for
        // reuse; closing the stream of a longer one would read it to its end.
        if (!skipToEnd(is)) {
          dropConnection(is);
        }
        throw new IOException("HTTP Response code: " + responseCode);
      }
      long contentLength = response.getEntity().getContentLength();
      byte[] readByteArray = contentLength > maxResponseSize ? null : readIntoByteArray(is);
      if (readByteArray == null) {
        // Closing the stream reads the rest of the response, so the connection is dropped first.
        dropConnection(is);
        throw new IOException(
            new TTransportException(
                TTransportException.MESSAGE_SIZE_LIMIT,
                "HTTP response larger than the maximum (" + maxResponseSize + ")"));
      }
      try {
        // Indicate we're done with the content.
        consume(response.getEntity());
      } catch (IOException ioe) {
        // We ignore this exception, it might only mean the server has no
        // keep-alive capability.
      }
      return new ByteArrayInputStream(readByteArray);
    } catch (IOException ioe) {
      throw ioe;
    }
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
    while ((len = is.read(buf)) != -1) {
      total += len;
      if (total > maxResponseSize) {
        return false;
      }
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
}
