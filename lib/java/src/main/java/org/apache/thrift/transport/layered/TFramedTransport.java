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

package org.apache.thrift.transport.layered;

import java.util.Objects;
import org.apache.thrift.TByteArrayOutputStream;
import org.apache.thrift.TConfiguration;
import org.apache.thrift.transport.TMemoryInputTransport;
import org.apache.thrift.transport.TTransport;
import org.apache.thrift.transport.TTransportException;
import org.apache.thrift.transport.TTransportFactory;

/**
 * TFramedTransport is a buffered TTransport that ensures a fully read message every time by
 * preceding messages with a 4-byte frame size.
 */
public class TFramedTransport extends TLayeredTransport {

  /** Buffer for output */
  private final TByteArrayOutputStream writeBuffer_ = new TByteArrayOutputStream(1024);

  /** Buffer for input */
  private final TMemoryInputTransport readBuffer_;

  public static class Factory extends TTransportFactory {
    /** Null when no maximum was asked for, which leaves each transport's own alone. */
    private final Integer maxLength_;

    public Factory() {
      maxLength_ = null;
    }

    public Factory(int maxLength) {
      maxLength_ = maxLength;
    }

    @Override
    public TTransport getTransport(TTransport base) throws TTransportException {
      return Objects.isNull(maxLength_)
          ? new TFramedTransport(base)
          : new TFramedTransport(base, maxLength_);
    }
  }

  /**
   * Something to fill in the first four bytes of the buffer to make room for the frame size. This
   * allows the implementation to write once instead of twice.
   */
  private static final byte[] sizeFiller_ = new byte[] {0x00, 0x00, 0x00, 0x00};

  /** Constructor wraps around another transport */
  public TFramedTransport(TTransport transport, int maxLength) throws TTransportException {
    super(transport);
    TConfiguration _configuration =
        Objects.isNull(transport.getConfiguration())
            ? new TConfiguration()
            : transport.getConfiguration();
    _configuration.setMaxFrameSize(maxLength);
    writeBuffer_.write(sizeFiller_, 0, 4);
    readBuffer_ = new TMemoryInputTransport(_configuration, new byte[0]);
  }

  public TFramedTransport(TTransport transport) throws TTransportException {
    // No maximum was asked for, so keep the one the transport already carries.
    // Passing the library default here would silently raise a limit its owner
    // had lowered -- and, because the configuration object belongs to the
    // transport underneath, would do so for everything else sharing it.
    this(transport, configuredMaxFrameSize(transport));
  }

  public void open() throws TTransportException {
    getInnerTransport().open();
  }

  public boolean isOpen() {
    return getInnerTransport().isOpen();
  }

  public void close() {
    getInnerTransport().close();
  }

  public int read(byte[] buf, int off, int len) throws TTransportException {
    int got = readBuffer_.read(buf, off, len);
    if (got > 0) {
      return got;
    }

    // Read another frame of data
    readFrame();

    return readBuffer_.read(buf, off, len);
  }

  @Override
  public byte[] getBuffer() {
    return readBuffer_.getBuffer();
  }

  @Override
  public int getBufferPosition() {
    return readBuffer_.getBufferPosition();
  }

  @Override
  public int getBytesRemainingInBuffer() {
    return readBuffer_.getBytesRemainingInBuffer();
  }

  @Override
  public void consumeBuffer(int len) {
    readBuffer_.consumeBuffer(len);
  }

  public void clear() {
    readBuffer_.clear();
  }

  private final byte[] i32buf = new byte[4];

  private void readFrame() throws TTransportException {
    // Hand the framing reads below a full budget. Whatever is left of the previous frame's bound
    // describes a frame we are done with, and an inner transport that decrements on read -- a
    // TMemoryBuffer, or the TMemoryInputTransport the nonblocking server uses -- would otherwise
    // refuse to let us read a frame larger than the last one.
    resetMessageSizeAndConsumedBytes();

    getInnerTransport().readAll(i32buf, 0, 4);
    int size = decodeFrameSize(i32buf);

    if (size < 0) {
      close();
      throw new TTransportException(
          TTransportException.CORRUPTED_DATA, "Read a negative frame size (" + size + ")!");
    }

    if (size > getInnerTransport().getConfiguration().getMaxFrameSize()) {
      close();
      throw new TTransportException(
          TTransportException.CORRUPTED_DATA,
          "Frame size ("
              + size
              + ") larger than max length ("
              + getInnerTransport().getConfiguration().getMaxFrameSize()
              + ")!");
    }

    byte[] buff = new byte[size];
    getInnerTransport().readAll(buff, 0, size);
    readBuffer_.reset(buff);

    // Bind the read budget to this frame, so that the protocol cannot be talked into sizing a
    // field or a container from a number the frame is too small to carry.
    //
    // This has to discard consumption rather than accumulate it, which is why it is not
    // updateKnownMessageSize(): getting the frame off the wire was itself charged to the inner
    // transport whenever that one decrements, and charging it again against the frame's own bound
    // would leave the frame unreadable. Everything the protocol reads from here on comes out of
    // readBuffer_, so what is bound here stands for the whole frame.
    resetMessageSizeAndConsumedBytes(size);
  }

  public void write(byte[] buf, int off, int len) throws TTransportException {
    writeBuffer_.write(buf, off, len);
  }

  @Override
  public void flush() throws TTransportException {
    byte[] buf = writeBuffer_.get();
    int len = writeBuffer_.len() - 4; // account for the prepended frame size
    writeBuffer_.reset();
    writeBuffer_.write(sizeFiller_, 0, 4); // make room for the next frame's size data

    // readFrame() refuses a frame larger than this, and so does a peer holding the same
    // configuration. A refused frame is dropped with the buffer, before any of it is written.
    checkWriteFrameSize(len);

    encodeFrameSize(len, buf); // this is the frame length without the filler
    getInnerTransport().write(buf, 0, len + 4); // we have to write the frame size and frame data
    getInnerTransport().flush();
  }

  /**
   * Refuses a frame of {@code size} bytes that a reader holding the inner transport's configuration
   * would refuse, with {@link TTransportException#MESSAGE_SIZE_LIMIT}. Nothing has been written
   * when this throws, so the transport stays usable for the next frame.
   */
  static void checkWriteFrameSize(TTransport inner, int size) throws TTransportException {
    int max = configuredMaxFrameSize(inner);
    if (size > max) {
      throw new TTransportException(
          TTransportException.MESSAGE_SIZE_LIMIT,
          "Frame size (" + size + ") larger than max length (" + max + ")!");
    }
  }

  private void checkWriteFrameSize(int size) throws TTransportException {
    checkWriteFrameSize(getInnerTransport(), size);
  }

  public static void encodeFrameSize(final int frameSize, final byte[] buf) {
    buf[0] = (byte) (0xff & (frameSize >> 24));
    buf[1] = (byte) (0xff & (frameSize >> 16));
    buf[2] = (byte) (0xff & (frameSize >> 8));
    buf[3] = (byte) (0xff & (frameSize));
  }

  public static int decodeFrameSize(final byte[] buf) {
    return ((buf[0] & 0xff) << 24)
        | ((buf[1] & 0xff) << 16)
        | ((buf[2] & 0xff) << 8)
        | ((buf[3] & 0xff));
  }
}
