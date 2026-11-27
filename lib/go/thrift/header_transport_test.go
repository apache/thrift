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

package thrift

import (
	"bytes"
	"compress/zlib"
	"context"
	"encoding/binary"
	"errors"
	"fmt"
	"hash/adler32"
	"io"
	"math"
	"runtime"
	"strings"
	"testing"
	"testing/iotest"
	"testing/quick"
)

func testTHeaderHeadersReadWriteProtocolID(t *testing.T, protoID THeaderProtocolID) {
	trans := NewTMemoryBuffer()
	reader := NewTHeaderTransport(trans)
	writer := NewTHeaderTransportConf(trans, &TConfiguration{
		THeaderProtocolID: &protoID,
	})

	const key1 = "key1"
	const value1 = "value1"
	const key2 = "key2"
	const value2 = "value2"
	const payload1 = "hello, world1\n"
	const payload2 = "hello, world2\n"

	// Write
	// A frame carries at most one transform, so apply a single ZLIB layer.
	if err := writer.AddTransform(TransformZlib); err != nil {
		t.Fatalf(
			"writer.AddTransform(TransformZlib) returned error: %v",
			err,
		)
	}
	writer.SetWriteHeader(key1, value1)
	writer.SetWriteHeader(key2, value2)
	if _, err := writer.Write([]byte(payload1)); err != nil {
		t.Errorf("writer.Write returned error: %v", err)
	}
	if err := writer.Flush(context.Background()); err != nil {
		t.Errorf("writer.Flush returned error: %v", err)
	}
	if _, err := writer.Write([]byte(payload2)); err != nil {
		t.Errorf("writer.Write returned error: %v", err)
	}
	if err := writer.Flush(context.Background()); err != nil {
		t.Errorf("writer.Flush returned error: %v", err)
	}

	// Read

	// Make sure multiple calls to ReadFrame is fine.
	if err := reader.ReadFrame(context.Background()); err != nil {
		t.Errorf("reader.ReadFrame returned error: %v", err)
	}
	if err := reader.ReadFrame(context.Background()); err != nil {
		t.Errorf("reader.ReadFrame returned error: %v", err)
	}
	read, err := io.ReadAll(reader)
	if err != nil {
		t.Errorf("Read returned error: %v", err)
	}
	if err := reader.ReadFrame(context.Background()); err != nil && err != io.EOF {
		t.Errorf("reader.ReadFrame returned error: %v", err)
	}
	if string(read) != payload1+payload2 {
		t.Errorf(
			"Read content expected %q, got %q",
			payload1+payload2,
			read,
		)
	}
	if prot := reader.Protocol(); prot != protoID {
		t.Errorf(
			"reader.Protocol() expected %d, got %d",
			protoID,
			prot,
		)
	}
	if reader.clientType != clientHeaders {
		t.Errorf(
			"reader.clientType expected %d, got %d",
			clientHeaders,
			reader.clientType,
		)
	}
	headers := reader.GetReadHeaders()
	if len(headers) != 2 || headers[key1] != value1 || headers[key2] != value2 {
		t.Errorf(
			"reader.GetReadHeaders() expected size 2, actual content: %+v",
			headers,
		)
	}
}

func TestTHeaderHeadersReadWrite(t *testing.T) {
	for label, id := range map[string]THeaderProtocolID{
		"default": THeaderProtocolDefault,
		"binary":  THeaderProtocolBinary,
		"compact": THeaderProtocolCompact,
	} {
		t.Run(label, func(t *testing.T) {
			testTHeaderHeadersReadWriteProtocolID(t, id)
		})
	}
}

func TestTHeaderTransportNoDoubleWrapping(t *testing.T) {
	trans := NewTMemoryBuffer()
	orig := NewTHeaderTransport(trans)
	wrapped := NewTHeaderTransport(orig)

	if wrapped != orig {
		t.Errorf("NewTHeaderTransport double wrapped THeaderTransport")
	}
}

// headerConfTransport is a memory buffer that remembers the configuration it
// was handed.
type headerConfTransport struct {
	*TMemoryBuffer
	conf *TConfiguration
}

func (h *headerConfTransport) SetTConfiguration(conf *TConfiguration) {
	h.conf = conf
}

// headerConfFactory hands out headerConfTransports and remembers the
// configuration it was handed.
type headerConfFactory struct {
	conf      *TConfiguration
	transport *headerConfTransport
}

func (f *headerConfFactory) GetTransport(TTransport) (TTransport, error) {
	f.transport = &headerConfTransport{TMemoryBuffer: NewTMemoryBuffer()}
	return f.transport, nil
}

func (f *headerConfFactory) SetTConfiguration(conf *TConfiguration) {
	f.conf = conf
}

// The factory hands its configuration to the factory it wraps when it is made
// and whenever it is given a new one, and to the transports it makes.
func TestTHeaderTransportFactoryConfPropagation(t *testing.T) {
	conf := &TConfiguration{MaxFrameSize: 1024}
	inner := &headerConfFactory{}
	factory := NewTHeaderTransportFactoryConf(inner, conf)
	if inner.conf != conf {
		t.Errorf("wrapped factory has configuration %v, want %v", inner.conf, conf)
	}

	base := &headerConfTransport{TMemoryBuffer: NewTMemoryBuffer()}
	trans, err := factory.GetTransport(base)
	if err != nil {
		t.Fatal(err)
	}
	if base.conf != conf {
		t.Errorf("transport handed to the factory has configuration %v, want %v", base.conf, conf)
	}
	if inner.transport.conf != conf {
		t.Errorf("wrapped transport has configuration %v, want %v", inner.transport.conf, conf)
	}
	if got := trans.(*THeaderTransport).cfg; got != conf {
		t.Errorf("header transport has configuration %v, want %v", got, conf)
	}

	updated := &TConfiguration{MaxFrameSize: 2048}
	PropagateTConfiguration(factory, updated)
	if inner.conf != updated {
		t.Errorf("wrapped factory has configuration %v after the update, want %v", inner.conf, updated)
	}
	trans, err = factory.GetTransport(NewTMemoryBuffer())
	if err != nil {
		t.Fatal(err)
	}
	if got := trans.(*THeaderTransport).cfg; got != updated {
		t.Errorf("header transport has configuration %v after the update, want %v", got, updated)
	}
}

// The deprecated constructor keeps its configuration to itself, as before.
func TestTHeaderTransportFactoryWithoutConf(t *testing.T) {
	inner := &headerConfFactory{}
	NewTHeaderTransportFactory(inner)
	if inner.conf != nil {
		t.Errorf("wrapped factory has configuration %v, want none", inner.conf)
	}
}

func TestTHeaderTransportNoReadBeyondFrame(t *testing.T) {
	trans := NewTMemoryBuffer()
	writeContent := func(writer TTransport, content string) error {
		if _, err := io.Copy(writer, strings.NewReader(content)); err != nil {
			return err
		}
		if err := writer.Flush(context.Background()); err != nil {
			return err
		}
		return nil
	}
	f := func(content string) bool {
		trans.Reset()
		if len(content) == 0 {
			return true
		}

		reader := NewTHeaderTransport(trans)
		writer := NewTHeaderTransport(trans)
		// Write content twice
		if err := writeContent(writer, content); err != nil {
			t.Error(err)
		}
		if err := writeContent(writer, content); err != nil {
			t.Error(err)
		}
		// buf is big enough to read both content out,
		// but it shouldn't read beyond the first one in a single Read call.
		buf := make([]byte, len(content)*3)
		read, err := reader.Read(buf)
		if err != nil {
			t.Error(err)
		}
		if read == 0 || read > len(content) {
			t.Errorf(
				"Expected read in no more than %d:%q, got %d:%q",
				len(content),
				content,
				read,
				buf[:read],
			)
		}

		// Check for endOfFrame handling
		if !reader.needReadFrame() {
			t.Error("Expected needReadFrame to be true after read the frame fully, got false")
		}
		return !t.Failed()
	}
	if err := quick.Check(f, nil); err != nil {
		t.Error(err)
	}
}

func TestTHeaderTransportEndOfFrameHandling(t *testing.T) {
	trans := NewTMemoryBuffer()
	writeContent := func(writer TTransport, content string) error {
		if _, err := io.Copy(writer, strings.NewReader(content)); err != nil {
			return err
		}
		if err := writer.Flush(context.Background()); err != nil {
			return err
		}
		return nil
	}

	readFully := func(content string) bool {
		trans.Reset()
		if len(content) == 0 {
			return true
		}

		reader := NewTHeaderTransport(trans)
		writer := NewTHeaderTransport(trans)
		// Write content
		if err := writeContent(writer, content); err != nil {
			t.Error(err)
		}
		buf := make([]byte, len(content))
		_, err := reader.Read(buf)
		if err != nil {
			t.Error(err)
		}
		if !reader.needReadFrame() {
			t.Error("Expected needReadFrame to be true after read the frame fully, got false")
		}
		return !t.Failed()
	}
	if err := quick.Check(readFully, nil); err != nil {
		t.Error(err)
	}

	readPartially := func(content string) bool {
		trans.Reset()
		if len(content) < 1 {
			return true
		}

		reader := NewTHeaderTransport(trans)
		writer := NewTHeaderTransport(trans)
		// Write content
		if err := writeContent(writer, content); err != nil {
			t.Error(err)
		}
		// Make the buf smaller so it can't read fully
		buf := make([]byte, len(content)-1)
		_, err := reader.Read(buf)
		if err != nil {
			t.Error(err)
		}
		if reader.needReadFrame() {
			t.Error("Expected needReadFrame to be false before read the frame fully, got true")
		}
		return !t.Failed()
	}
	if err := quick.Check(readPartially, nil); err != nil {
		t.Error(err)
	}
}

func BenchmarkTHeaderProtocolIDValidate(b *testing.B) {
	for _, c := range []THeaderProtocolID{
		THeaderProtocolBinary,
		THeaderProtocolCompact,
		-1,
	} {
		b.Run(fmt.Sprintf("%2v", c), func(b *testing.B) {
			b.RunParallel(func(pb *testing.PB) {
				for pb.Next() {
					c.Validate()
				}
			})
		})
	}
}

func TestSetTHeaderTransportProtocolID(t *testing.T) {
	const expected = THeaderProtocolCompact
	factory := NewTHeaderTransportFactoryConf(nil, &TConfiguration{
		THeaderProtocolID: THeaderProtocolIDPtrMust(expected),
	})
	buf := NewTMemoryBuffer()
	trans, err := factory.GetTransport(buf)
	if err != nil {
		t.Fatalf("Failed to get transport from factory: %v", err)
	}
	ht, ok := trans.(*THeaderTransport)
	if !ok {
		t.Fatalf("Transport is not *THeaderTransport: %#v", trans)
	}
	if actual := ht.Protocol(); actual != expected {
		t.Errorf("Expected protocol id %v, got %v", expected, actual)
	}

	ht.SetTConfiguration(&TConfiguration{})
	if actual := ht.Protocol(); actual != expected {
		t.Errorf("Expected protocol id %v, got %v", expected, actual)
	}
}

func TestTHeaderTransportReuseTransport(t *testing.T) {
	const (
		content = "Hello, world!"
		n       = 10
	)
	trans := NewTMemoryBuffer()
	reader := NewTHeaderTransport(trans)
	writer := NewTHeaderTransport(trans)

	t.Run("pair", func(t *testing.T) {
		for i := range n {
			// write
			if _, err := io.Copy(writer, strings.NewReader(content)); err != nil {
				t.Fatalf("Failed to write on #%d: %v", i, err)
			}
			if err := writer.Flush(context.Background()); err != nil {
				t.Fatalf("Failed to flush on #%d: %v", i, err)
			}

			// read
			read, err := io.ReadAll(iotest.OneByteReader(reader))
			if err != nil {
				t.Errorf("Failed to read on #%d: %v", i, err)
			}
			if string(read) != content {
				t.Errorf("Read #%d: want %q, got %q", i, content, read)
			}
		}
	})

	t.Run("batched", func(t *testing.T) {
		// write
		for i := range n {
			if _, err := io.Copy(writer, strings.NewReader(content)); err != nil {
				t.Fatalf("Failed to write on #%d: %v", i, err)
			}
			if err := writer.Flush(context.Background()); err != nil {
				t.Fatalf("Failed to flush on #%d: %v", i, err)
			}
		}

		// read
		for i := range n {
			const (
				size = len(content)
			)
			var buf []byte
			var err error
			if i%2 == 0 {
				// on even calls, use OneByteReader to make
				// sure that small reads are fine
				buf, err = io.ReadAll(io.LimitReader(iotest.OneByteReader(reader), int64(size)))
			} else {
				// on odd calls, make sure that we don't read
				// more than written per frame
				buf = make([]byte, size*2)
				var n int
				n, err = reader.Read(buf)
				buf = buf[:n]
			}
			if err != nil {
				t.Errorf("Failed to read on #%d: %v", i, err)
			}
			if string(buf) != content {
				t.Errorf("Read #%d: want %q, got %q", i, content, buf)
			}
		}
	})
}

// TestTHeaderTransportTransformCountBounded builds a frame by hand where the
// header declares a transformCount that is not backed by anywhere near that
// many transform ID entries -- the shape of an element count read straight
// off the wire, as opposed to a real transform list. It must be rejected by
// the same size check every other wire-supplied container count goes
// through, before it is used to size any allocation.
//
// The declared count (1000) is intentionally small enough that even without
// the fix, sizing allocations from it cannot exhaust memory; unpatched code
// still fails, but only later, via EOF from the transform-ID read loop
// running out of header bytes. A configured MaxMessageSize well below 1000
// distinguishes the two: fixed code rejects with SIZE_LIMIT before touching
// the read loop, unpatched code gets there and fails with EOF instead.
func TestTHeaderTransportTransformCountBounded(t *testing.T) {
	headers := NewTMemoryBuffer()
	hp := NewTCompactProtocol(headers)
	if _, err := hp.writeVarint32(int32(THeaderProtocolCompact)); err != nil {
		t.Fatalf("writeVarint32(protoID) returned error: %v", err)
	}
	const declaredTransformCount = 1000
	if _, err := hp.writeVarint32(declaredTransformCount); err != nil {
		t.Fatalf("writeVarint32(transformCount) returned error: %v", err)
	}
	// No transform ID entries follow, unlike a legitimate frame.

	if padding := 4 - headers.Len()%4; padding < 4 {
		if _, err := headers.Write(make([]byte, padding)); err != nil {
			t.Fatalf("headers.Write(padding) returned error: %v", err)
		}
	}

	meta := headerMeta{
		MagicFlags:   THeaderHeaderMagic,
		SequenceID:   0,
		HeaderLength: uint16(headers.Len() / 4),
	}
	frame := NewTMemoryBuffer()
	if err := binary.Write(frame, binary.BigEndian, meta); err != nil {
		t.Fatalf("binary.Write(meta) returned error: %v", err)
	}
	if _, err := io.Copy(frame, headers); err != nil {
		t.Fatalf("io.Copy(headers) returned error: %v", err)
	}

	trans := NewTMemoryBuffer()
	frameSizeBuf := make([]byte, size32)
	binary.BigEndian.PutUint32(frameSizeBuf, uint32(frame.Len()))
	if _, err := trans.Write(frameSizeBuf); err != nil {
		t.Fatalf("trans.Write(frameSize) returned error: %v", err)
	}
	if _, err := io.Copy(trans, frame); err != nil {
		t.Fatalf("io.Copy(trans, frame) returned error: %v", err)
	}

	reader := NewTHeaderTransportConf(trans, &TConfiguration{
		MaxMessageSize: 64,
	})
	err := reader.ReadFrame(context.Background())
	if err == nil {
		t.Fatal("ReadFrame with an over-limit transformCount unexpectedly succeeded")
	}
	terr, ok := err.(TProtocolException)
	if !ok || terr.TypeId() != SIZE_LIMIT {
		t.Fatalf(
			"ReadFrame returned %v, want a TProtocolException with TypeId SIZE_LIMIT (%d); "+
				"an EOF-shaped error here means transformCount was not bounds-checked "+
				"before being used to size an allocation",
			err, SIZE_LIMIT,
		)
	}
}

// headerDepthTransport records the call-stack depth observed on every Read of
// the underlying transport, so that a test can tell whether THeaderTransport
// consumes successive frames iteratively or by re-entering itself once per
// frame.
type headerDepthTransport struct {
	TTransport

	depths []int
}

func (h *headerDepthTransport) Read(p []byte) (int, error) {
	var pcs [8192]uintptr
	h.depths = append(h.depths, runtime.Callers(0, pcs[:]))
	return h.TTransport.Read(p)
}

// emptyPayloadHeaderFrame builds a THeader frame whose header block fills the
// whole frame, so that it carries no payload at all.
func emptyPayloadHeaderFrame(payload []byte) []byte {
	// One word of header block: protocol id 0 (binary) and a transform count
	// of 0, as varints, then padding.
	headerBlock := []byte{0x00, 0x00, 0x00, 0x00}

	var frame bytes.Buffer
	binary.Write(&frame, binary.BigEndian, THeaderHeaderMagic)
	binary.Write(&frame, binary.BigEndian, int32(0)) // sequence id
	binary.Write(&frame, binary.BigEndian, uint16(len(headerBlock)/4))
	frame.Write(headerBlock)
	frame.Write(payload)

	var out bytes.Buffer
	binary.Write(&out, binary.BigEndian, uint32(frame.Len()))
	out.Write(frame.Bytes())
	return out.Bytes()
}

func TestTHeaderTransportEmptyPayloadFrames(t *testing.T) {
	// A frame whose header block fills it carries no payload, so Read has to
	// move on to the next frame to satisfy its caller. It must do so without
	// adding a stack frame per empty frame: such a frame costs a peer 18 bytes.
	const (
		emptyFrames = 50000
		content     = "hello, world!"
	)

	var raw bytes.Buffer
	for range emptyFrames {
		raw.Write(emptyPayloadHeaderFrame(nil))
	}
	raw.Write(emptyPayloadHeaderFrame([]byte(content)))

	base := &headerDepthTransport{TTransport: NewStreamTransportR(&raw)}
	trans := NewTHeaderTransport(base)

	buf := make([]byte, len(content))
	n, err := io.ReadFull(trans, buf)
	if err != nil {
		t.Fatalf("Failed to read after %d empty frames: %v", emptyFrames, err)
	}
	if got := string(buf[:n]); got != content {
		t.Errorf("Read after %d empty frames: want %q, got %q", emptyFrames, content, got)
	}

	if len(base.depths) < 2 {
		t.Fatalf(
			"Expected the underlying transport to be read more than once, got %d reads",
			len(base.depths),
		)
	}
	first := base.depths[0]
	last := base.depths[len(base.depths)-1]
	// An iterative implementation reads every frame from the same depth, so
	// the difference is 0. Allow a small margin for the runtime rather than
	// pinning an exact number.
	if delta := last - first; delta > 16 {
		t.Errorf(
			"Stack depth grew by %d (from %d to %d) over %d reads of the underlying transport, "+
				"which means one empty frame costs one stack frame",
			delta, first, last, len(base.depths),
		)
	}
}

// poisonBufPool puts a buffer whose leftover bytes look like a compact framed
// message back into the pool, so that the next frame buffer taken from it
// would answer a version check with the previous request's data.
func poisonBufPool() {
	poison := bufPool.get()
	poison.Write(bytes.Repeat([]byte{COMPACT_PROTOCOL_ID, COMPACT_VERSION, 0xAA, 0xBB}, 200))
	poison.Reset()
	bufPool.put(&poison)
}

func TestTHeaderTransportShortFrame(t *testing.T) {
	// A frame carrying fewer than 4 bytes cannot hold the version word that
	// says what is in it. Reading one must not fall back on whatever the
	// recycled frame buffer happens to still contain.
	for _, frameSize := range []uint32{0, 1, 2, 3} {
		t.Run(fmt.Sprintf("size-%d", frameSize), func(t *testing.T) {
			poisonBufPool()

			// Fill the frame with the leading bytes of the poison, so
			// that whatever the frame is short of is supplied by the pool
			// and the four bytes together read as a compact framed message.
			trans := NewTMemoryBuffer()
			binary.Write(trans, binary.BigEndian, frameSize)
			trans.Write([]byte{COMPACT_PROTOCOL_ID, COMPACT_VERSION, 0xAA, 0xBB}[:frameSize])
			reader := NewTHeaderTransport(trans)

			err := reader.ReadFrame(context.Background())
			if err == nil {
				t.Fatalf(
					"ReadFrame accepted a %d-byte frame, client type is now %v",
					frameSize, reader.clientType,
				)
			}
			if reader.clientType != clientUnknown {
				t.Errorf(
					"ReadFrame rejected the frame but left client type %v, want %v",
					reader.clientType, clientUnknown,
				)
			}
		})
	}
}

// flushCountingTransport serves reads from in and counts, without keeping,
// every byte written to it.
type flushCountingTransport struct {
	in      io.Reader
	written int
}

func (c *flushCountingTransport) Read(p []byte) (int, error) { return c.in.Read(p) }

func (c *flushCountingTransport) Write(p []byte) (int, error) {
	c.written += len(p)
	return len(p), nil
}

func (c *flushCountingTransport) Close() error                { return nil }
func (c *flushCountingTransport) Flush(context.Context) error { return nil }
func (c *flushCountingTransport) RemainingBytes() uint64      { return UnknownRemainingBytes }
func (c *flushCountingTransport) Open() error                 { return nil }
func (c *flushCountingTransport) IsOpen() bool                { return true }

func requireFlushSizeLimit(t *testing.T, err error) {
	t.Helper()
	var pe TProtocolException
	if !errors.As(err, &pe) || pe.TypeId() != SIZE_LIMIT {
		t.Fatalf("Flush returned %v, want a TProtocolException of type SIZE_LIMIT", err)
	}
}

// headerFrameOverhead returns how many bytes a header frame written with conf
// adds to its payload, not counting the length in front of the frame.
func headerFrameOverhead(t *testing.T, conf *TConfiguration) int {
	t.Helper()
	trans := NewTMemoryBuffer()
	writer := NewTHeaderTransportConf(trans, conf)
	writer.Write([]byte{0})
	if err := writer.Flush(context.Background()); err != nil {
		t.Fatal(err)
	}
	return trans.Len() - size32 - 1
}

// Flush has to refuse a frame that ReadFrame, holding the same configuration,
// would refuse, and has to refuse it before writing any of it.
func TestTHeaderTransportFlushFrameSizeLimit(t *testing.T) {
	const limit = 1024
	conf := &TConfiguration{MaxFrameSize: limit}
	payloadLimit := limit - headerFrameOverhead(t, conf)

	t.Run("at-limit", func(t *testing.T) {
		trans := NewTMemoryBuffer()
		writer := NewTHeaderTransportConf(trans, conf)
		payload := bytes.Repeat([]byte("x"), payloadLimit)
		writer.Write(payload)
		if err := writer.Flush(context.Background()); err != nil {
			t.Fatalf("Flush refused a frame of exactly %d bytes: %v", limit, err)
		}
		if size := binary.BigEndian.Uint32(trans.Bytes()); size != limit {
			t.Fatalf("Flush wrote a frame of %d bytes, want %d", size, limit)
		}

		reader := NewTHeaderTransportConf(trans, conf)
		if err := reader.ReadFrame(context.Background()); err != nil {
			t.Fatalf("ReadFrame refused the frame Flush wrote: %v", err)
		}
		read := make([]byte, len(payload))
		if _, err := io.ReadFull(reader, read); err != nil {
			t.Fatal(err)
		}
		if !bytes.Equal(read, payload) {
			t.Error("payload read back differs from the payload written")
		}
	})

	t.Run("over-limit", func(t *testing.T) {
		out := &flushCountingTransport{in: bytes.NewReader(nil)}
		writer := NewTHeaderTransportConf(out, conf)
		writer.Write(bytes.Repeat([]byte("x"), payloadLimit+1))
		requireFlushSizeLimit(t, writer.Flush(context.Background()))
		if out.written != 0 {
			t.Errorf("Flush wrote %d bytes of a frame it refused, want 0", out.written)
		}
	})
}

// A transport that was asked in plain framing answers in plain framing, and
// that frame is held to the same limit.
func TestTHeaderTransportFlushFramedFrameSizeLimit(t *testing.T) {
	const limit = 1024
	for _, tc := range []struct {
		name       string
		protocol   func(TTransport) TProtocol
		clientType clientType
	}{
		{
			name:       "binary",
			protocol:   func(trans TTransport) TProtocol { return NewTBinaryProtocolConf(trans, nil) },
			clientType: clientFramedBinary,
		},
		{
			name:       "compact",
			protocol:   func(trans TTransport) TProtocol { return NewTCompactProtocolConf(trans, nil) },
			clientType: clientFramedCompact,
		},
	} {
		for _, size := range []int{limit, limit + 1} {
			t.Run(fmt.Sprintf("%s-%d", tc.name, size), func(t *testing.T) {
				ctx := context.Background()
				message := NewTMemoryBuffer()
				proto := tc.protocol(message)
				proto.WriteMessageBegin(ctx, "method", CALL, 1)
				proto.WriteStructBegin(ctx, "args")
				proto.WriteFieldStop(ctx)
				proto.WriteStructEnd(ctx)
				proto.WriteMessageEnd(ctx)
				proto.Flush(ctx)
				request := new(bytes.Buffer)
				binary.Write(request, binary.BigEndian, uint32(message.Len()))
				request.Write(message.Bytes())

				out := &flushCountingTransport{in: request}
				server := NewTHeaderTransportConf(out, &TConfiguration{MaxFrameSize: limit})
				if err := server.ReadFrame(ctx); err != nil {
					t.Fatal(err)
				}
				if server.clientType != tc.clientType {
					t.Fatalf("client type is %v after the request, want %v", server.clientType, tc.clientType)
				}

				server.Write(bytes.Repeat([]byte("x"), size))
				err := server.Flush(ctx)
				if size <= limit {
					if err != nil {
						t.Fatalf("Flush refused a frame of exactly %d bytes: %v", limit, err)
					}
					if want := size32 + size; out.written != want {
						t.Errorf("Flush wrote %d bytes, want %d", out.written, want)
					}
					return
				}
				requireFlushSizeLimit(t, err)
				if out.written != 0 {
					t.Errorf("Flush wrote %d bytes of a frame it refused, want 0", out.written)
				}
			})
		}
	}
}

// The header block's length travels as a 16-bit count of 4-byte words, so a
// frame cannot declare more than 4*math.MaxUint16 bytes of headers.
func TestTHeaderTransportFlushHeaderLengthLimit(t *testing.T) {
	// With a single header "k", the block holds the value plus nine bytes:
	// one each for the protocol id, the transform count, the info type, the
	// header count, the key's length and the key, and three for the value's
	// length at the sizes used here.
	const blockOverhead = 9
	maxValue := 4*math.MaxUint16 - blockOverhead

	t.Run("at-limit", func(t *testing.T) {
		trans := NewTMemoryBuffer()
		writer := NewTHeaderTransportConf(trans, &TConfiguration{})
		writer.SetWriteHeader("k", strings.Repeat("v", maxValue))
		writer.Write([]byte{0})
		if err := writer.Flush(context.Background()); err != nil {
			t.Fatalf("Flush refused a header block of exactly %d bytes: %v", 4*math.MaxUint16, err)
		}
		// Frame length, magic and flags, sequence id, then the header length.
		if words := binary.BigEndian.Uint16(trans.Bytes()[12:14]); words != math.MaxUint16 {
			t.Fatalf("header length field is %d words, want %d", words, math.MaxUint16)
		}

		reader := NewTHeaderTransportConf(trans, &TConfiguration{})
		if err := reader.ReadFrame(context.Background()); err != nil {
			t.Fatalf("ReadFrame refused the frame Flush wrote: %v", err)
		}
		if value := reader.GetReadHeaders()["k"]; len(value) != maxValue {
			t.Errorf("header read back has %d bytes, want %d", len(value), maxValue)
		}
	})

	t.Run("over-limit", func(t *testing.T) {
		out := &flushCountingTransport{in: bytes.NewReader(nil)}
		writer := NewTHeaderTransportConf(out, &TConfiguration{})
		writer.SetWriteHeader("k", strings.Repeat("v", maxValue+1))
		writer.Write([]byte{0})
		requireFlushSizeLimit(t, writer.Flush(context.Background()))
		if out.written != 0 {
			t.Errorf("Flush wrote %d bytes of a frame it refused, want 0", out.written)
		}
	})
}

// zlibHeaderFrames writes one THeader frame with the ZLIB transform for each
// payload, and returns the transport holding them.
func zlibHeaderFrames(t *testing.T, payloads ...[]byte) *TMemoryBuffer {
	t.Helper()
	trans := NewTMemoryBuffer()
	writer := NewTHeaderTransportConf(trans, &TConfiguration{
		THeaderTransforms: []THeaderTransformID{TransformZlib},
	})
	for _, payload := range payloads {
		if _, err := writer.Write(payload); err != nil {
			t.Fatal(err)
		}
		if err := writer.Flush(context.Background()); err != nil {
			t.Fatal(err)
		}
	}
	return trans
}

func requireReadSizeLimit(t *testing.T, err error) {
	t.Helper()
	var pe TProtocolException
	if !errors.As(err, &pe) || pe.TypeId() != SIZE_LIMIT {
		t.Fatalf("read returned %v, want a TProtocolException of type SIZE_LIMIT", err)
	}
}

// ReadFrame holds a frame to the maximum frame size as it comes off the wire.
// The payload the ZLIB transform inflates the frame to is held to the same
// size: a read that would go past it fails instead of returning more.
func TestTHeaderTransportZlibFrameSizeLimit(t *testing.T) {
	const limit = 64 * 1024
	conf := &TConfiguration{MaxFrameSize: limit}

	for _, tc := range []struct {
		name string
		size int
	}{
		{name: "at-limit", size: limit},
		{name: "one-over", size: limit + 1},
		{name: "far-over", size: 1024 * 1024},
	} {
		t.Run(tc.name, func(t *testing.T) {
			payload := bytes.Repeat([]byte("x"), tc.size)
			trans := zlibHeaderFrames(t, payload)
			wire := trans.Len()
			if wire > limit {
				t.Fatalf("frame on the wire is %d bytes, want it within the limit of %d", wire, limit)
			}

			reader := NewTHeaderTransportConf(trans, conf)
			var read bytes.Buffer
			n, err := io.Copy(&read, reader)
			if tc.size <= limit {
				if err != nil {
					t.Fatalf("read of a %d byte payload failed after %d bytes: %v", tc.size, n, err)
				}
				if !bytes.Equal(read.Bytes(), payload) {
					t.Fatalf("read back %d bytes, want the %d bytes written", n, tc.size)
				}
				return
			}
			if n > limit {
				t.Errorf(
					"read %d bytes of a %d byte payload from %d bytes on the wire, want at most %d",
					n, tc.size, wire, limit,
				)
			}
			requireReadSizeLimit(t, err)
		})
	}

	// Every frame gets the whole limit.
	t.Run("per-frame", func(t *testing.T) {
		payload := bytes.Repeat([]byte("x"), limit)
		trans := zlibHeaderFrames(t, payload, payload, payload)
		reader := NewTHeaderTransportConf(trans, conf)
		read, err := io.ReadAll(reader)
		if err != nil {
			t.Fatalf("read of three frames of %d bytes each failed after %d bytes: %v", limit, len(read), err)
		}
		if want := 3 * limit; len(read) != want {
			t.Fatalf("read %d bytes, want %d", len(read), want)
		}
	})
}

// emptyStoredBlocksZlibStream returns a zlib stream of the given number of
// empty stored blocks, five bytes each, which inflates to no data at all.
func emptyStoredBlocksZlibStream(blocks int) []byte {
	var stream bytes.Buffer
	stream.Write([]byte{0x78, 0x01}) // deflate, 32 KiB window, no dictionary
	for range blocks {
		// A block that is not the last one, stored, of length 0.
		stream.Write([]byte{0x00, 0x00, 0x00, 0xff, 0xff})
	}
	stream.Write([]byte{0x01, 0x00, 0x00, 0xff, 0xff}) // the last block
	binary.Write(&stream, binary.BigEndian, adler32.Checksum(nil))
	return stream.Bytes()
}

// A frame that lists the ZLIB transform more than once is refused: a frame
// carries at most one transform. The read returns no bytes and a SIZE_LIMIT
// error.
func TestTHeaderTransportStackedZlibFrameSizeLimit(t *testing.T) {
	const limit = 64 * 1024

	// The first transform inflates what is on the wire into this stream,
	// twice the limit, and the second inflates the stream into nothing.
	stream := emptyStoredBlocksZlibStream(2 * limit / 5)
	var compressed bytes.Buffer
	w := zlib.NewWriter(&compressed)
	if _, err := w.Write(stream); err != nil {
		t.Fatal(err)
	}
	if err := w.Close(); err != nil {
		t.Fatal(err)
	}

	// Protocol id 0 (binary) and two ZLIB transforms, as varints.
	headerBlock := []byte{0x00, 0x02, byte(TransformZlib), byte(TransformZlib)}
	var frame bytes.Buffer
	binary.Write(&frame, binary.BigEndian, THeaderHeaderMagic)
	binary.Write(&frame, binary.BigEndian, int32(0)) // sequence id
	binary.Write(&frame, binary.BigEndian, uint16(len(headerBlock)/4))
	frame.Write(headerBlock)
	frame.Write(compressed.Bytes())
	if frame.Len() > limit {
		t.Fatalf("frame on the wire is %d bytes, want it within the limit of %d", frame.Len(), limit)
	}

	trans := NewTMemoryBuffer()
	binary.Write(trans, binary.BigEndian, uint32(frame.Len()))
	trans.Write(frame.Bytes())

	reader := NewTHeaderTransportConf(trans, &TConfiguration{MaxFrameSize: limit})
	read, err := io.ReadAll(reader)
	if len(read) != 0 {
		t.Errorf("read %d bytes, want none", len(read))
	}
	requireReadSizeLimit(t, err)
}

// buildStackedZlibFrame builds a THeader frame that lists nZlib ZLIB transforms
// and carries payload deflated once per transform, by driving the writer, so
// the frame is exactly what a peer applying that many ZLIB layers would send.
func buildStackedZlibFrame(t *testing.T, payload []byte, nZlib int) []byte {
	t.Helper()
	transforms := make([]THeaderTransformID, nZlib)
	for i := range transforms {
		transforms[i] = TransformZlib
	}
	mb := NewTMemoryBuffer()
	w := NewTHeaderTransportConf(mb, &TConfiguration{
		THeaderTransforms: transforms,
		MaxFrameSize:      int32(THeaderMaxFrameSize), // allow a large frame on the writer
		noPropagation:     true,
	})
	if _, err := w.Write(payload); err != nil {
		t.Fatalf("write: %v", err)
	}
	if err := w.Flush(context.Background()); err != nil {
		t.Fatalf("flush: %v", err)
	}
	return mb.Bytes()
}

// A THeader frame carries at most one transform: a frame that lists more is
// refused before any transform reader is built, while a single ZLIB layer
// still round-trips.
func TestTHeaderTransportRefusesStackedZlib(t *testing.T) {
	// transformLayers reports how many transform readers the frame caused the
	// reader to build.
	transformLayers := func(rd *THeaderTransport) int {
		tr, ok := rd.frameReader.(*TransformReader)
		if !ok {
			return 0
		}
		return len(tr.closers)
	}

	t.Run("single-layer-round-trips", func(t *testing.T) {
		payload := bytes.Repeat([]byte("control payload "), 256) // 4096 bytes
		trans := buildStackedZlibFrame(t, payload, 1)
		rmb := NewTMemoryBuffer()
		rmb.Write(trans)
		reader := NewTHeaderTransportConf(rmb, &TConfiguration{})
		got, err := io.ReadAll(reader)
		if err != nil {
			t.Fatalf("single ZLIB layer: read failed after %d bytes: %v", len(got), err)
		}
		if !bytes.Equal(got, payload) {
			t.Fatalf("single ZLIB layer: read back %d bytes, want the %d written", len(got), len(payload))
		}
	})

	t.Run("stacked-layers-refused", func(t *testing.T) {
		const layers = 1000
		frame := buildStackedZlibFrame(t, []byte("A"), layers)
		rmb := NewTMemoryBuffer()
		rmb.Write(frame)
		reader := NewTHeaderTransportConf(rmb, &TConfiguration{})

		err := reader.ReadFrame(context.Background())
		if err == nil {
			t.Fatalf(
				"ReadFrame accepted a frame listing %d ZLIB transforms and built %d transform layers; want it refused",
				layers, transformLayers(reader),
			)
		}
		requireReadSizeLimit(t, err)
		if n := transformLayers(reader); n != 0 {
			t.Fatalf("refused frame still built %d transform layers, want 0", n)
		}
	})

	t.Run("two-layers-refused", func(t *testing.T) {
		// A frame that lists two transforms is refused and yields no bytes.
		payload := bytes.Repeat([]byte("ABCDEFGH"), 1024) // 8192 bytes
		frame := buildStackedZlibFrame(t, payload, 2)
		rmb := NewTMemoryBuffer()
		rmb.Write(frame)
		reader := NewTHeaderTransportConf(rmb, &TConfiguration{})

		got, err := io.ReadAll(reader)
		if len(got) != 0 {
			t.Fatalf("two stacked ZLIB layers: read back %d bytes, want none (frame refused)", len(got))
		}
		requireReadSizeLimit(t, err)
	})
}

func TestTHeaderTransportInfoKeyValueCountBounded(t *testing.T) {
	headers := NewTMemoryBuffer()
	hp := NewTCompactProtocol(headers)
	if _, err := hp.writeVarint32(int32(THeaderProtocolCompact)); err != nil {
		t.Fatalf("writeVarint32(protoID) returned error: %v", err)
	}
	if _, err := hp.writeVarint32(0); err != nil {
		t.Fatalf("writeVarint32(transformCount) returned error: %v", err)
	}
	if _, err := hp.writeVarint32(int32(InfoKeyValue)); err != nil {
		t.Fatalf("writeVarint32(infoType) returned error: %v", err)
	}
	const declaredPairCount = 1000
	if _, err := hp.writeVarint32(declaredPairCount); err != nil {
		t.Fatalf("writeVarint32(pairCount) returned error: %v", err)
	}
	// No key-value pairs follow, unlike a legitimate frame.

	if padding := 4 - headers.Len()%4; padding < 4 {
		if _, err := headers.Write(make([]byte, padding)); err != nil {
			t.Fatalf("headers.Write(padding) returned error: %v", err)
		}
	}

	meta := headerMeta{
		MagicFlags:   THeaderHeaderMagic,
		SequenceID:   0,
		HeaderLength: uint16(headers.Len() / 4),
	}
	frame := NewTMemoryBuffer()
	if err := binary.Write(frame, binary.BigEndian, meta); err != nil {
		t.Fatalf("binary.Write(meta) returned error: %v", err)
	}
	if _, err := io.Copy(frame, headers); err != nil {
		t.Fatalf("io.Copy(headers) returned error: %v", err)
	}

	trans := NewTMemoryBuffer()
	frameSizeBuf := make([]byte, size32)
	binary.BigEndian.PutUint32(frameSizeBuf, uint32(frame.Len()))
	if _, err := trans.Write(frameSizeBuf); err != nil {
		t.Fatalf("trans.Write(frameSize) returned error: %v", err)
	}
	if _, err := io.Copy(trans, frame); err != nil {
		t.Fatalf("io.Copy(trans, frame) returned error: %v", err)
	}

	reader := NewTHeaderTransportConf(trans, &TConfiguration{})
	err := reader.ReadFrame(context.Background())
	if err == nil {
		t.Fatal("ReadFrame with more declared pairs than the header can hold unexpectedly succeeded")
	}
	terr, ok := err.(TProtocolException)
	if !ok || terr.TypeId() != SIZE_LIMIT {
		t.Fatalf(
			"ReadFrame returned %v, want a TProtocolException with TypeId SIZE_LIMIT (%d)",
			err, SIZE_LIMIT,
		)
	}
}
