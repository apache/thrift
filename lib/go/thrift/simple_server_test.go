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
	"context"
	"errors"
	"io"
	"net"
	"os"
	"runtime"
	"sync"
	"syscall"
	"testing"
	"time"
)

const networkWaitDuration = 10 * time.Millisecond

type mockServerTransport struct {
	ListenFunc    func() error
	AcceptFunc    func() (TTransport, error)
	CloseFunc     func() error
	InterruptFunc func() error
}

func (m *mockServerTransport) Listen() error {
	return m.ListenFunc()
}

func (m *mockServerTransport) Accept() (TTransport, error) {
	return m.AcceptFunc()
}

func (m *mockServerTransport) Close() error {
	return m.CloseFunc()
}

func (m *mockServerTransport) Interrupt() error {
	return m.InterruptFunc()
}

type mockTTransport struct {
	TTransport
}

func (m *mockTTransport) Close() error {
	return nil
}

func TestMultipleStop(t *testing.T) {
	proc := &mockProcessor{
		ProcessFunc: func(in, out TProtocol) (bool, TException) {
			return false, nil
		},
	}

	var interruptCalled bool
	c := make(chan struct{})
	trans := &mockServerTransport{
		ListenFunc: func() error {
			return nil
		},
		AcceptFunc: func() (TTransport, error) {
			<-c
			return nil, nil
		},
		CloseFunc: func() error {
			c <- struct{}{}
			return nil
		},
		InterruptFunc: func() error {
			interruptCalled = true
			return nil
		},
	}

	serv := NewTSimpleServer2(proc, trans)
	go serv.Serve()
	serv.Stop()
	if !interruptCalled {
		t.Error("first server transport should have been interrupted")
	}

	serv = NewTSimpleServer2(proc, trans)
	interruptCalled = false
	go serv.Serve()
	serv.Stop()
	if !interruptCalled {
		t.Error("second server transport should have been interrupted")
	}
}

func TestWaitRace(t *testing.T) {
	proc := &mockProcessor{
		ProcessFunc: func(in, out TProtocol) (bool, TException) {
			return false, nil
		},
	}

	trans := &mockServerTransport{
		ListenFunc: func() error {
			return nil
		},
		AcceptFunc: func() (TTransport, error) {
			return &mockTTransport{}, nil
		},
		CloseFunc: func() error {
			return nil
		},
		InterruptFunc: func() error {
			return nil
		},
	}

	serv := NewTSimpleServer2(proc, trans)
	go serv.Serve()
	runtime.Gosched()
	serv.Stop()
}

func TestNoHangDuringStopFromDanglingLockAcquireDuringAcceptLoop(t *testing.T) {
	proc := &mockProcessor{
		ProcessFunc: func(in, out TProtocol) (bool, TException) {
			return false, nil
		},
	}

	trans := &mockServerTransport{
		ListenFunc: func() error {
			return nil
		},
		AcceptFunc: func() (TTransport, error) {
			return nil, errors.New("no sir")
		},
		CloseFunc: func() error {
			return nil
		},
		InterruptFunc: func() error {
			return nil
		},
	}

	serv := NewTSimpleServer2(proc, trans)
	go serv.Serve()
	runtime.Gosched()
	serv.Stop()
}

func TestNoHangDuringStopFromClientNoDataSendDuringAcceptLoop(t *testing.T) {
	ln, err := net.Listen("tcp", "localhost:0")

	if err != nil {
		t.Fatalf("Failed to listen: %v", err)
	}

	// Closed once the server is processing the connection, which is after
	// TSimpleServer added it to the wait group Stop waits on. Sleeping
	// instead makes the test fail whenever the accept and the goroutine
	// start take longer than the nap.
	processing := make(chan struct{})
	markProcessing := sync.OnceFunc(func() {
		close(processing)
	})

	proc := &mockProcessor{
		ProcessFunc: func(in, out TProtocol) (bool, TException) {
			markProcessing()
			in.ReadMessageBegin(context.Background())
			return false, nil
		},
	}

	trans := &mockServerTransport{
		ListenFunc: func() error {
			return nil
		},
		AcceptFunc: func() (TTransport, error) {
			conn, err := ln.Accept()
			if err != nil {
				return nil, err
			}

			return NewTSocketFromConnConf(conn, nil), nil
		},
		CloseFunc: func() error {
			return nil
		},
		InterruptFunc: func() error {
			return ln.Close()
		},
	}

	serv := NewTSimpleServer2(proc, trans)
	go serv.Serve()

	netConn, err := net.Dial("tcp", ln.Addr().String())
	if err != nil || netConn == nil {
		t.Fatalf("error when dial server: %v", err)
	}
	// The connection must outlive Stop: it is what keeps the processor
	// blocked in ReadMessageBegin.
	t.Cleanup(func() {
		netConn.Close()
	})

	select {
	case <-processing:
	case <-time.After(time.Minute):
		t.Fatal("server did not start processing the connection")
	}

	const serverStopTimeout = 50 * time.Millisecond
	backupServerStopTimeout := ServerStopTimeout
	t.Cleanup(func() {
		ServerStopTimeout = backupServerStopTimeout
	})
	ServerStopTimeout = serverStopTimeout

	st := time.Now()
	if err := serv.Stop(); err != nil {
		t.Errorf("error when stop server:%v", err)
	}

	if elapsed := time.Since(st); elapsed < serverStopTimeout {
		t.Errorf("stop cost less time than server stop timeout, server stop timeout:%v,cost time:%v", serverStopTimeout, elapsed)
	}
}

func TestStopTimeoutWithSocketTimeout(t *testing.T) {
	ln, err := net.Listen("tcp", "localhost:0")

	if err != nil {
		t.Fatalf("Failed to listen: %v", err)
	}

	proc := &mockProcessor{
		ProcessFunc: func(in, out TProtocol) (bool, TException) {
			in.ReadMessageBegin(context.Background())
			return false, nil
		},
	}

	conf := &TConfiguration{SocketTimeout: 5 * time.Millisecond}
	wg := &sync.WaitGroup{}
	trans := &mockServerTransport{
		ListenFunc: func() error {
			return nil
		},
		AcceptFunc: func() (TTransport, error) {
			conn, err := ln.Accept()
			if err != nil {
				return nil, err
			}
			defer wg.Done()
			return NewTSocketFromConnConf(conn, conf), nil
		},
		CloseFunc: func() error {
			return nil
		},
		InterruptFunc: func() error {
			return ln.Close()
		},
	}

	serv := NewTSimpleServer2(proc, trans)
	go serv.Serve()
	time.Sleep(networkWaitDuration)

	wg.Add(1)
	netConn, err := net.Dial("tcp", ln.Addr().String())
	if err != nil || netConn == nil {
		t.Fatal("error when dial server")
	}
	wg.Wait()

	expectedStopTimeout := time.Second
	backupServerStopTimeout := ServerStopTimeout
	t.Cleanup(func() {
		ServerStopTimeout = backupServerStopTimeout
	})
	ServerStopTimeout = expectedStopTimeout

	st := time.Now()
	err = serv.Stop()
	if elapsed := time.Since(st); elapsed > expectedStopTimeout/2 {
		t.Errorf("stop cost more time than socket timeout, socket timeout:%v,server stop timeout:%v,cost time:%v", conf.SocketTimeout, ServerStopTimeout, elapsed)
	}

	if err != nil {
		t.Fatalf("error when stop server:%v", err)
	}
}

func TestErrAbandonRequest(t *testing.T) {
	if !errors.Is(ErrAbandonRequest, ErrAbandonRequest) {
		t.Error("errors.Is(ErrAbandonRequest, ErrAbandonRequest) returned false")
	}
	if !errors.Is(ErrAbandonRequest, context.Canceled) {
		t.Error("errors.Is(ErrAbandonRequest, context.Canceled) returned false")
	}
	//lint:ignore SA1032 Intentional order for this test.
	if errors.Is(context.Canceled, ErrAbandonRequest) {
		t.Error("errors.Is(context.Canceled, ErrAbandonRequest) returned true")
	}
}

// TestAcceptLoopLogsProcessingErrorWithoutLogContext starts the server the way
// an application that owns the listener does, with Listen and AcceptLoop and
// no call to SetLogContext or Serve, and has the processor fail with a
// transport error, which TSimpleServer logs.
func TestAcceptLoopLogsProcessingErrorWithoutLogContext(t *testing.T) {
	ln, err := net.Listen("tcp", "localhost:0")
	if err != nil {
		t.Fatal(err)
	}
	processed := make(chan struct{})
	proc := &mockProcessor{
		ProcessFunc: func(TProtocol, TProtocol) (bool, TException) {
			defer close(processed)
			return false, NewTTransportException(UNKNOWN_TRANSPORT_EXCEPTION, "processing failed")
		},
	}
	server := NewTSimpleServer2(proc, &TServerSocket{listener: ln})
	if err := server.Listen(); err != nil {
		t.Fatal(err)
	}
	go server.AcceptLoop()

	conn, err := net.Dial("tcp", ln.Addr().String())
	if err != nil {
		t.Fatal(err)
	}
	defer conn.Close()

	select {
	case <-processed:
	case <-time.After(5 * time.Second):
		t.Fatal("the processor was not called")
	}
	// Stop waits for the connection goroutine, which logs the error.
	if err := server.Stop(); err != nil {
		t.Errorf("Stop returned %v", err)
	}
}

func TestTreatEOFErrorsAsNil(t *testing.T) {
	for _, tc := range []struct {
		name string
		err  error
		want bool // true if the error must be suppressed
	}{
		{"nil", nil, true},
		{"EOF", io.EOF, true},
		{"END_OF_FILE", NewTTransportException(END_OF_FILE, "eof"), true},
		{"NOT_OPEN", NewTTransportException(NOT_OPEN, "not open"), true},
		{"EPIPE", &net.OpError{Op: "write", Err: os.NewSyscallError("write", syscall.EPIPE)}, true},
		{"wrapped EPIPE", NewTTransportExceptionFromError(&net.OpError{Op: "write", Err: os.NewSyscallError("write", syscall.EPIPE)}), true},
		{"wrapped ECONNRESET", NewTTransportExceptionFromError(&net.OpError{Op: "read", Err: os.NewSyscallError("read", syscall.ECONNRESET)}), true},
		{"other", errors.New("boom"), false},
		{"UNKNOWN_TRANSPORT_EXCEPTION", NewTTransportException(UNKNOWN_TRANSPORT_EXCEPTION, "unknown"), false},
	} {
		t.Run(tc.name, func(t *testing.T) {
			got := treatEOFErrorsAsNil(tc.err)
			if tc.want && got != nil {
				t.Errorf("treatEOFErrorsAsNil(%v) = %v, want nil", tc.err, got)
			}
			if !tc.want && got == nil {
				t.Errorf("treatEOFErrorsAsNil(%v) = nil, want the error", tc.err)
			}
		})
	}
}
