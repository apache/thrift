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

#include <thrift/transport/TTransportException.h>
#include <thrift/transport/TPipe.h>
#ifdef _WIN32
#include <thrift/windows/OverlappedSubmissionThread.h>
#include <thrift/windows/Sync.h>
#endif

namespace apache {
namespace thrift {
namespace transport {

/**
* TPipe implementation.
*/

#ifdef _WIN32

uint32_t pipe_read(HANDLE pipe, uint8_t* buf, uint32_t len);
void pipe_write(HANDLE pipe, const uint8_t* buf, uint32_t len);

uint32_t pseudo_sync_read(HANDLE pipe,
                          HANDLE event,
                          HANDLE cancel_event,
                          HANDLE interrupt_event,
                          uint8_t* buf,
                          uint32_t len);
void pseudo_sync_write(HANDLE pipe,
                       HANDLE event,
                       HANDLE cancel_event,
                       HANDLE interrupt_event,
                       const uint8_t* buf,
                       uint32_t len);

class TPipeImpl : apache::thrift::TNonCopyable {
public:
  // Once interruptListener, if any, is signalled, read() gives up, and so does
  // a write() that waits on the pipe.  TPipeServer shares one among the pipes
  // it accepts, for interruptChildren().
  explicit TPipeImpl(std::shared_ptr<TManualResetEvent> interruptListener = nullptr)
    : interrupt_listener_(interruptListener) {}
  virtual ~TPipeImpl() {}
  // Makes a read() or write() that waits on the pipe, now or later, give up with
  // TTransportException::INTERRUPTED.  Anonymous pipes do synchronous I/O and are
  // not affected.
  void cancel() { ::SetEvent(cancel_event_.h); }
  virtual uint32_t read(uint8_t* buf, uint32_t len) = 0;
  virtual void write(const uint8_t* buf, uint32_t len) = 0;
  virtual HANDLE getPipeHandle() = 0; // doubles as the read handle for anon pipe
  virtual void setPipeHandle(HANDLE pipehandle) = 0;
  virtual HANDLE getWrtPipeHandle() { return INVALID_HANDLE_VALUE; }
  virtual void setWrtPipeHandle(HANDLE) {}
  virtual bool isBufferedDataAvailable() { return false; }
  virtual HANDLE getNativeWaitHandle() { return INVALID_HANDLE_VALUE; }

protected:
  HANDLE interruptListener() const {
    return interrupt_listener_ ? interrupt_listener_->h : nullptr;
  }

  // signalled by cancel(), and never reset
  TManualResetEvent cancel_event_;

private:
  std::shared_ptr<TManualResetEvent> interrupt_listener_;
};

class TNamedPipeImpl : public TPipeImpl {
public:
  explicit TNamedPipeImpl(TAutoHandle &pipehandle) : Pipe_(pipehandle.release()) {}
  virtual ~TNamedPipeImpl() {}
  virtual uint32_t read(uint8_t* buf, uint32_t len) {
    return pseudo_sync_read(Pipe_.h, read_event_.h, cancel_event_.h, interruptListener(), buf, len);
  }
  virtual void write(const uint8_t* buf, uint32_t len) {
    pseudo_sync_write(Pipe_.h, write_event_.h, cancel_event_.h, interruptListener(), buf, len);
  }

  virtual HANDLE getPipeHandle() { return Pipe_.h; }
  virtual void setPipeHandle(HANDLE pipehandle) { Pipe_.reset(pipehandle); }

private:
  TManualResetEvent read_event_;
  TManualResetEvent write_event_;
  TAutoHandle Pipe_;
};

class TAnonPipeImpl : public TPipeImpl {
public:
  TAnonPipeImpl(HANDLE PipeRd, HANDLE PipeWrt) : PipeRd_(PipeRd), PipeWrt_(PipeWrt) {}
  virtual ~TAnonPipeImpl() {}
  virtual uint32_t read(uint8_t* buf, uint32_t len) { return pipe_read(PipeRd_.h, buf, len); }
  virtual void write(const uint8_t* buf, uint32_t len) { pipe_write(PipeWrt_.h, buf, len); }

  virtual HANDLE getPipeHandle() { return PipeRd_.h; }
  virtual void setPipeHandle(HANDLE PipeRd) { PipeRd_.reset(PipeRd); }
  virtual HANDLE getWrtPipeHandle() { return PipeWrt_.h; }
  virtual void setWrtPipeHandle(HANDLE PipeWrt) { PipeWrt_.reset(PipeWrt); }

private:
  TAutoHandle PipeRd_;
  TAutoHandle PipeWrt_;
};

// If you want a select-like loop to work, use this subclass.  Be warned...
// the read implementation has several context switches, so this is slower
// than using the regular named pipe implementation
class TWaitableNamedPipeImpl : public TPipeImpl {
public:
  explicit TWaitableNamedPipeImpl(TAutoHandle& pipehandle,
                                  std::shared_ptr<TManualResetEvent> interruptListener = nullptr)
    : TPipeImpl(interruptListener), begin_unread_idx_(0), end_unread_idx_(0), read_pending_(false) {
    readOverlap_.action = TOverlappedWorkItem::READ;
    readOverlap_.h = pipehandle.h;
    cancelOverlap_.action = TOverlappedWorkItem::CANCELIO;
    cancelOverlap_.h = pipehandle.h;
    buffer_.resize(1024 /*arbitrary buffer size*/, '\0');
    beginAsyncRead(&buffer_[0], static_cast<uint32_t>(buffer_.size()));
    Pipe_.reset(pipehandle.release());
  }
  virtual ~TWaitableNamedPipeImpl() {
    // see if there is an outstanding read request
    if (read_pending_) {
      // if so, cancel it, and wait for the dead completion
      thread_->addWorkItem(&cancelOverlap_);
      readOverlap_.overlappedResults(false /*ignore errors*/);
    }
  }
  virtual uint32_t read(uint8_t* buf, uint32_t len);
  virtual void write(const uint8_t* buf, uint32_t len) {
    pseudo_sync_write(Pipe_.h, write_event_.h, cancel_event_.h, interruptListener(), buf, len);
  }

  virtual HANDLE getPipeHandle() { return Pipe_.h; }
  virtual void setPipeHandle(HANDLE pipehandle) { Pipe_.reset(pipehandle); }
  virtual bool isBufferedDataAvailable() { return begin_unread_idx_ < end_unread_idx_; }
  virtual HANDLE getNativeWaitHandle() { return ready_event_.h; }

private:
  void beginAsyncRead(uint8_t* buf, uint32_t len);
  uint32_t endAsyncRead();

  TAutoOverlapThread thread_;
  TAutoHandle Pipe_;
  TOverlappedWorkItem readOverlap_;
  TOverlappedWorkItem cancelOverlap_;
  TManualResetEvent ready_event_;
  TManualResetEvent write_event_;
  std::vector<uint8_t> buffer_;
  uint32_t begin_unread_idx_;
  uint32_t end_unread_idx_;
  // a ReadFile has been started and its result not collected yet
  bool read_pending_;
};

// Waits for an overlapped operation on the pipe to finish, as GetOverlappedResult()
// does.  If cancel_event or interrupt_event (which may be null) is signalled
// first, the operation is cancelled instead.  Either way, this returns only once
// the system is done with the OVERLAPPED and the buffer, which both belong to
// the caller.
static BOOL waitForOverlappedResult(HANDLE pipe,
                                    OVERLAPPED* overlap,
                                    HANDLE cancel_event,
                                    HANDLE interrupt_event,
                                    DWORD* bytes) {
  // the operation comes first, so that one that has finished wins over a cancel
  HANDLE events[3] = {overlap->hEvent, cancel_event, interrupt_event};
  DWORD count = interrupt_event ? 3 : 2;
  DWORD signalled = ::WaitForMultipleObjects(count, events, FALSE, INFINITE);
  if (signalled > WAIT_OBJECT_0 && signalled < WAIT_OBJECT_0 + count) {
    // fails with ERROR_NOT_FOUND if the operation has finished in the meantime
    ::CancelIoEx(pipe, overlap);
  }
  return ::GetOverlappedResult(pipe, overlap, bytes, TRUE);
}

static bool isSignalled(HANDLE event) {
  return event && ::WaitForSingleObject(event, 0) == WAIT_OBJECT_0;
}

// An interrupted pipe reads no more, not even data that has already arrived,
// as TSocket does.
static void checkNotInterrupted(HANDLE interrupt_event) {
  if (isSignalled(interrupt_event)) {
    throw TTransportException(TTransportException::INTERRUPTED, "TPipe: interrupted");
  }
}

// Throws for an overlapped operation that did not succeed.  Once the pipe has
// been cancelled or interrupted, that is an interruption rather than a failure.
static void throwOverlappedFailure(HANDLE cancel_event, HANDLE interrupt_event) {
  DWORD lastError = ::GetLastError();
  if (isSignalled(cancel_event) || isSignalled(interrupt_event)) {
    throw TTransportException(TTransportException::INTERRUPTED, "TPipe: interrupted");
  }
  TOutput::instance().perror("TPipe ::GetOverlappedResult errored GLE=", lastError);
  throw TTransportException(TTransportException::UNKNOWN, "TPipe: GetOverlappedResult failed");
}

void TWaitableNamedPipeImpl::beginAsyncRead(uint8_t* buf, uint32_t len) {
  begin_unread_idx_ = end_unread_idx_ = 0;
  read_pending_ = false;
  readOverlap_.reset(buf, len, ready_event_.h);
  thread_->addWorkItem(&readOverlap_);
  if (readOverlap_.success == FALSE && readOverlap_.last_error != ERROR_IO_PENDING) {
    // No read has started, so the system will not signal the event.  Signal it
    // here, so that whoever waits on it calls read() and learns of the failure.
    ::SetEvent(ready_event_.h);
    TOutput::instance().perror("TPipe ::ReadFile errored GLE=", readOverlap_.last_error);
    throw TTransportException(TTransportException::UNKNOWN, "TPipe: ReadFile failed");
  }
  read_pending_ = true;
}

uint32_t TWaitableNamedPipeImpl::endAsyncRead() {
  DWORD bytes = 0;
  BOOL done = waitForOverlappedResult(readOverlap_.h,
                                      &readOverlap_.overlap,
                                      cancel_event_.h,
                                      interruptListener(),
                                      &bytes);
  // either way, the system is done with the read
  read_pending_ = false;
  if (!done) {
    throwOverlappedFailure(cancel_event_.h, interruptListener());
  }
  return bytes;
}

uint32_t TWaitableNamedPipeImpl::read(uint8_t* buf, uint32_t len) {
  checkNotInterrupted(interruptListener());
  if (begin_unread_idx_ == end_unread_idx_) {
    if (!read_pending_) {
      // no read is under way: the last one failed, or the next one could not
      // be started (see below), and waiting would never end
      throw TTransportException(TTransportException::UNKNOWN, "TPipe: ReadFile failed");
    }
    end_unread_idx_ = endAsyncRead();
    // the interrupt may have come while we waited, together with the data
    checkNotInterrupted(interruptListener());
  }

  uint32_t __idxsize = end_unread_idx_ - begin_unread_idx_;
  uint32_t bytes_to_copy = (len < __idxsize) ? len : __idxsize;
  memcpy(buf, &buffer_[begin_unread_idx_], bytes_to_copy);
  begin_unread_idx_ += bytes_to_copy;
  if (begin_unread_idx_ != end_unread_idx_) {
    assert(len == bytes_to_copy);
    // we were able to fulfill the read with just the bytes in our
    // buffer, and we still have buffer left
    return bytes_to_copy;
  }
  uint32_t bytes_copied = bytes_to_copy;

  // all of the requested data has been read.  Kick off an async read for the next round.
  try {
    beginAsyncRead(&buffer_[0], static_cast<uint32_t>(buffer_.size()));
  } catch (const TTransportException&) {
    // The data copied above is the caller's, e.g. the last request of a client
    // that has closed the pipe since.  The next call reports the failure.
    if (bytes_copied == 0) {
      throw;
    }
  }

  return bytes_copied;
}

void pseudo_sync_write(HANDLE pipe,
                       HANDLE event,
                       HANDLE cancel_event,
                       HANDLE interrupt_event,
                       const uint8_t* buf,
                       uint32_t len) {
  OVERLAPPED tempOverlap;
  memset(&tempOverlap, 0, sizeof(tempOverlap));
  tempOverlap.hEvent = event;

  uint32_t written = 0;
  while (written < len) {
    BOOL result = ::WriteFile(pipe, buf + written, len - written, nullptr, &tempOverlap);

    if (result == FALSE && ::GetLastError() != ERROR_IO_PENDING) {
      TOutput::instance().perror("TPipe ::WriteFile errored GLE=", ::GetLastError());
      throw TTransportException(TTransportException::UNKNOWN, "TPipe: write failed");
    }

    DWORD bytes = 0;
    if (!waitForOverlappedResult(pipe, &tempOverlap, cancel_event, interrupt_event, &bytes)) {
      throwOverlappedFailure(cancel_event, interrupt_event);
    }
    written += bytes;
  }
}

uint32_t pseudo_sync_read(HANDLE pipe,
                          HANDLE event,
                          HANDLE cancel_event,
                          HANDLE interrupt_event,
                          uint8_t* buf,
                          uint32_t len) {
  checkNotInterrupted(interrupt_event);

  OVERLAPPED tempOverlap;
  memset(&tempOverlap, 0, sizeof(tempOverlap));
  tempOverlap.hEvent = event;

  BOOL result = ::ReadFile(pipe, buf, len, nullptr, &tempOverlap);

  if (result == FALSE && ::GetLastError() != ERROR_IO_PENDING) {
    TOutput::instance().perror("TPipe ::ReadFile errored GLE=", ::GetLastError());
    throw TTransportException(TTransportException::UNKNOWN, "TPipe: read failed");
  }

  DWORD bytes = 0;
  if (!waitForOverlappedResult(pipe, &tempOverlap, cancel_event, interrupt_event, &bytes)) {
    throwOverlappedFailure(cancel_event, interrupt_event);
  }
  // the interrupt may have come while we waited, together with the data
  checkNotInterrupted(interrupt_event);
  return bytes;
}

//---- Constructors ----
TPipe::TPipe(TAutoHandle &Pipe, std::shared_ptr<TConfiguration> config)
  : impl_(new TWaitableNamedPipeImpl(Pipe)), TimeoutSeconds_(3),
  isAnonymous_(false), TVirtualTransport(config) {
}

TPipe::TPipe(TAutoHandle& Pipe,
             std::shared_ptr<TManualResetEvent> interruptListener,
             std::shared_ptr<TConfiguration> config)
  : TVirtualTransport(config),
    impl_(new TWaitableNamedPipeImpl(Pipe, interruptListener)),
    TimeoutSeconds_(3),
    isAnonymous_(false) {}

TPipe::TPipe(HANDLE Pipe, std::shared_ptr<TConfiguration> config)
  : TimeoutSeconds_(3), isAnonymous_(false), TVirtualTransport(config)
{
  TAutoHandle pipeHandle(Pipe);
  impl_.reset(new TWaitableNamedPipeImpl(pipeHandle));
}

TPipe::TPipe(const char* pipename, std::shared_ptr<TConfiguration> config) : TimeoutSeconds_(3),
  isAnonymous_(false), TVirtualTransport(config) {
  setPipename(pipename);
}

TPipe::TPipe(const std::string& pipename, std::shared_ptr<TConfiguration> config) : TimeoutSeconds_(3),
  isAnonymous_(false), TVirtualTransport(config) {
  setPipename(pipename);
}

TPipe::TPipe(HANDLE PipeRd, HANDLE PipeWrt, std::shared_ptr<TConfiguration> config)
  : impl_(new TAnonPipeImpl(PipeRd, PipeWrt)), TimeoutSeconds_(3), isAnonymous_(true),
    TVirtualTransport(config) {
}

TPipe::TPipe(std::shared_ptr<TConfiguration> config) : TimeoutSeconds_(3), isAnonymous_(false),
                                                       TVirtualTransport(config) {
}

TPipe::~TPipe() {
}

//---------------------------------------------------------
// Transport callbacks
//---------------------------------------------------------
std::shared_ptr<TPipeImpl> TPipe::getImpl() const {
  TAutoCrit lock(impl_protect_);
  return impl_;
}

std::shared_ptr<TPipeImpl> TPipe::exchangeImpl(std::shared_ptr<TPipeImpl> impl) {
  TAutoCrit lock(impl_protect_);
  impl_.swap(impl);
  return impl;
}

bool TPipe::isOpen() const {
  return getImpl() != nullptr;
}

bool TPipe::peek() {
  return isOpen();
}

void TPipe::open() {
  if (isOpen())
    return;

  TAutoHandle hPipe;
  do {
    // FILE_FLAG_OVERLAPPED: async mode, so we can do reads at the same time as writes.
    // SECURITY_SQOS_PRESENT | SECURITY_IDENTIFICATION: the server may learn who the client is,
    // but cannot use ImpersonateNamedPipeClient() to act with the client's rights (THRIFT-5388).
    // Without SQOS flags the server gets full impersonation of the client.
    DWORD flags = FILE_FLAG_OVERLAPPED | SECURITY_SQOS_PRESENT | SECURITY_IDENTIFICATION;
    hPipe.reset(CreateFileA(pipename_.c_str(),
                            GENERIC_READ | GENERIC_WRITE,
                            0,             // no sharing
                            nullptr,          // default security attributes
                            OPEN_EXISTING, // opens existing pipe
                            flags,
                            nullptr)); // no template file

    if (hPipe.h != INVALID_HANDLE_VALUE)
      break; // success!

    if (::GetLastError() != ERROR_PIPE_BUSY) {
      TOutput::instance().perror("TPipe::open ::CreateFile errored GLE=", ::GetLastError());
      throw TTransportException(TTransportException::NOT_OPEN, "Unable to open pipe");
    }
  } while (::WaitNamedPipeA(pipename_.c_str(), TimeoutSeconds_ * 1000));

  if (hPipe.h == INVALID_HANDLE_VALUE) {
    TOutput::instance().perror("TPipe::open ::CreateFile errored GLE=", ::GetLastError());
    throw TTransportException(TTransportException::NOT_OPEN, "Unable to open pipe");
  }

  exchangeImpl(std::make_shared<TNamedPipeImpl>(hPipe));
}

void TPipe::close() {
  // Detach the implementation first, so that a concurrent read() or write()
  // that already took a reference keeps it alive, then cancel it, so that
  // such a call stops waiting for the peer.  The handles close with the last
  // reference, which for an anonymous pipe can be a call that cancel() does
  // not end.
  auto oldImpl = exchangeImpl(nullptr);
  if (oldImpl)
    oldImpl->cancel();
}

uint32_t TPipe::read(uint8_t* buf, uint32_t len) {
  checkReadBytesAvailable(len);
  auto myImpl = getImpl();
  if (!myImpl)
    throw TTransportException(TTransportException::NOT_OPEN, "Called read on non-open pipe");
  return myImpl->read(buf, len);
}

uint32_t pipe_read(HANDLE pipe, uint8_t* buf, uint32_t len) {
  DWORD cbRead;
  int fSuccess = ReadFile(pipe,    // pipe handle
                          buf,     // buffer to receive reply
                          len,     // size of buffer
                          &cbRead, // number of bytes read
                          nullptr);   // not overlapped

  if (!fSuccess && GetLastError() != ERROR_MORE_DATA)
    return 0; // No more data, possibly because client disconnected.

  return cbRead;
}

void TPipe::write(const uint8_t* buf, uint32_t len) {
  auto myImpl = getImpl();
  if (!myImpl)
    throw TTransportException(TTransportException::NOT_OPEN, "Called write on non-open pipe");
  myImpl->write(buf, len);
}

void pipe_write(HANDLE pipe, const uint8_t* buf, uint32_t len) {
  DWORD cbWritten;
  int fSuccess = WriteFile(pipe,       // pipe handle
                           buf,        // message
                           len,        // message length
                           &cbWritten, // bytes written
                           nullptr);      // not overlapped

  if (!fSuccess)
    throw TTransportException(TTransportException::NOT_OPEN, "Write to pipe failed");
}

//---------------------------------------------------------
// Accessors
//---------------------------------------------------------

std::string TPipe::getPipename() {
  return pipename_;
}

void TPipe::setPipename(const std::string& pipename) {
  if (pipename.find("\\\\") == std::string::npos)
    pipename_ = "\\\\.\\pipe\\" + pipename;
  else
    pipename_ = pipename;
}

HANDLE TPipe::getPipeHandle() {
  if (auto myImpl = getImpl())
    return myImpl->getPipeHandle();
  return INVALID_HANDLE_VALUE;
}

void TPipe::setPipeHandle(HANDLE pipehandle) {
  if (isAnonymous_)
    getImpl()->setPipeHandle(pipehandle);
  else
  {
    TAutoHandle pipe(pipehandle);
    // the implementation this replaces goes away as in close()
    auto oldImpl = exchangeImpl(std::make_shared<TNamedPipeImpl>(pipe));
    if (oldImpl)
      oldImpl->cancel();
  }
}

HANDLE TPipe::getWrtPipeHandle() {
  if (auto myImpl = getImpl())
    return myImpl->getWrtPipeHandle();
  return INVALID_HANDLE_VALUE;
}

void TPipe::setWrtPipeHandle(HANDLE pipehandle) {
  if (auto myImpl = getImpl())
    myImpl->setWrtPipeHandle(pipehandle);
}

HANDLE TPipe::getNativeWaitHandle() {
  if (auto myImpl = getImpl())
    return myImpl->getNativeWaitHandle();
  return INVALID_HANDLE_VALUE;
}

long TPipe::getConnTimeout() {
  return TimeoutSeconds_;
}

void TPipe::setConnTimeout(long seconds) {
  TimeoutSeconds_ = seconds;
}

#endif //_WIN32
}
}
} // apache::thrift::transport
