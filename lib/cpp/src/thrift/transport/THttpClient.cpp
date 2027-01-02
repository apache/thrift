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

#include <algorithm>
#include <cstdlib>
#include <limits>
#include <sstream>
#include <set>
#include <stdexcept>
#include <string>

#include <thrift/config.h>
#include <thrift/transport/THttpClient.h>
#include <thrift/transport/TSocket.h>

using std::string;

namespace apache {
namespace thrift {
namespace transport {

namespace {

// HTTP header names are ASCII; folding through std::tolower() would follow the
// C locale, where tolower('I') is not 'i' in a Turkish locale.
char asciiLower(char c) {
  return (c >= 'A' && c <= 'Z') ? static_cast<char>(c - 'A' + 'a') : c;
}

bool iequals(const string& a, const string& b) {
  return a.size() == b.size() && std::equal(a.begin(), a.end(), b.begin(), [](char x, char y) {
           return asciiLower(x) == asciiLower(y);
         });
}

bool iends_with(const string& s, const string& suffix) {
  return s.size() >= suffix.size() && iequals(s.substr(s.size() - suffix.size()), suffix);
}

string trim(const string& s) {
  const char* const whitespace = " \t\n\v\f\r";
  const string::size_type first = s.find_first_not_of(whitespace);
  if (first == string::npos) {
    return string();
  }
  return s.substr(first, s.find_last_not_of(whitespace) - first + 1);
}

} // namespace

THttpClient::THttpClient(std::shared_ptr<TTransport> transport,
                         std::string host,
                         std::string path,
                         std::shared_ptr<TConfiguration> config)
  : THttpTransport(transport, config),
    host_(host),
    path_(path),
    onewayResponsePending_(false),
    closeAfterResponse_(false) {}

THttpClient::THttpClient(string host, int port, string path, std::shared_ptr<TConfiguration> config)
  : THttpTransport(std::shared_ptr<TTransport>(new TSocket(host, port)), config),
    host_(host),
    path_(path),
    onewayResponsePending_(false),
    closeAfterResponse_(false) {}

THttpClient::~THttpClient() = default;

void THttpClient::close() {
  onewayResponsePending_ = false;
  closeAfterResponse_ = false;
  readBuffer_.resetBuffer();
  readHeaders_ = true;
  chunked_ = false;
  chunkedDone_ = false;
  chunkSize_ = 0;
  contentLength_ = 0;
  httpPos_ = 0;
  httpBufLen_ = 0;
  httpBuf_[0] = '\0';
  THttpTransport::close();
}

void THttpClient::parseHeader(char* header) {
  char* colon = strchr(header, ':');
  if (colon == nullptr) {
    return;
  }
  char* value = colon + 1;

  const string name(header, colon);
  if (iequals(name, "Transfer-Encoding")) {
    if (iends_with(value, "chunked")) {
      chunked_ = true;
    }
  } else if (iequals(name, "Content-Length")) {
    chunked_ = false;
    contentLength_ = parseContentLength(value);
  } else if (iequals(name, "Connection")) {
    const string options(value);
    string::size_type start = 0;
    for (;;) {
      const string::size_type comma = options.find(',', start);
      if (iequals(trim(options.substr(start, comma - start)), "close")) {
        closeAfterResponse_ = true;
        break;
      }
      if (comma == string::npos) {
        break;
      }
      start = comma + 1;
    }
  }
}

bool THttpClient::parseStatusLine(char* status) {
  closeAfterResponse_ = false;
  char* http = status;

  char* code = strchr(http, ' ');
  if (code == nullptr) {
    throw TTransportException(string("Bad Status: ") + status);
  }

  *code = '\0';
  while (*(code++) == ' ') {
  };

  char* msg = strchr(code, ' ');
  if (msg == nullptr) {
    throw TTransportException(string("Bad Status: ") + status);
  }
  *msg = '\0';

  if (strcmp(code, "200") == 0) {
    // HTTP 200 = OK, we got the response
    return true;
  } else if (strcmp(code, "100") == 0) {
    // HTTP 100 = continue, just keep reading
    return false;
  } else {
    throw TTransportException(string("Bad Status: ") + status);
  }
}

void THttpClient::flush() {
  resetConsumedMessageSize();

  uint8_t* buf;
  uint32_t len;
  writeBuffer_.getBuffer(&buf, &len);
  if (len == 0) {
    return;
  }

  if (onewayResponsePending_) {
    if (transport_->isOpen()) {
      drainPendingOnewayResponse();
    } else {
      onewayResponsePending_ = false;
    }
  }

  if (closeAfterResponse_) {
    close();
  }

  if (!transport_->isOpen()) {
    transport_->open();
  }

  // Construct the HTTP header
  std::ostringstream h;
  h << "POST " << path_ << " HTTP/1.1" << CRLF << "Host: " << host_ << CRLF
    << "Content-Type: application/x-thrift" << CRLF << "Content-Length: " << len << CRLF
    << "Accept: application/x-thrift" << CRLF << "User-Agent: Thrift/" << PACKAGE_VERSION
    << " (C++/THttpClient)" << CRLF;
  for (const auto& kv : customHeaders_) {
    h << kv.first << ": " << kv.second << CRLF;
  }
  h << CRLF;
  string header = h.str();

  if (header.size() > (std::numeric_limits<uint32_t>::max)())
    throw TTransportException("Header too big");
  // Write the header, then the data, then flush
  transport_->write((const uint8_t*)header.c_str(), static_cast<uint32_t>(header.size()));
  transport_->write(buf, len);
  transport_->flush();

  // Reset the buffer and header variables
  writeBuffer_.resetBuffer();
  readHeaders_ = true;
}

void THttpClient::onewayComplete() {
  onewayResponsePending_ = true;
}

void THttpClient::drainPendingOnewayResponse() {
  readBuffer_.resetBuffer();

  if (readHeaders_) {
    readHeaders();
  }

  if (chunked_) {
    while (!chunkedDone_) {
      char* line = readLine();
      uint32_t chunkSize = parseChunkSize(line);
      if (chunkSize == 0) {
        readChunkedFooters();
        break;
      }

      discardResponseBody(chunkSize);
      readLine();
    }
  } else {
    discardResponseBody(contentLength_);
  }

  readHeaders_ = true;
  onewayResponsePending_ = false;
}

void THttpClient::discardResponseBody(uint32_t size) {
  uint32_t remaining = size;
  while (remaining > 0) {
    uint32_t avail = httpBufLen_ - httpPos_;
    if (avail == 0) {
      httpPos_ = 0;
      httpBufLen_ = 0;
      refill();
      avail = httpBufLen_;
    }

    uint32_t give = (std::min)(remaining, avail);
    httpPos_ += give;
    remaining -= give;
  }
}

void THttpClient::setPath(std::string path) {
  path_ = path;
}

namespace {
// ASCII-only so the result does not depend on the C locale.
string validateCustomHeader(string name, const string& value) {
  if (name.empty()) {
    throw std::invalid_argument("HTTP header name must not be empty");
  }
  for (char c : name) {
    // RFC 9110 token: visible ASCII except delimiters; CR, LF, space and ':' are all excluded.
    if (c <= ' ' || c >= 0x7f || string("\"(),/:;<=>?@[\\]{}").find(c) != string::npos) {
      throw std::invalid_argument("invalid character in HTTP header name");
    }
  }
  for (unsigned char c : value) {
    if ((c < ' ' && c != '\t') || c == 0x7f) {
      throw std::invalid_argument("invalid character in HTTP header value");
    }
  }
  std::transform(name.begin(), name.end(), name.begin(), asciiLower);
  if (name == "host" || name == "content-type" || name == "content-length" || name == "accept"
      || name == "user-agent" || name == "transfer-encoding") {
    throw std::invalid_argument("HTTP header reserved by THttpClient: " + name);
  }
  return name;
}
} // namespace

void THttpClient::setCustomHeader(const std::string& name, const std::string& value) {
  validateCustomHeader(name, value);
  for (auto& kv : customHeaders_) {
    if (iequals(kv.first, name)) {
      kv.second = value;
      return;
    }
  }
  customHeaders_[name] = value;
}

void THttpClient::setCustomHeaders(const std::map<std::string, std::string>& headers) {
  std::set<string> names;
  for (const auto& kv : headers) {
    if (!names.insert(validateCustomHeader(kv.first, kv.second)).second) {
      throw std::invalid_argument("duplicate HTTP header: " + kv.first);
    }
  }
  customHeaders_ = headers;
}
}
}
} // apache::thrift::transport
