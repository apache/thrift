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

#ifndef _THRIFT_TRANSPORT_THTTPCLIENT_H_
#define _THRIFT_TRANSPORT_THTTPCLIENT_H_ 1

#include <map>
#include <string>
#include <thrift/transport/THttpTransport.h>

namespace apache {
namespace thrift {
namespace transport {

/**
 * @brief Client transport using HTTP. The path is an optional field that is
 * not required by Thrift HTTP server or client. It can be used i.e. with HTTP
 * redirection, load balancing or forwarding on the server.
 */
class THttpClient : public THttpTransport {
public:
  /**
   * @brief Constructor that wraps an existing transport, but also sets the
   * host and path. The host and path are not used for the connection but are
   * set in the HTTP header of the transport.
   */
  THttpClient(std::shared_ptr<TTransport> transport,
              std::string host = "localhost",
              std::string path = "/service",
              std::shared_ptr<TConfiguration> config = nullptr);

  /**
   * @brief Constructor that will create a new socket transport using the host
   * and port.
   */
  THttpClient(std::string host, int port, 
              std::string path = "",
              std::shared_ptr<TConfiguration> config = nullptr);

  ~THttpClient() override;

  void close() override;

  void flush() override;

  void onewayComplete() override;

  void setPath(std::string path);

  /**
   * @brief Adds a header sent with every request, after the built-in ones.
   * Nothing extra is sent unless this is called. Setting a name again replaces
   * its value. Names are case-insensitive.
   *
   * @throws std::invalid_argument for an invalid name, a control character
   * other than tab in a value, or a reserved header. The client sets Host,
   * Content-Type, Content-Length, Accept and User-Agent and does not support
   * Transfer-Encoding.
   */
  void setCustomHeader(const std::string& name, const std::string& value);

  /**
   * @brief Replaces all custom headers. Rejects duplicate names and validates
   * each header like setCustomHeader(). If validation fails,
   * the previous headers are kept.
   */
  void setCustomHeaders(const std::map<std::string, std::string>& headers);

protected:
  std::string host_;
  std::string path_;
  bool onewayResponsePending_;
  bool closeAfterResponse_;
  std::map<std::string, std::string> customHeaders_;

  void parseHeader(char* header) override;
  bool parseStatusLine(char* status) override;

  void drainPendingOnewayResponse();
  void discardResponseBody(uint32_t size);
};
}
}
} // apache::thrift::transport

#endif // #ifndef _THRIFT_TRANSPORT_THTTPCLIENT_H_
