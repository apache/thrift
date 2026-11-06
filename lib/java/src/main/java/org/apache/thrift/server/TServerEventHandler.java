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

package org.apache.thrift.server;

import org.apache.thrift.protocol.TProtocol;
import org.apache.thrift.transport.TTransport;

/**
 * Interface that can handle events from the server core. To use this you should subclass it and
 * implement the methods that you care about. Your subclass can also store local data that you may
 * care about, such as additional "arguments" to these methods (stored in the object instance's
 * state).
 *
 * <p>TODO: It seems this is a custom code entry point created for some resource management purpose
 * in hive. But when looking into hive code, we see that the arguments of TProtocol and TTransport
 * are never used. We probably should remove these arguments from all the methods.
 */
public interface TServerEventHandler {

  /** Called before the server begins. */
  void preServe();

  /** Called when a new client has connected and is about to being processing. */
  ServerContext createContext(TProtocol input, TProtocol output);

  /** Called when a client has finished request-handling to delete server context. */
  void deleteContext(ServerContext serverContext, TProtocol input, TProtocol output);

  /** Called when a client is about to call the processor. */
  void processContext(
      ServerContext serverContext, TTransport inputTransport, TTransport outputTransport);

  /**
   * Called after the processor has handled a request without throwing. That includes a request
   * whose reply carries an exception. If this method throws, the server logs it and the client
   * still gets the reply. Not called for asynchronous processors, because the request may still be
   * in flight when the processor returns.
   */
  default void postProcess(
      ServerContext serverContext, TTransport inputTransport, TTransport outputTransport) {}

  /**
   * Called when the processor throws after {@link #processContext}. An exception that the processor
   * turns into a reply is not reported here, and neither is one that an asynchronous method passes
   * to its callback. If this method throws, the server logs it.
   *
   * <p>{@link TSimpleServer} and {@link TThreadPoolServer} call the processor before a request has
   * arrived. They do not report a {@code TTransportException} of type {@code END_OF_FILE}, because
   * a client that disconnects causes one, so an {@code END_OF_FILE} from a call that the service
   * itself makes is not reported either. A read timeout on an idle connection is reported.
   */
  default void errorProcess(
      ServerContext serverContext,
      TTransport inputTransport,
      TTransport outputTransport,
      Throwable error) {}
}
