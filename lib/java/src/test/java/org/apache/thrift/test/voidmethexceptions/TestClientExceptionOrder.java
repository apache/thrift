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

package org.apache.thrift.test.voidmethexceptions;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;

import org.apache.thrift.protocol.TBinaryProtocol;
import org.apache.thrift.protocol.TMessage;
import org.apache.thrift.protocol.TMessageType;
import org.apache.thrift.protocol.TProtocol;
import org.apache.thrift.transport.TMemoryBuffer;
import org.junit.jupiter.api.Test;
import thrift.test.voidmethexceptions.TAppService01;
import thrift.test.voidmethexceptions.TExampleException;

/**
 * THRIFT-6502: a generated client checks the declared exceptions of a reply before its success
 * field, so a server that fills in both (a primitive success defaults to 0 on servers built without
 * THRIFT-1474) raises.
 */
public class TestClientExceptionOrder {

  private static TAppService01.Client clientReplying(
      TAppService01.returnString_result result, String method) throws Exception {
    TMemoryBuffer buffer = new TMemoryBuffer(128);
    TProtocol out = new TBinaryProtocol(buffer);
    out.writeMessageBegin(new TMessage(method, TMessageType.REPLY, 0));
    result.write(out);
    out.writeMessageEnd();
    return new TAppService01.Client(new TBinaryProtocol(buffer));
  }

  @Test
  public void exceptionWinsOverSuccess() throws Exception {
    TAppService01.returnString_result result = new TAppService01.returnString_result();
    result.setSuccess("ignored");
    result.setError(new TExampleException("boom"));
    TAppService01.Client client = clientReplying(result, "returnString");
    TExampleException thrown = assertThrows(TExampleException.class, client::recv_returnString);
    assertEquals("boom", thrown.getMessage());
  }

  @Test
  public void successIsReturnedWhenNoExceptionIsSet() throws Exception {
    TAppService01.returnString_result result = new TAppService01.returnString_result();
    result.setSuccess("ok");
    assertEquals("ok", clientReplying(result, "returnString").recv_returnString());
  }
}
