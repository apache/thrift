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

import static org.junit.jupiter.api.Assertions.assertArrayEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;

import java.util.Collections;
import java.util.stream.Stream;
import org.apache.thrift.protocol.TBinaryProtocol;
import org.apache.thrift.protocol.TCompactProtocol;
import org.apache.thrift.protocol.TJSONProtocol;
import org.apache.thrift.protocol.TProtocolException;
import org.apache.thrift.protocol.TProtocolFactory;
import org.apache.thrift.protocol.TSimpleJSONProtocol;
import org.apache.thrift.protocol.TTupleProtocol;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.Arguments;
import org.junit.jupiter.params.provider.MethodSource;
import thrift.test.ListTypeVersioningV2;
import thrift.test.StructWithAUnion;
import thrift.test.TestUnion;

public class TestTSerializer {

  private static Stream<Arguments> failedWrites() {
    return Stream.of(
            new TBinaryProtocol.Factory(),
            new TCompactProtocol.Factory(),
            new TJSONProtocol.Factory(),
            new TSimpleJSONProtocol.Factory(),
            new TTupleProtocol.Factory())
        .flatMap(
            factory ->
                Stream.of(
                    // The union has no value, which shows only after the fields around it have been
                    // started.
                    Arguments.of(
                        factory, new StructWithAUnion(new TestUnion()), TProtocolException.class),
                    // A null element fails inside a list, and not with a TException.
                    Arguments.of(
                        factory,
                        new ListTypeVersioningV2().setStrings(Collections.singletonList(null)),
                        NullPointerException.class)));
  }

  /** Tests that a write that fails half way does not affect the next outputs. */
  @ParameterizedTest
  @MethodSource("failedWrites")
  public void testSerializeAfterFailedWrite(
      TProtocolFactory factory, TBase<?, ?> invalid, Class<? extends Exception> failure)
      throws Exception {
    TSerializer serializer = new TSerializer(factory);
    assertThrows(failure, () -> serializer.serialize(invalid));

    StructWithAUnion valid = new StructWithAUnion(TestUnion.i32_field(1));
    byte[] expected = new TSerializer(factory).serialize(valid);
    // Twice: what a failed write leaves behind need not show on the first reuse.
    assertArrayEquals(expected, serializer.serialize(valid));
    assertArrayEquals(expected, serializer.serialize(valid));
  }
}
