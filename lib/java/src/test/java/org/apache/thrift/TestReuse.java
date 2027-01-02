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

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertSame;

import java.util.Arrays;
import java.util.Collections;
import java.util.HashMap;
import java.util.HashSet;
import java.util.Map;
import java.util.Set;
import org.apache.thrift.protocol.TBinaryProtocol;
import org.apache.thrift.protocol.TProtocolFactory;
import org.apache.thrift.protocol.TTupleProtocol;
import org.junit.jupiter.api.Test;
import thrift.test.Reuse;
import thrift.test.ReuseInner;
import thrift.test.ReuseUnion;
import thrift.test.ReuseUnionHolder;

// Tests reusing objects for deserialization.
//
public class TestReuse extends TestStruct {

  @Test
  public void testReuseObject() throws Exception {
    TSerializer binarySerializer = new TSerializer(new TBinaryProtocol.Factory());
    TDeserializer binaryDeserializer = new TDeserializer(new TBinaryProtocol.Factory());

    Reuse ru1 = new Reuse();
    HashSet<String> hs1 = new HashSet<>();
    byte[] serBytes;
    String st1 = "string1";
    String st2 = "string2";

    ru1.setVal1(11);
    ru1.setVal2(hs1);
    ru1.addToVal2(st1);

    serBytes = binarySerializer.serialize(ru1);

    // update hash set after serialization
    hs1.add(st2);

    binaryDeserializer.deserialize(ru1, serBytes);

    assertSame(hs1, ru1.getVal2());
    assertEquals(2, hs1.size());
  }

  // THRIFT-5141: reading a union with reuse_objects must compile and round-trip, in both the
  // standard and the tuple scheme.
  @Test
  public void testUnionRoundTrip() throws Exception {
    for (TProtocolFactory factory :
        Arrays.asList(new TBinaryProtocol.Factory(), new TTupleProtocol.Factory())) {
      TSerializer serializer = new TSerializer(factory);
      TDeserializer deserializer = new TDeserializer(factory);

      Map<String, Set<Integer>> index = new HashMap<>();
      index.put("a", new HashSet<>(Arrays.asList(1, 2)));

      ReuseUnionHolder holder = new ReuseUnionHolder();
      holder.setChoice(ReuseUnion.inner(new ReuseInner(7)));
      holder.setChoices(
          Arrays.asList(
              ReuseUnion.inners(Collections.singletonList(new ReuseInner(1))),
              ReuseUnion.index(index),
              ReuseUnion.number(42)));
      Map<String, ReuseUnion> byName = new HashMap<>();
      byName.put("n", ReuseUnion.number(5));
      holder.setByName(byName);

      ReuseUnionHolder copy = new ReuseUnionHolder();
      deserializer.deserialize(copy, serializer.serialize(holder));

      assertEquals(holder, copy);
    }
  }
}
