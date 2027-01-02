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

package org.apache.thrift.scheme;

import static org.junit.jupiter.api.Assertions.assertSame;

import java.lang.reflect.Field;
import org.junit.jupiter.api.Test;
import thrift.test.Bonk;

// The generated schemes are stateless, so each factory should hand out one shared instance.
public class TestSchemeFactoryReuse {
  private static SchemeFactory factory(String fieldName) throws Exception {
    Field field = Bonk.class.getDeclaredField(fieldName);
    field.setAccessible(true);
    return (SchemeFactory) field.get(null);
  }

  @Test
  public void testStandardSchemeIsShared() throws Exception {
    SchemeFactory factory = factory("STANDARD_SCHEME_FACTORY");
    assertSame(factory.getScheme(), factory.getScheme());
  }

  @Test
  public void testTupleSchemeIsShared() throws Exception {
    SchemeFactory factory = factory("TUPLE_SCHEME_FACTORY");
    assertSame(factory.getScheme(), factory.getScheme());
  }
}
