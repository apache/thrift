/*
 * Licensed to the Apache Software Foundation (ASF) under one
 * or more contributor license agreements.  See the NOTICE file
 * distributed with this work for additional information
 * regarding copyright ownership.  The ASF licenses this file
 * to you under the Apache License, Version 2.0 (the
 * "License"); you may not use this file except in compliance
 * with the License.  You may obtain a copy of the License at
 *
 *   http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing,
 * software distributed under the License is distributed on an
 * "AS IS" BASIS, WITHOUT WARRANTIES OR CONDITIONS OF ANY
 * KIND, either express or implied.  See the License for the
 * specific language governing permissions and limitations
 * under the License.
 */


import java.util.Hashtable;
import org.apache.thrift.TDeserializer;
import org.apache.thrift.TException;
import org.apache.thrift.protocol.TBinaryProtocol;
import org.apache.thrift.protocol.TField;
import org.apache.thrift.protocol.TMap;
import org.apache.thrift.protocol.TProtocol;
import org.apache.thrift.protocol.TStruct;
import org.apache.thrift.protocol.TType;
import org.apache.thrift.transport.TMemoryBuffer;

/**
 * equals() and hashCode() of generated structs, and the maps the generated reader fills with them
 * (HashCode.thrift). The message for the reader is written field by field, so that it can hold keys the
 * generated maps would fold together.
 */
public class TestStructHashCode {
  private static int checks = 0;
  private static int failures = 0;

  private static void check(boolean ok, String msg) {
    checks++;
    if (ok) {
      System.out.println("  pass: " + msg);
    } else {
      failures++;
      System.out.println("  FAIL: " + msg);
    }
  }

  private static HashPoint point(double x) {
    HashPoint p = new HashPoint();
    p.setX(x);
    return p;
  }

  private static HashBlob blob(byte[] data, int id) {
    HashBlob b = new HashBlob();
    b.setData(data);
    b.setId(id);
    return b;
  }

  private static void equalsAndHashCode() {
    System.out.println("equals() and hashCode():");
    check(point(1.5).equals(point(1.5)), "equal points are equal");
    check(point(1.5).hashCode() == point(1.5).hashCode(), "equal points hash alike");
    check(point(1.5).hashCode() != point(2.5).hashCode(), "different points hash differently");
    double otherNan = Double.longBitsToDouble(0x7ff8000000000001L);
    check(point(Double.NaN).equals(point(otherNan)), "NaN fields are equal, whatever their bits");
    check(point(Double.NaN).hashCode() == point(otherNan).hashCode(), "NaN fields hash alike");
    check(!point(0.0).equals(point(-0.0)), "0.0 and -0.0 differ, as their hash codes do");
    try {
      check(blob(new byte[] {1, 2, 3}, 7).equals(blob(new byte[] {1, 2, 3}, 7)), "equal binary fields are equal");
      check(!blob(new byte[] {1, 2, 3}, 7).equals(blob(new byte[] {1, 2, 4}, 7)), "different binary fields differ");
      check(blob(new byte[] {1, 2, 3}, 7).hashCode() == blob(new byte[] {1, 2, 3}, 7).hashCode(),
          "equal binary fields hash alike");
    } catch (StackOverflowError e) {
      check(false, "binary fields of the same length compare without a StackOverflowError");
    }
  }

  private static void readerFillsMaps() throws TException {
    System.out.println("reader:");
    int n = 2000;
    TMemoryBuffer buffer = new TMemoryBuffer(64);
    TProtocol out = new TBinaryProtocol(buffer);
    out.writeStructBegin(new TStruct("HashHolder"));
    out.writeFieldBegin(new TField("weights", TType.MAP, (short) 1));
    out.writeMapBegin(new TMap(TType.STRUCT, TType.I32, n + 1));
    for (int i = 0; i < n; i++) {
      point(i + 0.5).write(out);
      out.writeI32(i);
    }
    point(0.5).write(out); // a repeat of the first key, read last
    out.writeI32(n);
    out.writeMapEnd();
    out.writeFieldEnd();
    out.writeFieldBegin(new TField("blobs", TType.MAP, (short) 2));
    out.writeMapBegin(new TMap(TType.STRUCT, TType.I32, 3));
    blob(new byte[] {1, 2, 3}, 7).write(out);
    out.writeI32(1);
    blob(new byte[] {1, 2, 3}, 7).write(out);
    out.writeI32(2);
    blob(new byte[] {1, 2, 4}, 7).write(out);
    out.writeI32(3);
    out.writeMapEnd();
    out.writeFieldEnd();
    out.writeFieldStop();
    out.writeStructEnd();

    byte[] bytes = new byte[buffer.length()];
    buffer.read(bytes, 0, bytes.length);
    HashHolder holder = new HashHolder();
    try {
      new TDeserializer(new TBinaryProtocol.Factory()).deserialize(holder, bytes);
    } catch (StackOverflowError e) {
      check(false, "the reader fills the maps without a StackOverflowError");
      return;
    }
    Hashtable weights = holder.getWeights();
    check(weights.size() == n, "a map keeps one entry per key (" + weights.size() + " of " + (n + 1) + " read)");
    check(((Integer) weights.get(point(0.5))).intValue() == n, "the key read last keeps its value");
    check(((Integer) weights.get(point(n - 0.5))).intValue() == n - 1, "a key read is found again");
    Hashtable blobs = holder.getBlobs();
    check(blobs.size() == 2, "binary keys of the same length are told apart (" + blobs.size() + " of 3)");
    check(((Integer) blobs.get(blob(new byte[] {1, 2, 3}, 7))).intValue() == 2, "a binary key read is found again");
  }

  public static void main(String[] args) throws Exception {
    equalsAndHashCode();
    readerFillsMaps();
    System.out.println(checks + " checks, " + failures + " failure(s)");
    if (failures != 0) {
      throw new RuntimeException(failures + " hash code check(s) failed");
    }
  }
}
