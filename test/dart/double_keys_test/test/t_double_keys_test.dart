// Licensed to the Apache Software Foundation (ASF) under one
// or more contributor license agreements. See the NOTICE file
// distributed with this work for additional information
// regarding copyright ownership. The ASF licenses this file
// to you under the Apache License, Version 2.0 (the
// "License"); you may not use this file except in compliance
// with the License. You may obtain a copy of the License at
//
// http://www.apache.org/licenses/LICENSE-2.0
//
// Unless required by applicable law or agreed to in writing,
// software distributed under the License is distributed on an
// "AS IS" BASIS, WITHOUT WARRANTIES OR CONDITIONS OF ANY
// KIND, either express or implied.  See the License for the
// specific language governing permissions and limitations
// under the License.

// Reads double set elements and map keys through the *generated* struct
// reader (double_keys.thrift). A plain Set<double> or Map<double, V> keeps
// every NaN it is given, so the sender below can hold several; the reader
// keeps one, as for any other repeated value.

import 'dart:typed_data';

import 'package:double_keys/double_keys.dart';
import 'package:test/test.dart';
import 'package:thrift/thrift.dart';

double _fromBits(int high, int low) {
  final data = ByteData(8)
    ..setUint32(0, high)
    ..setUint32(4, low);
  return data.getFloat64(0);
}

void main() {
  // Separate NaNs, with and without a payload or a sign bit.
  final nans = <double>[
    double.nan,
    _fromBits(0x7ff80000, 1),
    _fromBits(0xfff80000, 0),
  ];

  DoubleKeys roundTrip(DoubleKeys sent) {
    final received = DoubleKeys();
    TDeserializer().read(received, TSerializer().write(sent));
    return received;
  }

  test('a set read from the wire keeps one NaN', () {
    final sent = DoubleKeys()
      ..values = <double>{...nans, 1.5}
      ..weights = <double, int>{};
    expect(sent.values!.length, nans.length + 1);

    final values = roundTrip(sent).values!;
    expect(values.length, 2);
    expect(values.where((v) => v.isNaN).length, 1);
    expect(values.contains(double.nan), isTrue);
    expect(values.contains(1.5), isTrue);
  });

  test('a map read from the wire keeps one NaN key, with the value read last',
      () {
    // Written field by field: the generated writer looks each key up again,
    // which a plain Map<double, V> cannot do for a NaN key.
    final transport = TBufferedTransport();
    final protocol = TBinaryProtocol(transport);
    protocol.writeStructBegin(TStruct('DoubleKeys'));
    protocol.writeFieldBegin(TField('weights', TType.MAP, 2));
    protocol.writeMapBegin(TMap(TType.DOUBLE, TType.I32, nans.length + 1));
    for (var i = 0; i < nans.length; i++) {
      protocol.writeDouble(nans[i]);
      protocol.writeI32(i + 1);
    }
    protocol.writeDouble(1.5);
    protocol.writeI32(10);
    protocol.writeMapEnd();
    protocol.writeFieldEnd();
    protocol.writeFieldStop();
    protocol.writeStructEnd();

    final received = DoubleKeys();
    TDeserializer().read(received, transport.consumeWriteBuffer());
    final weights = received.weights!;
    expect(weights.length, 2);
    expect(weights[double.nan], nans.length);
    expect(weights[1.5], 10);
  });

  test('ordinary doubles stay separate set elements and map keys', () {
    final values = <double>{for (var i = 1; i <= 1000; i++) i / 1001};
    final sent = DoubleKeys()
      ..values = values
      ..weights = {for (final v in values) v: 1};

    final received = roundTrip(sent);
    expect(received.values!.length, 1000);
    expect(received.weights!.length, 1000);
  });
}
