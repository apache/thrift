/// Licensed to the Apache Software Foundation (ASF) under one
/// or more contributor license agreements. See the NOTICE file
/// distributed with this work for additional information
/// regarding copyright ownership. The ASF licenses this file
/// to you under the Apache License, Version 2.0 (the
/// "License"); you may not use this file except in compliance
/// with the License. You may obtain a copy of the License at
///
/// http://www.apache.org/licenses/LICENSE-2.0
///
/// Unless required by applicable law or agreed to in writing,
/// software distributed under the License is distributed on an
/// "AS IS" BASIS, WITHOUT WARRANTIES OR CONDITIONS OF ANY
/// KIND, either express or implied. See the License for the
/// specific language governing permissions and limitations
/// under the License.

library thrift.test.t_collections_test;

import 'dart:typed_data';

import 'package:test/test.dart';
import 'package:thrift/thrift.dart';

double _fromBits(int high, int low) {
  final data = ByteData(8)
    ..setUint32(0, high)
    ..setUint32(4, low);
  return data.getFloat64(0);
}

void main() {
  final otherNan = _fromBits(0x7ff80000, 1);

  test('doubleSet keeps one NaN, whatever its bits', () {
    final set = TCollections.doubleSet()
      ..add(double.nan)
      ..add(otherNan)
      ..add(-double.nan)
      ..add(1.5);
    expect(set.length, 2);
    expect(set.contains(double.nan), isTrue);
    expect(set.contains(otherNan), isTrue);
    expect(set.contains(1.5), isTrue);
    expect(set.contains(2.5), isFalse);
  });

  test('doubleSet keeps 0.0 and -0.0 as one element, as Set<double> does', () {
    final set = TCollections.doubleSet()
      ..add(0.0)
      ..add(-0.0);
    expect(set.length, 1);
  });

  test('doubleMap keeps one NaN key, with the value set last', () {
    final map = TCollections.doubleMap<int>();
    map[double.nan] = 1;
    map[otherNan] = 2;
    map[1.5] = 3;
    expect(map.length, 2);
    expect(map[double.nan], 2);
    expect(map[1.5], 3);
  });
}
