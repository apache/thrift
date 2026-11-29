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

part of thrift;

/// The sets and maps that generated readers create for `set<double>` and
/// `map<double, ...>`.
///
/// `double`'s `==` does not treat a NaN as equal to any NaN, so a plain
/// `Set<double>` or `Map<double, V>` keeps every NaN added to it as a separate
/// element or key. These treat every NaN as one value, as `0.0` and `-0.0`
/// already are, and as the other Thrift libraries read them.
class TCollections {
  TCollections._();

  static Set<double> doubleSet() =>
      LinkedHashSet<double>(equals: _doubleEquals, hashCode: _doubleHashCode);

  static Map<double, V> doubleMap<V>() => LinkedHashMap<double, V>(
      equals: _doubleEquals, hashCode: _doubleHashCode);

  static bool _doubleEquals(double a, double b) =>
      a == b || (a.isNaN && b.isNaN);

  static int _doubleHashCode(double value) => value.isNaN ? 0 : value.hashCode;
}
