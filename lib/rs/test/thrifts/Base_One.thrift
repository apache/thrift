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
 *
 * Contains some contributions under the Thrift Software License.
 * Please see doc/old-thrift-license.txt in the Thrift distribution for
 * details.
 */

typedef i64 Temperature

typedef i8 Size

typedef string Location

const i32 BoilingPoint = 100

const list<Temperature> Temperatures = [10, 11, 22, 33]

// IMPORTANT: temps should end with ".0" because this tests
// that we don't have a problem with const float list generation
const list<double> CommonTemperatures = [300.0, 450.0]

const double MealsPerDay = 2.5;

const string DefaultRecipeName = "Soup-rise of the Day"
const binary DefaultRecipeBinary = "Soup-rise of the 01010101"

struct Noodle {
  1: string flourType
  2: Temperature cookTemp
}

struct Spaghetti {
  1: optional list<Noodle> noodles
}

const Noodle SpeltNoodle = { "flourType": "spelt", "cookTemp": 110 }

struct MeasuringSpoon {
  1: Size size
}

struct MeasuringCup {
  1: double millis
}

union MeasuringAids {
  1: MeasuringSpoon spoon
  2: MeasuringCup cup
}

// LateUnion is declared after its use, so the generated code has to put it into a Box.
struct AidContainers {
  1: optional list<MeasuringAids> aidList
  2: optional set<MeasuringAids> aidSet
  3: optional map<MeasuringAids, MeasuringAids> aidMap
  4: optional list<LateUnion> lateList
  5: optional set<LateUnion> lateSet
  6: optional map<LateUnion, LateUnion> lateMap
}

union LateUnion {
  1: i32 number
  2: string text
}

struct LateAliases {
  1: required LateNumber number
  2: optional LateNumberAlias numberAlias
  3: optional LateBinary data
  4: optional LateDouble ratio
  5: LateNumbers numbers
  6: optional list<LateNumber> numberList
  7: optional map<LateText, LateNumbers> numbersByText
  8: optional LateStructAlias aStruct
  9: optional list<LateStructAlias> structList
  10: optional LateEnumAlias anEnum
  11: optional set<LateEnumAlias> enumSet
  12: optional LateUnionAlias aUnion
  13: optional list<LateUnionAlias> unionList
  14: optional map<LateUnionAlias, LateUnionAlias> unionMap
}

union LateAliasUnion {
  1: LateNumberAlias number
  2: LateDouble ratio
  3: LateFlag flag
  4: LateText text
  5: LateNumbers numbers
  6: LateStructAlias aStruct
  7: LateEnumAlias anEnum
  8: LateUnionAlias aUnion
}

typedef LateErrorAlias LateErrorAliasAlias
typedef LateAliasError LateErrorAlias

exception LateAliasError {
  1: LateNumber code
}

service LateAliasService {
  LateNumbers numbers(1: LateNumber number, 2: LateStructAlias aStruct) throws (1: LateErrorAliasAlias error)
  LateUnionAlias aUnion(1: LateUnionAlias aUnion, 2: list<LateEnumAlias> enums)
}

typedef LateNumber LateNumberAlias
typedef i32 LateNumber
typedef binary LateBinary
typedef double LateDouble
typedef bool LateFlag
typedef string LateText
typedef list<LateNumber> LateNumbers
typedef late_struct LateStructAlias
typedef late_enum LateEnumAlias
typedef later_union LateUnionAlias

struct late_struct {
  1: optional i32 number
  2: optional late_struct next
}

enum late_enum {
  ONE = 1
  TWO = 2
}

const LateEnumAlias LateEnumConst = late_enum.TWO
const map<LateEnumAlias, list<LateEnumAlias>> LateEnumMapConst = { late_enum.ONE: [late_enum.TWO] }
const LateText LateTextConst = "text"
const LateBinary LateBinaryConst = "data"

union later_union {
  1: i32 number
}

struct AidKit {
  1: optional MeasuringAids aid
}

union InstrumentUnion {
  1: MeasuringAids measuring_aids
}

struct InstrumentBox {
  1: optional InstrumentUnion instrument
  2: optional i32 tag
}

struct CookingTemperatures {
  1: set<double> commonTemperatures
  2: list<double> usedTemperatures
  3: map<double, double> fahrenheitToCentigradeConversions
}

struct Recipe {
  1: string recipeName
  2: string cuisine
  3: i8 page
  4: uuid recipeId
}

union CookingTools {
  1: set<MeasuringSpoon> measuringSpoons
  2: map<Size, Location> measuringCups,
  3: list<Recipe> recipes
}

