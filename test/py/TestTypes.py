#!/usr/bin/env python

#
# Licensed to the Apache Software Foundation (ASF) under one
# or more contributor license agreements. See the NOTICE file
# distributed with this work for additional information
# regarding copyright ownership. The ASF licenses this file
# to you under the Apache License, Version 2.0 (the
# "License"); you may not use this file except in compliance
# with the License. You may obtain a copy of the License at
#
#   http://www.apache.org/licenses/LICENSE-2.0
#
# Unless required by applicable law or agreed to in writing,
# software distributed under the License is distributed on an
# "AS IS" BASIS, WITHOUT WARRANTIES OR CONDITIONS OF ANY
# KIND, either express or implied. See the License for the
# specific language governing permissions and limitations
# under the License.
from ThriftTest import ThriftTest
from ThriftTest.ThriftTest import Client
from ThriftTest.ttypes import Xtruct
from uuid import UUID

import unittest

# only run this test if the string 'options string: py:type_hints' esxists in the file


def has_type_hints_option():
    with open(ThriftTest.__file__) as f:
        return 'options string: py:type_hints' in f.read()


@unittest.skipUnless(has_type_hints_option(), "type hints not enabled")
class TypeAnnotationsTest(unittest.TestCase):

    def test_void(self):
        self.assertEqual(Client.testVoid.__annotations__, {'return': None})

    def test_string(self):
        self.assertEqual(Client.testString.__annotations__, {'return': str, 'thing': str})

    def test_byte(self):
        self.assertEqual(Client.testByte.__annotations__, {'return': int, 'thing': int})

    def test_i32(self):
        self.assertEqual(Client.testI32.__annotations__, {'return': int, 'thing': int})

    def test_i64(self):
        self.assertEqual(Client.testI64.__annotations__, {'return': int, 'thing': int})

    def test_double(self):
        self.assertEqual(Client.testDouble.__annotations__, {'return': float, 'thing': float})

    def test_binary(self):
        self.assertEqual(Client.testBinary.__annotations__, {'return': bytes, 'thing': bytes})

    def test_struct(self):
        self.assertEqual(Client.testStruct.__annotations__, {'return': Xtruct, 'thing': Xtruct})

    def test_map(self):
        self.assertEqual(Client.testMap.__annotations__, {'return': dict[int, int], 'thing': dict[int, int]})

    def test_list(self):
        self.assertEqual(Client.testList.__annotations__, {'return': list[int], 'thing': list[int]})

    def test_set(self):
        self.assertEqual(Client.testSet.__annotations__, {'return': set[int], 'thing': set[int]})

    def test_uuid(self):
        self.assertEqual(Client.testUuid.__annotations__, {'return': UUID, 'thing': UUID})


def uses_plain_slots(cls):
    # py:slots without py:dynamic: the class generates its own __eq__
    return hasattr(cls, '__slots__') and '__eq__' in cls.__dict__


@unittest.skipUnless(uses_plain_slots(Xtruct), "slots option not enabled, or dynamic")
class SlotsEqualityTest(unittest.TestCase):

    def test_eq_names_members_directly(self):
        names = Xtruct.__eq__.__code__.co_names
        self.assertNotIn('getattr', names)
        self.assertNotIn('__slots__', names)
        for member in Xtruct.__slots__:
            self.assertIn(member, names)

    def test_eq_by_value(self):
        a = Xtruct(string_thing='a', byte_thing=1, i32_thing=2, i64_thing=3)
        b = Xtruct(string_thing='a', byte_thing=1, i32_thing=2, i64_thing=3)
        self.assertEqual(a, b)
        self.assertFalse(a != b)
        for member, other in (('string_thing', 'b'), ('byte_thing', 9),
                              ('i32_thing', 9), ('i64_thing', 9)):
            c = Xtruct(string_thing='a', byte_thing=1, i32_thing=2, i64_thing=3)
            setattr(c, member, other)
            self.assertNotEqual(a, c, member)

    def test_eq_other_type(self):
        self.assertNotEqual(Xtruct(), 'Xtruct')
