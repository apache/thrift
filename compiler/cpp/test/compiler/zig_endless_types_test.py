#!/usr/bin/env python3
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
#
"""Tests that the Zig generator rejects types whose values cannot exist.

lib/zig/tests compiles and runs the code generated for the recursive types it accepts.
"""

import os
import shutil
import subprocess
import sys
import tempfile
import unittest


class TestZigEndlessTypes(unittest.TestCase):

    THRIFT_COMPILER = None

    def setUp(self):
        self.tmp_dir = tempfile.mkdtemp()

    def tearDown(self):
        shutil.rmtree(self.tmp_dir, ignore_errors=True)

    def generate_zig(self, idl):
        path = os.path.join(self.tmp_dir, "Zig.thrift")
        with open(path, "w") as f:
            f.write(idl)
        return subprocess.run(
            [self.THRIFT_COMPILER, "--gen", "zig", "-o", self.tmp_dir, path],
            capture_output=True,
            text=True,
        )

    def test_rejects_types_that_contain_themselves_by_value(self):
        cases = {
            "direct": "struct A { 1: i32 v; 2: optional A next }",
            "after a string": "struct A { 1: string s; 2: optional A next }",
            "after a list": "struct A { 1: list<A> kids; 2: optional A next }",
            "union": "union A { 1: string s; 2: A next }",
            "exception": "exception A { 1: string s; 2: optional A cause }",
            "mutual": "struct A { 1: string s; 2: B b } struct B { 1: string s; 2: optional A a }",
            "typedef": "typedef A Alias struct A { 1: string s; 2: optional Alias next }",
        }
        for name, idl in cases.items():
            with self.subTest(name):
                result = self.generate_zig(idl)
                self.assertEqual(result.returncode, 1, result.stderr)
                self.assertIn("contains itself by value", result.stderr)

    def test_rejects_endless_types_of_included_files(self):
        with open(os.path.join(self.tmp_dir, "Included.thrift"), "w") as f:
            f.write("struct A { 1: i32 v; 2: optional A next }")
        cases = {
            "constant": "const list<Included.A> C = [{'v': 1}]",
            "service": "service S { Included.A f(1: Included.A a) }",
            "struct": "struct B { 1: Included.A a }",
        }
        for name, idl in cases.items():
            with self.subTest(name):
                result = self.generate_zig('include "Included.thrift"\n' + idl)
                self.assertEqual(result.returncode, 1, result.stderr)
                self.assertIn("contains itself by value", result.stderr)

    def test_rejects_references_that_never_end(self):
        cases = {
            "required": "struct A { 1: required A & next }",
            "defaulted": "struct B { 1: required A & a } struct A { 1: optional B & b = {} }",
            "mutual": "struct A { 1: required B & b } struct B { 1: string s; 2: A a }",
        }
        for name, idl in cases.items():
            with self.subTest(name):
                result = self.generate_zig(idl)
                self.assertEqual(result.returncode, 1, result.stderr)
                self.assertIn("always contains another", result.stderr)


if __name__ == "__main__":
    if len(sys.argv) < 2:
        print(f"Usage: {sys.argv[0]} <path-to-thrift-compiler>", file=sys.stderr)
        sys.exit(1)
    TestZigEndlessTypes.THRIFT_COMPILER = sys.argv[1]
    sys.argv = [sys.argv[0]] + sys.argv[2:]
    unittest.main()
