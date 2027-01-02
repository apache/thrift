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
"""THRIFT-5228: with -r, the Python generator rejects a program that would
overwrite the definitions of another one with the same namespace."""

import os
import shutil
import subprocess
import sys
import tempfile
import unittest


class TestPySharedNamespace(unittest.TestCase):

    THRIFT_COMPILER = None

    def setUp(self):
        self.tmp_dir = tempfile.mkdtemp()
        self.addCleanup(shutil.rmtree, self.tmp_dir, ignore_errors=True)

    def write(self, name, text):
        path = os.path.join(self.tmp_dir, name)
        with open(path, "w") as f:
            f.write(text)
        return path

    def generate(self, path, *options):
        return subprocess.run(
            [self.THRIFT_COMPILER, "--gen", "py", *options, "-o", self.tmp_dir, path],
            capture_output=True, text=True, timeout=60)

    def write_pair(self, included, including):
        self.write("crop.thrift", "namespace py common.media\n" + included)
        return self.write("media.thrift",
                          'include "crop.thrift"\nnamespace py common.media\n' + including)

    def assert_rejected(self, result):
        self.assertEqual(result.returncode, 1, result.stderr)
        self.assertIn("declare the same Python namespace 'common.media'", result.stderr)

    def assert_generated(self, result):
        self.assertEqual(result.returncode, 0, result.stderr)

    def test_lost_struct_is_rejected(self):
        path = self.write_pair("struct CropRequest { 1: i32 a }\n",
                               "struct Request { 1: crop.CropRequest c }\n")
        self.assert_rejected(self.generate(path, "-r"))

    def test_lost_constant_and_enum_are_rejected(self):
        for definition in ("const i32 SIZE = 5\n", "enum Kind { A = 1 }\n"):
            path = self.write_pair(definition, "service Media { void ping() }\n")
            self.assert_rejected(self.generate(path, "-r"))

    def test_included_program_with_only_services_generates(self):
        path = self.write_pair("service Crop { void crop() }\n",
                               "struct Request { 1: i32 a }\n")
        self.assert_generated(self.generate(path, "-r"))
        with open(os.path.join(self.tmp_dir, "gen-py", "common", "media", "ttypes.py")) as f:
            self.assertIn("class Request", f.read())

    def test_without_recursion_generates(self):
        path = self.write_pair("struct CropRequest { 1: i32 a }\n",
                               "struct Request { 1: i32 a }\n")
        self.assert_generated(self.generate(path))

    def test_program_included_twice_generates(self):
        self.write("base.thrift", "namespace py base_ns\nstruct B { 1: i32 a }\n")
        for side in ("left", "right"):
            self.write(side + ".thrift",
                       'include "base.thrift"\nnamespace py %s_ns\n'
                       "struct S { 1: base.B b }\n" % side)
        path = self.write("top.thrift",
                          'include "left.thrift"\ninclude "right.thrift"\nnamespace py top_ns\n'
                          "struct T { 1: left.S l 2: right.S r }\n")
        self.assert_generated(self.generate(path, "-r"))


if __name__ == "__main__":
    TestPySharedNamespace.THRIFT_COMPILER = os.path.abspath(sys.argv.pop(1))
    unittest.main()
