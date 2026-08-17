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
"""Tests how the Zig generator names its files, which all go into the same directory.

lib/zig/tests compiles and runs the code generated for files with the same name.
"""

import os
import shutil
import subprocess
import sys
import tempfile
import unittest


class TestZigFileNames(unittest.TestCase):

    THRIFT_COMPILER = None

    def setUp(self):
        self.tmp_dir = tempfile.mkdtemp()

    def tearDown(self):
        shutil.rmtree(self.tmp_dir, ignore_errors=True)

    def write(self, name, idl):
        path = os.path.join(self.tmp_dir, name)
        os.makedirs(os.path.dirname(path), exist_ok=True)
        with open(path, "w") as f:
            f.write(idl)

    def generate_zig(self, name, out, *options):
        out_dir = os.path.join(self.tmp_dir, out)
        os.makedirs(out_dir, exist_ok=True)
        return subprocess.run(
            [self.THRIFT_COMPILER, *options, "--gen", "zig", "-out", out_dir,
             os.path.join(self.tmp_dir, name)],
            capture_output=True,
            text=True,
        )

    def generated_files(self, out):
        files = {}
        for name in os.listdir(os.path.join(self.tmp_dir, out)):
            with open(os.path.join(self.tmp_dir, out, name)) as f:
                files[name] = f.read()
        return files

    def test_namespace_is_part_of_the_file_name(self):
        cases = {
            "": "common.zig",
            "namespace zig x": "x.common.zig",
            "namespace zig x.y": "x.y.common.zig",
            "namespace * x": "common.zig",
            "namespace java x": "common.zig",
        }
        for i, (namespace, expected) in enumerate(cases.items()):
            with self.subTest(namespace):
                self.write("common.thrift", namespace + "\nstruct A {}\n")
                result = self.generate_zig("common.thrift", f"out{i}")
                self.assertEqual(result.returncode, 0, result.stderr)
                self.assertEqual([expected], list(self.generated_files(f"out{i}")))

    def test_separate_runs_give_the_same_files_as_a_recursive_one(self):
        self.write("api/common.thrift",
                   'include "../shared/common.thrift"\nstruct B { 1: common.A a }\n')
        self.write("shared/common.thrift", "namespace zig shared\nstruct A {}\n")

        result = self.generate_zig("api/common.thrift", "recursive", "-r")
        self.assertEqual(result.returncode, 0, result.stderr)
        for name in ("api/common.thrift", "shared/common.thrift"):
            result = self.generate_zig(name, "separate")
            self.assertEqual(result.returncode, 0, result.stderr)

        files = self.generated_files("recursive")
        self.assertEqual(["common.zig", "shared.common.zig"], sorted(files))
        self.assertEqual(files, self.generated_files("separate"))
        self.assertIn('pub const shared_common = @import("shared.common.zig");', files["common.zig"])
        self.assertIn("a: shared_common.A,", files["common.zig"])

    def test_rejects_different_files_with_the_same_output(self):
        self.write("x/common.thrift", "struct A {}\n")
        self.write("y/common.thrift", "struct B {}\n")
        self.write("nested.thrift", 'include "x/common.thrift"\n')
        cases = {
            "includes": 'include "x/common.thrift"\ninclude "y/common.thrift"\n',
            "nested includes": 'include "nested.thrift"\ninclude "y/common.thrift"\n',
        }
        for name, idl in cases.items():
            with self.subTest(name):
                self.write("main.thrift", idl)
                self.check_rejected("main.thrift", "x/common.thrift", "y/common.thrift")
        with self.subTest("the file itself"):
            self.write("common.thrift", 'include "x/common.thrift"\n')
            self.check_rejected("common.thrift", "x/common.thrift", "/common.thrift")

    def check_rejected(self, name, *paths):
        result = self.generate_zig(name, "out")
        self.assertEqual(result.returncode, 1, result.stderr)
        self.assertIn("common.zig", result.stderr)
        self.assertIn("namespace zig", result.stderr)
        for path in paths:
            self.assertIn(path, result.stderr)
        self.assertEqual({}, self.generated_files("out"))

    def test_accepts_a_file_that_is_included_twice(self):
        self.write("x/common.thrift", "struct A {}\n")
        self.write("other.thrift", 'include "x/common.thrift"\nstruct B { 1: common.A a }\n')
        self.write("main.thrift", 'include "other.thrift"\ninclude "x/../x/common.thrift"\n'
                   "struct C { 1: common.A a; 2: other.B b }\n")
        result = self.generate_zig("main.thrift", "out", "-r")
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(["common.zig", "main.zig", "other.zig"],
                         sorted(self.generated_files("out")))


if __name__ == "__main__":
    if len(sys.argv) < 2:
        print(f"Usage: {sys.argv[0]} <path-to-thrift-compiler>", file=sys.stderr)
        sys.exit(1)
    TestZigFileNames.THRIFT_COMPILER = sys.argv[1]
    sys.argv = [sys.argv[0]] + sys.argv[2:]
    unittest.main()
