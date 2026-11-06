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
"""THRIFT-3707: the Python generator rejects a module name Python cannot import."""

import os
import shutil
import subprocess
import sys
import tempfile
import unittest


class TestPythonModuleName(unittest.TestCase):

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
        out = os.path.join(self.tmp_dir, "out")
        os.makedirs(out, exist_ok=True)
        return subprocess.run(
            [self.THRIFT_COMPILER, "--gen", "py", *options, "-o", out, path],
            capture_output=True, text=True)

    def test_dashed_file_name_without_namespace_fails(self):
        path = self.write("my-file.thrift", "struct S { 1: i32 a }\n")
        result = self.generate(path)
        self.assertEqual(result.returncode, 1, result.stderr)
        self.assertIn("Python module name 'my-file' is not a valid identifier", result.stderr)

    def test_dashed_file_name_with_namespace_generates(self):
        path = self.write("my-file.thrift", "namespace py my_file\nstruct S { 1: i32 a }\n")
        result = self.generate(path)
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertTrue(os.path.exists(
            os.path.join(self.tmp_dir, "out", "gen-py", "my_file", "ttypes.py")))

    def test_dashed_dotted_namespace_generates(self):
        path = self.write("my-file.thrift", "namespace py a.b_c.d\nstruct S { 1: i32 a }\n")
        self.assertEqual(self.generate(path).returncode, 0)

    def test_keyword_namespace_component_fails(self):
        for keyword in ("class", "async", "await"):
            with self.subTest(keyword=keyword):
                path = self.write("service.thrift", f"namespace py pkg.{keyword}\nservice S {{ void f() }}\n")
                result = self.generate(path)
                self.assertEqual(result.returncode, 1, result.stderr)
                self.assertIn(f"'pkg.{keyword}' is not a valid identifier", result.stderr)

    def test_python3_identifiers_generate(self):
        path = self.write("valid.thrift", "namespace py print.exec.match.case\nstruct S { 1: i32 a }\n")
        self.assertEqual(self.generate(path).returncode, 0)

    def test_dashed_include_without_namespace_fails(self):
        self.write("dep-file.thrift", "struct D { 1: i32 a }\n")
        path = self.write("main.thrift", 'include "dep-file.thrift"\nstruct S { 1: i32 d }\n')
        result = self.generate(path)
        self.assertEqual(result.returncode, 1, result.stderr)
        self.assertIn("'dep-file' is not a valid identifier", result.stderr)

    def test_dashed_include_with_namespace_generates(self):
        self.write("dep-file.thrift", "namespace py dep_file\nstruct D { 1: i32 a }\n")
        path = self.write("main.thrift", 'include "dep-file.thrift"\nstruct S { 1: i32 d }\n')
        result = self.generate(path)
        self.assertEqual(result.returncode, 0, result.stderr)
        with open(os.path.join(self.tmp_dir, "out", "gen-py", "main", "ttypes.py")) as f:
            self.assertIn("import dep_file.ttypes", f.read())


if __name__ == "__main__":
    TestPythonModuleName.THRIFT_COMPILER = os.path.abspath(sys.argv.pop(1))
    unittest.main()
