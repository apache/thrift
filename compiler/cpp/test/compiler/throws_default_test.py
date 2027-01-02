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
"""THRIFT-6666: checks that the compiler ignores default values in throws
clauses, so a new result struct never starts with an exception set."""

import os
import shutil
import subprocess
import sys
import tempfile
import unittest


class TestThrowsDefault(unittest.TestCase):

    THRIFT_COMPILER = None
    GENERATORS = ["cpp", "java", "js:node", "php:server", "py", "rb"]

    def setUp(self):
        self.tmp_dir = tempfile.mkdtemp()

    def tearDown(self):
        shutil.rmtree(self.tmp_dir, ignore_errors=True)

    def generate(self, name, throws, field="1: Oops oops"):
        """Returns the compiler's messages and the generated files by path."""
        work_dir = os.path.join(self.tmp_dir, name)
        os.mkdir(work_dir)
        with open(os.path.join(work_dir, "Throws.thrift"), "w") as f:
            f.write("exception Oops { 1: string why }\n"
                    "struct Holder { %s }\n"
                    "service Svc {\n"
                    "  void ping() throws (%s)\n"
                    "  i32 num() throws (%s)\n"
                    "}\n" % (field, throws, throws))
        command = [os.path.abspath(self.THRIFT_COMPILER)]
        for generator in self.GENERATORS:
            command += ["--gen", generator]
        result = subprocess.run(command + ["Throws.thrift"], cwd=work_dir,
                                capture_output=True, text=True, timeout=60)
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)

        files = {}
        for directory, _, names in os.walk(work_dir):
            for file_name in names:
                path = os.path.join(directory, file_name)
                with open(path, encoding="utf-8") as f:
                    files[os.path.relpath(path, work_dir)] = f.read()
        del files["Throws.thrift"]
        return result.stdout + result.stderr, files

    def test_default_is_ignored_with_a_warning(self):
        plain_output, plain = self.generate("plain", "1: Oops oops")
        output, defaulted = self.generate("defaulted", '1: Oops oops = {"why": "default"}')
        self.assertNotIn("default value", plain_output)
        self.assertEqual(sorted(defaulted), sorted(plain))
        for path in plain:
            with self.subTest(path=path):
                self.assertEqual(defaulted[path], plain[path])
        self.assertIn("Exception field oops: a default value is illegal here, ignoring.", output)

    def test_default_of_an_exception_in_a_struct_is_kept(self):
        output, files = self.generate("struct", "1: Oops oops", field='1: Oops oops = {"why": "kept"}')
        self.assertNotIn("default value", output)
        for path in ("gen-py/Throws/ttypes.py", "gen-rb/throws_types.rb"):
            with self.subTest(path=path):
                self.assertIn('"kept"', files[os.path.normpath(path)])


if __name__ == "__main__":
    if len(sys.argv) < 2:
        print(f"Usage: {sys.argv[0]} <path-to-thrift-compiler>", file=sys.stderr)
        sys.exit(1)
    TestThrowsDefault.THRIFT_COMPILER = sys.argv[1]
    sys.argv = [sys.argv[0]] + sys.argv[2:]
    unittest.main()
