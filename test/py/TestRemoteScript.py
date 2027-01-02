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
#

# The generated <Service>-remote script lives in the package directory of the
# service (gen-py/pkg/sub for "namespace py pkg.sub"). It must be runnable from
# any working directory, which needs the generated output root on sys.path.

import os
import shutil
import subprocess
import sys
import tempfile
import unittest

SCRIPT_DIR = os.path.dirname(os.path.abspath(__file__))

SCHEMA = """
namespace py %s

service Svc {
  i32 add(1: i32 a, 2: i32 b)
}
"""


def find_compiler():
    candidates = [
        os.environ.get('THRIFT'),
        os.path.join(SCRIPT_DIR, '..', '..', 'compiler', 'cpp', 'thrift'),
        shutil.which('thrift'),
    ]
    for candidate in candidates:
        if candidate and os.path.isfile(candidate):
            return os.path.abspath(candidate)
    raise RuntimeError('thrift compiler not found; set THRIFT')


class TestRemoteScript(unittest.TestCase):

    def setUp(self):
        self.tmp_dir = tempfile.mkdtemp()
        self.addCleanup(shutil.rmtree, self.tmp_dir, ignore_errors=True)

    def check(self, namespace):
        idl = os.path.join(self.tmp_dir, 'RemoteTest.thrift')
        with open(idl, 'w') as f:
            f.write(SCHEMA % namespace)
        out = os.path.join(self.tmp_dir, 'gen-py')
        os.mkdir(out)
        subprocess.run([find_compiler(), '--gen', 'py', '-out', out, idl],
                       check=True, capture_output=True, text=True)
        script = os.path.join(out, *namespace.split('.'), 'Svc-remote')
        elsewhere = os.path.join(self.tmp_dir, 'elsewhere')
        os.mkdir(elsewhere)
        result = subprocess.run([sys.executable, script, '--help'], cwd=elsewhere,
                                capture_output=True, text=True)
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertIn('i32 add(i32 a, i32 b)', result.stdout)

    def test_nested_namespace(self):
        self.check('pkg.sub')

    def test_single_part_namespace(self):
        self.check('remotetest')


if __name__ == '__main__':
    unittest.main()
