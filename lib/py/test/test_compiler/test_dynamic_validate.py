#!/usr/bin/env python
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

# THRIFT-3511: structs generated with py:dynamic derive from TBase, which has
# no validate(); the generator has to emit the required-field check itself.

import importlib
import os
import subprocess
import sys
import tempfile

TEST_DIR = os.path.dirname(os.path.dirname(os.path.realpath(__file__)))
sys.path.insert(0, TEST_DIR)

import _import_local_thrift  # noqa: E402,F401
from test_keyword_escape import find_thrift  # noqa: E402

THRIFT_SOURCE = """
namespace py thrift3511

struct Foo {
  1: required string name
  2: optional i32 count
}

struct Options {
  1: bool validate
}
"""


def test_dynamic_validate():
    thrift_bin = find_thrift()
    if not thrift_bin:
        print("WARNING: thrift compiler not found, skipping test")
        return 0

    for options in ('py:dynamic', 'py:dynamic,slots'):
        check_dynamic_validate(thrift_bin, options)


def check_dynamic_validate(thrift_bin, options):
    from thrift.protocol import TBinaryProtocol
    from thrift.protocol.TProtocol import TProtocolException
    from thrift.transport import TTransport

    with tempfile.TemporaryDirectory() as tmpdir:
        thrift_file = os.path.join(tmpdir, 'thrift3511.thrift')
        with open(thrift_file, 'w') as f:
            f.write(THRIFT_SOURCE)
        result = subprocess.run(
            [thrift_bin, '-gen', options, '-out', tmpdir, thrift_file],
            capture_output=True, text=True)
        if result.returncode != 0:
            raise AssertionError("thrift compiler failed: " + result.stderr)

        sys.path.insert(0, tmpdir)
        try:
            types = importlib.import_module('thrift3511.ttypes')

            if types.Options(validate=True).validate is not True:
                raise AssertionError("validate field was shadowed")

            types.Foo(name='x').validate()
            try:
                types.Foo(count=1).validate()
                raise AssertionError("validate() accepted an unset required field")
            except TProtocolException:
                pass

            def protocol():
                return TBinaryProtocol.TBinaryProtocol(TTransport.TMemoryBuffer())

            types.Foo(name='x').write(protocol())
        finally:
            sys.path.pop(0)
            for name in list(sys.modules):
                if name == 'thrift3511' or name.startswith('thrift3511.'):
                    del sys.modules[name]

    print('OK: %s structs have a required-field validate()' % options)


if __name__ == '__main__':
    test_dynamic_validate()
