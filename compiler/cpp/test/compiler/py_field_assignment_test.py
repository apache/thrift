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
"""Tests for how structs from the Python generator store the values of their fields."""

import importlib.util
import os
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest

runtime = Path(__file__).resolve().parents[4] / "lib/py/src/__init__.py"
spec = importlib.util.spec_from_file_location("thrift", runtime)
thrift = importlib.util.module_from_spec(spec)
sys.modules["thrift"] = thrift
spec.loader.exec_module(thrift)
from thrift.protocol import TBinaryProtocol, TCompactProtocol, TJSONProtocol
from thrift.transport import TTransport

PROTOCOLS = (TBinaryProtocol.TBinaryProtocol,
             TCompactProtocol.TCompactProtocol,
             TJSONProtocol.TJSONProtocol)


class TestPyFieldAssignment(unittest.TestCase):
    THRIFT_COMPILER = None

    def setUp(self):
        self.directory = tempfile.TemporaryDirectory()
        self.addCleanup(self.directory.cleanup)
        self.output = Path(self.directory.name)

    def generate_schema(self, schema, options):
        fixture = self.output / "Schema.thrift"
        fixture.write_text(schema)
        subprocess.run([self.THRIFT_COMPILER, "--gen", options,
                        "-out", str(self.output), str(fixture)], check=True,
                       capture_output=True, text=True)
        source = (self.output / "Schema/ttypes.py").read_text()
        namespace = {}
        exec(compile(source, "ttypes.py", "exec"), namespace)
        return namespace

    def round_trips(self, message):
        structure = type(message)
        for protocol in PROTOCOLS:
            wire = TTransport.TMemoryBuffer()
            message.write(protocol(wire))
            reader = protocol(TTransport.TMemoryBuffer(wire.getvalue()))
            if getattr(structure.read, "__self__", None) is structure:
                yield structure.read(reader)
            else:
                restored = structure()
                restored.read(reader)
                yield restored

    def test_enum_fields_accept_integers(self):
        # The C extension, and py:dynamic without it, pass enum fields to the
        # constructor of an immutable struct as integers.
        schema = """
            enum Color { Red = 1, Green = 2 }
            typedef Color Shade
            struct Mutable {
                1: optional Color color,
                2: optional Shade shade,
            }
            struct Frozen {
                1: optional Color color,
                2: optional Shade shade,
            } (python.immutable)
            exception Failure {
                1: optional Color color,
                2: optional Shade shade,
            }
        """
        for options in ("py:enum", "py:enum,type_hints", "py:enum,slots", "py:enum,dynamic"):
            ns = self.generate_schema(schema, options)
            color = ns["Color"]
            for name in ("Mutable", "Frozen", "Failure"):
                for value in (None, 1, color.Red):
                    with self.subTest(options=options, structure=name, value=value):
                        expected = None if value is None else color.Red
                        message = ns[name](color=value, shade=value)
                        self.assertIs(message.color, expected)
                        self.assertIs(message.shade, expected)
                        for restored in self.round_trips(message):
                            self.assertIs(restored.color, expected)
                            self.assertIs(restored.shade, expected)


if __name__ == "__main__":
    TestPyFieldAssignment.THRIFT_COMPILER = os.path.abspath(sys.argv.pop(1))
    unittest.main()
