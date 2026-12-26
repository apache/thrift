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
"""Tests that py:enum decodes enum values inside containers to enum members."""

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

SCHEMA = """
enum Color { RED = 1, GREEN = 2 }
typedef Color Shade

struct Box {
  1: optional list<Color> colors,
  2: optional set<Color> palette,
  3: optional map<Color, i32> counts,
  4: optional map<i32, Color> labels,
  5: optional list<list<Color>> grid,
  6: optional list<Shade> shades,
}

struct FrozenBox {
  1: optional list<Color> colors,
  2: optional set<Color> palette,
  3: optional map<Color, i32> counts,
  4: optional map<i32, Color> labels,
  5: optional list<list<Color>> grid,
  6: optional list<Shade> shades,
} (python.immutable)

struct Raw {
  1: optional list<i32> colors,
}
"""

OPTIONS = ("py:enum", "py:enum,slots", "py:type_hints,enum",
           "py:enum,dynamic", "py:enum,dynamic,slots")
PROTOCOLS = (TBinaryProtocol.TBinaryProtocol,
             TCompactProtocol.TCompactProtocol,
             TJSONProtocol.TJSONProtocol)


class TestPyEnumContainers(unittest.TestCase):
    THRIFT_COMPILER = None

    def setUp(self):
        self.directory = tempfile.TemporaryDirectory()
        self.addCleanup(self.directory.cleanup)
        self.output = Path(self.directory.name)

    def generate(self, options):
        fixture = self.output / "Schema.thrift"
        fixture.write_text(SCHEMA)
        subprocess.run([self.THRIFT_COMPILER, "--gen", options,
                        "-out", str(self.output), str(fixture)], check=True,
                       capture_output=True, text=True)
        source = (self.output / "Schema/ttypes.py").read_text()
        namespace = {}
        exec(compile(source, "ttypes.py", "exec"), namespace)
        return namespace

    @staticmethod
    def serialize(obj, protocol):
        transport = TTransport.TMemoryBuffer()
        obj.write(protocol(transport))
        return transport.getvalue()

    @staticmethod
    def deserialize(cls, data, protocol):
        reader = protocol(TTransport.TMemoryBuffer(data))
        if getattr(cls.read, "__self__", None) is cls:
            return cls.read(reader)
        obj = cls()
        obj.read(reader)
        return obj

    @staticmethod
    def elements(box):
        yield from box.colors
        yield from box.palette
        yield from box.counts
        yield from box.labels.values()
        for row in box.grid:
            yield from row
        yield from box.shades

    def test_container_elements_are_enum_members(self):
        for options in OPTIONS:
            namespace = self.generate(options)
            color = namespace["Color"]
            fields = dict(colors=[color.RED, color.GREEN], palette={color.GREEN},
                          counts={color.RED: 1}, labels={1: color.GREEN},
                          grid=[[color.RED], [color.GREEN]], shades=[color.RED])
            for name in ("Box", "FrozenBox"):
                for protocol in PROTOCOLS:
                    with self.subTest(options=options, struct=name, protocol=protocol.__name__):
                        original = namespace[name](**fields)
                        restored = self.deserialize(namespace[name],
                                                    self.serialize(original, protocol), protocol)
                        self.assertEqual(restored, original)
                        for value in self.elements(restored):
                            self.assertIs(type(value), color)

    def test_unknown_container_values_raise(self):
        for options in OPTIONS:
            namespace = self.generate(options)
            for name in ("Box", "FrozenBox"):
                for protocol in PROTOCOLS:
                    with self.subTest(options=options, struct=name, protocol=protocol.__name__):
                        data = self.serialize(namespace["Raw"](colors=[99]), protocol)
                        with self.assertRaises(ValueError):
                            self.deserialize(namespace[name], data, protocol)


if __name__ == "__main__":
    TestPyEnumContainers.THRIFT_COMPILER = os.path.abspath(sys.argv.pop(1))
    unittest.main()
