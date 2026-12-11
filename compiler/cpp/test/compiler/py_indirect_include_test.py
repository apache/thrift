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
"""Tests Python code that uses typedefs of types from indirectly included files."""

import importlib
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
from thrift.protocol import TBinaryProtocol
from thrift.transport import TTransport

# app.thrift uses the typedefs of alias.thrift, which name types of base.thrift through mid.thrift.
# app.thrift includes neither mid.thrift nor base.thrift. mid.thrift also includes range.thrift,
# which has no py namespace: importing its module would hide the builtin range().
SCHEMAS = {
    "base.thrift": """
        namespace py shared.base
        enum Color { RED = 1, GREEN = 2 }
        struct Point { 1: optional i32 x }
    """,
    "range.thrift": """
        struct Bounds { 1: optional i32 low }
    """,
    "mid.thrift": """
        namespace py mid
        include "base.thrift"
        include "range.thrift"
        typedef base.Color Shade
        typedef base.Point Spot
    """,
    "alias.thrift": """
        namespace py alias
        include "mid.thrift"
        typedef mid.Shade Shade
        typedef mid.Spot Spot
    """,
    "app.thrift": """
        namespace py app
        include "alias.thrift"
        struct Canvas {
          1: optional alias.Spot spot,
          2: optional list<alias.Spot> spots,
          3: optional alias.Shade shade,
          4: optional list<alias.Shade> shades,
        }
        const alias.Spot ORIGIN = {"x": 0}
        service Painter {
          alias.Spot paint(1: alias.Shade shade)
        }
    """,
}
OPTIONS = ("py", "py:dynamic", "py:enum", "py:enum,dynamic")
PACKAGES = ("app", "alias", "mid", "range", "shared")


class TestPyIndirectInclude(unittest.TestCase):
    THRIFT_COMPILER = None

    def setUp(self):
        self.directory = tempfile.TemporaryDirectory()
        self.addCleanup(self.directory.cleanup)
        self.addCleanup(self.forget_generated)

    @staticmethod
    def forget_generated():
        for name in list(sys.modules):
            if name.split(".")[0] in PACKAGES:
                del sys.modules[name]

    def generate(self, options):
        root = Path(self.directory.name) / options.replace(":", "_").replace(",", "_")
        root.mkdir()
        for name, text in SCHEMAS.items():
            (root / name).write_text(text)
        subprocess.run([self.THRIFT_COMPILER, "-r", "--gen", options, "-out", str(root),
                        str(root / "app.thrift")], check=True, capture_output=True, text=True)
        self.forget_generated()
        sys.path.insert(0, str(root))
        self.addCleanup(sys.path.remove, str(root))
        return [importlib.import_module(name) for name in
                ("app.ttypes", "app.constants", "app.Painter", "shared.base.ttypes")]

    @staticmethod
    def round_trip(obj):
        transport = TTransport.TMemoryBuffer()
        obj.write(TBinaryProtocol.TBinaryProtocol(transport))
        reader = TBinaryProtocol.TBinaryProtocol(TTransport.TMemoryBuffer(transport.getvalue()))
        restored = type(obj)()
        restored.read(reader)
        return restored

    def test_typedefs_of_indirectly_included_types(self):
        for options in OPTIONS:
            with self.subTest(options=options):
                ttypes, constants, painter, base = self.generate(options)
                self.assertEqual(constants.ORIGIN, base.Point(x=0))
                messages = (
                    ttypes.Canvas(spot=base.Point(x=1), spots=[base.Point(x=2)],
                                  shade=base.Color.GREEN, shades=[base.Color.RED]),
                    painter.paint_args(shade=base.Color.RED),
                    painter.paint_result(success=base.Point(x=3)),
                )
                for message in messages:
                    self.assertEqual(self.round_trip(message), message)


if __name__ == "__main__":
    TestPyIndirectInclude.THRIFT_COMPILER = os.path.abspath(sys.argv.pop(1))
    unittest.main()
