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
"""Regression tests for errors a generator raises while generating code."""

import os
import shutil
import subprocess
import sys
import tempfile
import unittest


class TestGeneratorError(unittest.TestCase):

    CURRENT_DIR = os.path.dirname(os.path.realpath(__file__))
    THRIFT_COMPILER = None
    FIXTURE_THRIFT = os.path.join(CURRENT_DIR, "GeneratorError.thrift")

    def setUp(self):
        self.tmp_dir = tempfile.mkdtemp()

    def tearDown(self):
        shutil.rmtree(self.tmp_dir, ignore_errors=True)

    def generate_zeitwerk(self, source, **includes):
        for name, text in dict(includes, shop=source).items():
            with open(os.path.join(self.tmp_dir, name + ".thrift"), "w") as f:
                f.write(text)
        return subprocess.run(
            [os.path.abspath(self.THRIFT_COMPILER), "--gen", "rb:zeitwerk", "--recurse", "shop.thrift"],
            cwd=self.tmp_dir, capture_output=True, text=True,
        )

    def test_zeitwerk_reports_unwritable_type_file(self):
        os.makedirs(os.path.join(self.tmp_dir, "gen-rb", "shop", "item.rb"))
        result = self.generate_zeitwerk("namespace rb Shop\nstruct Item {}")
        self.assertEqual(result.returncode, 1, result.stderr)
        self.assertIn("item.rb", result.stderr)

    def test_zeitwerk_rejects_namespace_constant_loading_its_own_dependency(self):
        result = self.generate_zeitwerk(
            'include "orders.thrift"\nnamespace rb Shop.Api\nconst list<orders.Order> SAMPLE = [{}]',
            types="namespace rb Shop.Api\nstruct Item {}",
            orders='include "types.thrift"\nnamespace rb Sales\nstruct Order { 1: types.Item item }',
        )
        self.assertEqual(result.returncode, 1, result.stderr)
        self.assertIn("Shop::Api::SAMPLE", result.stderr)
        self.assertFalse(os.path.exists(os.path.join(self.tmp_dir, "gen-rb")))

    def test_zeitwerk_follows_field_defaults_when_loading_namespace_constants(self):
        result = self.generate_zeitwerk(
            'include "orders.thrift"\nnamespace rb Shop\nstruct Box { 1: orders.Order order = {} }\nconst Box BOX = {}',
            types="namespace rb Shop\nenum Color { RED }",
            orders='include "types.thrift"\nnamespace rb Sales\nstruct Order { 1: types.Color color }',
        )
        self.assertEqual(result.returncode, 1, result.stderr)
        self.assertIn("Box.order", result.stderr)

    def test_zeitwerk_follows_loads_through_another_namespace(self):
        result = self.generate_zeitwerk(
            'include "orders.thrift"\nnamespace rb Shop\nconst orders.Order SAMPLE = {}',
            types="namespace rb Shop\nstruct Item {}",
            stock='include "types.thrift"\nnamespace rb Stock\nstruct Count {}\nconst types.Item ITEM = {}',
            orders='include "stock.thrift"\nnamespace rb Sales\nstruct Order { 1: stock.Count count }',
        )
        self.assertEqual(result.returncode, 1, result.stderr)
        self.assertIn("reference cycle", result.stderr)

    def test_zeitwerk_namespace_constant_cannot_mask_a_field_cycle(self):
        result = self.generate_zeitwerk(
            'include "sales.thrift"\ninclude "types.thrift"\nnamespace rb Shop\n'
            'struct Box { 1: sales.Cart cart, 2: types.Item item }\nconst Box SAMPLE = {}',
            types="namespace rb Shop\nstruct Tag {}\nstruct Item { 1: Order order }\n"
                  "struct Order { 1: Item featured = {} }",
            sales='include "types.thrift"\nnamespace rb Sales\nstruct Cart { 1: types.Tag tag, 2: types.Order order }',
        )
        self.assertEqual(result.returncode, 1, result.stderr)
        self.assertIn("Order.featured", result.stderr)

    def test_zeitwerk_allows_child_namespace_loaded_by_parent(self):
        result = self.generate_zeitwerk(
            'include "parent.thrift"\nnamespace rb Shop.Api\nconst parent.Wrapper WRAPPED = {}',
            child="namespace rb Shop.Api\nstruct Item {}",
            parent='include "child.thrift"\nnamespace rb Shop\nstruct Wrapper { 1: child.Item item }\n'
                   'const child.Item DEFAULT_ITEM = {}',
        )
        self.assertEqual(result.returncode, 0, result.stderr)

    def test_zeitwerk_allows_includes_with_only_typedefs(self):
        result = self.generate_zeitwerk(
            'include "aliases.thrift"\nnamespace rb Shop\nstruct Item { 1: aliases.Id id, 2: aliases.Spot spot }',
            aliases='include "geo.thrift"\ntypedef i64 Id\ntypedef geo.Point Spot',
            geo="namespace rb Geo\nstruct Point {}",
        )
        self.assertEqual(result.returncode, 0, result.stderr)
        with open(os.path.join(self.tmp_dir, "gen-rb", "shop", "item.rb")) as f:
            self.assertIn("class: ::Geo::Point", f.read())

    def test_zeitwerk_requires_namespace_where_a_typedef_target_is_defined(self):
        result = self.generate_zeitwerk(
            'include "aliases.thrift"\nnamespace rb Shop\nstruct Item { 1: aliases.Spot spot }',
            aliases='include "geo.thrift"\ntypedef geo.Point Spot',
            geo="struct Point {}",
        )
        self.assertEqual(result.returncode, 1, result.stderr)
        self.assertIn("requires namespace rb in", result.stderr)
        self.assertIn("geo.thrift", result.stderr)

    def test_zeitwerk_rejects_constants_shadowed_by_the_runtime(self):
        result = self.generate_zeitwerk("namespace rb Thrift\nconst i32 LIMIT = 1")
        self.assertEqual(result.returncode, 1, result.stderr)
        self.assertIn("Thrift::LIMIT", result.stderr)

    def test_std_exception_from_generator_is_reported_as_failure(self):
        result = subprocess.run(
            [self.THRIFT_COMPILER, "--gen", "c_glib", "-o", self.tmp_dir,
             self.FIXTURE_THRIFT],
            capture_output=True,
            text=True,
        )
        # A crash ends in a signal on POSIX (negative return code) and in an
        # NTSTATUS or abort() code on Windows; failure() always exits with 1.
        self.assertEqual(result.returncode, 1, result.stderr)
        self.assertIn("[FAILURE:", result.stderr)
        self.assertIn("no C base type name for base type uuid", result.stderr)


if __name__ == "__main__":
    if len(sys.argv) < 2:
        print(f"Usage: {sys.argv[0]} <path-to-thrift-compiler>", file=sys.stderr)
        sys.exit(1)
    TestGeneratorError.THRIFT_COMPILER = sys.argv[1]
    sys.argv = [sys.argv[0]] + sys.argv[2:]
    unittest.main()
