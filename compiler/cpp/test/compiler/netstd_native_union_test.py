#!/usr/bin/env python3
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

"""Native union generation and diagnostics; requires only the compiler and Python."""
from pathlib import Path
import re
import subprocess
import sys
import tempfile
import unittest


class NativeUnionTest(unittest.TestCase):
    compiler = None

    def setUp(self):
        self.directory = tempfile.TemporaryDirectory()
        self.addCleanup(self.directory.cleanup)
        self.path = Path(self.directory.name)

    def generate(self, schema, options="netstd:net11", error=None):
        source = self.path / "model.thrift"
        source.write_text("namespace netstd Example\n" + schema)
        result = subprocess.run([self.compiler, "-r", "--gen", options, "-out",
                                 str(self.path), str(source)], capture_output=True, text=True)
        if error:
            self.assertNotEqual(result.returncode, 0)
            self.assertIn(error, result.stdout + result.stderr)
            return ""
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        return (self.path / "Example/U.cs").read_text()

    def test_precedence(self):
        for global_mode, inherited in [("", "struct"), (",union", "legacy"),
                                       (",native_union=typed", "typed"),
                                       (",native_union=tagged", "tagged")]:
            for annotation in [None, "typed", "tagged", "legacy", "struct"]:
                with self.subTest(global_mode=global_mode, annotation=annotation):
                    schema = "union U {1:string text, 2:i64 number}"
                    if annotation:
                        schema += ' (netstd.native_union = "' + annotation + '")'
                    source = self.generate(schema, "netstd:net11" + global_mode)
                    mode = annotation or inherited
                    self.assertEqual("Runtime.CompilerServices.Union]" in source,
                                     mode in ("typed", "tagged"))
                    self.assertEqual("public abstract partial class U" in source, mode == "legacy")
                    self.assertEqual("public sealed class Text" in source, mode == "tagged")
                    self.assertEqual("class U : TBase" in source, mode == "struct")

    def test_explicit_legacy_modes_preserve_complete_output(self):
        declaration = 'union U {1:string text,2:i64 number}'
        uses = (' const U initial={"text":"hello"}'
                ' struct Envelope {1:optional U value,2:list<U> values}'
                ' service Echo { U echo(1:U value) }')
        for target in ('', 'net10', 'net11'):
            for mode, option in (('struct', ''), ('legacy', 'union')):
                with self.subTest(target=target, mode=mode):
                    self.generate(declaration + uses, 'netstd:' + ','.join(filter(None, (target, option))))
                    baseline = {p.name: p.read_bytes() for p in (self.path / 'Example').glob('*.cs')}
                    for global_mode in ('typed', 'tagged'):
                        self.generate(declaration + ' (netstd.native_union="' + mode + '")' + uses,
                                      'netstd:' + ','.join(filter(None, (target, 'native_union=' + global_mode))))
                        generated = {p.name: p.read_bytes() for p in (self.path / 'Example').glob('*.cs')}
                        self.assertEqual(baseline, generated)

    def test_included_container_deepcopy(self):
        (self.path / "included.thrift").write_text(
            "namespace netstd Example\nstruct Shared {1:list<string> values}\n")
        source = self.generate('include "included.thrift"\n'
                               'union U {1:list<string> values,2:included.Shared shared}',
                               "netstd:net11,native_union=typed")
        self.assertIn("includedExtensions.DeepCopy(", source)

    def test_duplicate_resolved_types(self):
        for schema in ["union U {1:string a,2:string b}",
                       "typedef i64 A typedef i64 B union U {1:A a,2:B b}",
                       "typedef i64 A union U {1:A a,2:i64 b}",
                       "typedef i64 A typedef A B union U {1:A a,2:B b}",
                       "typedef i64 A union U {1:list<A> a,2:list<i64> b}",
                       "typedef i64 A union U {1:set<A> a,2:set<i64> b}",
                       "typedef i64 A union U {1:map<string,A> a,2:map<string,i64> b}",
                       "union U {1:list<string> a,2:list<string> b}",
                       "union U {1:map<string,list<i64>> a,2:map<string,list<i64>> b}"]:
            with self.subTest(schema=schema):
                self.generate(schema, "netstd:net11,native_union=typed", "same C# type")
                self.generate(schema, "netstd:net11,native_union=tagged")

    def test_annotations_and_options_are_validated(self):
        self.generate("union U {1:i64 x}", "netstd:native_union=invalid", "netstd:native_union must be typed or tagged")
        self.generate('union U {1:i64 x} (netstd.native_union="invalid")', error="netstd.native_union")
        self.generate('union U {1:i64 x} (netstd.native_union="typed",netstd.native_union="tagged")',
                      error="netstd.native_union")
        self.generate("union U {1:i64 x}", "netstd:union,native_union=typed", "cannot combine")
        self.generate("union U {}", "netstd:native_union=typed", "at least one")

    def test_empty_options_and_self_reference(self):
        self.generate("union U {1:i64 x}", "netstd:native_union=",
                      "netstd:native_union must be typed or tagged")
        self.generate('union U {1:i64 x} (netstd.native_union="")',
                      error="netstd.native_union on U must occur once and be typed, tagged, legacy or struct")
        self.generate("union U {1:U recursive}", "netstd:native_union=typed",
                      "a typed case cannot be the union itself; use tagged representation")
        self.generate("union U {1:U recursive}", "netstd:native_union=tagged")

    def test_annotation_is_local(self):
        schema = 'union U {1:i64 x} union Neighbor {1:string text}'
        for options in ("netstd:net11", "netstd:net11,union"):
            self.generate(schema, options)
            before = (self.path / "Example/Neighbor.cs").read_text()
            self.generate(schema.replace('} union', '} (netstd.native_union="typed") union'), options)
            # Temporary names are numbered across all declarations in a program.

            def normalize(text):
                return re.sub(r"\btmp\d+\b", "tmp", text)
            self.assertEqual(normalize(before), normalize((self.path / "Example/Neighbor.cs").read_text()))

    def test_other_generator_ignores_annotation(self):
        source = self.path / "model.thrift"
        outputs = []
        for annotation in ('', ' (netstd.native_union="typed")'):
            source.write_text('union U {1:string text,2:i64 number}' + annotation)
            result = subprocess.run([self.compiler, '--gen', 'py', '-out', str(self.path),
                                     str(source)], capture_output=True, text=True)
            self.assertEqual(0, result.returncode, result.stdout + result.stderr)
            outputs.append({p.relative_to(self.path / 'model'): p.read_bytes()
                            for p in (self.path / 'model').rglob('*.py')})
        self.assertTrue(outputs[0])
        self.assertEqual(*outputs)

    def test_union_name_collisions(self):
        for name in ('Value', 'FieldId', 'ReadAsync', 'WriteAsync', 'DeepCopy', 'Equals',
                     'GetHashCode', 'ToString', 'GetType', 'ReferenceEquals', 'MemberwiseClone', 'Finalize'):
            for mode in ('typed', 'tagged'):
                with self.subTest(name=name, mode=mode):
                    self.generate('union ' + name + ' {1:string text}', 'netstd:native_union=' + mode,
                                  'name conflicts with a generated member: ' + name)

    def test_wrapper_collisions(self):
        for fields in ["1:string value", "1:i64 field_id", "1:i64 u", "1:string data",
                       "1:i64 get_type", "1:string foo_bar,2:i64 FooBar",
                       "1:i64 read_async", "1:i64 write_async", "1:i64 deep_copy",
                       "1:i64 equals", "1:i64 get_hash_code", "1:i64 to_string",
                       "1:i64 reference_equals", "1:i64 memberwise_clone", "1:i64 finalize",
                       "1:i64 TProtocol", "1:i64 TProtocolUtil", "1:i64 TProtocolException",
                       "1:i64 TType", "1:i64 TStruct", "1:i64 TField", "1:i64 TList",
                       "1:i64 TMap", "1:i64 TSet", "1:i64 Task", "1:i64 CancellationToken"]:
            with self.subTest(fields=fields):
                self.generate("union U {" + fields + "}", "netstd:net11,native_union=tagged", "case name")

    def test_no_deepcopy(self):
        for mode in ["typed", "tagged"]:
            source = self.generate("union U {1:list<string> values}",
                                   "netstd:native_union=" + mode + ",no_deepcopy")
            self.assertNotIn("public U DeepCopy(", source)
            self.assertIn("ReadAsync(", source)

    def test_field_rename_preserves_typed_constructors(self):
        before = self.generate("union U {1:string before,2:i64 other}", "netstd:native_union=typed")
        after = self.generate("union U {1:string after,2:i64 renamed}", "netstd:native_union=typed")

        def constructors(text):
            return [line.strip() for line in text.splitlines() if "public U(" in line]
        self.assertEqual(constructors(before), constructors(after))
        self.assertIn("public U(string value)", before)
        self.assertNotIn("class UnionAttribute", before)
        self.assertNotIn("IUnion", before)

    def test_included_type_identity(self):
        for name in ("a", "b"):
            (self.path / (name + ".thrift")).write_text("namespace netstd Same\nstruct Item {1:i64 id}")
        self.generate('include "a.thrift" include "b.thrift" union U {1:a.Item a,2:b.Item b}',
                      "netstd:net11,native_union=typed", "same C# type")

    def test_distinct_enum_and_container_types(self):
        self.generate("enum A {X=1} enum B {Y=1} union U {1:A a,2:B b,3:binary data,4:list<byte> values}",
                      "netstd:native_union=typed")

    def test_invalid_native_constant(self):
        for literal in ["{}", '{"a":1,"b":"two"}']:
            self.generate("union U {1:i64 a,2:string b} const U value=" + literal,
                          "netstd:net11,native_union=typed", "exactly one")

    def test_native_constant_with_legacy_payload(self):
        for mode in ["typed", "tagged"]:
            with self.subTest(mode=mode):
                self.generate('union L {1:string text} (netstd.native_union="legacy")\n'
                              'typedef L Alias\n'
                              'union U {1:Alias legacy,2:string text}\n'
                              'const U v = {"legacy":{"text":"hi"}}\n'
                              'const list<U> values = [{"legacy":{"text":"nested"}}]',
                              "netstd:net11,native_union=" + mode)
                constants = (self.path / "Example/model.Constants.cs").read_text()
                self.assertIn("new global::Example.L.@text(", constants)
                self.assertNotIn('.Text = ', constants)


if __name__ == "__main__":
    NativeUnionTest.compiler = sys.argv.pop(1)
    unittest.main()
