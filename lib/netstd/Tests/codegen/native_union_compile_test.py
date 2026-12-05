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

"""Compile native models and consumers with real SDKs, without adding NuGet dependencies.

Run in build.yml / lib-netstd-codegen (net10), which installs both SDK 10 and 11.
The compiler-only CMake job deliberately does not run these tests.
"""
import re
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path


class NativeUnionCompileTest(unittest.TestCase):
    compiler = None
    root = Path(__file__).resolve().parents[4]

    @classmethod
    def run_command(cls, args):
        return subprocess.run([str(a) for a in args], capture_output=True, text=True, timeout=180)

    @classmethod
    def setUpClass(cls):
        cls.directory = tempfile.TemporaryDirectory(prefix="thrift-native-compile-")
        cls.addClassCleanup(cls.directory.cleanup)
        cls.path = Path(cls.directory.name)
        sdks = cls.run_command(['dotnet', '--list-sdks'])
        cls.sdks = {}
        for version, location in re.findall(r'^(\S+) \[(.+)\]$', sdks.stdout, re.M):
            cls.sdks[int(version.split('.')[0])] = Path(location) / version
        for version in (10, 11):
            if version not in cls.sdks:
                raise RuntimeError('SDK %s is required; installed SDKs: %s' % (version, sdks.stdout))
        cls.references = {}
        for tfm, pack, version in [('net10.0', 'Microsoft.NETCore.App.Ref', '10'),
                                    ('net11.0', 'Microsoft.NETCore.App.Ref', '11'),
                                    ('netstandard2.1', 'NETStandard.Library.Ref', '2')]:
            packs = cls.sdks[11].parents[1] / 'packs' / pack
            refs = sorted(packs.glob(version + '.*/ref/' + tfm),
                          key=lambda p: (tuple(int(n) for n in p.parents[1].name.split('-')[0].split('.')),
                                         '-' not in p.parents[1].name, p.parents[1].name))
            if not refs:
                raise RuntimeError('Missing reference pack for ' + tfm)
            output = cls.path / tfm
            result = cls.run_command(['dotnet', 'build', cls.root / 'lib/netstd/Thrift/Thrift.csproj',
                                      '-f', tfm, '-o', output, '-v', 'quiet', '-m:1', '-nr:false',
                                      '-p:CopyLocalLockFileAssemblies=true'])
            if result.returncode:
                raise RuntimeError(result.stdout + result.stderr)
            cls.references[tfm] = list(refs[-1].glob('*.dll')) + list(output.glob('*.dll'))

    def setUp(self):
        self.work = self.path / self._testMethodName
        self.work.mkdir()
        self.counter = 0

    def generate(self, schema=None, options='net11', source=None):
        self.counter += 1
        output = self.work / str(self.counter)
        output.mkdir()
        if source is None:
            source = output / 'model.thrift'
            source.write_text('namespace netstd Example\n' + schema)
        result = self.run_command([self.compiler, '-r', '--gen', 'netstd:' + options,
                                   '-out', output, source])
        self.assertEqual(0, result.returncode, result.stdout + result.stderr)
        return list(output.rglob('*.cs'))

    def compile(self, sources, tfm='net11.0', sdk=11, references=(), diagnostic=None):
        self.counter += 1
        output = self.work / ('assembly%s.dll' % self.counter)
        defines = [] if tfm == 'netstandard2.1' else ['-define:' + tfm.split('.')[0].upper() + '_0_OR_GREATER']
        response = self.work / ('compile%s.rsp' % self.counter)
        args = ['-nologo', '-target:library', '-langversion:' + ('14' if sdk == 10 else '15'), '-nullable:enable',
                '-warnaserror+', '-out:"%s"' % output] + defines
        args += ['-r:"%s"' % p for p in self.references[tfm] + list(references)]
        args += ['"%s"' % p for p in sources]
        response.write_text('\n'.join(args))
        result = self.run_command(['dotnet', self.sdks[sdk] / 'Roslyn/bincore/csc.dll', '@' + str(response)])
        log = result.stdout + result.stderr
        if diagnostic:
            self.assertNotEqual(0, result.returncode, log)
            self.assertIn('error ' + diagnostic + ':', log)
        else:
            self.assertEqual(0, result.returncode, log)
            self.assertNotIn('warning CS', log)
        return output

    def consumer(self, code, references, diagnostic=None):
        source = self.work / 'Consumer.cs'
        source.write_text('using Example; public static class Consumer { ' + code + ' }')
        return self.compile([source], references=references, diagnostic=diagnostic)

    def test_codegen_target_matrix(self):
        schema = self.root / 'lib/netstd/Tests/Thrift.Compile.Tests/NativeUnions.thrift'
        compatibility = Path(__file__).with_name('UnionAttribute.cs')
        for target, isolated in ((t, i) for t in ('net10', 'net11') for i in ('', ',isolated')):
            with self.subTest(target=target, isolated=isolated):
                sources = self.generate(options=target + isolated, source=schema)
                if target == 'net10':
                    # No attribute is generated, and the old framework does not provide it.
                    self.compile(sources, tfm='net10.0', diagnostic='CS0234')
                sources.append(compatibility)
                self.compile(sources, tfm=target + '.0')

    def test_consumer_diagnostics(self):
        for mode in ('typed', 'tagged'):
            with self.subTest(mode=mode):
                model = self.compile(self.generate('union U {1:string text,2:i64 number}',
                                                   'net11,native_union=' + mode))
                text_type = 'string' if mode == 'typed' else 'U.Text'
                number_type = 'long' if mode == 'typed' else 'U.Number'
                text_value = '"hi"' if mode == 'typed' else 'new U.Text("hi")'
                arms = text_type + ' t => 1, ' + number_type + ' n => 2'
                self.consumer('public static int Match(U u) => u switch { ' + arms + ' };'
                              'public static U Make() => ' + text_value + ';', [model])
                self.consumer('public static int Match(U u) => u switch { ' + text_type + ' t => 1 };',
                              [model], 'CS8509')
                self.consumer('public static U Make() => true;', [model], 'CS0029')
                self.consumer('public static int Match(U u) => u switch { ' + arms + ', bool b => 3 };',
                              [model], 'CS8121')
                self.consumer('public static U Make(' + text_type + '? value) => new U(value);',
                              [model], 'CS8604')
                self.consumer('public static short Id(U? u) => u.FieldId;', [model], 'CS8602')
                self.consumer('public static U Make() => null;', [model], 'CS8603')
                self.consumer('public static int Match(U? u) => u switch { ' + arms + ', null => 0 };', [model])
                self.consumer('public static U Make() => new U();', [model], 'CS1729')
                self.consumer('public static void Set(U u) { u.Value = "other"; }', [model], 'CS0200')
                self.consumer('public static void Set(U u) { u.FieldId = 2; }', [model], 'CS0200')
                if mode == 'tagged':
                    self.consumer('public static void Set(U.Text t) { t.Data = "other"; }', [model], 'CS0200')

    def test_aliases_containers_and_keywords_compile(self):
        schemas = [
            'typedef i64 A typedef A B enum First {X=1} enum Second {Y=1} '
            'union U {1:B number,2:First a,3:Second b,4:binary blob,5:list<byte> bytes,'
            '6:set<A> ids,7:map<string,list<B>> nested}',
            'union class {1:string namespace,2:i64 event} '
            'union U {1:class class,2:string string}',
        ]
        for schema in schemas:
            for mode in ('typed', 'tagged'):
                with self.subTest(schema=schema, mode=mode):
                    self.compile(self.generate(schema, 'net11,native_union=' + mode))
        for fields in ('1:i64 a,2:A b', '1:B a,2:A b', '1:set<A> a,2:set<i64> b',
                       '1:list<B> a,2:list<i64> b', '1:map<A,list<B>> a,2:map<i64,list<i64>> b'):
            self.compile(self.generate('typedef i64 A typedef A B union U {' + fields + '}',
                                       'net11,native_union=tagged'))

    def test_tagged_self_reference_and_no_deepcopy(self):
        self.compile(self.generate('union U {1:U recursive,2:string text}', 'net11,native_union=tagged'))
        for mode in ('typed', 'tagged'):
            model = self.compile(self.generate('union U {1:list<string> items}',
                                               'net11,native_union=' + mode + ',no_deepcopy'))
            self.consumer('public static object Copy(U u) => u.DeepCopy();', [model], 'CS1061')

    def test_renaming_and_reordering_preserve_typed_consumer(self):
        for fields in ('1:string old_name,17:i64 number', '17:i64 renamed_number,1:string renamed'):
            model = self.compile(self.generate('union U {' + fields + '}', 'net11,native_union=typed'))
            self.consumer('public static U Make() => "hello"; '
                          'public static long Match(U u) => u switch {string s => s.Length, long n => n};', [model])
        model = self.compile(self.generate('union U {1:string text,17:i64 number,29:bool added}',
                                           'net11,native_union=typed'))
        self.consumer('public static long Match(U u) => u switch {string s => s.Length, long n => n};',
                      [model], 'CS8509')

    def test_tagged_rename_changes_source_case_names(self):
        model = self.compile(self.generate('union U {1:string before,17:i64 number}',
                                           'net11,native_union=tagged'))
        consumer = 'public static U Make() => new U.Before("hello");'
        self.consumer(consumer, [model])
        renamed = self.compile(self.generate('union U {17:i64 number,1:string after}',
                                             'net11,native_union=tagged'))
        self.consumer(consumer, [renamed], 'CS0426')

    def test_old_compiler_netstandard_model_new_consumer(self):
        sources = self.generate('union U {1:string text,17:i64 number}', 'native_union=typed')
        sources.append(Path(__file__).with_name('UnionAttribute.cs'))
        model = self.compile(sources, tfm='netstandard2.1', sdk=10)
        self.consumer('public static U Make() => "hello"; '
                      'public static long Match(U u) => u switch {string s => s.Length, long n => n};', [model])


if __name__ == '__main__':
    NativeUnionCompileTest.compiler = str(Path(sys.argv.pop(1)).resolve())
    unittest.main()
