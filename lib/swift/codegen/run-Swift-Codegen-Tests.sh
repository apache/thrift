#!/usr/bin/env bash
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
# Generates Swift code for the IDL files under test/ and in this directory and
# compiles it against lib/swift, one SwiftPM target per IDL file, so that a
# generator change that emits code the Swift compiler rejects is caught here.
# Then runs CodegenTests/, the tests of what the generated code does.
#
# usage: run-Swift-Codegen-Tests.sh [path/to/thrift]
#   Without an argument, compiler/cpp/thrift is used if it has been built,
#   otherwise thrift from the PATH.

set -euo pipefail

here="$(cd "$(dirname "$0")" && pwd)"
root="$(cd "$here/../../.." && pwd)"

thrift="${1:-}"
if [ -z "$thrift" ]; then
  if [ -x "$root/compiler/cpp/thrift" ]; then
    thrift="$root/compiler/cpp/thrift"
  else
    thrift="thrift"
  fi
fi

work="$(mktemp -d "${TMPDIR:-/tmp}/swift-codegen.XXXXXX")"
trap 'rm -rf "$work"' EXIT

# These IDL files are meant to be rejected by the compiler.
skip=" BrokenConstants.thrift "

# The IDL files in this directory are for Swift only. The codegen tests of other
# languages take every .thrift file in the repository, hence the extension .in.
mkdir -p "$work/codegen" "$work/namespaced"
for idl in "$here"/*.thrift.in; do
  cp "$idl" "$work/codegen/$(basename "$idl" .in)"
done
for idl in "$here"/namespaced/*.thrift.in; do
  cp "$idl" "$work/namespaced/$(basename "$idl" .in)"
done

targets=()
for idl in "$root"/test/*.thrift "$root"/test/v0.16/*.thrift "$work"/codegen/*.thrift; do
  name="$(basename "$idl")"
  case "$skip" in
    *" $name "*) continue ;;
  esac
  dir="$(basename "$(dirname "$idl")")"
  target="Gen_$(printf '%s_%s' "$dir" "${name%.thrift}" | tr -c 'A-Za-z0-9_' '_')"
  mkdir -p "$work/Sources/$target"
  echo "Generating $target from ${idl#"$root"/}"
  "$thrift" --gen swift -r -out "$work/Sources/$target" "$idl"
  targets+=("$target")
done

# The options of the generator, all at once. With namespaced, every IDL file is a
# module of its own, with the name of its namespace swift or of the file.
"$thrift" --gen swift:namespaced,async_clients,debug_descriptions,safe_enums -r \
  -out "$work/Sources" "$work/codegen/CodegenTest.thrift"

# These have types with the same names in different files, so they need modules.
"$thrift" --gen swift:namespaced,async_clients -r \
  -out "$work/Sources" "$work/namespaced/Shop.thrift"

mkdir -p "$work/Tests"
cp -R "$here/CodegenTests" "$work/Tests/"
# The tests need the generated modules that they import.
tested="$(sed -n 's/^import \(Gen_.*\)$/"\1"/p' "$here"/CodegenTests/*.swift |
  sort -u | paste -sd, -)"

{
  echo '// swift-tools-version:5.9'
  echo 'import PackageDescription'
  echo
  echo 'let package = Package('
  echo '  name: "SwiftCodegenTests",'
  echo "  dependencies: [.package(path: \"$root/lib/swift\")],"
  echo '  targets: ['
  thrift='.product(name: "Thrift", package: "swift")'
  # An app can be built without the names of its properties, to make it smaller.
  settings='swiftSettings: [.unsafeFlags(["-Xfrontend", "-disable-reflection-metadata"])]'
  for target in "${targets[@]}"; do
    echo "    .target(name: \"$target\", dependencies: [$thrift], $settings),"
  done
  echo "    .target(name: \"Codegen_Shared\", dependencies: [$thrift],"
  echo "      path: \"Sources/Codegen.Shared\"),"
  echo "    .target(name: \"Codegen_Base\", dependencies: [$thrift, \"Codegen_Shared\"],"
  echo "      path: \"Sources/Codegen.Base\"),"
  echo "    .target(name: \"CodegenTest\", dependencies: [$thrift, \"Codegen_Base\"]),"
  for target in Feed Tweet user; do
    echo "    .target(name: \"$target\", dependencies: [$thrift]),"
  done
  echo "    .target(name: \"Codegen_Shop\", dependencies: [$thrift, \"Feed\", \"Tweet\", \"user\"],"
  echo "      path: \"Sources/Codegen.Shop\"),"
  echo "    .testTarget(name: \"CodegenTests\", dependencies: [$thrift, \"CodegenTest\","
  echo "      \"Codegen_Shop\", $tested]),"
  echo '  ]'
  echo ')'
} > "$work/Package.swift"

swift build --build-tests --package-path "$work"
echo "The generated code for ${#targets[@]} IDL files compiles."
swift test --skip-build --package-path "$work"
