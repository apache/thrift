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
# Generates Swift code for the IDL files under test/ and compiles it against
# lib/swift, one SwiftPM target per IDL file, so that a generator change that
# emits code the Swift compiler rejects is caught here.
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

targets=()
for idl in "$root"/test/*.thrift "$root"/test/v0.16/*.thrift; do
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

{
  echo '// swift-tools-version:5.9'
  echo 'import PackageDescription'
  echo
  echo 'let package = Package('
  echo '  name: "SwiftCodegenTests",'
  echo "  dependencies: [.package(path: \"$root/lib/swift\")],"
  echo '  targets: ['
  for target in "${targets[@]}"; do
    echo "    .target(name: \"$target\", dependencies: [.product(name: \"Thrift\", package: \"swift\")]),"
  done
  echo '  ]'
  echo ')'
} > "$work/Package.swift"

swift build --package-path "$work"
echo "The generated code for ${#targets[@]} IDL files compiles."
