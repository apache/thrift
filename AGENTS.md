<!--
Licensed to the Apache Software Foundation (ASF) under one
or more contributor license agreements. See the NOTICE file
distributed with this work for additional information
regarding copyright ownership. The ASF licenses this file
to you under the Apache License, Version 2.0 (the
"License"); you may not use this file except in compliance
with the License. You may obtain a copy of the License at

  http://www.apache.org/licenses/LICENSE-2.0

Unless required by applicable law or agreed to in writing,
software distributed under the License is distributed on an
"AS IS" BASIS, WITHOUT WARRANTIES OR CONDITIONS OF ANY
KIND, either express or implied. See the License for the
specific language governing permissions and limitations
under the License.
-->

# Apache Thrift

## 1. Licensing

Check [ASF categories](https://www.apache.org/legal/resolved.html) before adding
dependencies, snippets or binaries. Reject Category X and flag Apache 2.0
conflicts. Update [LICENSE and NOTICE](https://www.apache.org/dev/licensing-howto.html)
as required. Include doubtful notices for review.

## 2. Issues

Apply §6 first. Search Jira and open or closed PRs by symptom and file.
Significant changes need THRIFT tickets. Write failing tests before fixes.

## 3. Pull requests

Follow [CONTRIBUTING.md](CONTRIBUTING.md) for standalone PRs, squash and `Client:`.
Unless requested, avoid direct master commits, unrelated changes, CHANGES.md
and version edits. Run `make style`. Complete the [template](.github/pull_request_template.md).

## 4. AI

Disclose any AI tool and version in the PR and a `Generated-by:` or
`Co-Authored-By:` trailer. Flag substantial generated blocks. Declare non-use
when applicable. Authors own review and testing. Exclude internal links,
session URLs and session trailers from commits, PRs, Jira and email.

## 5. Bindings

Apply this guide and `lib/<lang>` AGENTS.md and CLAUDE.md also under
`test/<lang>` and `tutorial/<lang>`. Combine local rules. Closest wins conflicts.

## 6. Security

Follow [SECURITY.md](SECURITY.md). Report privately to security@apache.org.
Use neutral functional wording in public commits, PRs and comments.
Read the [threat model](doc/thrift-threat-model.md) before proposing mitigations
or defaults for transport limits, TLS, authentication, serialization bounds
or team-flagged changes. Verify reachability, exploitability and component
claims empirically on the specific release.

## 7. Verification

Include tests and before/after results. Cite new tests in named CI job logs
or reports. Mark gaps. Local `ctest -N` and `lib/java/build/test-results/test`
cannot prove CI execution. Compiler CI uses `-DBUILD_LIBRARIES=OFF`, so
`compiler/cpp/test/compiler` cannot require an installed thrift package.

Inspect generated code first. Explain every generator diff hunk in the PR.
Compare `test/ThriftTest.thrift` before and after. For c_glib, perl, erl and dart
use `test/v0.16/ThriftTest.thrift` (no uuid). Update and check `tutorial/<lang>`
for signature changes. Only netstd runs both ends together in CI.
`lib-cpp-without-boost` builds C++ overrides. Port behavior changes to affected
bindings or file and cite a Jira ticket.

For prose-only edits to existing docs end commit subject and PR title with
`[skip ci]`. Push alone. Check `git log --format=%B` and PR text for session
links manually.

Remove it for other changes or doubt, including comments, build, packaging,
workflows, tests, fixtures like `compiler/cpp/test/compiler/DocTest.md`,
file additions, removals or renames. Check EXTRA_DIST and package manifests.
Keep markers out of PR descriptions and other commit messages, even quoted.
Squashes can copy them. Variants include `[ci skip]`, `[no ci]`,
`[skip actions]` and `[actions skip]`.
