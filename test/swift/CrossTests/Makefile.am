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

TESTTHRIFT=../../ThriftTest.thrift

# The test programs link the Swift runtime statically, so that they also run
# where no Swift toolchain is installed (the CI cross-test job). They are copied
# to bin/ because the build directory layout differs between SwiftPM versions.
SWIFT_BUILD = swift build --static-swift-stdlib

stubs: $(THRIFT) $(TESTTHRIFT)
	$(THRIFT) -o Sources/Common --gen swift $(TESTTHRIFT)

precross: stubs
	$(SWIFT_BUILD)
	$(MKDIR_P) bin
	cp "`$(SWIFT_BUILD) --show-bin-path`/TestServer" bin/TestServer
	cp "`$(SWIFT_BUILD) --show-bin-path`/TestClient" bin/TestClient

check: stubs

clean-local:
	$(RM) -r Sources/Common/gen-swift/ bin/ .build/

distdir:
	$(MAKE) $(AM_MAKEFLAGS) distdir-am

# test/Makefile.am distributes test/swift whole: drop what a build left in it.
dist-hook:
	$(RM) -r $(distdir)/.build $(distdir)/bin $(distdir)/Sources/Common/gen-swift

EXTRA_DIST = \
	Package.swift \
	Sources/Common/Parameters.swift \
	Sources/TestClient/main.swift \
	Sources/TestServer/main.swift \
	Sources/TestServer/ThriftTestService.swift
