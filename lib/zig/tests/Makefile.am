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

THRIFT = $(top_builddir)/compiler/cpp/thrift
THRIFT_TEST = $(top_srcdir)/test/ThriftTest.thrift
OPTIONAL_REQUIRED_TEST = $(top_srcdir)/test/OptionalRequiredTest.thrift
FUZZ_TEST = $(top_srcdir)/test/v0.16/FuzzTestNoUuid.thrift
CONSTANTS_DEMO_TEST = $(top_srcdir)/test/ConstantsDemo.thrift
SERVICE_INHERITANCE_TEST = $(top_srcdir)/lib/zig/tests/idl/service_inheritance.thrift
ALLOCATORLESS_UNION_TEST = $(top_srcdir)/lib/zig/tests/idl/allocatorless_union.thrift
EMPTY_UNION_TEST = $(top_srcdir)/lib/zig/tests/idl/empty_union.thrift
ONEWAY_TEST = $(top_srcdir)/lib/zig/tests/idl/oneway.thrift
DEFAULT_VALUES_TEST = $(top_srcdir)/lib/zig/tests/idl/default_values.thrift
OPTIONAL_FIELDS_TEST = $(top_srcdir)/lib/zig/tests/idl/optional_fields.thrift
UNION_VALUES_TEST = $(top_srcdir)/lib/zig/tests/idl/union_values.thrift
CONTAINER_DEFAULTS_TEST = $(top_srcdir)/lib/zig/tests/idl/container_defaults.thrift
NAME_CLASHES_TEST = $(top_srcdir)/lib/zig/tests/idl/name_clashes.thrift
NAME_CLASHES_PAYLOAD_TEST = $(top_srcdir)/lib/zig/tests/idl/payload.thrift
ENUM_ALIASES_TEST = $(top_srcdir)/lib/zig/tests/idl/enum_aliases.thrift
PRINTING_TEST = $(top_srcdir)/lib/zig/tests/idl/printing.thrift
CONTAINER_KEYS_TEST = $(top_srcdir)/lib/zig/tests/idl/container_keys.thrift
ARGS_EVOLUTION_TEST = $(top_srcdir)/lib/zig/tests/idl/args_evolution.thrift
RECURSIVE_TYPES_TEST = $(top_srcdir)/lib/zig/tests/idl/recursive_types.thrift
RECURSIVE_TEST = $(top_srcdir)/test/Recursive.thrift
REFERENCES_TEST = $(top_srcdir)/lib/zig/tests/idl/references.thrift
STRING_ESCAPES_TEST = $(top_srcdir)/lib/zig/tests/idl/string_escapes.thrift
UPPER_CASE_INCLUDES_TEST = $(top_srcdir)/lib/zig/tests/idl/UpperCaseIncludes.thrift
UPPER_CASE_INCLUDED_TESTS = $(top_srcdir)/lib/zig/tests/idl/SharedTypes.thrift $(top_srcdir)/lib/zig/tests/idl/BaseTypes.thrift $(top_srcdir)/lib/zig/tests/idl/dotted.types.thrift $(top_srcdir)/lib/zig/tests/idl/shared_types.thrift
SAME_NAME_TEST = $(top_srcdir)/lib/zig/tests/idl/same_name/common.thrift
SAME_NAME_INCLUDED_TESTS = $(top_srcdir)/lib/zig/tests/idl/same_name/other.thrift $(top_srcdir)/lib/zig/tests/idl/same_name/x/common.thrift $(top_srcdir)/lib/zig/tests/idl/same_name/y/common.thrift

stubs: $(THRIFT) $(THRIFT_TEST) $(OPTIONAL_REQUIRED_TEST) $(FUZZ_TEST) $(CONSTANTS_DEMO_TEST) $(SERVICE_INHERITANCE_TEST) $(ALLOCATORLESS_UNION_TEST) $(EMPTY_UNION_TEST) $(ONEWAY_TEST) $(DEFAULT_VALUES_TEST) $(OPTIONAL_FIELDS_TEST) $(UNION_VALUES_TEST) $(CONTAINER_DEFAULTS_TEST) $(NAME_CLASHES_TEST) $(NAME_CLASHES_PAYLOAD_TEST) $(UPPER_CASE_INCLUDES_TEST) $(UPPER_CASE_INCLUDED_TESTS) $(ENUM_ALIASES_TEST) $(PRINTING_TEST) $(CONTAINER_KEYS_TEST) $(ARGS_EVOLUTION_TEST) $(STRING_ESCAPES_TEST) $(RECURSIVE_TYPES_TEST) $(RECURSIVE_TEST) $(REFERENCES_TEST) $(SAME_NAME_TEST) $(SAME_NAME_INCLUDED_TESTS)
	$(MKDIR_P) gen-zig
	$(THRIFT) -out gen-zig --gen zig $(THRIFT_TEST)
	$(THRIFT) -out gen-zig --gen zig $(OPTIONAL_REQUIRED_TEST)
	$(THRIFT) -out gen-zig --gen zig $(FUZZ_TEST)
	$(THRIFT) -out gen-zig --gen zig $(CONSTANTS_DEMO_TEST)
	$(THRIFT) -out gen-zig --gen zig $(SERVICE_INHERITANCE_TEST)
	$(THRIFT) -out gen-zig --gen zig $(ALLOCATORLESS_UNION_TEST)
	$(THRIFT) -out gen-zig --gen zig $(EMPTY_UNION_TEST)
	$(THRIFT) -out gen-zig --gen zig $(ONEWAY_TEST)
	$(THRIFT) -out gen-zig --gen zig $(DEFAULT_VALUES_TEST)
	$(THRIFT) -out gen-zig --gen zig $(OPTIONAL_FIELDS_TEST)
	$(THRIFT) -out gen-zig --gen zig $(UNION_VALUES_TEST)
	$(THRIFT) -out gen-zig --gen zig $(CONTAINER_DEFAULTS_TEST)
	$(THRIFT) -r -out gen-zig --gen zig $(NAME_CLASHES_TEST)
	$(THRIFT) -r -out gen-zig --gen zig $(UPPER_CASE_INCLUDES_TEST)
	$(THRIFT) -out gen-zig --gen zig $(ENUM_ALIASES_TEST)
	$(THRIFT) -out gen-zig --gen zig $(PRINTING_TEST)
	$(THRIFT) -out gen-zig --gen zig $(CONTAINER_KEYS_TEST)
	$(THRIFT) -out gen-zig --gen zig $(ARGS_EVOLUTION_TEST)
	$(THRIFT) -out gen-zig --gen zig $(STRING_ESCAPES_TEST)
	$(THRIFT) -out gen-zig --gen zig $(RECURSIVE_TYPES_TEST)
	$(THRIFT) -out gen-zig --gen zig $(RECURSIVE_TEST)
	$(THRIFT) -out gen-zig --gen zig $(REFERENCES_TEST)
	$(THRIFT) -r -out gen-zig --gen zig $(SAME_NAME_TEST)

style-local:
	$(ZIG) fmt --check src
	$(ZIG) fmt --check build.zig

check-local: stubs
	$(ZIG) build test --summary all

clean-local:
	$(RM) -r .zig-cache
	$(RM) -r gen-zig/*

distdir:
	$(MAKE) $(AM_MAKEFLAGS) distdir-am

EXTRA_DIST = \
	build.zig \
	idl \
	src
