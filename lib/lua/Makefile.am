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

AUTOMAKE_OPTIONS = subdir-objects nostdinc

SUBDIRS = .

lib_LTLIBRARIES = \
			libluasocket.la \
			liblualongnumber.la \
			libluabpack.la \
			libluabitwise.la

libluasocket_la_SOURCES = \
			src/luasocket.c \
			src/usocket.c

nobase_include_HEADERS = src/socket.h

libluasocket_la_CPPFLAGS = $(AM_CPPFLAGS) $(LUA_INCLUDE) -DLUA_COMPAT_MODULE
libluasocket_la_LDFLAGS = $(AM_LDFLAGS)
libluasocket_la_LIBADD = $(LUA_LIB) -lm

libluabpack_la_SOURCES = src/luabpack.c

libluabpack_la_CPPFLAGS = $(AM_CPPFLAGS) $(LUA_INCLUDE) -DLUA_COMPAT_MODULE
libluabpack_la_LDFLAGS = $(AM_LDFLAGS)
libluabpack_la_LIBADD = liblualongnumber.la $(LUA_LIB) -lm

libluabitwise_la_SOURCES = src/luabitwise.c

libluabitwise_la_CPPFLAGS = $(AM_CPPFLAGS) $(LUA_INCLUDE) -DLUA_COMPAT_MODULE
libluabitwise_la_LDFLAGS = $(AM_LDFLAGS)
libluabitwise_la_LIBADD = $(LUA_LIB) -lm

liblualongnumber_la_SOURCES = \
		src/lualongnumber.c \
		src/longnumberutils.c

liblualongnumber_la_CPPFLAGS = $(AM_CPPFLAGS) $(LUA_INCLUDE) -DLUA_COMPAT_MODULE
liblualongnumber_la_LDFLAGS = $(AM_LDFLAGS)
liblualongnumber_la_LIBADD = $(LUA_LIB) -lm

distdir:
	$(MAKE) $(AM_MAKEFLAGS) distdir-am

# The Lua modules are required by their bare name (e.g. require 'TTransport'),
# so they install flat into luadir. dist_ keeps them in the release tarball too.
dist_lua_DATA = \
		TBinaryProtocol.lua \
		TBufferedTransport.lua \
		TCompactProtocol.lua \
		TFramedTransport.lua \
		Thrift.lua \
		THttpTransport.lua \
		TJsonProtocol.lua \
		TMemoryBuffer.lua \
		TProtocol.lua \
		TServer.lua \
		TSocket.lua \
		TTransport.lua

EXTRA_DIST = \
		coding_standards.md \
		test/RecursionDepth.thrift \
		test/test_recursion_depth.lua \
		test/RaisedException.thrift \
		test/test_raised_exception.lua \
		test/test_http_headers.lua \
		test/test_simple_server.lua \
		test/test_frame_and_string_limits.lua \
		test/test_container_limits.lua \
		test/test_json_escapes.lua \
		test/test_tobject_new.lua \
		test/test_socket_write.lua \
		test/test_socket_timeout.lua \
		test/test_longnumber_arith.lua

THRIFT = $(top_builddir)/compiler/cpp/thrift

# test_socket_send, test_socket_accept and test_socket_flags compile usocket.c into themselves,
# with send(), accept(), select() and fcntl() replaced by scripted stand-ins, so they
# need neither Lua nor a network.
check_PROGRAMS = test/test_socket_send test/test_socket_accept test/test_socket_flags
test_test_socket_send_SOURCES = test/test_socket_send.c
test_test_socket_accept_SOURCES = test/test_socket_accept.c
test_test_socket_flags_SOURCES = test/test_socket_flags.c

# test_recursion_depth.lua loads its generated types from gen-lua/ next to it.
test/gen-lua/RecursionDepth_ttypes.lua: test/RecursionDepth.thrift $(THRIFT)
	$(THRIFT) -o test --gen lua test/RecursionDepth.thrift

# test_raised_exception.lua loads its generated service from gen-lua/ too.
test/gen-lua/RaisedException_Raiser.lua: test/RaisedException.thrift $(THRIFT)
	$(THRIFT) -o test --gen lua test/RaisedException.thrift

check-local: test/gen-lua/RecursionDepth_ttypes.lua test/gen-lua/RaisedException_Raiser.lua
	$(LUA) test/test_recursion_depth.lua
	$(LUA) test/test_raised_exception.lua
	$(LUA) test/test_http_headers.lua
	$(LUA) test/test_simple_server.lua
	$(LUA) test/test_frame_and_string_limits.lua
	$(LUA) test/test_container_limits.lua
	$(LUA) test/test_json_escapes.lua
	$(LUA) test/test_tobject_new.lua
	$(LUA) test/test_socket_write.lua
	$(LUA) test/test_socket_timeout.lua
	$(LUA) test/test_longnumber_arith.lua
	./test/test_socket_send
	./test/test_socket_accept
	./test/test_socket_flags

clean-local:
	$(RM) -r test/gen-lua
