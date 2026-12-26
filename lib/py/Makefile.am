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
AUTOMAKE_OPTIONS = serial-tests
DESTDIR ?= /

if WITH_PY3
py3-build:
	$(PYTHON3) setup.py build
py3-test: py3-build
	$(PYTHON3) test/thrift_json.py
	$(PYTHON3) test/thrift_transport.py
	$(PYTHON3) test/test_nonblocking_server_frame_size.py
	$(PYTHON3) test/test_nonblocking_server_read_buffer.py
	$(PYTHON3) test/test_nonblocking_server_select_progress.py
	$(PYTHON3) test/test_process_pool_server_respawn.py
	$(PYTHON3) test/test_sslsocket.py
	$(PYTHON3) test/test_ssl_server_handshake.py
	$(PYTHON3) test/thrift_TBinaryProtocol.py
	$(PYTHON3) test/thrift_THeaderProtocol.py
	$(PYTHON3) test/thrift_TZlibTransport.py
	$(PYTHON3) test/test_twisted_frame_size.py
	$(PYTHON3) test/thrift_TCompactProtocol.py
	$(PYTHON3) test/thrift_TNonblockingServer.py
	$(PYTHON3) test/test_http_server_body_size.py
	$(PYTHON3) test/test_http_server_content_length.py
	$(PYTHON3) test/thrift_TSerializer.py
	$(PYTHON3) test/test_recursion_depth.py
	$(PYTHON3) test/test_container_sizing.py
	$(PYTHON3) test/test_protocol_string_length_limit.py
	$(PYTHON3) test/test_json_protocol_malformed.py
	$(PYTHON3) test/test_framed_frame_size.py
	$(PYTHON3) test/test_sasl_frame_size.py
	$(PYTHON3) test/test_sasl_transport.py
	$(PYTHON3) test/test_tornado_frame_size.py
	$(PYTHON3) test/test_json_numeric_eof.py
	$(PYTHON3) test/test_server_handler_errors.py
else
py3-build:
py3-test:
endif

all-local: py3-build
	$(PYTHON) setup.py build
	${THRIFT} --gen py test/test_thrift_file/TestServer.thrift
	${THRIFT} --gen py ../../test/v0.16/FuzzTestNoUuid.thrift
	${THRIFT} --gen py ../../test/Recursive.thrift
	${THRIFT} --gen py:dynamic test/test_thrift_file/RecursiveDynamic.thrift

# We're ignoring prefix here because site-packages seems to be
# the equivalent of /usr/local/lib in Python land.
# Old version (can't put inline because it's not portable).
#$(PYTHON) setup.py install --prefix=$(prefix) --root=$(DESTDIR) $(PYTHON_SETUPUTIL_ARGS)
install-exec-hook:
	$(PYTHON) -m pip install . --root=$(DESTDIR) --prefix=$(PY_PREFIX) $(PYTHON_SETUPUTIL_ARGS)

check-local: all py3-test
	$(PYTHON) test/thrift_json.py
	$(PYTHON) test/thrift_transport.py
	$(PYTHON) test/test_nonblocking_server_frame_size.py
	$(PYTHON) test/test_nonblocking_server_read_buffer.py
	$(PYTHON) test/test_nonblocking_server_select_progress.py
	$(PYTHON) test/test_process_pool_server_respawn.py
	$(PYTHON) test/test_sslsocket.py
	$(PYTHON) test/test_ssl_server_handshake.py
	$(PYTHON) test/test_socket.py
	$(PYTHON) test/thrift_TBinaryProtocol.py
	$(PYTHON) test/thrift_THeaderProtocol.py
	$(PYTHON) test/thrift_TZlibTransport.py
	$(PYTHON) test/test_twisted_frame_size.py
	$(PYTHON) test/thrift_TCompactProtocol.py
	$(PYTHON) test/thrift_TNonblockingServer.py
	$(PYTHON) test/test_http_server_body_size.py
	$(PYTHON) test/test_http_server_content_length.py
	$(PYTHON) test/thrift_TSerializer.py
	THRIFT=${THRIFT} $(PYTHON) test/test_compiler/test_keyword_escape.py
	THRIFT=${THRIFT} $(PYTHON) test/test_compiler/test_default_struct.py
	$(PYTHON) test/test_recursion_depth.py
	$(PYTHON) test/test_container_sizing.py
	$(PYTHON) test/test_protocol_string_length_limit.py
	$(PYTHON) test/test_json_protocol_malformed.py
	$(PYTHON) test/test_framed_frame_size.py
	$(PYTHON) test/test_sasl_frame_size.py
	$(PYTHON) test/test_sasl_transport.py
	$(PYTHON) test/test_tornado_frame_size.py
	$(PYTHON) test/test_json_numeric_eof.py
	$(PYTHON) test/test_server_handler_errors.py


clean-local:
	$(RM) -r build
	$(RM) -r gen-py
	find . -type f \( -iname "*.pyc" \) | xargs rm -f
	find . -type d \( -iname "__pycache__" -or -iname "_trial_temp" \) | xargs rm -rf

dist-hook:
	find $(distdir) -type f \( -iname "*.pyc" \) | xargs rm -f
	find $(distdir) -type d \( -iname "__pycache__" -or -iname "_trial_temp" \) | xargs rm -rf

distdir:
	$(MAKE) $(AM_MAKEFLAGS) distdir-am

EXTRA_DIST = \
	CMakeLists.txt \
	MANIFEST.in \
	coding_standards.md \
	compat \
	setup.py \
	setup.cfg \
	pyproject.toml \
	src \
	test \
	README.md
