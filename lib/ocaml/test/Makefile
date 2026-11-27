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

# Self-contained recursion-depth test (THRIFT-6051). It depends only on
# lib/ocaml/src/Thrift.ml (which holds the depth guard); it deliberately does
# not use TBinaryProtocol or generated code, neither of which compiles on
# modern OCaml. Build and run with: make
SRC = ../src
OCAMLC = ocamlc -thread unix.cma threads.cma -I $(SRC)

all: test

test: test_recursion_depth test_skip_container test_accept_retry
	./test_recursion_depth
	./test_skip_container
	sh -c 'ulimit -n 64 && ./test_accept_retry'

test_recursion_depth: $(SRC)/Thrift.ml test_recursion_depth.ml
	$(OCAMLC) $(SRC)/Thrift.ml test_recursion_depth.ml -o test_recursion_depth

test_skip_container: $(SRC)/Thrift.ml test_skip_container.ml
	$(OCAMLC) $(SRC)/Thrift.ml test_skip_container.ml -o test_skip_container

# src/TChannelTransport.ml does not compile on current OCaml, so this test
# links a stand-in for it, found before anything a build left in $(SRC).
test_accept_retry: $(SRC)/Thrift.ml stubs/TChannelTransport.ml $(SRC)/TServerSocket.ml test_accept_retry.ml
	ocamlc -thread unix.cma threads.cma -I stubs -I $(SRC) $(SRC)/Thrift.ml stubs/TChannelTransport.ml $(SRC)/TServerSocket.ml test_accept_retry.ml -o test_accept_retry

clean:
	rm -f *.cm* *.o stubs/*.cm* stubs/*.o test_recursion_depth test_skip_container test_accept_retry $(SRC)/Thrift.cm* $(SRC)/Thrift.o $(SRC)/TServerSocket.cm* $(SRC)/TServerSocket.o

.PHONY: all test clean
