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

# The Rakefile does the work, as with autotools; THRIFT points it at the
# compiler this build uses instead of ../../compiler/cpp/thrift.
set(RUBY_RAKE ${CMAKE_COMMAND} -E env THRIFT=${THRIFT_COMPILER} ${BUNDLER_EXECUTABLE} exec rake)

add_custom_target(ruby_build ALL
    COMMAND ${BUNDLER_EXECUTABLE} install
    COMMAND ${RUBY_RAKE} build_ext
    WORKING_DIRECTORY ${CMAKE_CURRENT_SOURCE_DIR}
    COMMENT "Building Ruby library"
    VERBATIM
)
if(TARGET thrift-compiler)
    add_dependencies(ruby_build thrift-compiler)
endif()

if(BUILD_TESTING)
    add_test(NAME RubySpec COMMAND ${RUBY_RAKE} spec WORKING_DIRECTORY ${CMAKE_CURRENT_SOURCE_DIR})
endif()
