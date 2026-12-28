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

Pod::Spec.new do |s|
  s.name          = 'Thrift'
  s.version       = '0.26.0'
  s.summary       = "Apache Thrift is a lightweight, language-independent software stack with an associated code generation mechanism for RPC."
  s.description   = <<-DESC
The Apache Thrift scalable cross-language software framework for networked services development combines a software stack with a code generation engine to build services that work efficiently and seamlessly between many programming languages.
                    DESC
  s.homepage      = 'https://thrift.apache.org'
  s.license       = { :type => 'Apache License, Version 2.0', :url => 'https://www.apache.org/licenses/LICENSE-2.0' }
  s.author        = { 'Apache Thrift Developers' => 'dev@thrift.apache.org' }
  s.ios.deployment_target = '12.0'
  s.osx.deployment_target = '10.13'
  s.swift_version = '5.0'
  s.source        = { :git => 'https://github.com/apache/thrift.git', :tag => 'v0.26.0' }
  s.source_files  = 'lib/swift/Sources/*.swift'
end
