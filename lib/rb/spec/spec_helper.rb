# encoding: UTF-8
# frozen_string_literal: true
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

require "rubygems"
require "rspec"

# rake spec:coverage sets COVERAGE to the name of each run, and SimpleCov
# merges the runs into one report. It must start before lib/thrift loads.
if ENV["COVERAGE"]
  require "simplecov"
  SimpleCov.command_name ENV["COVERAGE"]
  SimpleCov.merge_timeout 3600
  SimpleCov.start do
    enable_coverage :branch
    track_files "lib/**/*.rb"
    add_filter { |file| !file.project_filename.start_with?("/lib/") }
  end

  if ENV["COVERAGE"] == "pure"
    # Hide the native extension so the specs cover the Ruby methods it
    # replaces. lib/thrift/thrift_native.rb rescues the LoadError.
    Kernel.prepend(Module.new do
      private def require(feature)
        raise LoadError, "thrift_native is hidden in the pure coverage run" if feature == "thrift_native"

        super
      end
    end)
  end
end

$:.unshift File.join(File.dirname(__FILE__), *%w[.. ext])

require "thrift"

RSpec.configure do |configuration|
  configuration.before(:each) do
    Thrift.type_checking = true
  end
end

$:.unshift File.join(File.dirname(__FILE__), *%w[.. test debug_proto gen-rb])
require "srv"
require "debug_proto_test_constants"

$:.unshift File.join(File.dirname(__FILE__), *%w[gen-rb])
require "thrift_spec_types"
require "nonblocking_service"

module Fixtures
  COMPACT_PROTOCOL_TEST_STRUCT = Thrift::Test::COMPACT_TEST.dup
  COMPACT_PROTOCOL_TEST_STRUCT.a_binary = [0, 1, 2, 3, 4, 5, 6, 7, 8].pack("c*")
  COMPACT_PROTOCOL_TEST_STRUCT.set_byte_map = nil
  COMPACT_PROTOCOL_TEST_STRUCT.map_byte_map = nil
end

$:.unshift File.join(File.dirname(__FILE__), *%w[gen-rb/flat])

if defined?(GC.verify_compaction_references) == "method"
  # This method was added in Ruby 3.0.0. Calling it this way asks the GC to
  # move objects around, helping to find object movement bugs.
  GC.verify_compaction_references(double_heap: true, toward: :empty)
end
