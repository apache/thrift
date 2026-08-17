// Licensed to the Apache Software Foundation (ASF) under one
// or more contributor license agreements. See the NOTICE file
// distributed with this work for additional information
// regarding copyright ownership. The ASF licenses this file
// to you under the Apache License, Version 2.0 (the
// "License"); you may not use this file except in compliance
// with the License. You may obtain a copy of the License at
//
//   http://www.apache.org/licenses/LICENSE-2.0
//
// Unless required by applicable law or agreed to in writing,
// software distributed under the License is distributed on an
// "AS IS" BASIS, WITHOUT WARRANTIES OR CONDITIONS OF ANY
// KIND, either express or implied. See the License for the
// specific language governing permissions and limitations
// under the License.

test {
    _ = @import("allocatorless_union.zig");
    _ = @import("constants_demo_test.zig");
    _ = @import("container_wire_type_test.zig");
    _ = @import("default_values_test.zig");
    _ = @import("duplicate_field_test.zig");
    _ = @import("hash_test.zig");
    _ = @import("protocol_conformance_test.zig");
    _ = @import("struct_init_test.zig");
    _ = @import("union_wire_test.zig");
    _ = @import("processor_test.zig");
    _ = @import("oneway_processor_test.zig");
    _ = @import("service_inheritance_test.zig");
}
