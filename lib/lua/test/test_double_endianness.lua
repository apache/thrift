--
-- Licensed to the Apache Software Foundation (ASF) under one
-- or more contributor license agreements. See the NOTICE file
-- distributed with this work for additional information
-- regarding copyright ownership. The ASF licenses this file
-- to you under the Apache License, Version 2.0 (the
-- "License"); you may not use this file except in compliance
-- with the License. You may obtain a copy of the License at
--
--   http://www.apache.org/licenses/LICENSE-2.0
--
-- Unless required by applicable law or agreed to in writing,
-- software distributed under the License is distributed on an
-- "AS IS" BASIS, WITHOUT WARRANTIES OR CONDITIONS OF ANY
-- KIND, either express or implied. See the License for the
-- specific language governing permissions and limitations
-- under the License.
--

-- A double goes on the wire in network (big-endian) order in TBinaryProtocol
-- and in little-endian order in TCompactProtocol, whatever the byte order of
-- the host. The expected bytes come from string.pack, so the test passes or
-- fails the same way on a little-endian and a big-endian host.
--
-- Unlike most scripts here, this one loads the C extensions that make builds
-- into ../.libs, since the byte order is decided in libluabpack.
--
--   lua lib/lua/test/test_double_endianness.lua

local script_dir = arg[0]:match('(.*[/\\])') or './'
package.path = script_dir .. '../?.lua;' .. package.path
package.cpath = script_dir .. '../.libs/?.so;' .. package.cpath

require('Thrift')
require('TMemoryBuffer')
require('TBinaryProtocol')
require('TCompactProtocol')

local failures = 0

local function check(condition, message)
  if condition then
    print('ok - ' .. message)
  else
    failures = failures + 1
    print('not ok - ' .. message)
  end
end

local function hex(s)
  return (s:gsub('.', function(c) return string.format('%02X ', c:byte()) end))
end

local values = {1.0, -2.5, 0.1, 3.141592653589793, 1e300, 0.0}

local protocols = {
  {name = 'TBinaryProtocol', class = TBinaryProtocol, pack = '>d'},
  {name = 'TCompactProtocol', class = TCompactProtocol, pack = '<d'},
}

for _, p in ipairs(protocols) do
  for _, v in ipairs(values) do
    local expected = string.pack(p.pack, v)

    local out = p.class:new{trans = TMemoryBuffer:new{}}
    out:writeDouble(v)
    local wire = out.trans:getBuffer()
    check(wire == expected, string.format('%s writes %g as %s(got %s)',
          p.name, v, hex(expected), hex(wire)))

    local trans = TMemoryBuffer:new{}
    trans:resetBuffer(expected)
    local read = p.class:new{trans = trans}:readDouble()
    check(read == v, string.format('%s reads %s as %g (got %g)',
          p.name, hex(expected), v, read))
  end
end

if failures > 0 then
  print(string.format('%d check(s) failed', failures))
  os.exit(1)
end
print('all checks passed')
