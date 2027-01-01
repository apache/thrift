<?php

/*
 * Licensed to the Apache Software Foundation (ASF) under one
 * or more contributor license agreements. See the NOTICE file
 * distributed with this work for additional information
 * regarding copyright ownership. The ASF licenses this file
 * to you under the Apache License, Version 2.0 (the
 * "License"); you may not use this file except in compliance
 * with the License. You may obtain a copy of the License at
 *
 *   http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing,
 * software distributed under the License is distributed on an
 * "AS IS" BASIS, WITHOUT WARRANTIES OR CONDITIONS OF ANY
 * KIND, either express or implied. See the License for the
 * specific language governing permissions and limitations
 * under the License.
 *
 * @package thrift
 */

declare(strict_types=1);

namespace Thrift\Base;

use Thrift\Protocol\TProtocol;
use Thrift\Type\TType;

/**
 * Base class from which other Thrift structs extend. This is so that we can
 * cut back on the size of the generated code which is turning out to have a
 * nontrivial cost just to load thanks to the wondrously abysmal implementation
 * of PHP. Field and container read/write live in TStructSerialization, which
 * is flattened into this class, so generated code does not pay a call per field.
 */
#[\AllowDynamicProperties]
abstract class TBase
{
    use TStructSerialization;

    /** @var array<int, string> */
    public static array $tmethod = [
        TType::BOOL => 'Bool',
        TType::BYTE => 'Byte',
        TType::I16 => 'I16',
        TType::I32 => 'I32',
        TType::I64 => 'I64',
        TType::DOUBLE => 'Double',
        TType::STRING => 'String',
        TType::UUID => 'Uuid'
    ];

    abstract public function read(TProtocol $input): int;

    abstract public function write(TProtocol $output): int;

    /**
     * @param array<int, array<string, mixed>>|null $spec
     * @param array<string, mixed>|null             $vals
     */
    public function __construct(?array $spec = null, ?array $vals = null)
    {
        if (is_array($spec) && is_array($vals)) {
            foreach ($spec as $fid => $fspec) {
                $var = $fspec['var'];
                if (isset($vals[$var])) {
                    $this->$var = $vals[$var];
                }
            }
        }
    }

    public function __wakeup(): void
    {
        // PHP restores instance state automatically on unserialize();
        // re-invoking __construct() with get_object_vars() was a no-op
        // (it would short-circuit because the second parameter is null)
        // and tripped strict-mode type checks on the first parameter.
    }
}
