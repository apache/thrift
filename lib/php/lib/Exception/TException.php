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

namespace Thrift\Exception;

use Thrift\Base\TStructSerialization;
use Thrift\Type\TType;

/**
 * Can be called with standard Exception constructor (message, code) or with
 * Thrift Base object constructor (spec, vals).
 *
 * Struct serialization is in TStructSerialization. This class extends
 * \Exception, so it cannot extend TBase.
 *
 * @param string|array|null $p1 Message (string) or type-spec (array)
 * @param int|array          $p2 Code (integer) or values (array)
 */
#[\AllowDynamicProperties]
class TException extends \Exception
{
    use TStructSerialization;

    /**
     * @param string|array<int, array<string, mixed>>|null $p1
     * @param int|array<string, mixed>                     $p2
     */
    public function __construct(string|array|null $p1 = null, int|array $p2 = 0)
    {
        if (is_array($p1) && is_array($p2)) {
            $spec = $p1;
            $vals = $p2;
            foreach ($spec as $fid => $fspec) {
                $var = $fspec['var'];
                if (isset($vals[$var])) {
                    $this->$var = $vals[$var];
                }
            }
        } else {
            parent::__construct($p1 ?? '', $p2);
        }
    }

    /** @var array<int, string> */
    public static array $tmethod = [
        TType::BOOL => 'Bool',
        TType::BYTE => 'Byte',
        TType::I16 => 'I16',
        TType::I32 => 'I32',
        TType::I64 => 'I64',
        TType::DOUBLE => 'Double',
        TType::STRING => 'String',
        TType::UUID => 'Uuid',
    ];
}
