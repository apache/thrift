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
 */

declare(strict_types=1);

namespace Test\Thrift\Unit\Lib\Protocol;

use PHPUnit\Framework\Attributes\DataProvider;
use PHPUnit\Framework\TestCase;
use Thrift\Exception\TProtocolException;
use Thrift\Factory\TBinaryProtocolAcceleratedFactory;
use Thrift\Factory\TBinaryProtocolFactory;
use Thrift\Factory\TCompactProtocolFactory;
use Thrift\Factory\TJSONProtocolFactory;
use Thrift\Protocol\TBinaryProtocol;
use Thrift\Protocol\TBinaryProtocolAccelerated;
use Thrift\Protocol\TCompactProtocol;
use Thrift\Protocol\TJSONProtocol;
use Thrift\Protocol\TProtocol;
use Thrift\Transport\TMemoryBuffer;
use Thrift\Type\TType;

/**
 * The protocols read the element count of a list, set or map off the wire.
 * These tests hold them to a maximum container size, and check that a
 * container over it is refused before any element is read.
 */
class ContainerSizeLimitTest extends TestCase
{
    private const LIMIT = 20;

    public static function cases(): array
    {
        $cases = [];
        foreach (['binary', 'accelerated', 'compact', 'json'] as $kind) {
            foreach (['list' => TType::LST, 'set' => TType::SET, 'map' => TType::MAP] as $name => $type) {
                $cases["$kind $name"] = [$kind, $type];
            }
        }

        return $cases;
    }

    #[DataProvider('cases')]
    public function testAContainerAtTheMaximumIsRead(string $kind, int $type): void
    {
        $proto = self::make($kind, self::container($kind, $type, self::LIMIT), self::LIMIT);
        $this->assertSame(self::LIMIT, self::readBegin($proto, $type));
    }

    #[DataProvider('cases')]
    public function testAContainerOverTheMaximumIsRefused(string $kind, int $type): void
    {
        $proto = self::make($kind, self::oversizedHeader($kind, $type), self::LIMIT);
        $this->assertRefused(static fn () => self::readBegin($proto, $type));
    }

    #[DataProvider('cases')]
    public function testASkippedContainerOverTheMaximumIsRefused(string $kind, int $type): void
    {
        $proto = self::make($kind, self::oversizedHeader($kind, $type), self::LIMIT);
        $this->assertRefused(static fn () => $proto->skip($type));
    }

    #[DataProvider('cases')]
    public function testThereIsNoMaximumUnlessOneIsSet(string $kind, int $type): void
    {
        foreach ([null, 0, -1] as $max) {
            $proto = self::make($kind, self::container($kind, $type, self::LIMIT + 1), $max);
            $this->assertSame(self::LIMIT + 1, self::readBegin($proto, $type));
        }
    }

    #[DataProvider('cases')]
    public function testFactoriesPassTheirMaximum(string $kind, int $type): void
    {
        $factory = match ($kind) {
            'binary' => new TBinaryProtocolFactory(false, false, 0, self::LIMIT),
            'accelerated' => new TBinaryProtocolAcceleratedFactory(false, true, 0, self::LIMIT),
            'compact' => new TCompactProtocolFactory(0, self::LIMIT),
            'json' => new TJSONProtocolFactory(0, self::LIMIT),
        };
        $proto = $factory->getProtocol(self::container($kind, $type, self::LIMIT + 1));
        $this->assertRefused(static fn () => self::readBegin($proto, $type));
    }

    public function testJsonChecksTheCountBeforeIntegerConversion(): void
    {
        foreach ([TType::LST, TType::SET, TType::MAP] as $type) {
            $header = $type === TType::MAP ? '["i8","i8",1e309,{}]' : '["i8",1e309]';
            $proto = self::make('json', new TMemoryBuffer($header), self::LIMIT);
            $this->assertRefused(static fn () => self::readBegin($proto, $type));
        }
    }

    // Supply only the header, so any attempt to read an element fails the test.
    private static function oversizedHeader(string $kind, int $type): TMemoryBuffer
    {
        $size = self::LIMIT + 1;
        $map = $type === TType::MAP;
        $header = match ($kind) {
            'binary', 'accelerated' => $map
                ? pack('CCN', TType::BYTE, TType::BYTE, $size)
                : pack('CN', TType::BYTE, $size),
            // Compact maps carry the size first. Lists and sets use the extended size form.
            'compact' => $map ? chr($size) : chr(0xf3) . chr($size),
            // The JSON reader peeks at the delimiter after the number.
            'json' => ($map ? '["i8","i8",' : '["i8",') . $size . ',',
        };

        return new TMemoryBuffer($header);
    }

    private function assertRefused(callable $read): void
    {
        try {
            $read();
        } catch (TProtocolException $e) {
            $this->assertSame(TProtocolException::SIZE_LIMIT, $e->getCode());

            return;
        }
        $this->fail('the declared size was not refused');
    }

    private static function readBegin(TProtocol $proto, int $type): int
    {
        match ($type) {
            TType::LST => $proto->readListBegin($elemType, $size),
            TType::SET => $proto->readSetBegin($elemType, $size),
            TType::MAP => $proto->readMapBegin($keyType, $valType, $size),
        };

        return $size;
    }

    /**
     * A complete container of $size elements, as the protocol itself writes it.
     */
    private static function container(string $kind, int $type, int $size): TMemoryBuffer
    {
        $trans = new TMemoryBuffer();
        $proto = self::make($kind, $trans);
        match ($type) {
            TType::LST => $proto->writeListBegin(TType::BYTE, $size),
            TType::SET => $proto->writeSetBegin(TType::BYTE, $size),
            TType::MAP => $proto->writeMapBegin(TType::BYTE, TType::BYTE, $size),
        };
        for ($i = 0; $i < ($type === TType::MAP ? 2 * $size : $size); $i++) {
            $proto->writeByte($i);
        }
        match ($type) {
            TType::LST => $proto->writeListEnd(),
            TType::SET => $proto->writeSetEnd(),
            TType::MAP => $proto->writeMapEnd(),
        };

        return $trans;
    }

    private static function make(string $kind, TMemoryBuffer $trans, ?int $max = null): TProtocol
    {
        $extra = $max === null ? [] : [TProtocol::DEFAULT_MAX_STRING_SIZE, $max];

        return match ($kind) {
            'binary' => new TBinaryProtocol($trans, false, true, ...$extra),
            'accelerated' => new TBinaryProtocolAccelerated($trans, false, true, ...$extra),
            'compact' => new TCompactProtocol($trans, ...$extra),
            'json' => new TJSONProtocol($trans, ...$extra),
        };
    }
}
