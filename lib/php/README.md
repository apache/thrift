Thrift PHP Software Library

# License

Licensed to the Apache Software Foundation (ASF) under one
or more contributor license agreements. See the NOTICE file
distributed with this work for additional information
regarding copyright ownership. The ASF licenses this file
to you under the Apache License, Version 2.0 (the
"License"); you may not use this file except in compliance
with the License. You may obtain a copy of the License at

  http://www.apache.org/licenses/LICENSE-2.0

Unless required by applicable law or agreed to in writing,
software distributed under the License is distributed on an
"AS IS" BASIS, WITHOUT WARRANTIES OR CONDITIONS OF ANY
KIND, either express or implied. See the License for the
specific language governing permissions and limitations
under the License.

# Using Thrift with PHP

Thrift requires PHP 8.2 Thrift makes as few assumptions about your PHP
environment as possible while trying to make some more advanced PHP
features (i.e. APCu cacheing using asbolute path URLs) as simple as possible.

To use Thrift in your PHP codebase, take the following steps:

1. Copy all of thrift/lib/php/lib into your PHP codebase
2. Configure Symfony Autoloader (or whatever you usually use)

After that, you have to manually include the Thrift package
created by the compiler:

```
require_once 'packages/Service/Service.php';
require_once 'packages/Service/Types.php';
```

## Generating a server

The compiler writes the `*Processor` class that a server needs (for example
`\tutorial\CalculatorProcessor`) only when you pass the `server` option. Without
it, you get the client, the service interface and the types, but no processor:

```
thrift --gen php:server -r tutorial.thrift
```

The tutorial server, `tutorial/php/PhpServer.php`, passes the processor a handler
that implements the generated `CalculatorIf` interface. The other options are
listed by `thrift --help` under `php`.

# Dependencies

PHP_INT_SIZE

    This built-in signals whether your architecture is 32 or 64 bit and is
    used by the TBinaryProtocol to properly use pack() and unpack() to
    serialize data.

apcu_fetch(), apcu_store()

    APCu cache is used by the TSocketPool class. If you do not have APCu installed,
    Thrift will fill in null stub function definitions.

# Breaking Changes

## 0.26.0

1. `TCurlClient::read()` returns the end of a response only once. A `read()` with nothing left to return throws a `TTransportException`, as `THttpClient::read()` does; before, every later `read()` returned the last bytes of the response again.

## 0.25.0

1. `TJSONProtocol` now holds a string, binary or numeric value to the same maximum string size as `TBinaryProtocol` and `TCompactProtocol`, and reports a longer one with a `TProtocolException` of type `SIZE_LIMIT`. A JSON value carries no length in front of it, so the maximum applies to the bytes it takes on the wire while it is read. The maximum defaults to `TProtocol::DEFAULT_MAX_STRING_SIZE`, 16384000 bytes; it is an optional constructor argument of `TJSONProtocol` and of `TJSONProtocolFactory`; pass `0` to read values of any length, as before.

1. `TCurlClient` follows a redirect only within the origin of the URL it is configured with, that is to the same scheme, host and port. It sends the request again there, with its headers and body, and follows at most one redirect, as before. A redirect to another origin, including one from `http` to `https`, now fails the request with a `TTransportException`, as any redirect does with `THttpClient`. Configure the client with the scheme, host and port that serve the requests.

1. `TBinaryProtocol`, `TBinaryProtocolAccelerated` and `TCompactProtocol` now refuse a string or binary field longer than their maximum string size before reading it, with a `TProtocolException` of type `SIZE_LIMIT`. The maximum defaults to `TProtocol::DEFAULT_MAX_STRING_SIZE`, 16384000 bytes, the frame size limit the framed transports apply. It is an optional constructor argument of the three protocols and of their factories; pass `0` to read strings of any length, as before.

1. The legacy callable/string `$debugHandler` argument has been removed from `TSocket`, `TSSLSocket` and `TSocketPool`. The constructors now accept a PSR-3 logger via the `$logger` parameter instead. `TSocket::setDebug()`, `TSocket::DEFAULT_DEBUG_HANDLER` and `TSSLServerSocket::getSSLHost()` have also been removed. The `ssl://` prefix is still applied automatically by `TSSLServerSocket` and `TSSLSocket`. Additionally, `TSocket::open()` no longer falls back to the send timeout for the connect step; use `TSocket::setConnectTimeout()` to configure a dedicated connect timeout. The default connect timeout is now 1 second.

### Scalar sets

Scalar sets now also accept sequential lists of values, such as `[10, 20]`.
Keyed sets should use boolean `true` markers: `array_fill_keys($elements, true)`.
Previously the marker value was ignored. A keyed set whose keys are `0..n-1`
and whose markers are not all strictly `true` is now interpreted as a value list;
for example, `array_fill_keys([0, 1], 1)` is interpreted as the values `[1, 1]`.
Update callers using other markers to use `true`. Generated REST wrappers and
deserialized sets use `true` markers.

An all-`true` list retains the keyed interpretation for compatibility: `[true]`
represents the key `0`, so use `[1 => true]` to represent a `set<bool>` containing
only `true`. Scalar set elements are cast to their declared Thrift type in both
forms, consistently across generated serializers and the OOP runtime.

## 0.12.0

1. [PSR-4](https://www.php-fig.org/psr/psr-4/) loader is now the default. If you want to use class maps instead, use `-gen php:classmap`.

2. If using PSR-4, use `$thriftClassLoader->registerNamespace('namespace', '<path>')` instead of `$thriftClassLoader->registerDefinition('namespace', '<path>')`.

# Running the tests

Run `composer install` in the repository root, generate the test code the way the `lib-php` job
in `.github/workflows/build.yml` does (the `thrift --gen php...` commands that write to
`lib/php/test/Resources/packages`), then run `vendor/bin/phpunit -c lib/php/phpunit.xml`.
Without the generated code the integration tests fail with class-not-found errors. Without the
`thrift_protocol` extension, the generated code and `TBinaryProtocolAccelerated` take their
pure-PHP paths, so the tests pass without exercising the extension.

To run the tests with the extension, build it in `lib/php/src/ext/thrift_protocol`, then load it
from an ini file. `phpunit.xml` runs each test in its own process (`processIsolation`), so a
`php -d extension=...` option does not reach the tests. `lib/php/thrift_protocol.ini` names the
module without a path, which only works for an installed extension, so write an ini file that
gives the full path. From the repository root:

```bash
(cd lib/php/src/ext/thrift_protocol && phpize && ./configure && make)
mkdir -p /tmp/thrift-php-ini
echo "extension=$PWD/lib/php/src/ext/thrift_protocol/modules/thrift_protocol.so" > /tmp/thrift-php-ini/thrift.ini
PHP_INI_SCAN_DIR=":/tmp/thrift-php-ini" vendor/bin/phpunit -c lib/php/phpunit.xml
```

The leading `:` keeps the directories PHP scans by default.
