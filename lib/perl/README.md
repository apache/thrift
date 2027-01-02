Thrift Perl Software Library

# Summary

Apache Thrift is a software framework for scalable cross-language services development.
It combines a software stack with a code generation engine to build services that work
efficiently and seamlessly between many programming languages.  A language-neutral IDL
is used to generate functioning client libraries and server-side handling frameworks.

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

# For More Information

See the [Apache Thrift Web Site](http://thrift.apache.org/) for more information.

# Using Thrift with Perl

Thrift requires Perl >= 5.10.0

Unexpected exceptions in a service handler are converted to
TApplicationException with type INTERNAL ERROR and the string
of the exception is delivered as the message.

On the client side, exceptions are thrown with die, so be sure
to wrap eval{} statements around any code that contains exceptions.

Please see tutorial and test dirs for examples.

The Perl ForkingServer ignores SIGCHLD allowing the forks to be
reaped by the operating system naturally when they exit.  This means
one cannot use a custom SIGCHLD handler in the consuming perl
implementation that calls serve().  It is acceptable to use
a custom SIGCHLD handler within a thrift handler implementation
as the ForkingServer resets the forked child process to use
default signal handling.

## Limiting container sizes

`Thrift::BinaryProtocol` can refuse a list, set or map that declares more elements than
a maximum container size. The error is a `Thrift::TProtocolException` of type
`SIZE_LIMIT`. There is no maximum by default. It is the optional third argument of
`Thrift::BinaryProtocol->new` and the second of `Thrift::BinaryProtocolFactory->new`;
pass `undef` as the maximum string size to keep that one's default:

`my $protocol = Thrift::BinaryProtocol->new($transport, undef, 1000000);`

# Dependencies

The following modules are not provided by Perl 5.10.0 but are required
to use Thrift.

## Runtime

  * Bit::Vector
  * Class::Accessor

## Test

This is only required when running tests:

  * Test::Exception

### HttpClient Transport

These are only required if using Thrift::HttpClient:

  * HTTP::Request
  * IO::String
  * LWP::UserAgent

### SSL/TLS

These are only required if using Thrift::SSLSocket or Thrift::SSLServerSocket:

  * IO::Socket::SSL

# Breaking Changes

## 0.10.0

The socket classes were refactored in 0.10.0 so that there is one package per
file.  This means `use Socket;` no longer defines SSLSocket.  You can use this
technique to make your application run against 0.10.0 as well as earlier versions:

`eval { require Thrift::SSLSocket; } or do { require Thrift::Socket; }`

## 0.11.0

  * Namespaces of packages that were not scoped within Thrift have been fixed.
  ** TApplicationException is now Thrift::TApplicationException
  ** TException is now Thrift::TException
  ** TMessageType is now Thrift::TMessageType
  ** TProtocolException is now Thrift::TProtocolException
  ** TProtocolFactory is now Thrift::TProtocolFactory
  ** TTransportException is now Thrift::TTransportException
  ** TType is now Thrift::TType

If you need a single version of your code to work with both older and newer thrift
namespace changes, you can make the new, correct namespaces behave like the old ones
in your files with this technique to create an alias, which will allow you code to
run against either version of the perl runtime for thrift:

`BEGIN {*TType:: = *Thrift::TType::}`

  * Packages found in Thrift.pm were moved into the Thrift/ directory in separate files:
  ** Thrift::TApplicationException is now in Thrift/Exception.pm
  ** Thrift::TException is now in Thrift/Exception.pm
  ** Thrift::TMessageType is now in Thrift/MessageType.pm
  ** Thrift::TType is now in Thrift/Type.pm

If you need to modify your code to work against both older or newer thrift versions,
you can deal with these changes in a backwards compatible way in your projects using eval:

`eval  { require Thrift::Exception; require Thrift::MessageType; require Thrift::Type; }
 or do { require Thrift; }`

## 0.25.0

`Thrift::SSLSocket` no longer sets `SSL_verify_mode` on the connections it creates,
so `IO::Socket::SSL` applies its own defaults instead: it verifies the server's
certificate chain -- against `ca` when one is given, and against the system trust
store otherwise -- and checks the host name it derives from the peer address
against the certificate.

Clients that pass `ca` are unaffected; that combination already verified both the
chain and the name. Clients that do not pass `ca` now require the server's
certificate to be trusted by the system store, and will fail a handshake they
previously completed.

The new `verify` option, default true, restores the previous handshake for callers
who need it:

`my $socket = Thrift::SSLSocket->new(host => $host, port => $port, verify => 0);`

A false `verify` accepts any certificate, which leaves the connection open to
interception, and is only appropriate on a network you already trust.

`Thrift::SSLServerSocket` is unchanged. The same branch on a listener means "do not
demand a client certificate", which is the ordinary posture for a TLS server.

`Thrift::BinaryProtocol` now refuses a string or binary field longer than its maximum
string size before reading it, with a `Thrift::TProtocolException` of type `SIZE_LIMIT`.
The maximum defaults to `Thrift::BinaryProtocol::DEFAULT_MAX_STRING_SIZE`, 16384000
bytes, the frame size limit the framed transports apply. It is the optional second
argument of `Thrift::BinaryProtocol->new` and the first of
`Thrift::BinaryProtocolFactory->new`; pass `0` to read strings of any length, as before:

`my $protocol = Thrift::BinaryProtocol->new($transport, 0);`

## 0.26.0

`Thrift::HttpClient` now refuses an HTTP response larger than its maximum response size,
whatever the status of the response, with a `Thrift::TTransportException` of type
`SIZE_LIMIT`. The maximum defaults to `Thrift::HttpClient::DEFAULT_MAX_RESPONSE_SIZE`,
16384000 bytes, and is changed with `setMaxResponseSize()`:

`$client->setMaxResponseSize(64 * 1024 * 1024);`

Pass `0` or `undef` to `setMaxResponseSize()` to accept a response of any size.

# Deprecations

## 0.11.0

Thrift::HttpClient setRecvTimeout() and setSendTimeout() are deprecated. 
Use setTimeout instead.

