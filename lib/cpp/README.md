Thrift C++ Software Library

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

# Using Thrift with C++

The Thrift C++ libraries are built using the GNU tools. Follow the instructions
in the top-level README.md

In case you do not want to open another README.md file, do this thrift src:

    ./bootstrap.sh
    ./configure (--with-boost=/usr/local)
    make
    sudo make install

Thrift is divided into two libraries.

* libthrift - The core Thrift library contains all the core Thrift code.  This requires
  openssl, pthreads, and librt.

* libthriftnb - This library contains the Thrift nonblocking server, which uses libevent.
  To link this library you will also need to link libevent.

## Linking Against Thrift

After you build and install Thrift the libraries are installed to
/usr/local/lib by default. Make sure this is in your LDPATH.

On Linux, the best way to do this is to ensure that /usr/local/lib is in
your /etc/ld.so.conf and then run /sbin/ldconfig.

Depending upon whether you are linking dynamically or statically and how
your build environment it set up, you may need to include additional
libraries when linking against thrift, such as librt and/or libpthread. If
you are using libthriftnb you will also need libevent.

## Dependencies

C++11 is required at a minimum.  C++03/C++98 are not supported after version 0.12.0.

Boost is required to build and run the C++ unit tests, and by the autotools build.
The CMake build of the runtime libraries does not need it when the tests are off
(`-DBUILD_TESTING=OFF`), and nothing needs to link against it.

libevent (for libthriftnb only) - most linux distributions have dev packages for this:
http://monkey.org/~provos/libevent/

# Using Thrift with C++ on Windows

Both the autoconf and cmake build systems are able to automatically detect many
system configurations without the need to specify library locations, however if
you run into problems or want to redirect thrift to build and link against your
own provided third party libraries:

BOOST_ROOT : For boost, e.g. D:\boost_1_55_0
OPENSSL_ROOT_DIR : For OpenSSL, e.g. D:\OpenSSL-Win32

only required by libthriftnb:

LIBEVENT_ROOT_DIR : For Libevent e.g. D:\libevent-2.0.21-stable

See /3rdparty.user for more details.

The same linking guidelines described above for libthriftnb apply to windows as well.

## Linking Against Thrift

You need to link your project that uses thrift against all the thrift
dependencies; in the case of libthrift, openssl, pthreads, and librt and for
libthriftnb, libevent.

In the project properties you must also set HAVE_CONFIG_H as force include
the config header: "windows/config.h"

## Dependencies

libevent (for libthriftnb only)
http://monkey.org/~provos/libevent/

## Windows version compatibility

The Thrift library targets Windows 7 or latter versions. The supports for windows XP and Vista are available until 0.12.0.

## Thrift and the VCPKG Package manager

You can download and install thrift using the 
[vcpkg](https://github.com/Microsoft/vcpkg) dependency manager:

    git clone https://github.com/Microsoft/vcpkg.git
    cd vcpkg
    ./bootstrap-vcpkg.sh
    ./vcpkg integrate install
    ./vcpkg install thrift

The thrift port in vcpkg is kept up to date by Microsoft team members 
and community contributors. The Apache Thrift project is *not* responsible
for the vcpkg port. Therefore, if the version is out of date, please 
[create an issue or pull request](https://github.com/Microsoft/vcpkg) 
on the vcpkg repository. 


## Named Pipes

Named Pipe transport has been added in the TPipe and TPipeServer classes. This
is currently Windows-only. Named pipe transport for *NIX has not been
implemented. Domain sockets are a better choice for local IPC under non-Windows
OS's. *NIX named pipes only support 1:1 client-server connection.

# Thrift/SSL

## Scope

This SSL only supports blocking mode socket I/O. It can only be used with
TSimpleServer, TThreadedServer, and TThreadPoolServer.

## Implementation

There are two main classes TSSLSocketFactory and TSSLSocket. Instances of
TSSLSocket are always created from TSSLSocketFactory.

The default TSSLSocketFactory context uses OpenSSL's version-flexible TLS
method and sets TLS 1.2 as the minimum negotiated protocol version. Applications
that need a different protocol range can provide a custom SSLContext factory and
adjust the OpenSSL context options before creating sockets. Applications that
link against an OpenSSL-compatible TLS library can also create and configure an
SSL_CTX externally, wrap it with `SSLContext`, and pass it through the factory
(for example, protocol-specific or dual-certificate setups that the default
factory methods cannot express).

## How to use SSL APIs

See the TestClient.cpp and TestServer.cpp files for examples.

### AccessManager (certificate validation)

An example of certificate validation can be found in TestServer.cpp.

AccessManager defines a callback interface. It has three callback methods:

(a) Decision verify(const sockaddr_storage& sa);

(b) Decision verify(const string& host, const char* name, int size);

(c) Decision verify(const sockaddr_storage& sa, const char* data, int size);

After SSL handshake completes, additional checks are conducted. Application
is given the chance to decide whether or not to continue the conversation
with the remote. Application is queried through the above three "verify"
method. They are called at different points of the verification process.

Decisions can be one of ALLOW, DENY, and SKIP. ALLOW and DENY means the
conversation should be continued or disconnected, respectively. ALLOW and
DENY decision stops the verification process. SKIP means there's no decision
based on the given input, continue the verification process.

First, (a) is called with the remote IP. It is called once at the beginning.
"sa" is the IP address of the remote peer.

Then, the certificate of remote peer is loaded. SubjectAltName extensions
are extracted and sent to application for verification. When a DNS
subjectAltName field is extracted, (b) is called. When an IP subjectAltName
field is extracted, (c) is called, except on a client side socket that was
opened with a host name rather than an address literal.

The "host" in (b) is the value from TSocket::getHost() if this is a client
side socket, or TSocket::getPeerHost() if this is a server side socket. The
reason is client side socket initiates the connection. TSocket::getHost()
is the remote host name. On server side, the remote host name is unknown
unless it's retrieved through TSocket::getPeerHost(). Either way, "host"
should be the remote host name. Keep in mind, if TSocket::getPeerHost()
failed, it would return the remote host name in numeric format.

The common name field is checked only for a certificate that carried no DNS
subjectAltName extension at all. Once one is present it is the identity, per
RFC 6125 6.4.4 and RFC 9525 6.3, so a DNS subjectAltName that did not match is
an answer and not an absence -- SKIP from (b) does not hand the question on to
the common name. A certificate with no DNS subjectAltName, or one carrying only
IP entries, still reaches the common name; it is sent to the application
through (b), where "host" is the remote host name as above, "data" is the
common name, and "size" is its length.

If any of the above "verify" methods returned a decision ALLOW or DENY, the
verification process would be stopped.

If any of the above "verify" methods returned SKIP, that decision would be
ignored and the verification process would move on till the last item is
examined. At that point, if there's still no decision, the connection is
terminated.

Thread safety, an access manager should not store state information if it's
to be used by many SSL sockets.

## SIGPIPE signal

Applications running OpenSSL over network connections may crash if SIGPIPE
is not ignored. This happens when they receive a connection reset by remote
peer exception, which somehow triggers a SIGPIPE signal. If not handled,
this signal would kill the application.

## How to run test client/server in SSL mode

The server and client expects the following from the directory /test/

- keys/server.crt
- keys/server.key
- keys/CA.pem

The file names are hard coded in the source code. You need to create these
certificates before you can run the test code in SSL mode. Make sure
"keys/server.crt" names the host the client connects to; for "localhost",
at least one of the following,

- subjectAltName, DNS localhost
- common name,    localhost (only for a certificate without DNS subjectAltName)

An IP 127.0.0.1 subjectAltName covers a client that connects to 127.0.0.1.

Run within /test/ folder,

         ./cpp/TestServer --ssl &
         ./cpp/TestClient --ssl

If "-h <host>" is used to run client, the above "localhost" in the above
keys/server.crt has to be replaced with that host name.

## TSSLSocketFactory::randomize()

The default implementation of OpenSSLSocketFactory::randomize() simply calls
OpenSSL's RAND_poll() when OpenSSL library is first initialized.

The PRNG seed is key to the application security. This method should be
overridden if it's not strong enough for you.

# Thrift UUID

The `uuid` `BaseType` is implemented in C++ by the `apache::thrift::TUuid` class. This class
is a strong wrapper class around an internal buffer of 16 bytes.

The `apache::thrift::TUuid` supports construction from different UUID string representations.
Some examples of supported string formats are:

* `"hhhhhhhh-hhhh-hhhh-hhhh-hhhhhhhhhhhh"`
* `"{hhhhhhhh-hhhh-hhhh-hhhh-hhhhhhhhhhhh}"`
* `"hhhhhhhhhhhhhhhhhhhhhhhhhhhhhhhh"`
* `"{hhhhhhhhhhhhhhhhhhhhhhhhhhhhhhhh}"`

## `TUuid` and `boost::uuids::uuid`

The TUuid class stores the same 16 bytes, in the same order, as `boost::uuids::uuid`, so the two
types interoperate even though the thrift library itself does not use boost.

For convenience, when boost is already used by a project the `THRIFT_TUUID_SUPPORT_BOOST_UUID` preprocessor
directive can be set when including the thrift library to enable construction of a `TUuid` from a
`boost::uuids::uuid`. By default this is an implicit constructor that can be changed to be explicit
by defining the `THRIFT_TUUID_BOOST_CONSTRUCTOR_EXPLICIT` preprocessor directive.

The thrift library does not need to be compiled differently when this constructor is needed. The preprocessor
directives can be set on the project that uses the thrift library.

# The cpp.type annotation

The `cpp.type` annotation replaces the C++ type that the generator uses for a base type. It goes
right after the base type: before the alias name of a typedef, inside the angle brackets of a
container, or before the name of a field, an argument or a function's return value, as in
`1: i32 ( cpp.type = "std::int32_t" ) bar`. The generator ignores the usual trailing form after the alias name,
`typedef i64 my_i64 ( cpp.type = "..." )`, which annotates the typedef, not the type.

    typedef i64 ( cpp.type = "std::int64_t" ) my_i64
    struct s {
      1: list<i32 ( cpp.type = "std::int32_t" )> nums
      2: list<my_i64> ids
    }

The generated header then contains `typedef std::int64_t my_i64;`, `std::vector<std::int32_t> nums;`
and `std::vector<my_i64> ids;`.

The generated code still reads and writes the value with the protocol method of the Thrift base
type, `readI32(int32_t&)` for an `i32`, so the C++ type must be that type or an alias of it, for
example a typedef brought in with `cpp_include`. A type of another width or signedness, such as
`unsigned int` for an `i32` or `int16_t` for an `i64`, declares the member, but the generated
reader does not compile.

The generator ignores the annotation on a struct, union or exception, after a field's name, and
after a typedef's alias name. A struct `struct foo2 { 1: i32 x } ( cpp.type = "DenseFoo2" )` still
generates `class foo2`, a field `1: i32 bar ( cpp.type = "int16_t" )` still generates
`int32_t bar`, and `typedef i64 my_i64 ( cpp.type = "int16_t" )` still generates
`typedef int64_t my_i64`.

`test/AnnotationTest.thrift` sets `cpp.type = "DenseFoo"` on the struct `foo`, and the generated
header still declares `class foo`. The `test_cpp_type` case in `lib/cpp/test/AnnotationTest.cpp`, which
expects `DenseFoo`, is commented out.

# Deprecations

## 0.12.0

Support for C++03/C++98 was deprecated.
Support for Boost at runtime was deprecated.

# Breaking Changes

## 0.26.0

TSSLSocket::authorize() consults a certificate's IP subjectAltName entries in
client mode only when the host the socket was opened with is itself an IP
address literal, recognised the way TSocket resolves it (getaddrinfo() with
AI_NUMERICHOST). Previously an IP entry equal to the address the connection
went to was accepted for any host, so a client that connected to a host name
accepted a certificate that named the resolved address but not the name. A
client that connects to a host name now needs that name in the certificate's
DNS subjectAltName, or in the common name for a certificate that carries no DNS
entry. Connecting to the address literal, and a socket opened from a descriptor
with no host, are unchanged. An AccessManager of your own is not offered the IP
entries through (c) for a client opened with a host name; (a) and (b) are
called as before.

With an accept timeout set (TServerSocket::setAcceptTimeout()), accept() throws
a TTransportException of type TIMED_OUT when the timeout elapses with no
connection, and no longer logs "TServerSocket::acceptImpl() THRIFT_POLL 0". It
threw UNKNOWN before, which ended TServerFramework::serve(), so a server with an
accept timeout stopped in the first interval without a connection. Code that
calls accept() itself and takes UNKNOWN for the timeout has to check for
TIMED_OUT instead.

DefaultClientAccessManager honours a wildcard in a certificate name only as the
whole of the name's leftmost label, as RFC 9525 6.3 requires. A leftmost label
that ended in a wildcard after other characters used to stand in for host names
in its place -- "f*.example.com" matched "foo.example.com" -- and no longer
matches anything. "*.example.com" is unchanged. A certificate affected needs
reissuing with the host, or a whole-label wildcard, in its subjectAltName.

Regenerated clients check the declared exceptions of a reply before success. If
a reply contains both, the client throws the exception instead of returning the
value. Java servers generated before Thrift 0.9 can send such replies for
methods that return a primitive type. So can a server generated from an IDL file
with a default value on an exception in a throws clause, even when the call
succeeded; regenerate that server with Thrift 0.26.0 before its clients.

## 0.25.0

The HTTP transport reads a header name as the whole token before the colon.  It
used to compare only as many characters as the peer had sent, so any name that
is a prefix of one it knows was accepted as that name: `C: 5` set the content
length, `T: chunked` switched on chunked decoding, `X: 1.2.3.4` set the origin,
and on the WebSocket server `U:`, `C:` and `S:` satisfied the handshake.  A
deployment that relied on any of those abbreviations has to send the full name;
every other HTTP implementation already required it.

`Content-Length` is now parsed against RFC 9110 8.6's `1*DIGIT`.  `atoi()` could
not report a negative number, a value too large for the field, or text that is
not a number at all -- `Content-length: -1` used to arrive as 4294967295 -- and
all three are now refused with a `TTransportException`.

The body of an HTTP message is held to `TConfiguration::maxMessageSize`, 100 MB
by default, counting a chunked body by the sum of its chunks.  Nothing bounded
it before: the declared length, or the number of chunks, was the peer's choice.
A client or server that exchanges bodies larger than the configured maximum has
to raise it, the same way it would for any other transport.

TSSLSocket::authorize() consults the certificate's common name only when the
certificate carries no DNS subjectAltName extension. Previously the common name
was consulted whenever no subjectAltName entry had returned ALLOW, which meant a
certificate whose subjectAltName named other hosts got a second chance from a
common name that matched -- DefaultClientAccessManager::verify returns SKIP for a
name that does not match, so "names other hosts" and "names no hosts" arrived at
the fallthrough as the same state.

A peer presenting a certificate whose subjectAltName does not cover the host,
whose common name does, and that was accepted before, is now rejected with
"authorize: cannot authorize peer". Reissue the certificate with the host in its
subjectAltName, which is what every other TLS client on the machine already
requires of it. An AccessManager of your own is otherwise unaffected: it is still
offered subjectAltName entries through (b) and (c) until one of them answers, and
what changes is only whether it is asked about the common name afterwards.

## 1.0.0

THRIFT-4720:
The classes Monitor and TimerManager now use std::chrono::milliseconds for timeout, the methods and functions involving THRIFT_TIMESPEC and timeval have been removed, the related tests have been modified.

Support for Windows XP/Vista has been dropped.

Support for C++03/C++98 has been dropped.  Use version 0.12.0 to support that
language level.  As a consequence, boost is no longer required as a runtime
library dependency, but is is still required to build the runtime library
and to run the unit tests.  We will work towards removing boost as a
build dependency for folks who just want to build the runtime and not
run the tests.  This means the header thrift/stdcxx.h has been removed and
anything that relied on it has been changed to directly use C++11 concepts.

THRIFT-4730:
The classes BoostThreadFactory, PosixThreadFactory, StdThreadFactory, and
PlatformThreadFactory have been removed, and we will use a ThreadFactory
based on C++11 (essentially StdThreadFactory was renamed ThreadFactory).

THRIFT-4732:
The CMake build options WITH_SHARED_LIBS and WITH_STATIC_LIBS are deprecated.
The project no longer performs a side-by-side static and shared build; you
tell CMake through BUILD_SHARED_LIBS whether to make shared or static
libraries now.  This is CMake standard behavior.

THRIFT-4735:
Qt4 support was removed.

THRIFT-4762:
Added `const` specifier to `TTransport::getOrigin()`. This changes its function signature.
It's recommended to add the `override` specifier in implementations derived from `TTransport`.

## 0.11.0

Older versions of thrift depended on the <boost/smart_ptr.hpp> classes which
were used in thrift headers to define interfaces.  Thrift now detects C++11
at build time and will prefer to use <memory> classes from C++11 instead.
You can force the library to build with boost memory classes by defining the
preprocessor macro `FORCE_BOOST_SMART_PTR`.  (THRIFT-2221)

In the pthread mutex implementation, the contention profiling code was enabled
by default in all builds.  This changed to be disabled by default.  (THRIFT-4151)

In older releases, if a TSSLSocketFactory's lifetime was not at least as long
as the TSSLSockets it created, we silently reverted openssl to unsafe multithread behavior
and so the results were undefined.  Changes were made in 0.11.0 that cause either an
assertion or a core instead of undefined behavior.  The lifetime of a TSSLSocketFactory
*must* be longer than any TSSLSocket that it creates, otherwise openssl will be cleaned
up too early.  If the static boolean is set to disable openssl initialization and
cleanup and leave it up to the consuming application, this requirement is not needed.
(THRIFT-4164)
