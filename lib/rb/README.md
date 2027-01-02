# Thrift Ruby Software Library

## License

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

# Using Thrift with Ruby

Ruby bindings for the Apache Thrift RPC system. The gem contains the runtime
types, transports, protocols, and servers used by generated Ruby code for both
clients and services.

## Compatibility

- Ruby MRI >= 3.1 (tested against current supported releases).
- JRuby works with the pure-Ruby implementation; the native extension is
  skipped automatically.
- For the repo-wide transport, protocol, and server support matrix, see
  [Language Feature Matrix](https://github.com/apache/thrift/blob/master/LANGUAGES.md). This README focuses on Ruby-specific
  behavior and migration notes.

## Installation

- Requirements: Ruby >= 3.1.
- From RubyGems: `gem install thrift`
- From source: `bundle install`, `gem build thrift.gemspec`, then install the
  resulting `thrift-*.gem`. The native accelerator is built when the gem is
  installed on supported runtimes.

## Generating Ruby Code

The Ruby library does not include the Thrift compiler. Use a compiler built
from the root of this repository to generate Ruby bindings:

```bash
thrift --gen rb path/to/service.thrift
# with namespaced modules
thrift --gen rb:namespaced --recurse path/to/service.thrift
```

Both commands write to `gen-rb/` by default. Use these modes if your
application loads generated files with `require`.

## Autoloading with Zeitwerk and Rails

Run `thrift --gen rb:zeitwerk --recurse shop.thrift` to generate one file per
enum, struct, union, exception, and service. This option implies `namespaced`.
With `namespace rb Shop.Api`, Zeitwerk loads `Shop::Api::Item` from
`gen-rb/shop/api/item.rb`. You don't need to add `gen-rb` to `$LOAD_PATH` or
require any generated files.

Constants keep their usual Ruby names. For example, `Shop::Api::MAX_ITEMS`
loads from `gen-rb/shop/api.rb`. The compiler combines constants from all IDLs
in `Shop.Api` in that file. If the namespace has no constants, Zeitwerk creates
the module from the directory instead.

`--recurse` is required, even for a single IDL. Declare `namespace rb` in each
IDL that defines types, services, or constants. If you have several entry points,
create a `shop.thrift` that only includes them:

```thrift
include "catalog.thrift"
include "orders.thrift"
```

Follow these four rules when using Zeitwerk:

1. Require `thrift` before `loader.setup`. Otherwise a reload can remove the
   runtime's `Thrift` module along with generated code in `Thrift.Test`.
2. Lazy-load on one thread only. Call `loader.eager_load` before serving requests
   concurrently and again after every `loader.reload`. Two threads loading
   mutually dependent types for the first time can deadlock.
3. Generate the entire tree in one run into a clean directory. Separate runs
   can overwrite the same namespace file. Let Zeitwerk define modules that own
   constants. If your app already defines `Shop::Api`, Zeitwerk skips
   `shop/api.rb`, even during `zeitwerk:check`. The compiler rejects constants
   directly in `Thrift` because the runtime defines that module. A nested
   namespace such as `Thrift.Test` works.
4. In Rails, give generated code its own loader outside the application's
   autoload paths. This keeps Rails acronym rules from changing `Api` to `API`.
   Rails eager-loads registered loaders when eager loading is enabled. Rails
   classic mode is unsupported.

```ruby
# config/initializers/thrift_generated.rb
require "thrift"
loader = Zeitwerk::Loader.new
loader.push_dir(Rails.root.join("gen-rb"))
loader.setup
```

Run `bin/rails zeitwerk:check` after regenerating the files. Rails eager-loads
all registered loaders, including the one above. Outside Rails, install the
`zeitwerk` gem and run this check from the directory containing `gen-rb`:

```bash
ruby -rthrift -rzeitwerk -e '
  loader = Zeitwerk::Loader.new
  loader.push_dir("gen-rb")
  loader.setup
  loader.eager_load
'
```

If the compiler warns about a name, add the suggested override before
`loader.setup` in both your app and the check, for example
`loader.inflector.inflect("sort_order" => "Sort_order")`. Zeitwerk applies
the override to every `sort_order` file or directory the loader manages.
The compiler rejects `SortOrder` and `Sort_order` in the same run, even in
different namespaces, because they need different mappings for `sort_order`.

The compiler checks Ruby names and output paths across all includes before
writing files. For example, two IDLs can share `Shop.Api`, but they cannot
both define `Shop::Api::MAX_ITEMS`.

A field default cannot construct a struct that refers back to the enclosing type,
even through a container. For example, if `Item` refers to `Order`, use an
empty list as the default for `Order.items` and add items after loading.

A namespace constant can also create a loading cycle. If `Sales::Order`
has a `Shop::Api::Item` field, loading `Order` can load `Shop::Api` before
`Order` is ready. Define an `Order` constant in `Sales` instead of `Shop::Api`.

## Basic Client Usage

```ruby
$:.push File.expand_path('gen-rb', __dir__)
require 'thrift'
require 'calculator'

socket     = Thrift::Socket.new('localhost', 9090)
transport  = Thrift::BufferedTransport.new(socket)
protocol   = Thrift::BinaryProtocol.new(transport)
client     = Calculator::Client.new(protocol)

transport.open
puts client.add(1, 1)
transport.close
```

## Basic Server Usage

```ruby
$:.push File.expand_path('gen-rb', __dir__)
require 'thrift'
require 'calculator'

class CalculatorHandler
  def add(a, b)
    a + b
  end
end

handler            = CalculatorHandler.new
processor          = Calculator::Processor.new(handler)
server_transport   = Thrift::ServerSocket.new(9090)
transport_factory  = Thrift::BufferedTransportFactory.new
protocol_factory   = Thrift::BinaryProtocolFactory.new

server = Thrift::ThreadedServer.new(processor, server_transport,
                                    transport_factory, protocol_factory)
server.serve
```

### Stopping a server

`shutdown(timeout = 0, block = true)` stops `SimpleServer`, `ThreadedServer`,
`ThreadPoolServer` and `NonblockingServer`. The server stops accepting clients
and closes the connections that are waiting for their next request. It then
waits up to `timeout` seconds for the running calls to reply. A timeout of 0
waits for as long as the calls take. Once the timeout passes, the server closes
the connections of the calls still running and kills their threads. The
exception is `SimpleServer`: it runs calls in the thread that called `serve`,
so it does not kill that thread. `serve` returns once the calls are done.

A signal trap cannot wait for a lock, so it must pass `block = false`. The
server then stops in a new thread:

```ruby
%w[INT TERM].each { |signal| trap(signal) { server.shutdown(10, false) } }

server.serve # returns once the running calls reply, or 10 s after the signal
```

On `SimpleServer`, `ThreadedServer` and `ThreadPoolServer`, a handler can call
`server.shutdown` and still send its reply. A `NonblockingServer` handler must
call `server.shutdown(0, false)` and return without joining the shutdown
thread. Otherwise, shutdown waits for the handler that called it.

To end connections, the blocking servers call `to_io` on each client transport
the server transport accepted and shut down that socket. `Thrift::Socket`,
`Thrift::SSLSocket` and `Thrift::UNIXSocket` provide `to_io`. A custom server
transport whose clients do not provide it cannot be stopped this way:
`shutdown` raises `NoMethodError`.

If you subclass `Thrift::Socket`, don't override `read`. The servers watch
`Thrift::Socket#read` to tell connections waiting for a request from those
running a call, and stop reading only from the waiting ones. To change how a
connection is read, wrap the socket in a transport from your
`transport_factory` instead.

When the servers can't tell, as with a subclass that overrides `read` or a
client transport that isn't a `Thrift::Socket`, they stop reading from every
connection. A request that arrives just as the server stops may still run, and
on macOS a running call loses its reply if the client sends anything more.

## Rack HTTP Endpoint

Ruby HTTP transport can be mounted as a Rack application, so applications can
run Thrift on an existing Rack server such as Puma or Falcon.
The examples below use the generated `Calculator::Processor` and the
`CalculatorHandler` from [Basic Server Usage](#basic-server-usage).

```ruby
# config.ru
require 'thrift'
require 'thrift/server/rack_application'

processor = Calculator::Processor.new(CalculatorHandler.new)
run Thrift::RackApplication.new(processor)
```

For Rails or another Rack router, mount the endpoint at the route that should
receive Thrift HTTP requests:

```ruby
# config/routes.rb
processor = Calculator::Processor.new(CalculatorHandler.new)
mount Thrift::RackApplication.new(processor) => "/thrift"
```

### Error responses

HTTP 200 does not necessarily mean the RPC succeeded: Thrift also uses it to
return exceptions to the client.

| Event | HTTP status and body | Unexpected-error reporting |
| --- | --- | --- |
| Successful call | 200, encoded Thrift result | None |
| Exception declared in the method's IDL | 200, encoded declared exception | None |
| Successful oneway call | 200, empty | None |
| Malformed or truncated request | 400, empty | None |
| Unexpected error before reply encoding (CALL) | 200, generic Thrift `INTERNAL_ERROR` | Original exception |
| Unexpected error before reply encoding (ONEWAY) | 200, empty | Original exception |
| Reply encoding fails, including an error reply | 500, empty | Original writer exception |
| Wrong HTTP method or content type | 404, `Not Found` | None |

These responses use `application/x-thrift`. Unexpected error messages and
backtraces are not sent to clients.

### Error reporting with Sentry or another tracker

The endpoint puts unexpected errors in `env['rack.exception']`, keeping the
original exception, backtrace and cause even when the response is 200.
Reporting middleware must check this key after calling the app; catching raised
exceptions alone will miss errors that Thrift has already handled.

Sentry's `Sentry::Rack::CaptureExceptions`, Honeybadger and Airbrake support this
convention. Place your reporter's middleware outside the endpoint. If your
framework already sets up reporting, use that rather than adding a second
reporter.

For a reporting client without Rack middleware, you can write a small adapter:

```ruby
class ThriftErrorReporter
  def initialize(app, reporter)
    @app = app
    @reporter = reporter
  end

  def call(env)
    response = @app.call(env)
    error = env['rack.exception']
    @reporter.call(error) if error
    response
  end
end

use ThriftErrorReporter, ->(error) { YourErrorTracker.capture_exception(error) }
run Thrift::RackApplication.new(processor)
```

If you wrap a generated processor, forward `&on_error` when calling its
`process` method. Otherwise, the endpoint won't see errors that the processor
handles itself.

## Development and Tests

- `bundle exec rake spec` runs the Ruby specs. It uses the Thrift compiler
  named by the `THRIFT` environment variable, or `../../compiler/cpp/thrift`
  when that is not set.
- `bundle exec rake spec:coverage` measures line and branch coverage of `lib`
  with SimpleCov. It runs the specs three times: with the native extension,
  `spec/flat_spec.rb` on its own, and without the extension, so the Ruby
  methods that the extension replaces are covered too. It prints the merged
  totals and writes a report for each file to `coverage/index.html`. When the
  extension is not built (`SKIP_BUILD_EXT=1` or JRuby), the first run uses the
  Ruby methods as well, and the totals miss code that only runs with the
  extension.
- `bundle exec rake test` runs the cross-language test suite; it must be
  executed from a full Thrift checkout.
- `bundle exec rake build_ext` (implicit in the tasks above) compiles the
  optional native extension that accelerates protocols and buffers.

## More Ruby Code

- Tutorial client and server: `tutorial/rb/RubyClient.rb` and `tutorial/rb/RubyServer.rb`
- Runtime benchmarks: `lib/rb/benchmark`
- Protocol benchmark: `test/rb/benchmarks/protocol_benchmark.rb`
- Library specs: `lib/rb/spec`
- Fuzzing harnesses and notes: `lib/rb/test/fuzz`
- Cross-language and integration tests: `test/rb`

## Breaking Changes

### 0.26.0

Ruby 3.0 support has been removed because the runtime reached end of life on
April 23, 2024. The Thrift gem now requires Ruby 3.1 or newer. Applications
still running Ruby 3.0 must upgrade Ruby before installing Thrift 0.26.0 or
remain on an earlier Thrift release.

Regenerated clients check the declared exceptions of a reply before `success`. If a
reply contains both, the client raises the exception instead of returning the value.
Java servers generated before Thrift 0.9 can send such replies for methods that return
a primitive type. So can a server generated from an IDL file with a default value on an
exception in a `throws` clause, even when the call succeeded; regenerate that server
with Thrift 0.26.0 before its clients.

`Thrift::JsonProtocol` can now use any transport's `read_byte` method to read JSON
strings. This cuts the number of temporary Strings. If you override `read`, keep
`read_byte` consistent with it: `read` alone no longer sees every byte in JSON
strings. `read_byte` must return the next byte as an Integer from 0 to 255, or raise
an error at end of input. The same rule applies to custom `LookaheadReader` hooks.
Transports without `read_byte` still use `read(1)`.

The readers store every NaN they read as the one `Float::NAN` object, and
`Thrift::Struct#eql?` and `Thrift::Union#eql?` compare each field with `eql?` after an
identity check instead of with `==`. A set element or map key that is a NaN, or holds
one in a list, struct or union, now matches an equal one, so repeated NaNs read into a
`Set` or `Hash` become one entry. `==` still compares fields with `==`, under which a
NaN equals nothing, and the sign and payload bits of a NaN read are not kept.

You can now rescue `Thrift::TransportTimedOut` or `Thrift::ProtocolBadVersion`
directly. Each subclass takes an optional message and sets its own numeric
`type`. The following classes all live under `Thrift`:

| Base class | Subclasses |
| --- | --- |
| `TransportException` | `TransportNotOpen`, `TransportAlreadyOpen`, `TransportTimedOut`, `TransportEndOfFile`, `TransportNegativeSize`, `TransportSizeLimitExceeded`, `TransportUnknownError` |
| `ProtocolException` | `ProtocolInvalidData`, `ProtocolNegativeSize`, `ProtocolSizeLimitExceeded`, `ProtocolBadVersion`, `ProtocolNotImplemented`, `ProtocolDepthLimitExceeded`, `ProtocolUnknownError` |

The subclasses follow the existing numeric codes. For example, `FramedTransport`
reports an oversized frame as `UNKNOWN`, so it raises
`TransportUnknownError`. Rescuing `TransportSizeLimitExceeded` won't catch it.

Rescuing either base class still catches all its subclasses. Use
`e.is_a?(Thrift::TransportException)` instead of `e.class == Thrift::TransportException`.
Calling `Thrift::TransportException.new(type, message)` still creates a base
exception. For a subclass, use `e.class.new(message)`. Passing both `type` and
`message` to a subclass raises `ArgumentError`.

Logs and Ruby `Marshal` dumps use the subclass names, which older versions of
the gem don't define. The Thrift wire format hasn't changed.

Upgrade the Ruby runtime before regenerating code. New validators raise
`Thrift::ProtocolInvalidData` for missing required fields and unset unions.
Older generated code still raises `Thrift::ProtocolException` with type `INVALID_DATA`.

Generated structs and unions no longer check enum fields against the enum's
`VALID_VALUES`, so adding a value to an enum no longer breaks older readers. A field
read with a value its IDL does not define keeps the Integer and writes it back
unchanged, as enum values in lists, sets and maps already did, and as the C++, Go,
Rust and C# bindings do. `validate`, `read` and `write` no longer raise
`Invalid value of field ...!`. To reject values your code does not know, check
`MyEnum::VALID_VALUES.include?(value)` yourself.

`Thrift::SSLServerSocket` now performs TLS handshakes in one background thread
that drives them all without blocking, so a client that is slow to complete its
handshake no longer delays the others. `accept` still returns a transport whose
handshake has finished, or raises the error of one that failed. `to_io` now
returns an IO that is readable while `accept` has a result to return, instead of
the listening `TCPServer`; use `handle.to_io` to reach the listening socket, for
example to read its port. At most `max_handshakes` connections (default 64) are
held at a time, counting handshakes in progress and finished ones not yet
returned by `accept`; further connections wait in the listen backlog.

`listen` now raises `IOError` if the socket is already listening. Connections
use the context the socket listened with; one assigned with `ssl_context=`
takes effect at the next `listen`. `close` now waits for a lock, which a signal
trap cannot take. Called from a trap, `close` closes only the listening socket:
`accept` returns the connections that had already finished their handshake,
then raises `IOError`, and a later `close` outside the trap releases what is
left. To stop a server from a trap, call `shutdown(timeout, false)` on it
instead, as described under Stopping a server. Closing the listening socket
directly has the same effect on `accept`, but the port can stay bound for up to
a second.

`Thrift::SSLServerSocket#listen` now sets `OpenSSL::SSL::OP_IGNORE_UNEXPECTED_EOF`
on the context it listens with, when OpenSSL provides that option. A server no
longer treats a client that ends its TLS stream without a `close_notify` as an
error: it writes the replies it owes and then closes the connection, as it does
over plain TCP. Before, OpenSSL 3 failed the connection, and the client got a
TLS alert instead of its replies. The option is set on the context you pass in.
A context that has already been used for a connection is frozen and keeps the
options it has.

`Thrift::HTTPClientTransport` now raises `Thrift::TransportException::SIZE_LIMIT` for a
response body larger than `max_response_size`, and stops reading it. The option defaults to
`Thrift::HTTPClientTransport::DEFAULT_MAX_RESPONSE_SIZE` (16,384,000 bytes, the default
frame and string size limit); pass a higher value, as in
`HTTPClientTransport.new(url, max_response_size: 64_000_000)`, for larger responses. When
`Net::HTTP` chose the `Accept-Encoding` header, as it does unless `add_headers` sets one, a
gzip or deflate response is still inflated, and the limit counts the inflated body. Bytes
sent after the end of the compressed data count too. Other responses, including partial
ones with a `Content-Range`, are counted as received.

`Thrift::NonblockingServer` now handles one request per connection at a time. Before, it
read and queued every request a connection sent, and several workers could run requests
from the same connection at once, so a fast call could reply before an earlier slow one.
Now, while a worker handles a request, the server reads that connection only until the
next request is complete. It keeps the rest of that last read, up to 1 MiB, which can
hold many more small requests, and stops reading the connection until the last request
it has read is with a worker. Anything more the client sends waits in the socket
buffers, and once they fill, the client's writes block. Replies on a connection come
back in the order of the requests. A client that pipelines calls on one connection still
gets every reply until a call fails, as described below, but the calls no longer run in
parallel; open several connections to run calls in parallel. A client that sends many
requests on one connection before it reads any reply can fill the socket buffers in both
directions, as it already could with `SimpleServer` and `ThreadedServer`. The server then
waits to write a reply while the client waits to write a request. With the default
`client_timeout` of the server socket, the server closes the connection after that many
seconds. With `client_timeout: nil` or `0`, the connection stays stuck and holds a worker
until the client reads. Read replies while you write, or limit how many requests you send
ahead.

`Thrift::NonblockingServer` now closes a connection after a call whose processor raised
an error, as `SimpleServer`, `ThreadedServer` and `ThreadPoolServer` do, and runs none of
the calls the client sent after it on that connection. It still logs the error with its
backtrace. Before, it kept the connection open and answered the later calls, so a client
that pipelined calls read the reply to a later call as the reply to the failed one.

`Thrift::MultiplexedProcessor` now answers a call it cannot route with a
`Thrift::ApplicationException` reply instead of raising `Thrift::Exception`, as the C#,
Haxe and Delphi multiplexed processors do. A call to a service name that is not registered
gets `INTERNAL_ERROR`. A call without a service name, when no default processor is
registered, gets `INVALID_PROTOCOL`. A message that is neither a call nor a oneway call gets
`INVALID_MESSAGE_TYPE`. A oneway call gets no reply. The processor reads past the arguments
of the call and returns `false`, as a service processor does for an unknown method, so the
connection stays open and the server answers later calls on it. Before, `SimpleServer`,
`ThreadedServer` and `ThreadPoolServer` closed the connection after the error, and
`NonblockingServer` kept it open. The client's call raises `Thrift::ApplicationException`.
Code that rescued `Thrift::Exception` from `process` for these calls no longer sees it. A
call whose arguments cannot be read still raises. In a subclass, the protected `processor`
method now returns `nil` for a service name that is not registered instead of raising, and
the protected `check_type` and `check_default_processor` methods are gone.

`Thrift::RackApplication` now answers a call to a service name that is not registered, or a
call without a service name, with status 200 and the exception instead of status 500. It
answers such a call whose arguments cannot be read with status 400 instead of 500. A message
of another type still gets status 400.

`Thrift::MemoryBufferTransport` now raises `Thrift::TransportException` with type
`END_OF_FILE` when a read runs past its data, as the other transports do, instead of
`EOFError`. `Thrift::Deserializer` reads through it, so `deserialize` raises the same error
for truncated input. Code that rescues `EOFError` there must rescue
`Thrift::TransportException` instead. `Thrift::JsonProtocol` now raises
`Thrift::ProtocolException` for input that ends inside a `\u` escape from any transport, not
only from a memory buffer.

### 0.25.0

Ruby 2.7 support has been removed because the runtime reached end of life on
March 31, 2023. The Thrift gem now requires Ruby 3.0 or newer. Applications
still running Ruby 2.7 must upgrade Ruby before installing Thrift 0.25.0 or
remain on an earlier Thrift release.

Ruby HTTP servers now share one Rack endpoint. Run `Thrift::RackApplication`
as a Rack app, or mount it at one path in an app such as Rails. The
cross-language HTTP tests now cover Puma and Falcon.

`Thrift::MongrelHTTPServer` has been removed because Mongrel no longer works
with supported Ruby versions. To migrate, mount `Thrift::RackApplication` in
a supported Rack server. See [Rack HTTP Endpoint](#rack-http-endpoint).

`Thrift::ThinHTTPServer` is deprecated because Thin is no longer maintained.
Its EventMachine dependency also does not build on new Ruby development
versions. Creating a Thin server now prints a warning. Move to
`Thrift::RackApplication` with a supported Rack server such as Puma or Falcon.

`Thrift::SSLSocket` now verifies peers by default when no SSL context is
provided. It creates a context that uses the system certificate store. A
supplied SSL context is not reconfigured by Thrift, so the application is
responsible for its verification mode and trust sources. A newly constructed
`OpenSSL::SSL::SSLContext` defaults to `OpenSSL::SSL::VERIFY_NONE`; configuring
a trust source alone does not enable certificate chain verification. The server
certificate must still match the connection hostname.

`Thrift::NonblockingServer` now closes a connection whose frame declares more than
`max_frame_size` before it collects the frame. `max_frame_size` is a new keyword argument
and defaults to `Thrift::FramedTransport::DEFAULT_MAX_FRAME_SIZE` (16,384,000 bytes), the
limit `FramedTransport` already applies to the frame the worker reads back. A server that
accepted larger frames must pass a higher `max_frame_size:` to keep doing so.

`Thrift::Socket#open` now raises
`Thrift::TransportException::ALREADY_OPEN` when the TCP transport is already
open. Close the transport before opening it again.

Ruby struct, union, and exception serialization methods now accept an optional
remaining struct depth: `read(protocol, depth = 64)` and
`write(protocol, depth = 64)`.
Unknown and mismatched fields remain independently bounded by
`Thrift::BaseProtocol#skip`. The `write_field` and `write_type` helpers accept
an optional `remaining_depth`: custom writers must use
`write_field(field_info, fid, value, remaining_depth)` or
`write_type(field_info, value, remaining_depth)` for struct values. Custom
protocols and custom struct, union, or exception serialization overrides with
exact argument counts must accept and forward the optional depth argument (or
use `*args`) before upgrading.

`Thrift::BinaryProtocol`, `Thrift::BinaryProtocolAccelerated` and `Thrift::CompactProtocol`
now refuse a string or binary field longer than `max_string_size` before reading it,
with a `ProtocolException` of type `SIZE_LIMIT`. The maximum defaults to
`Thrift::BaseProtocol::DEFAULT_MAX_STRING_SIZE`, 16384000 bytes, the frame size limit
the framed transports apply, and is a keyword argument of the three protocols and
their factories. Pass `max_string_size: nil` to read strings of any length, as before.

### 0.24.0

Connect timeout handling changed for both `Thrift::Socket` and
`Thrift::SSLSocket`.

- `timeout == nil` and `timeout == 0` now use blocking connect/open semantics.
  Older releases already treated `nil` that way, but treated `0` differently
  across operations: `read` and `write` used the blocking path, plain TCP
  `open` used a zero-length poll, and TLS `open` could spin in the handshake
  retry loop.
- Positive timeouts now bound the whole connect/open operation instead of
  effectively applying a fresh timeout window at each wait or address attempt.
  For plain TCP this budget is shared across address fallback. For TLS it is
  shared across the TCP connect and the SSL handshake.
- Connect/open timeout expiry now raises
  `Thrift::TransportException::TIMED_OUT`. Older releases could report the same
  condition as `NOT_OPEN`, and `Thrift::SSLSocket` could keep retrying the
  handshake after the wait timed out.

If your application matched `NOT_OPEN` for connect timeout handling, update it
to handle `TIMED_OUT`. If you relied on `timeout = 0` meaning immediate failure
or on repeated retries extending the effective timeout during TCP fallback or
TLS handshake, update those call paths before upgrading.

Ruby server socket transports now apply a 5-second timeout to accepted client
sockets by default. This prevents stalled clients from blocking server threads
indefinitely during response writes. Applications that intentionally require
blocking accepted sockets can pass `client_timeout: nil` or `client_timeout: 0`
when constructing `Thrift::ServerSocket`, `Thrift::SSLServerSocket`, or
`Thrift::UNIXServerSocket`.

Generated Ruby structs and unions now suffix field ID constants as
`*_FIELD_ID` instead of exposing bare uppercased field names. For example,
`MyStruct::FOO` becomes `MyStruct::FOO_FIELD_ID`. This avoids collisions with
the generated `FIELDS` metadata hash for field names such as `fields`, but it
is a source-compatible break if your application referenced the old constants
directly. Regenerate Ruby code and update those constant references atomically.

Ruby binary protocol writers now enforce signed Thrift integer ranges before
serializing values. `byte`, `i16`, `i32`, and `i64` writes reject values outside
their declared signed ranges, and binary/string/container sizes must fit in a
non-negative signed `i32` length. Older releases could silently wrap or clip
some out-of-range values, such as writing `255` as a byte that read back as
`-1`. This applies to both `Thrift::BinaryProtocol` and
`Thrift::BinaryProtocolAccelerated`.

### 0.23.0

The documented source-build flow now effectively requires Ruby `2.7+`.
The committed development bundle no longer resolves on Ruby `2.6`
(`json-2.18.1 requires ruby version >= 2.7`), so building and testing this
library from source should be treated as `2.7+`.

Generated structs and unions now consistently raise
`Thrift::ProtocolException::INVALID_DATA` for invalid payloads such as unset
required fields, invalid enum values, or invalid union state. If your
application or tests matched older exception types or messages, update them.

Regenerated Ruby clients now validate replies more strictly. Mismatched reply
message types, method names, or sequence IDs raise
`Thrift::ApplicationException::INVALID_MESSAGE_TYPE`,
`Thrift::ApplicationException::WRONG_METHOD_NAME`, or
`Thrift::ApplicationException::BAD_SEQUENCE_ID`. If you relied on older,
looser reply handling in servers, proxies, or tests, regenerate and update
those call paths together.

Generated Ruby clients have never been safe to share across concurrent
threads. A client tracks pending sequence IDs on a single reply stream, so use
one client/transport pair per thread or serialize access yourself.

Treat `Thrift::ApplicationException::BAD_SEQUENCE_ID` as a correctness bug
that needs immediate attention. It means the client read a reply whose
sequence ID did not match the next pending request, so the connection may
already be out of sync and you may be reading a reply intended for a
different call. The most common cause is sharing one client across threads,
but a buggy proxy or server can also cause it.

### 0.13.0

Ruby development and CI moved to Ruby `2.4+`, but the runtime still claimed
support for older interpreters. Treat Ruby `< 2.4` on the `0.13.x` line as
best-effort, not guaranteed.

- Historical note for very old releases: the Ruby runtime was rearranged to use
  more Ruby-like names, and generated files switched to underscored filenames.
  If you are upgrading very old code, regenerate your Ruby bindings and update
  any old `T*` constants or legacy require paths such as
  `TBinaryProtocol` -> `Thrift::BinaryProtocol`.
- `rb:namespaced` changes the generated file layout. Flat output from
  `thrift --gen rb` and namespaced output from `thrift --gen rb:namespaced`
  use different require paths, so switch them atomically with regenerated code.

  ```ruby
  # --gen rb
  require 'calculator'

  # --gen rb:namespaced
  require 'my_namespace/calculator'
  ```

## Migration Notes

- If you upgrade to `0.25.0`, note that `Thrift::SSLSocket` now verifies peers
  by default when it creates the SSL context. Supplied contexts are used
  unchanged and must configure their own verification mode and trust sources.
  A blank supplied context defaults to `OpenSSL::SSL::VERIFY_NONE`. Hostname
  checking is performed for both supplied and default contexts.
- If you upgrade to `0.25.0`, close a `Thrift::Socket` before calling `open`
  again. A duplicate open now raises
  `Thrift::TransportException::ALREADY_OPEN`.
- If you upgrade to `0.24.0`, treat `timeout` on `Thrift::Socket` and
  `Thrift::SSLSocket` as one budget for the whole open path. For
  `Thrift::SSLSocket`, that includes both the TCP connect and the TLS
  handshake.
- If you upgrade to `0.24.0`, handle connect/open timeout expiry as
  `Thrift::TransportException::TIMED_OUT` instead of `NOT_OPEN`.
- If you upgrade across the stricter reply-validation changes, regenerate all
  Ruby stubs and deploy them with the matching Ruby runtime. Do not mix old
  generated code, new generated code, and new runtime code on the same client
  path without testing that combination.
- If you receive `Thrift::ApplicationException::BAD_SEQUENCE_ID`, treat the
  connection as out of sync. Close it, create a new client/transport pair, and
  investigate the root cause before retrying.
- Do not share one generated Ruby client across concurrent threads. Use one
  client/transport pair per thread, or serialize access to a shared client.
- If you switch between `thrift --gen rb` and `thrift --gen rb:namespaced`,
  regenerate all Ruby output and update `require` paths in the same change.

## Runtime Notes

- Loading the `thrift_native` extension changes which implementation you are
  running. It replaces
  `Thrift::Struct`, `Thrift::Union`, and `Thrift::CompactProtocol` methods
  with C implementations in place. `Thrift::BinaryProtocol` remains available
  in pure Ruby, and the C-backed binary protocol is opt-in through
  `Thrift::BinaryProtocolAcceleratedFactory` or
  `Thrift::BinaryProtocolAccelerated` when that class is available.
- The native extension is optional. If it cannot be built or loaded, Thrift
  falls back to the pure-Ruby implementation. This mainly changes performance
  and implementation details.
- JRuby skips the native extension automatically and uses the pure-Ruby path.
- Do not share one client instance across concurrent threads. A client tracks
  request and reply state on a single transport stream.
- `Thrift::NonblockingServer` expects framed input. Use
  `Thrift::FramedTransport` with it on the wire.
- `Thrift::NonblockingServer` handles one request per connection at a time and
  replies in request order. Once the next request of a connection is complete,
  it stops reading that connection until the last request it has read is with
  a worker. It then holds the request being handled, the next request, and the
  rest of the read that completed it, up to 1 MiB. Use several connections to
  run calls in parallel. A client that sends requests without reading replies,
  until the server can no longer write them, holds a worker until it reads or
  until `client_timeout` closes the connection. With `client_timeout: nil` or
  `0`, one such client per worker stops the server from answering anyone.
- Client and server must agree on transport and protocol choices. If you
  switch to SSL, HTTP, header transport, zlib transport, compact protocol, or
  namespaced generated code, update both ends together.
- `Thrift::ZlibTransport` works with the zlib transports of the other Thrift
  libraries. A message may decompress to at most 16,384,000 bytes by default;
  pass `max_decompressed_size:` to change it.
- `Thrift::HTTPClientTransport` rejects a response body larger than 16,384,000
  bytes by default, counting an inflated gzip or deflate body after inflating
  it; pass `max_response_size:` to change the limit.
- HTTPS client transport and `Thrift::SSLSocket` verify peers by default.
  When no SSL context is provided, `Thrift::SSLSocket` creates one with peer
  verification and the system certificate store. Thrift passes a context
  supplied to `Thrift::SSLSocket` to OpenSSL without reconfiguring it;
  `Thrift::SSLServerSocket` adds only `OpenSSL::SSL::OP_IGNORE_UNEXPECTED_EOF`
  to its context, as described under 0.26.0. `Thrift::SSLSocket` always
  checks the certificate against `server_hostname` (or the connection host by
  default). `OpenSSL::SSL::SSLContext.new` defaults to
  `OpenSSL::SSL::VERIFY_NONE`, and setting `ca_file`, `ca_path`, or `cert_store`
  does not enable verification by itself. Set `verify_mode` explicitly when
  supplying a context. For example, to disable certificate chain verification:

  ```ruby
  context = OpenSSL::SSL::SSLContext.new
  context.verify_mode = OpenSSL::SSL::VERIFY_NONE
  socket = Thrift::SSLSocket.new(host, port, nil, context)
  ```
