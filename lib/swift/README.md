Thrift Swift Library
=========================

License
-------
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


## Requirements
Swift 6.0 or later, on macOS, iOS, tvOS, watchOS and Linux. The library and the
generated code build in the Swift 5 language mode. CI builds and tests them with
Swift 6.0.3 and 6.4.4 on Linux, and with the Swift of the default Xcode on macOS.

## Build
    swift build

## Test
    swift test

`make check` also generates code for the IDL files under `test/` and compiles
it; `codegen/run-Swift-Codegen-Tests.sh` does that on its own.

## Install Library
##### Swift Package Manager
Add the following to your Package.swift
```swift
dependencies: [
    .package(url: "https://github.com/apache/thrift.git", from: "0.26.0")
],
targets: [
    .target(name: "MyTarget", dependencies: [.product(name: "Thrift", package: "thrift")])
]
```

A package with `swift-tools-version:6.0` or later uses the Swift 6 language mode, unless you say
otherwise. The generated code of a service does not compile in that mode, and neither do some
constants. So set the Swift 5 mode for the target that has the generated code:
```swift
    .target(name: "MyTarget", dependencies: [.product(name: "Thrift", package: "thrift")],
            swiftSettings: [.swiftLanguageMode(.v5)])
```

##### CocoaPods
Add the following to your Podfile
```ruby
    pod 'Thrift', :git => 'https://github.com/apache/thrift.git', :tag => 'v0.26.0'
```

## Thrift Compiler

You can compile IDL sources for Swift with the following command:

    thrift --gen swift thrift_file

In Xcode, new app projects have `MainActor` as their "Default Actor Isolation". Put the generated
code into a target or a package of its own, without this setting. Clients do not compile with it,
and as their functions wait for the server, the main thread is the wrong place for them anyway.

## Client Example
```swift
do {
    let transport = try TSocketTransport(hostname: "localhost", port: 9090, connectTimeout: 5)
    transport.timeout = 10

    let proto = TBinaryProtocol(on: transport)
    let client = ThriftTestClient(inoutProtocol: proto)
    try client.testVoid()
} catch let error {
    print("\(error)")
}
```

The timeouts are in seconds. Without them, a client waits for its server for as long as it takes.

After an exception that the service declares, or a `TApplicationError` of the server, the client can
go on with the next call. After any other error, close the transport and use a new one.
`TSocketTransport` closes itself when a read or a write fails, but not when the protocol gives up,
for example because of a limit (see below). The rest of the message has not been sent or read then,
and the next call would begin in the middle of it. A new connection is also needed after a
`TApplicationError` with the code `badSequenceId`, `wrongMethodName` or `invalidMessageType`: the
client has got the reply to another call.

When a transport fails, for example because of a timeout, it throws a `TTransportError`. The binary
and the compact protocol wrap that in a `TProtocolError`, as its `underlyingError`:

```swift
} catch let error as TProtocolError {
    if case .timedOut? = (error.underlyingError as? TTransportError)?.error {
        print("The server has not answered in time")
    }
}
```

## Server Example
```swift
let server = try TSocketServer(port: 9090,
                               inProtocol: TBinaryProtocol.self,
                               outProtocol: TBinaryProtocol.self,
                               processor: ThriftTestProcessor(service: handler),
                               configuration: TConfiguration(maxMessageSize: 1024 * 1024),
                               clientTimeout: 60)
```

`TSocketServer` listens on all IPv4 addresses of the machine until you call `stop()`. It serves
each client on a thread of its own, so your handler has to guard what its calls share. You can
leave out the last two arguments: the `configuration` has the limits for messages (see below), and
after `clientTimeout` seconds without data the server ends a connection. `TFramedSocketServer` is
the same for clients that use `TFramedTransport`.

When a client has left, the server posts the notification `TSocketServerClientConnectionFinished` on
the main queue. So the main thread has to run that queue, for example with `dispatchMain()`.

The library has no HTTP server. With the one that you use, hand the body of a request to the
processor, and answer with what this returns:

```swift
func respond(to body: Data) throws -> Data {
    let request = TMemoryBufferTransport(readBuffer: body)
    let response = TMemoryBufferTransport()
    try processor.process(on: TBinaryProtocol(on: request),
                          outProtocol: TBinaryProtocol(on: response))
    return response.writeBuffer
}
```

## Limits
As in the other languages, the library limits what it reads from a peer. The limits are in the
`configuration` of a transport, a `TConfiguration`, and the protocols on top of it take them from
there:

```swift
let framed = TFramedTransport(transport: transport)
framed.configuration.maxMessageSize = 1024 * 1024
framed.configuration.maxContainerSize = 10000
```

| Property           | Default         | Limit |
| ------------------ | --------------- | ----- |
| `maxMessageSize`   | 104857600 bytes | The size of a message, or of a struct that is read outside of a message. |
| `maxFrameSize`     | 16384000 bytes  | The size of a frame in `TFramedTransport`. If `maxMessageSize` is smaller, that is the limit. |
| `recursionLimit`   | 64              | How deep structs may be nested. Holds for writing as well. In a field that the code does not know, every value inside of another one counts. |
| `maxContainerSize` | none            | The number of elements of a list, set or map. |

A message over a limit ends with a `TProtocolError`: `.depthLimit` for the `recursionLimit` and
`.sizeLimit` for the others. For a frame that is too large, `TFramedTransport` closes the connection
and throws a `TTransportError.sizeLimit`; the binary and the compact protocol make it a
`TProtocolError` with the same text. Raise a limit if your messages need it.

A transport of your own has the default limits. To make them adjustable, give it a property
`var configuration: TConfiguration`.

The generated code counts the structs that it reads. Code from an older compiler does not, so
generate it again. A protocol class of your own has to store `recursionDepth` to have this limit.

In Foundation of Swift 6.0, `Data` only looks at its first 80 bytes when it is hashed. A set with
thousands of long `binary` elements that start the same takes long to read there, and so does a map
with such keys. `maxContainerSize` helps against that.

## Library Notes
- Eliminated Protocol Factories, They were only used in async clients and server implementations,
  where Generics provide a better alternative.
- Swifty Errors, All `TError` types have a nested Enum with their codes, called `ErrorCode` or
  `Code`, as well as some extra flavor where needed.
- Value typed everything.  `TTransport` operates on value typed `Data` rather than reference typed
  `NSData` or `UnsafeBufferPointer`s
- Swift 3 Named protocols.  Swift 3 naming conventions suggest the elimination of redundant words
  that can be inferred from variable/function signatures.  This renaming is applied throughout the
  Swift 3 library converting most naming conventions used in the Swift2/Cocoa library to Swift
  3-esque naming conventions. eg.
```swift
func readString() throws -> String
func writeString(_ val: String) throws
```
have been renamed to eliminate redundant words:
```swift
func read() throws -> String
func write(_ val: String) throws
```

- Eliminated `THTTPTransport` that uses `NSURLConnection` due to it being deprecated and not
  available at all in Swift 3 for Linux.  `THTTPSessionTransport` from the Swift2/Cocoa library that
  uses `NSURLSession` leverages `URLSession`, providing both synchronous (with semaphores) and
  asynchronous behavior.
- Probably some More things I've missed here.

## Generator Notes
#### Generator Flags
| Flag          | Description           |
| ------------- |:-------------:|
| async_clients | Generate clients which invoke asynchronously via block syntax. The clients are called `<Service>AsyncClient` |
| no_strict     | Accepted, but has no effect so far |
| namespaced     | Generate a directory for every `namespace swift`, to be compiled as a module of its own that imports the ones of the included files. A file without a namespace gets a directory with its own name. The module is called like the directory, with `_` for characters that Swift does not allow in an identifier. Needed when two files declare the same name. |
| debug_descriptions | Allow use of debugDescription so the app can add description via a category/extension       |
| log_unexpected | Accepted, but has no effect so far |
| safe_enums     | Generate enum types with an `unknown` case (`unknownValue` if the IDL has a value of that name) to handle unspecified values rather than throw a serialization error  |

Without `namespaced`, the code for an IDL file and for the files it includes belongs in one Swift
module, where a name stands for one type. So the files must not define the same name twice, and a
type called like one of Swift's, such as `Data`, also replaces that one in the code for the included
files. With `namespaced`, every namespace has its own names.

Swift looks for a type before it looks for a module. So if a module has the name of a type, such as
`Order` for an `Order.thrift` with a struct `Order`, the code for other files names the types in it
without the module. That only works if no other module there has a type with the same name.

Most thrift libraries allow empty initialization of Structs, initializing `required` fields with
nil/null/None (Python and Node generators).  Swift on the other hand requires initializers to
initialize all non-Optional fields, and thus an initializer needs a value for every field that is
neither `optional` nor has a default value in the IDL (unlike in the Swift 2/Cocoa generator).  In
other languages, this allows the sending of NULL values in fields that are marked `required`, and
thus will throw an error in Swift clients attempting to validate fields.

#### Names
The values of an enum are written in small letters, and the name of a constant starts with a capital
one, unless that is the name of a type. A field called `hashValue` is the property `hashValue_`,
since every generated type is `Hashable`. If two values of an enum have the same number, the second
name stands for the first value.

#### Default values
A field that nobody sets has its default value from the IDL, as in the other
languages. The initializer without the `optional` fields has the default values
as default arguments, an `optional` field starts with its default value instead
of `nil`, and so does a field that the data being read leaves out.

#### Recursive types
A struct can contain itself through an `optional` field, a container or a union.
If it contains itself through a field that is neither `optional` nor `required`,
that field is an Optional in Swift: otherwise nobody could construct a value.

#### Unions
A union is an enum in Swift, which has no case for a member that the code does not know, for example
one from a newer version of the IDL. An `optional` field with such a union is `nil`. In any other
place, such as in a list, the whole message cannot be read.

#### Strings as keys
Two strings are equal in Swift if they have the same characters, even if these are encoded in
different ways, such as "é" as one code point or as two. So they are one key of a map and one
element of a set, while other languages may keep both.

## What's implemented
#### Library
##### Transports
- [x] TSocketTransport - CFSocket and PosixSocket variants available. CFSocket variant only
  currently available for Darwin platforms
- [x] TSSLSocketTransport - TLS 1.2 over TCP, checks the certificate and the host name. Currently
  only available for Darwin platforms
- [x] THTTPSessionTransport - On Linux, `URLSession` does not tell how much of a response has
  arrived. So the size of one without a `Content-Length` is checked when it is complete.
- [x] TSocketServer - Over TCP or a Unix domain socket
- [x] TFramedTransport
- [x] TMemoryBufferTransport
- [x] TFileTransport - A few variants using File handles and file descriptors.
- [x] TStreamTransport - Fully functional in Darwin, Foundation backing not yet completed in Linux
  (This limits TCFSocketTransport to Darwin)
- [ ] HTTPServer - Currently there is no lightweight  HTTPServer implementation the Swift Standard
  Library, so other 3rd party alternatives are required and out of scope for the Thrift library. See
  the server example for how to use one.
- [ ] Other (gz, etc)

##### Protocols
- [x] TBinaryProtocol
- [x] TCompactProtocol
- [x] TJSONProtocol
- [x] TMultiplexedProtocol - Several services on one connection, with `MultiplexedProcessor` in the
  server

##### Generator
- [x] Code Complete Generator
- [x] Async clients
- [x] Documentation Generation - Generator will transplant IDL docs to Swift code for easy lookup in
  Xcode
- [x] Default Values
- [ ] no_strict mode
- [x] Namespacing - One module for each namespace, with the option `namespaced`

## Breaking Changes
### Since 0.23.0
0.24.0 and 0.25.0 did not have this library (THRIFT-5864). Generate your code again: code from the
compiler of 0.23.0 still builds, but lacks most of what follows.

On the wire:
- The binary and the compact protocol write a `uuid` in network byte order, as the specification
  says. Its two halves were swapped, so 0.23.0 reads another value.
- If a handler throws an error that the IDL does not declare, the client gets a `TApplicationError`
  with the code `internalError`. It used to get no reply.
- `TApplicationError` has the codes of the other languages for `invalidTransform` (8) and
  `invalidProtocol` (9). They were swapped.

For programs:
- Swift 6.0 or later is needed.
- Messages, frames and nested structs over a limit are refused, see [Limits](#limits).
- A field that the data leaves out has its default value unless it is `required`, see
  [Default values](#default-values). It used to be `nil` if it was `optional`, and otherwise the
  struct could not be read.
- A field that is neither `optional` nor `required` is an Optional if its struct contains itself
  through it, see [Recursive types](#recursive-types). Nobody could construct such a struct before.
- A server calls the handler of a one-way function. It used to ignore the call.
- A client throws a `TApplicationError` if a reply does not belong to its call.
- `TSocketTransport` closes the connection when a read or a write fails. Its `write(data:)` can
  throw.
- `THTTPSessionTransport` calls `responseValidate` for every response, and reports `timedOut` only
  for a timeout.
- TLS needs version 1.2 or later.
- A subclass of `TSocketServer` that overrides an initializer has to take the new parameters
  `configuration` and `clientTimeout`.
- If two values of an enum have the same number, a `switch` has one case for both, see
  [Names](#names).
- With the option `namespaced`, a Swift file has the name of its IDL file.
