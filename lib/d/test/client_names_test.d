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
 */
module client_names_test;

import std.exception : enforce;
import thrift.base;
import thrift.codegen.base;
import thrift.codegen.client;
import thrift.codegen.processor;
import thrift.protocol.binary;
import thrift.protocol.processor;
import thrift.transport.base;
import thrift.transport.memory;

/// Method parameters named like the locals of the generated client methods
/// (THRIFT-3457).
interface Names {
  string echo(string skip, string result, string msg, string args);
  string more(string seqid_, string methodName, string _return, string x);
  string prefixed(string thrift_args, string thrift_result,
    string iprot_, string oprot_
  );
  void ping(string skip);

  enum methodMeta = [
    TMethodMeta("echo", [TParamMeta("skip", 1), TParamMeta("result", 2),
      TParamMeta("msg", 3), TParamMeta("args", 4)]),
    TMethodMeta("more", [TParamMeta("seqid_", 1), TParamMeta("methodName", 2),
      TParamMeta("_return", 3), TParamMeta("x", 4)]),
    TMethodMeta("prefixed", [TParamMeta("thrift_args", 1),
      TParamMeta("thrift_result", 2),
      TParamMeta("iprot_", 3), TParamMeta("oprot_", 4)]),
    TMethodMeta("ping", [TParamMeta("skip", 1)], [], TMethodType.ONEWAY)
  ];
}

class NamesHandler : Names {
  override string echo(string skip, string result, string msg, string args) {
    return skip ~ "|" ~ result ~ "|" ~ msg ~ "|" ~ args;
  }
  override string more(string seqid_, string methodName, string _return,
    string x
  ) {
    return seqid_ ~ "|" ~ methodName ~ "|" ~ _return ~ "|" ~ x;
  }
  override string prefixed(string thrift_args, string thrift_result,
    string iprot_, string oprot_
  ) {
    return thrift_args ~ thrift_result ~ iprot_ ~ oprot_;
  }
  override void ping(string skip) {
    pinged = skip;
  }
  string pinged;
}

/// Answers each flushed request by running it through the server processor.
class LoopbackTransport : TBaseTransport {
  this(TProcessor processor) {
    processor_ = processor;
    request_ = new TMemoryBuffer;
    reply_ = new TMemoryBuffer;
  }

  override bool isOpen() @property {
    return true;
  }

  override size_t read(ubyte[] buf) {
    return reply_.read(buf);
  }

  override void write(in ubyte[] buf) {
    request_.write(buf);
  }

  override void flush() {
    auto pf = new TBinaryProtocolFactory!();
    auto input = new TMemoryBuffer(request_.getContents());
    request_.reset();
    processor_.process(pf.getProtocol(input), pf.getProtocol(reply_));
  }

  TProcessor processor_;
  TMemoryBuffer request_;
  TMemoryBuffer reply_;
}

void main() {
  auto handler = new NamesHandler;
  auto transport = new LoopbackTransport(new TServiceProcessor!Names(handler));
  auto client = tClient!Names(new TBinaryProtocol!()(transport));

  enforce(client.echo("a", "b", "c", "d") == "a|b|c|d");
  enforce(client.more("e", "f", "g", "h") == "e|f|g|h");
  enforce(client.prefixed("i", "j", "k", "l") == "ijkl");
  client.ping("p");
  enforce(handler.pinged == "p", "oneway call lost its argument");
}
