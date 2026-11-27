(*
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
*)

(* Stands in for src/TChannelTransport.ml in test_accept_retry, which needs
   the class TServerSocket hands a connection to but never reads or writes
   through it. The real one reads into a string, which current OCaml no longer
   compiles. *)

open Thrift

class t ((i : in_channel), (_o : out_channel)) =
object
  inherit Transport.t
  val mutable opened = true
  method isOpen = opened
  method opn = ()
  method close = close_in i; opened <- false
  method read _buf _off _len = 0
  method write _buf _off _len = ()
  method flush = ()
end
