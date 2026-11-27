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

(* Accept test for TServerSocket.

   A connection waits in the listen queue while the process has no file
   descriptor left for it, so accept fails with EMFILE. The descriptors are
   given back shortly after. TServerSocket#accept has to come back with that
   connection, not with the error: a server's accept loop ends on an exception.

   The Makefile runs this with a low descriptor limit, so that running out
   takes a few dozen descriptors. *)

let fail msg = prerr_endline ("FAIL: " ^ msg); exit 1

let free_port () =
  let s = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
    Unix.bind s (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
    let port = match Unix.getsockname s with
        Unix.ADDR_INET (_, p) -> p
      | _ -> fail "no port" in
      Unix.close s;
      port

(* Opens descriptors until the process has none left, and returns them. *)
let rec use_up_descriptors held =
  if List.length held > 4096 then
    fail "the descriptor limit is too high for this test; run it under ulimit -n 64";
  match (try Some (Unix.openfile "/dev/null" [Unix.O_RDONLY] 0) with
           Unix.Unix_error (Unix.EMFILE, _, _) -> None) with
      Some fd -> use_up_descriptors (fd :: held)
    | None -> held

let () =
  let port = free_port () in
  let server = new TServerSocket.t port in
    server#listen;
    let client = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
      Unix.connect client (Unix.ADDR_INET (Unix.inet_addr_loopback, port));
      (* The thread that gives the descriptors back is started while there
         are still some to start it with. *)
      let held = ref [] in
      let release () =
        while !held = [] do Thread.delay 0.05 done;
        Thread.delay 0.3;
        List.iter Unix.close !held in
        ignore (Thread.create release ());
        held := use_up_descriptors [];
        (match (try Ok server#accept with e -> Error e) with
             Ok _ -> ()
           | Error e ->
               fail ("accept raised " ^ Printexc.to_string e
                     ^ " while the process was out of file descriptors"));
        print_endline "test_accept_retry: ok"
