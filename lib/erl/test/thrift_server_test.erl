%%
%% Licensed to the Apache Software Foundation (ASF) under one
%% or more contributor license agreements. See the NOTICE file
%% distributed with this work for additional information
%% regarding copyright ownership. The ASF licenses this file
%% to you under the Apache License, Version 2.0 (the
%% "License"); you may not use this file except in compliance
%% with the License. You may obtain a copy of the License at
%%
%%   http://www.apache.org/licenses/LICENSE-2.0
%%
%% Unless required by applicable law or agreed to in writing,
%% software distributed under the License is distributed on an
%% "AS IS" BASIS, WITHOUT WARRANTIES OR CONDITIONS OF ANY
%% KIND, either express or implied. See the License for the
%% specific language governing permissions and limitations
%% under the License.
%%

-module(thrift_server_test).

-include_lib("eunit/include/eunit.hrl").

%% thrift_server accepts through prim_inet:async_accept/2, which answers with
%% an inet_async message. These tests send the server the message of an accept
%% that failed, or have it start an accept that fails at once.

failed_accept_test_() ->
    [
        {"an aborted connection leaves the server accepting",
            with_server(fun(Server) ->
                Ref = acceptor_ref(Server),
                fail_accept(Server, econnaborted),
                ?assertNotEqual(Ref, wait_for_new_acceptor(Server, Ref))
            end)},
        {"running out of file descriptors leaves the server accepting",
            with_server(fun(Server) ->
                Ref = acceptor_ref(Server),
                fail_accept(Server, emfile),
                ?assertNotEqual(Ref, wait_for_new_acceptor(Server, Ref))
            end)},
        {"a closed listen socket stops the server",
            with_server(fun(Server) ->
                Monitor = erlang:monitor(process, Server),
                fail_accept(Server, closed),
                receive
                    {'DOWN', Monitor, process, Server, Reason} ->
                        ?assertEqual({error, closed}, Reason)
                after 5000 ->
                    ?assert(false)
                end
            end)},
        {"an accept that cannot be started stops the server",
            with_server(fun(Server) ->
                Monitor = erlang:monitor(process, Server),
                {ok, Closed} = gen_tcp:listen(0, []),
                ok = gen_tcp:close(Closed),
                sys:replace_state(Server, fun(State) ->
                    setelement(3, setelement(2, State, Closed), undefined)
                end),
                Server ! accept_retry,
                receive
                    {'DOWN', Monitor, process, Server, Reason} ->
                        ?assertMatch({error, _}, Reason)
                after 5000 ->
                    ?assert(false)
                end
            end)}
    ].

with_server(Test) ->
    fun() ->
        {ok, Server} = thrift_server:start_link(0, undefined, ?MODULE),
        true = unlink(Server),
        try
            Test(Server)
        after
            %% the server has a registered name: the next one starts once
            %% this one is gone
            Monitor = erlang:monitor(process, Server),
            exit(Server, kill),
            receive
                {'DOWN', Monitor, process, Server, _} -> ok
            end
        end
    end.

%% The state is #state{listen_socket, acceptor_ref, service, handler}.
listen_socket(Server) -> element(2, sys:get_state(Server)).
acceptor_ref(Server) -> element(3, sys:get_state(Server)).

fail_accept(Server, Reason) ->
    Server ! {inet_async, listen_socket(Server), acceptor_ref(Server), {error, Reason}},
    ok.

%% Returns the reference of the accept the server started after the one that
%% failed. A server that stopped has no state to ask for, which fails the test.
wait_for_new_acceptor(Server, OldRef) ->
    wait_for_new_acceptor(Server, OldRef, 50).

wait_for_new_acceptor(Server, OldRef, Attempts) ->
    case acceptor_ref(Server) of
        Ref when Ref =/= undefined, Ref =/= OldRef ->
            Ref;
        _ when Attempts > 0 ->
            timer:sleep(20),
            wait_for_new_acceptor(Server, OldRef, Attempts - 1)
    end.
