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

-module(test_thrift_unix_socket).

-include_lib("eunit/include/eunit.hrl").

-export([handle_function/2, handle_error/2]).

-define(SERVICE, multiplexing__calculator_thrift).

handle_function(add, {X, Y}) ->
    {reply, X + Y}.

handle_error(_Function, _Reason) ->
    ok.

%% Short, because sun_path holds about 100 bytes, and unique per VM.
socket_path() ->
    Name = io_lib:format("thrift-~s-~b.sock", [os:getpid(), erlang:unique_integer([positive])]),
    filename:join("/tmp", lists:flatten(Name)).

start_server(Path) ->
    thrift_socket_server:start([
        {unix_socket, Path}, {handler, ?MODULE}, {service, ?SERVICE}, {name, unix_socket_test_srv}
    ]).

%% Start a server, call it once and stop it.
serve_add(Path, X, Y) ->
    {ok, Server} = start_server(Path),
    try
        ?assertEqual(0, gen_server:call(Server, {get, port})),
        {ok, Client} = thrift_client_util:new({local, Path}, 0, ?SERVICE, []),
        {Client1, {ok, Sum}} = thrift_client:call(Client, add, [X, Y]),
        thrift_client:close(Client1),
        Sum
    after
        stop_server(Server)
    end.

%% The server is linked to its caller, so a refused start would end the test.
%% Before OTP 26 the exit also arrives as a message.
start_refused(Path) ->
    Old = process_flag(trap_exit, true),
    try
        Result = start_server(Path),
        receive
            {'EXIT', _, _} -> Result
        after 200 -> Result
        end
    after
        process_flag(trap_exit, Old)
    end.

%% thrift_socket_server:stop/1 does not wait for the server to exit.
stop_server(Server) ->
    Ref = monitor(process, Server),
    thrift_socket_server:stop(Server),
    receive
        {'DOWN', Ref, process, Server, _} -> ok
    after 5000 -> error(server_did_not_stop)
    end.

%% A client transport talks to a plain listener on a unix domain socket.
client_test() ->
    Path = socket_path(),
    {ok, Listen} = gen_tcp:listen(0, [local, {ip, {local, Path}}, binary, {active, false}]),
    Self = self(),
    Acceptor = spawn_link(fun() ->
        {ok, S} = gen_tcp:accept(Listen),
        {ok, Data} = gen_tcp:recv(S, 4, 5000),
        ok = gen_tcp:send(S, Data),
        Self ! {echoed, Data},
        gen_tcp:close(S)
    end),
    {ok, Factory} = thrift_socket_transport:new_transport_factory({local, Path}, 0, []),
    {ok, Transport} = Factory(),
    {T1, ok} = thrift_transport:write(Transport, <<"ping">>),
    {T2, ok} = thrift_transport:flush(T1),
    {T3, {ok, <<"ping">>}} = thrift_transport:read(T2, 4),
    receive
        {echoed, <<"ping">>} -> ok
    after 5000 -> ?assert(false)
    end,
    thrift_transport:close(T3),
    unlink(Acceptor),
    gen_tcp:close(Listen),
    file:delete(Path).

%% Connecting to {local, Path} must not pass TCP-only options.
client_options_test() ->
    Path = socket_path(),
    {ok, Listen} = gen_tcp:listen(0, [local, {ip, {local, Path}}, binary, {active, false}]),
    meck:new(gen_tcp, [unstick, passthrough]),
    try
        {ok, Factory} = thrift_socket_transport:new_transport_factory({local, Path}, 0, []),
        {ok, Transport} = Factory(),
        [Opts] = [O || {_, {gen_tcp, connect, [{local, _}, 0, O, _]}, _} <- meck:history(gen_tcp)],
        ?assertNot(lists:keymember(nodelay, 1, Opts)),
        ?assert(lists:member(local, Opts)),
        thrift_transport:close(Transport)
    after
        meck:unload(gen_tcp),
        gen_tcp:close(Listen),
        file:delete(Path)
    end.

%% thrift_socket_server answers calls on the path given by unix_socket, and can
%% be started again on the file it left behind.
server_test() ->
    Path = socket_path(),
    try
        ?assertEqual(3, serve_add(Path, 1, 2)),
        ?assertEqual(7, serve_add(Path, 3, 4))
    after
        file:delete(Path)
    end.

%% A path that another server listens on is not taken over.
server_path_in_use_test() ->
    Path = socket_path(),
    {ok, Listen} = gen_tcp:listen(0, [local, {ip, {local, Path}}, binary, {active, false}]),
    try
        ?assertEqual({error, eaddrinuse}, start_refused(Path)),
        {ok, Socket} = gen_tcp:connect({local, Path}, 0, [local]),
        gen_tcp:close(Socket)
    after
        gen_tcp:close(Listen),
        file:delete(Path)
    end.

%% Neither is a file that is not a socket deleted.
server_path_is_a_file_test() ->
    Path = socket_path(),
    ok = file:write_file(Path, <<"data">>),
    try
        ?assertEqual({error, eaddrinuse}, start_refused(Path)),
        ?assertEqual({ok, <<"data">>}, file:read_file(Path))
    after
        file:delete(Path)
    end.

%% A link to an abandoned socket belongs to the caller.
server_path_is_a_link_test() ->
    Path = socket_path(),
    Link = socket_path(),
    {ok, Listen} = gen_tcp:listen(0, [local, {ip, {local, Path}}, binary, {active, false}]),
    gen_tcp:close(Listen),
    try
        ok = file:make_symlink(Path, Link),
        ?assertEqual({error, eaddrinuse}, start_refused(Link)),
        ?assertEqual({ok, Path}, file:read_link(Link))
    after
        file:delete(Link),
        file:delete(Path)
    end.

%% TCP clients keep TCP_NODELAY.
tcp_nodelay_test() ->
    {ok, Listen} = gen_tcp:listen(0, [binary, {active, false}, {ip, {127, 0, 0, 1}}]),
    {ok, Port} = inet:port(Listen),
    meck:new(gen_tcp, [unstick, passthrough]),
    try
        {ok, Factory} = thrift_socket_transport:new_transport_factory("127.0.0.1", Port, []),
        {ok, Transport} = Factory(),
        [Opts] = [O || {_, {gen_tcp, connect, ["127.0.0.1", _, O, _]}, _} <- meck:history(gen_tcp)],
        ?assert(lists:member({nodelay, true}, Opts)),
        ?assertNot(lists:member(local, Opts)),
        thrift_transport:close(Transport)
    after
        meck:unload(gen_tcp),
        gen_tcp:close(Listen)
    end.
