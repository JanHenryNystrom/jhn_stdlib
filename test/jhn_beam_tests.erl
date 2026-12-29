%%==============================================================================
%% Copyright 2025-2026 Jan Henry Nystrom <JanHenryNystrom@gmail.com>
%%
%% Licensed under the Apache License, Version 2.0 (the "License");
%% you may not use this file except in compliance with the License.
%% You may obtain a copy of the License at
%%
%% http://www.apache.org/licenses/LICENSE-2.0
%%
%% Unless required by applicable law or agreed to in writing, software
%% distributed under the License is distributed on an "AS IS" BASIS,
%% WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
%% See the License for the specific language governing permissions and
%% limitations under the License.
%%==============================================================================

%%%-------------------------------------------------------------------
%%% @doc
%%%   eunit unit tests for the jhn_beam library module.
%%% @end
%%%
%% @author Jan Henry Nystrom <JanHenryNystrom@gmail.com>
%% @copyright (C) 2025-2026, Jan Henry Nystrom <JanHenryNystrom@gmail.com>
%%%-------------------------------------------------------------------
-module(jhn_beam_tests).
-copyright('Jan Henry Nystrom <JanHenryNystrom@gmail.com>').

%% Includes
-include_lib("eunit/include/eunit.hrl").

%% Defines

-define(MODS, [ets, kernel, mnesia, a_module]).

%% ===================================================================
%% Tests.
%% ===================================================================

%%--------------------------------------------------------------------
%% Encode
%%--------------------------------------------------------------------
decode_1_encode_1_test_() ->
        [{atom_to_binary(M),
          ?_test(jhn_beam:encode(jhn_beam:decode(M)))} || M <- ?MODS].

load_decode_1_encode_1_test_() ->
        [{atom_to_binary(a_module),
          ?_test(?assertMatch({module, a_module},
                              code:load_binary(
                                a_module,
                                "a_module",
                                jhn_beam:encode(jhn_beam:decode(a_module)))))}].

%%--------------------------------------------------------------------
%% Decode
%%--------------------------------------------------------------------
decode_1_test_() ->
    [{atom_to_binary(M), ?_test(jhn_beam:decode(M))} || M <- ?MODS].


decode_1_fail_test_() ->
    [{"gurka", ?_test(?assertMatch({error, _}, jhn_beam:decode(gurka)))}].

%%--------------------------------------------------------------------
%% List
%%--------------------------------------------------------------------
list_1_test_() ->
    [{atom_to_binary(M), ?_test(jhn_beam:list(M))} || M <- ?MODS].

list_1_fail_test_() ->
    [{"gurka", ?_test(?assertMatch({error, _}, jhn_beam:list(gurka)))}].

decode_1_list_1_test_() ->
    [{atom_to_binary(M),
      ?_test(jhn_beam:list(jhn_beam:decode(M)))} || M <- ?MODS].

%%--------------------------------------------------------------------
%% Rename module
%%--------------------------------------------------------------------
rename_2_test_() ->
    BEAM = jhn_beam:decode(a_module, [atoms, literals], [slim]),
    BEAM1 = jhn_beam:rename(b_module, BEAM),
    Bin = jhn_beam:encode(BEAM1),
    [{"Load",
      ?_test(?assertMatch({module, b_module},
                          code:load_binary(b_module, "New module", Bin)))},
     {"b_module:me/0", ?_test(?assertMatch(#{me := b_module}, b_module:me()))},
     {"b_module:myself/0", ?_test(?assertMatch(b_module, b_module:myself()))},
     {"b_module:i/0",
      ?_test(
         ?assertMatch(#b_module:b_module{b_module = b_module}, b_module:i()))},
     {"b_module:b_module/0",
      ?_test(?assertMatch(#b_module:b_module{b_module = b_module},
                          b_module:b_module()))},
     {"b_module:funny/1",
      ?_test(?assertMatch({x, y, b_module},
                          (b_module:funny(x))(y)))}
    ].

rename_3_test_() ->
    BEAM = jhn_beam:decode(a_module, [atoms, code, recs], [slim]),
    BEAM1 = jhn_beam:rename(b_module, BEAM, [old]),
    Bin = jhn_beam:encode(BEAM1),
    [{"Load",
      ?_test(?assertMatch({module, b_module},
                          code:load_binary(b_module, "New module", Bin)))},
     {"b_module:me/0", ?_test(?assertMatch(#{me := a_module}, b_module:me()))},
     {"b_module:myself/0", ?_test(?assertMatch(a_module, b_module:myself()))},
     {"b_module:i/0",
      ?_test(
         ?assertMatch(#b_module:a_module{a_module = a_module}, b_module:i()))},
     {"b_module:b_module/0",
      ?_test(?assertMatch(#a_module:a_module{a_module = a_module},
                          a_module:a_module()))},
     {"b_module:funny/1",
      ?_test(?assertMatch({x, y, a_module},
                          (b_module:funny(x))(y)))}
    ].

%% ===================================================================
%% Internal functions.
%% ===================================================================

