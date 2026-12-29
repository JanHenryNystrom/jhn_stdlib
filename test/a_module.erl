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
%%%   A utility module for the jhn_beam_tests unit test module.
%%% @end
%%%
%% @author Jan Henry Nystrom <JanHenryNystrom@gmail.com>
%% @copyright (C) 2024-2025, Jan Henry Nystrom <JanHenryNystrom@gmail.com>
%%%-------------------------------------------------------------------
-module(a_module).
-moduledoc #{author => "Jan Henry Nystrom <JanHenryNystrom@gmail.com>",
             copyright => "Jan Henry Nystrom <JanHenryNystrom@gmail.com>"}.

%% API
-export([me/0, myself/0, i/0, a_module/0, funny/1]).

%% Records
-record #a_module{a_module = ?MODULE}.

-export_record([a_module]).

%%====================================================================
%% API
%%====================================================================

me() -> #{me => ?MODULE}.

myself() -> ?MODULE.

i() -> #a_module{}.

a_module() -> #a_module{a_module = a_module}.

funny(X) ->
    Me = ?MODULE,
    fun(Y) ->
            {X, Y, Me}
    end.

%%====================================================================
%% Internal functions
%%====================================================================

