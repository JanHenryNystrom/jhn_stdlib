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
%%%  A beam handling lib ...
%%%
%%%
%% @author Jan Henry Nystrom <JanHenryNystrom@gmail.com>
%% @copyright (C) 2025-2026, Jan Henry Nystrom <JanHenryNystrom@gmail.com>
%%%-------------------------------------------------------------------
-module(jhn_beam).

%% Library functions
-export([list/1,
         decode/1, decode/2, decode/3,
         encode/1, encode/2,
         select/3, add/3, update/3, patch/3,
         rename/2, rename/3
        ]).

%% Includes
-include_lib("compiler/src/beam_opcodes.hrl").

%% Defines
-define(BINARY_ENCODED,
        [attributes, compile_info, docs, debug_info, meta, abstract_code]).

-define(FUNC_TABLE_ENCODED, [exports, imports, locals]).

-define(GENERATED, [atoms, imports, locals, strings, funs,
                    literals, line, type_info, meta]).

-define(UPDATABLE,
        [attributes, exports, code, compile_info, debug_info, docs, meta]).

-define(TAG_U, ?tag_u).
-define(TAG_I, ?tag_i).
-define(TAG_A, ?tag_a).
-define(TAG_X, ?tag_x).
-define(TAG_Y, ?tag_y).
-define(TAG_F, ?tag_f).
-define(TAG_H, ?tag_h).
-define(TAG_Z, ?tag_z).

-define(TAG_FLOAT, 0).
-define(TAG_LIST, 1).
-define(TAG_FR, 2).
-define(TAG_ALLOC_LIST, 3).
-define(TAG_LITERAL, 4).
-define(TAG_TYPE_TAGGED, 5).

-define(ESSENTIAL,
        [atoms, code, strings, imports, exports, funs, literals, recs, meta]).

-define(SLIM, ?ESSENTIAL ++ [attributes, type_info]).
-define(ALL, ?ESSENTIAL ++
            [locals, attributes, compile_info,
             %% Extra Chunks
             abstract_code, debug_info, docs,
             line, type_info]).

-define(DEPS, [atoms, literals, type_info]).

%% Records
-record(tables,
        {atoms     = gb_trees:empty() :: gb_tree:tree(pos_integer(), atom()),
         literals  = gb_trees:empty() :: gb_tree:tree(non_neg_integer(), _),
         type_info = gb_trees:empty() :: gb_tree:tree(non_neg_integer(),
                                                      beam_types:type())}).

%% Types
-export_type([beam/0]).

-type shorthand() :: all | essential | slim.
-type essential() :: atoms | code | strings | imports | exports | funs |
                     literals | recs | meta.
-type slim()      :: essential() | attributes | type_info.
-type all()       :: slim() | locals | compile_info | abstract_code |
                     debug_info | docs | line.
-type generated() :: atoms | imports | locals | strings | funs | literals |
                     line | type_info | meta.
-type updatable() :: attributes | exports | code | compile_info | debug_info |
                     docs | meta.

-type opt()            :: new | old | {atom_placement(), new | old}.

-type atom_placement() :: code | literal | export | record.

-opaque beam() ::
          #{tables := #tables{},
            chunks := binary(),
            atoms =>
                #{original := binary(), decoded => atoms(), new => atoms()},
            code =>
                #{original := binary(), decoded => code(), new => code()},
            strings =>
                #{original := binary(), decoded => binary(), new => binary()},
            imports =>
                #{original := binary(), decoded => imports(), new => imports()},
            exports =>
                #{original := binary(), decoded => exports(), new => exports()},
            funs =>
                #{original := binary(), decoded => funs(), new => funs()},
            literals =>
                #{original := binary(),
                  decoded => literals(),
                  new => literals()},
            meta =>
                #{original := binary(), decoded => meta(), new => meta()},
            attributes =>
                #{original := binary(), decoded =>
                      attributes(),
                  new => attributes()},
            type_info =>
                #{original := binary(),
                  decoded => type_info(),
                  new => type_info()},
            locals =>
                #{original := binary(), decoded => locals(), new => locals()},
            compile_info =>
                #{original := binary(),
                  decoded => compile_info(),
                  new => compile_info()},
            abstract_code =>
                #{original := binary(), decoded => _, new => _},
            debug_info =>
                #{original := binary(), decoded => _, new => _},
            docs =>
                #{original := binary(), decoded => _, new => _},
            line =>
                #{original := binary(), decoded => line(), new => line()},
            recs =>
                #{original := binary()}
           }.

-type atoms() :: [{pos_integer(), atom()}].
-type code() :: #{instruction_set     := non_neg_integer(),
                  opcode_max          := pos_integer(),
                  number_of_labels    := pos_integer(),
                  number_of_functions := pos_integer(),
                  functions           := [beam_asm:asm_function()]}.
-type exports() :: [{atom(), arity(), label()}].
-type imports() :: [{atom(), arity(), label()}].
-type funs() :: [{atom(), arity(), label(),
                  non_neg_integer(), non_neg_integer(), non_neg_integer()}].
-type literals() :: [{non_neg_integer(), _}].
-type meta() :: [{atom(), _}].
-type attributes() :: [{atom(), _}].
-type type_info() :: [{non_neg_integer(),beam_types:type()}].
-type locals() :: [{atom(), arity(), label()}].
-type compile_info() :: [{atom(), _}].
-type line() :: #{version := non_neg_integer(),
                  bits    := non_neg_integer(),
                  lines   := [{non_neg_integer(), pos_integer()}]}.

-type label() :: pos_integer().

-type stage() :: original | decoded | new.

%% ===================================================================
%% Library functions
%% ===================================================================

%%--------------------------------------------------------------------
%% Function: 
%% @doc
%%   
%% @end
%%--------------------------------------------------------------------
-spec list(beam() | binary() | module()) -> [all()] | {error, _}.
%%--------------------------------------------------------------------
list(BEAM = #{}) -> maps:keys(BEAM) -- [chunks, tables];
list(<<"FOR1", _:32, "BEAM", Cs/binary>>) -> list(Cs, []);
list(Mod) when is_atom(Mod) ->
    case code:get_object_code(Mod) of
        {_, Bin, _} -> list(Bin);
        _ -> {error, failed_to_read}
    end.

%%--------------------------------------------------------------------
%% Function: 
%% @doc
%%   
%% @end
%%--------------------------------------------------------------------
-spec decode(module()) -> beam() | {error, _}.
%%--------------------------------------------------------------------
decode(Mod) -> decode(Mod, all).

%%--------------------------------------------------------------------
%% Function: 
%% @doc
%%   
%% @end
%%--------------------------------------------------------------------
-spec decode(module(), shorthand() | [shorthand() | all()]) ->
          beam() |{error, _}.
%%--------------------------------------------------------------------
decode(Mod, Decode) -> decode(Mod, Decode, []).

%%--------------------------------------------------------------------
%% Function: 
%% @doc
%%   
%% @end
%%--------------------------------------------------------------------
-spec decode(module() | binary(),
             shorthand() | [shorthand() | all()],
             shorthand() | [shorthand() | all()]) ->
          beam() |{error, _}.
%%--------------------------------------------------------------------
decode(Mod, Decode, Include) when is_atom(Mod) ->
    case code:get_object_code(Mod) of
        {_, Bin, _} -> decode(Bin, Decode, Include);
        _-> {error, failed_to_read}
    end;
decode(<<"FOR1", _:32, "BEAM", Cs/binary>>, Decode, Include) ->
    Decode1 = shorthand(Decode),
    AddLocals =
        lists:member(locals, Decode1) andalso not has_locals(Cs),
    Decode2 = case AddLocals of
                  true -> Decode1 ++ [code, exports, funs];
                  false -> Decode1
              end,
    Decode3 = shorthand(Decode2),
    Include1 = shorthand(Include),
    Deps = lists:usort(lists:append([depends_on(C) || C <- Decode2])),
    All = lists:usort(Deps ++ Decode1 ++ Include1),
    {PreChunks, Tables} =
        decode_pre(Deps, read_chunks(Cs, All, #{}), #tables{}),
    DC = decode_chunks(maps:to_list(PreChunks), Decode3,
                       Tables,
                       PreChunks#{chunks => Cs, tables => Tables}),
    case AddLocals of
        true -> add_locals(DC);
        false -> DC
    end.

-spec encode(beam()) -> binary().
encode(BEAM) -> encode(all, BEAM).

%%--------------------------------------------------------------------
%% Function: 
%% @doc
%%   
%% @end
%%--------------------------------------------------------------------
-spec encode([all()], beam()) -> beam().
%%--------------------------------------------------------------------
encode(Chunks, BEAM) ->
    Present = list(BEAM),
    Wanted = [C || C <- shorthand(Chunks), lists:member(C, Present)],
    build_beam(Wanted, BEAM).

%%--------------------------------------------------------------------
%% Function: 
%% @doc
%%   
%% @end
%%--------------------------------------------------------------------
-spec select(all(), stage(), beam()) -> {ok, _} | false.
%%--------------------------------------------------------------------
select(Key, Stage, BEAM) ->
    case {Stage, BEAM} of
        {original, #{Key := #{original := Original}}} -> {ok, Original};
        {decoded, #{Key := #{decoded := Decoded}}} -> {ok, Decoded};
        {new, #{Key := #{new := New}}} -> {ok, New};
        _ -> false
    end.

%%--------------------------------------------------------------------
%% Function: 
%% @doc
%%   
%% @end
%%--------------------------------------------------------------------
-spec add(updatable(), _, beam()) -> {ok, beam()} | {error, _}.
%%--------------------------------------------------------------------
add(Key, Value, BEAM) ->
    case {lists:member(Key, ?UPDATABLE), BEAM} of
        {true, #{Key := Value}} -> {error, {already_present, Key}};
        {false, _} -> {error, not_updatable};
        _ -> {ok, BEAM#{Key => #{new => Value}}}
    end.

%%--------------------------------------------------------------------
%% Function: 
%% @doc
%%   
%% @end
%%--------------------------------------------------------------------
-spec update(updatable(), _, beam()) -> {ok, beam()} | {error, _}.
%%--------------------------------------------------------------------
update(Key, Value, BEAM) ->
    case {lists:member(Key, ?UPDATABLE), BEAM} of
        {true, #{Key := V}} -> {ok, BEAM#{Key => V#{new => Value}}};
        {false, _} -> {error, not_updatable};
        _ -> {error, not_present}
    end.

%%--------------------------------------------------------------------
%% Function: 
%% @doc
%%   
%% @end
%%--------------------------------------------------------------------
-spec patch(generated(), _, beam()) -> {ok, beam()} | {error, _}.
%%--------------------------------------------------------------------
patch(Key, Value, BEAM) ->
    case {lists:member(Key, ?GENERATED), BEAM} of
        {true, #{Key := V}} -> {ok, BEAM#{Key => V#{new => Value}}};
        {false, _} -> {error, not_patchable};
        _ -> {ok, BEAM#{Key => #{new => Value}}}
    end.

%%--------------------------------------------------------------------
-spec rename(atom(), beam()) -> beam().
%%--------------------------------------------------------------------
rename(New, BEAM) -> rename(New, BEAM, [new]).

%%--------------------------------------------------------------------
-spec rename(atom(), beam(), [opt()]) -> beam().
%%--------------------------------------------------------------------
%% If no literals that chunk will not be present
%%
rename(New, BEAM = #{atoms := Atoms, literals := Lits, tables := Ts}, [new]) ->
    [{1, Old} | T] = newest(Atoms),
    ANew = [{1, New} | T],
    NewestLits = newest(Lits),
    LNew = [{N, lit_swap_atom(Lit, New, Old)} || {N, Lit} <- NewestLits],
    BEAM#{atoms => Atoms#{new => ANew},
          literals => Lits#{new => LNew},
          tables => Ts#tables{atoms = gb_trees:from_orddict(ANew),
                              literals = gb_trees:from_orddict(LNew)}};
rename(New, BEAM = #{atoms := Atoms, tables := Ts}, [new]) ->
    [_ | T] = newest(Atoms),
    ANew = [{1, New} | T],
    BEAM#{atoms => Atoms#{new => ANew},
          tables => Ts#tables{atoms = gb_trees:from_orddict(ANew)}};
rename(New, BEAM = #{atoms := Atoms, code := Code, recs := Recs}, [old]) ->
    Ts = maps:get(tables, BEAM),
    [{1, Old} | T] = newest(Atoms),
    Rev = [{Max, _} | _] = lists:reverse(T),
    Idx1 = Max + 1,
    ANew = [{1, New} | lists:reverse([{Idx1, Old} | Rev])],
    NewestCode = #{functions := Functions} = newest(Code),
    Functions1 = code_swap_atom(Functions, 1, Idx1, Old),
    NewestRecs = newest(Recs),
    BEAM#{atoms => Atoms#{new => ANew},
          code => Code#{new => NewestCode#{functions => Functions1}},
          recs => Recs#{new => code_swap_atom(NewestRecs, 1, Idx1, Old)},
          tables => Ts#tables{atoms = gb_trees:from_orddict(ANew)}}.

%% ===================================================================
%% Internal functions
%% ===================================================================

%%--------------------------------------------------------------------
%% List
%%--------------------------------------------------------------------
list(<<>>, Acc) -> lists:reverse(Acc);
list(<<Name:4/binary, Sz:32, T/binary>>, Acc) ->
    Pad = align_by_four(Sz) - Sz,
    <<_:Sz/binary, _:Pad/binary, T1/binary>> = T,
    list(T1, [decode_chunk_name(Name) | Acc]).

%%--------------------------------------------------------------------
%% Decode
%%--------------------------------------------------------------------
shorthand(all) -> ?ALL;
shorthand(slim) -> ?SLIM;
shorthand(essential) -> ?ESSENTIAL;
shorthand(Chunks) ->
    case lists:member(all, Chunks) of
        true -> ?ALL;
        false ->
            case lists:member(slim, Chunks) of
                true ->
                    lists:usort((Chunks -- [slim, essential]) ++ ?SLIM);
                false ->
                    case lists:member(essential, Chunks) of
                        true ->
                            lists:usort(lists:delete(essential, Chunks) ++
                                            ?ESSENTIAL);
                        false ->
                            Chunks
                    end
            end
    end.

read_chunks(<<>>, _, Acc) -> Acc;
read_chunks(<<NameBin:4/binary, Sz:32, T/binary>>, Which, Acc) ->
    Pad = align_by_four(Sz) - Sz,
    <<Chunk:Sz/binary, _:Pad/binary, T1/binary>> = T,
    Name = decode_chunk_name(NameBin),
    case lists:member(Name, Which) of
        true -> read_chunks(T1, Which, Acc#{Name => Chunk});
        false -> read_chunks(T1, Which, Acc)
    end.

align_by_four(N) -> (4 * ((N + 3) div 4)).

decode_chunk_name(<<"AtU8">>) -> atoms;
decode_chunk_name(<<"ExpT">>) -> exports;
decode_chunk_name(<<"ImpT">>) -> imports;
decode_chunk_name(<<"Code">>) -> code;
decode_chunk_name(<<"StrT">>) -> strings;
decode_chunk_name(<<"Attr">>) -> attributes;
decode_chunk_name(<<"CInf">>) -> compile_info;
decode_chunk_name(<<"LocT">>) -> locals;
decode_chunk_name(<<"LitT">>) -> literals;
decode_chunk_name(<<"Abst">>) -> abstract_code;
decode_chunk_name(<<"Line">>) -> line;
decode_chunk_name(<<"FunT">>) -> funs;
decode_chunk_name(<<"Type">>) -> type_info;
decode_chunk_name(<<"Dbgi">>) -> debug_info;
decode_chunk_name(<<"Docs">>) -> docs;
decode_chunk_name(<<"Meta">>) -> meta;
decode_chunk_name(<<"Recs">>) -> recs.


decode_pre([], Chunks, Tables) -> {Chunks, Tables};
decode_pre([atoms | T], B = #{atoms := O}, Tables) ->
    D = decode_chunk(atoms, O, Tables),
    Tables1 = Tables#tables{atoms = gb_trees:from_orddict(lists:keysort(1, D))},
    decode_pre(T, B#{atoms => #{original => O, decoded => D}}, Tables1);
decode_pre([literals | T], B = #{literals := O}, Tables) ->
    D = decode_chunk(literals, O, Tables),
    Tables1 =
        Tables#tables{literals = gb_trees:from_orddict(lists:keysort(1, D))},
    decode_pre(T, B#{literals => #{original => O, decoded => D}}, Tables1);
decode_pre([literals | T], B, Tables) ->
    decode_pre(T, B, Tables);
decode_pre([type_info | T], B = #{type_info := O}, Tables) ->
    D = decode_chunk(type_info, O, Tables),
    Tables1 =
        Tables#tables{type_info = gb_trees:from_orddict(lists:keysort(1, D))},
    decode_pre(T, B#{type_info => #{original => O, decoded => D}}, Tables1).

decode_chunks([], _, _, Acc) -> Acc;
decode_chunks([{K, V = #{decoded := _}} | T], Decode, Tables, Acc) ->
    decode_chunks(T, Decode, Tables, Acc#{K => V});
decode_chunks([{K, V} | T], Decode, Tables, Acc) ->
    Acc1 =
        case lists:member(K, Decode) of
            true ->
                Decoded = decode_chunk(K, V, Tables),
                Acc#{K => #{original => V, decoded => Decoded}};
            false ->
                Acc#{K => #{original => V}}
        end,
    decode_chunks(T, Decode, Tables, Acc1).

decode_chunk(atoms, <<V:1, _:31, A/binary>>, _) -> decode_atoms(V, A);
decode_chunk(funs, <<_:32, F/binary>>, Tables) -> decode_funs(F, Tables, []);
decode_chunk(line, L, _) -> decode_line(L);
decode_chunk(literals, <<S:32, L/binary>>, _) -> decode_literals(S, L);
decode_chunk(type_info, <<V:32, _:32, T/binary>>, _) -> decode_type_info(V, T);
decode_chunk(strings, S, _) -> S;
decode_chunk(code, C, Tables) -> decode_code(C, Tables);
decode_chunk(recs, C, Tables) -> decode_recs(C, Tables);
decode_chunk(Name, Content, Tables) ->
    case encoding(Name) of
        binary -> binary_to_term(Content);
        func_table -> decode_table(Name, Content, Tables);
        other -> ok
    end.

encoding(Name) ->
    case lists:member(Name, ?BINARY_ENCODED) of
        true -> binary;
        false ->
            case lists:member(Name, ?FUNC_TABLE_ENCODED) of
                true -> func_table;
                false -> other
            end
    end.

decode_type_info(Version, Table) ->
    case beam_types:convert_ext(Version, Table) of
        none -> none;
        Table1 -> decode_type_info(Table1, 0, [])
    end.

decode_type_info(Table, N, Acc) ->
    case beam_types:decode_ext(Table) of
        done -> lists:reverse(Acc);
        {Type, Table1}  ->
            decode_type_info(Table1, N + 1, [{N, Type} | Acc])
    end.

decode_atoms(0, A) -> decode_atoms_0(A, 1, []);
decode_atoms(1, A) ->  decode_atoms_1(A, 1, []).

decode_atoms_0(<<>>, _, Acc) -> lists:reverse(Acc);
decode_atoms_0(<<Len, A:Len/binary, T/binary>>, N, Acc) ->
    decode_atoms_0(T, N + 1, [{N, binary_to_atom(A, utf8)} | Acc]).

decode_atoms_1(<<>>, _, Acc) -> lists:reverse(Acc);
decode_atoms_1(<<Size:4, 0:1, _:3, T/binary>>, N, Acc) ->
    <<A:Size/binary, T1/binary>> = T,
    decode_atoms_1(T1, N + 1, [{N, binary_to_atom(A, utf8)} | Acc]);
decode_atoms_1(<<High:3, 0:1, 1:1, _:3, Low:8, T/binary>>, N, Acc) ->
    <<A:((High bsl 8) bor Low)/binary, T1/binary>> = T,
    decode_atoms_1(T1, N + 1, [{N, binary_to_atom(A, utf8)} | Acc]).

decode_literals(0, <<_:32, T/binary>>) -> decode_literals(T, 0, []);
decode_literals(_, L) ->
    <<_:32, T/binary>> = zlib:uncompress(L),
    decode_literals(T, 0, []).

decode_literals(<<>>, _, Acc) -> lists:reverse(Acc);
decode_literals(<<Size:32, Literal:Size/binary, T/binary>>, N, Acc) ->
    decode_literals(T, N + 1, [{N, binary_to_term(Literal)} | Acc]).

decode_table(Name, <<_:32, Table/binary>>, Tables) ->
    decode_table(Table, Name, Tables, []).

decode_table(<<>>, _, _, Acc) -> Acc;
decode_table(<<F:32, A:32, L:32, T/binary>>, Name, Tables, Acc) ->
    decode_table(T, Name, Tables, [decode_entry(Name, F, A, L, Tables) | Acc]).

decode_entry(exports, F, A, L, Tables) -> {atom(F, Tables), A, L};
decode_entry(imports, M, F, A, Tables) -> {atom(M, Tables), atom(F, Tables), A};
decode_entry(locals, F, A, L, Tables) -> {atom(F, Tables), A, L}.

decode_funs(<<>>, _, Acc) -> lists:reverse(Acc);
decode_funs(<<F:32, A:32, L:32, I:32, Free:32, U:32,T/binary>>, Tables, Acc) ->
    decode_funs(T, Tables, [{atom(F, Tables), A, L, I, Free, U} | Acc]).

decode_line(<<V:32, B:32, _:32, NumLines:32, _:32, LineTable/binary>>) ->
    {L, F} = decode_line(LineTable, 0, NumLines, 0, []),
    #{version => V, bits => B, lines => L, function_names => decode_fnames(F)}.

decode_fnames(F) -> decode_fnames(F, []).

decode_fnames(<<>>, Acc) -> lists:reverse(Acc);
decode_fnames(<<Size:16, F:Size/binary, T/binary>>, Acc) ->
    decode_fnames(T, [F | Acc]).

decode_line(T, _, NumLines, NumLines, Acc) -> {lists:reverse(Acc), T};
decode_line(T = <<_:5, _:1, ?TAG_I:2, _/binary>>, F, NumLines, C, Acc) ->
    {{_, Num}, T1} = decode_int(i, T),
    decode_line(T1, F, NumLines, C + 1, [{F, Num} | Acc]);
decode_line(T = <<_:5, _:1, ?TAG_A:2, _/binary>>, _, NumLines, C, Acc) ->
    {{_, Num}, T1} = decode_int(a, T),
    decode_line(T1, Num, NumLines, C, Acc).

decode_recs(<<Version:32, NumItems:32, NumFields:32, Defs/binary>>, Tables) ->
    #{version => Version,
      num_items => NumItems,
      num_fields => NumFields,
      records => decode_code(Defs, Tables, [])
     }.

decode_code(<<SubSize:32, Info:SubSize/binary, Code/binary>>, Tables) ->
    <<InstrSet:32, OpcodeMax:32, NoLabels:32, NoFuns:32>> = Info,
    #{instruction_set => InstrSet,
      opcode_max => OpcodeMax,
      number_of_labels => NoLabels,
      number_of_functions => NoFuns,
      functions => gather_funs(decode_code(Code, Tables, []), [], [])
     }.

decode_code(<<>>, _, Acc) -> lists:reverse(Acc);
decode_code(<<H, T/binary>>, Tables, Acc) ->
    {Op, Arity} = beam_opcodes:opname(H),
    {Args, T1} = decode_args(Arity, T, Tables),
    decode_code(T1, Tables, [{Op, Args} | Acc]).

decode_args(N, T, Tables) -> decode_args(N, T, Tables, []).

decode_args(0, T, _, Acc) -> {lists:reverse(Acc), T};
decode_args(N, T, Tables, Acc) ->
    {A, T1} = decode_arg(T, Tables),
    decode_args(N - 1, T1, Tables, [A | Acc]).

decode_arg(T) -> decode_arg(T, #tables{}).

decode_arg(T = <<_:5, ?TAG_U:3, _/binary>>, _) -> decode_int(u, T);
decode_arg(T = <<_:5, ?TAG_I:3, _/binary>>, _) -> decode_int(i, T);
decode_arg(T = <<_:5, ?TAG_X:3, _/binary>>, _) -> decode_int(x, T);
decode_arg(T = <<_:5, ?TAG_Y:3, _/binary>>, _) -> decode_int(y, T);
decode_arg(T = <<_:5, ?TAG_F:3, _/binary>>, _) -> decode_int(f, T);
decode_arg(T = <<_:5, ?TAG_H:3, _/binary>>, _) -> decode_int(h, T);
decode_arg(<<?TAG_FLOAT:4, 0:1, ?TAG_Z:3, T/binary>>, _) -> decode_float(T);
decode_arg(<<?TAG_LIST:4, 0:1, ?TAG_Z:3, T/binary>>, Tables) ->
    decode_list(T, Tables);
decode_arg(<<?TAG_FR:4, 0:1, ?TAG_Z:3, T/binary>>, _) -> decode_fr(T);
decode_arg(<<?TAG_ALLOC_LIST:4, 0:1, ?TAG_Z:3, T/binary>>, _) ->
    decode_alloc_list(T);
decode_arg(<<?TAG_LITERAL:4, 0:1, ?TAG_Z:3, T/binary>>, Tables) ->
    {{u, I}, T1} = decode_arg(T),
    case literal(I, Tables) of
        Float when is_float(Float) -> {{float, Float}, T1};
        Literal -> {{literal, I, Literal}, T1}
    end;
decode_arg(<<?TAG_TYPE_TAGGED:4, 0:1, ?TAG_Z:3, T/binary>>, Tables) ->
    decode_tr(T, Tables);
decode_arg(T = <<_:5, ?TAG_A:3, _/binary>>, Tables) ->
    case decode_int(a, T) of
        {{a, 0}, T1} -> {nil, T1};
        {{a, Idx}, T1} -> {{atom, Idx, atom(Idx, Tables)}, T1}
    end.

decode_int(Tag, <<N:4, 0:1, _:3, T/binary>>) -> {{Tag, N}, T};
decode_int(Tag, <<I:3, 1:2, _:3, H, T/binary>>) ->
    <<N:11>> = <<I:3, H>>,
    {{Tag, N}, T};
decode_int(Tag, <<7:3, _:5, T/binary>>) ->
    {{u, L}, T1} = decode_arg(T),
    decode_int_large(Tag, L + 9,  T1);
decode_int(Tag, <<I:3, _:5, T/binary>>) ->
    decode_int_large(Tag, I + 2, T).

decode_int_large(i, Len, T = <<1:1, _/bits>>) ->
    <<N:(8 * Len)/integer, T1/binary>> = T,
    {{i, decode_negative(N, Len)}, T1};
decode_int_large(Tag, Len, T) ->
    <<N:(8 * Len)/integer, T1/binary>> = T,
    {{Tag, N}, T1}.

decode_negative(N, Len) -> N - (1 bsl (Len * 8)).

decode_float(<<Float:64/float, T>>) -> {{float, Float}, T}.

decode_tr(T, Tables) ->
    {Reg, T1} = decode_arg(T),
    {{u, I}, T2} = decode_arg(T1),
    {{tr, [Reg, I, type_info(I, Tables)]}, T2}.

decode_list(T, Tables) ->
    {{u, N}, T1} = decode_arg(T),
    decode_list(N, T1, Tables, []).

decode_list(0, T, _, Acc) -> {{list, lists:reverse(Acc)}, T};
decode_list(N, T, Tables, Acc) ->
    {Val, T1} = decode_arg(T, Tables),
    decode_list(N - 1, T1, Tables, [Val | Acc]).

decode_fr(T) ->
    {{u, Fr}, T1} = decode_arg(T),
    {{fr, Fr}, T1}.

decode_alloc_list(T) ->
    {{u, N}, T1} = decode_arg(T),
    decode_alloc_list(N, T1, []).

decode_alloc_list(0, T, Acc) -> {{alloc, lists:reverse(Acc)}, T};
decode_alloc_list(N, T, Acc) ->
    {{u, Type}, T1} = decode_arg(T),
    {{u, Val}, T2} = decode_arg(T1),
    TypesName =
        case Type of
            0 -> words;
            1 -> floats;
            2 -> funs
        end,
    decode_alloc_list(N - 1, T2, [{TypesName, Val} | Acc]).

atom(I, #tables{atoms = Atoms}) -> gb_trees:get(I, Atoms).
literal(I, #tables{literals = Literals}) -> gb_trees:get(I, Literals).
type_info(I, #tables{type_info = TypeInfo}) -> gb_trees:get(I, TypeInfo).

gather_funs([H = {label, _} | T], Pre, Acc) -> gather_funs(T, [H | Pre], Acc);
gather_funs([H = {line, _} | T], Pre, Acc) -> gather_funs(T, [H | Pre], Acc);
gather_funs([Func = {func_info, [_, F, A]},Label = {label,[E]} | T], Pre,Acc) ->
    gather_funs(T, {info, F, A, E}, [Label, Func | Pre], Acc).

gather_funs(T = [{func_info, [_, _, _]} | _], Func, I, Acc) ->
    {info, {atom, _, F}, {u, A}, {u, E}} = Func,
    gather_funs(T, [], [{function, F, A, E, lists:reverse(I)} | Acc]);
gather_funs([{int_code_end, _}], Func, I, Acc) ->
    {info, {atom, _, F}, {u, A}, {u, E}} = Func,
    lists:reverse([{function, F, A, E, lists:reverse(I)} | Acc]);
gather_funs([H | T], Func, I, Acc) ->
    gather_funs(T, Func, [H | I], Acc).

depends_on(code) -> [atoms, literals, type_info];
depends_on(recs) -> [atoms, literals, type_info];
depends_on(exports) -> [atoms];
depends_on(imports) -> [atoms];
depends_on(locals) -> [atoms];
depends_on(funs) ->  [atoms];
depends_on(_) -> [].

has_locals(<<>>) -> false;
has_locals(<<Name:4/binary, Sz:32, T/binary>>) ->
    Pad = align_by_four(Sz) - Sz,
    <<_:Sz/binary, _:Pad/binary, T1/binary>> = T,
    case decode_chunk_name(Name) of
        locals -> true;
        _ -> has_locals(T1)
    end.

add_locals(BEAM) ->
    #{code := #{decoded := Code},
      exports := #{decoded := Exp},
      funs := #{decoded := Funs}} = BEAM,
    Locals = find_locals(Code, Exp, Funs, []),
    BEAM#{locals => #{decoded => Locals}}.

find_locals([], _, _, Acc) -> lists:reverse(Acc);
find_locals([{function, F, A, _, _} | T], Exp, Funs, Acc) ->
    case member(F, A, Exp) orelse member(F, A, Funs) of
        true -> find_locals(T, Exp, Funs, Acc);
        false ->
            [{label, [{u, L}]} | T1] = T,
            find_locals(T1, Exp, Funs, [{F, A, L} | Acc])
    end.

member(_, _, []) -> false;
member(F, A, [{F, A, _} | _]) -> true;
member(F, A, [_ | T]) -> member(F, A, T).

%%--------------------------------------------------------------------
%% Encode
%%--------------------------------------------------------------------

build_beam(Chunks, BEAM) ->
    BChunks =
        iolist_to_binary(
          [build_chunk(Name, maps:get(Name, BEAM)) || Name <- Chunks]),
    <<"FOR1", (byte_size(BChunks) + 4):32, "BEAM", BChunks/binary>>.

build_chunk(Name, #{new := New}) ->
    CName = encode_chunk_name(Name),
    Chunk = encode_chunk(Name, New),
    Size = byte_size(Chunk),
    <<CName/binary, Size:32, Chunk/binary, 0:(pad(Size))>>;
build_chunk(Name, #{original := Orig}) ->
    CName = encode_chunk_name(Name),
    Size = byte_size(Orig),
    <<CName/binary, Size:32, Orig/binary, 0:(pad(Size))>>.

pad(Size) ->
    case Size rem 4 of
        0 -> 0;
        Rem -> (4 - Rem) * 8
    end.

encode_chunk(atoms, Atoms) ->
    Table = << (encode_atom(A))  || {_, A} <- lists:sort(Atoms) >>,
    <<(-length(Atoms)):32, Table/binary>>;
encode_chunk(code, Code) ->
    #{instruction_set := InstrSet,
      opcode_max := OpcodeMax,
      number_of_labels := NoLabels,
      number_of_functions := NoFuns,
      functions := Functions
     } = Code,
    Info = <<InstrSet:32, OpcodeMax:32, NoLabels:32, NoFuns:32>>,
    Functions1 = encode_functions(Functions),
    <<(byte_size(Info)):32, Info/binary, Functions1/binary>>;
encode_chunk(literals, Literals) ->
    Table = << <<(byte_size(B)):32, B/binary>> ||
                B <- [term_to_binary(L) || {_, L} <- lists:sort(Literals)] >>,
    <<0:32, (length(Literals)):32, Table/binary>>;
encode_chunk(strings, Strings) ->
    <<(byte_size(Strings)):32, Strings/binary>>;
encode_chunk(recs, Recs) ->
    #{version := V, num_items := NI, num_fields := NF, records := Defs} = Recs,
    Defs1 = iolist_to_binary([encode_instr(Instr) || Instr <- Defs]),
    <<V:32, NI:32, NF:32, Defs1/binary>>.

%% encode_chunk(Name, Chunk) ->
%%     case encoding(Name) of
%%         binary -> term_to_binary(Chunk);
%%         func_table -> encode_table(Name, Chunk);
%%         other -> erlang:error({unknown_chunk, Name})
%%     end.

encode_atom(Atom) ->
    Binary = atom_to_binary(Atom, utf8),
    case byte_size(Binary) of
        Size when Size =< 15 -> <<Size:4, 0:1, 0:3, Binary:Size/binary>>;
        Size when Size =< 2047 ->
            <<_:5, High:3, Low:8>> = <<Size:16>>,
            <<High:3, 0:1, 1:1, 0:3, Low:8, Binary:Size/binary>>
    end.

%% encode_table(Name, _) -> encode_chunk_name(Name).

encode_chunk_name(atoms) -> <<"AtU8">>;
encode_chunk_name(exports) -> <<"ExpT">>;
encode_chunk_name(imports) -> <<"ImpT">>;
encode_chunk_name(code) -> <<"Code">>;
encode_chunk_name(strings) -> <<"StrT">>;
encode_chunk_name(attributes) -> <<"Attr">>;
encode_chunk_name(compile_info) -> <<"CInf">>;
encode_chunk_name(locals) -> <<"LocT">>;
encode_chunk_name(literals) -> <<"LitT">>;
encode_chunk_name(abstract_code) -> <<"Abst">>;
encode_chunk_name(line) -> <<"Line">>;
encode_chunk_name(funs) -> <<"FunT">>;
encode_chunk_name(type_info) -> <<"Type">>;
encode_chunk_name(debug_info) -> <<"Dbgi">>;
encode_chunk_name(docs) -> <<"Docs">>;
encode_chunk_name(meta) -> <<"Meta">>;
encode_chunk_name(recs) -> <<"Recs">>.

encode_functions(Functions) ->
    iolist_to_binary([[encode_function(Function) || Function <- Functions], 3]).
%%  3 =  encode_instr({int_code_end, []}).

encode_function({function, _, _, _, Instrs}) ->
    [encode_instr(Instr) || Instr <- Instrs].

encode_instr({OpName, Args}) ->
    OpCode = beam_opcodes:opcode(OpName, length(Args)),
    [OpCode, encode_args(Args, [])].

encode_args([], Acc) -> lists:reverse(Acc);
encode_args([H | T], Acc) -> encode_args(T, [encode_arg(H) | Acc]).

%%
%% Excluded for now: char, string, extfunc, field_flags
%%
encode_arg({u, U}) -> encode_tag(?tag_u, U);
encode_arg({x, X}) -> encode_tag(?tag_x, X);
encode_arg({y, Y}) -> encode_tag(?tag_y, Y);
encode_arg({atom, Idx, _}) -> encode_tag(?tag_a, Idx);
encode_arg({integer, N}) -> encode_tag(?tag_i, N);
encode_arg(nil) -> encode_tag(?tag_a, 0);
encode_arg({f, W}) -> encode_tag(?tag_f, W);
encode_arg({float, Float}) -> <<Float:64/float>>;
encode_arg({fr, Fr}) -> [encode_tag(?tag_z, 2),encode_tag(?tag_u, Fr)];
encode_arg({alloc, List}) -> encode_alloc_list(List);
encode_arg({list, List}) ->
    [encode_tag(?tag_z, 1),
     encode_tag(?tag_u, length(List)),
     encode_list(List, [])];
encode_arg({commands, List}) ->
    Fun = fun(Tuple) ->
                  [H | T] = tuple_to_list(Tuple),
                  [{atom, H} | T]
          end,
    List1 = lists:append([Fun(Tuple) || Tuple <- List]),
    encode_arg({list, List1});
encode_arg({tr, Reg, I, _}) ->
    [encode(?tag_z, 5), encode(Reg), encode(?tag_u, I)];
encode_arg({literal, Idx, _}) ->
    [encode_tag(?tag_z, 4),encode_tag(?tag_u, Idx)].

encode_list([], Acc) -> lists:reverse(Acc);
encode_list([H | T], Acc) -> encode_list(T, [encode_arg(H) | Acc]).

encode_alloc_list(L) ->
    [encode_tag(?tag_z, 3),
     encode_tag(?tag_u, length(L)),
     encode_alloc_list(L, [])].

encode_alloc_list([], Acc) -> lists:reverse(Acc);
encode_alloc_list([{words, Words} | T], Acc) ->
    encode_alloc_list(T, [[encode_tag(?tag_u, 0),
                           encode_tag(?tag_u, Words)] | Acc]);
encode_alloc_list([{floats, Floats} | T], Acc) ->
    encode_alloc_list(T, [[encode_tag(?tag_u, 1),
                           encode_tag(?tag_u, Floats)] | Acc]);
encode_alloc_list([{funs, Funs} | T], Acc) ->
    encode_alloc_list(T, [[encode_tag(?tag_u, 2),
                           encode_tag(?tag_u, Funs)] | Acc]).

encode_tag(Tag, N) when N < 0 -> encode1(Tag, negative_to_bytes(N));
encode_tag(Tag, N) when N < 16 -> (N bsl 4) bor Tag;
encode_tag(Tag, N) when N < 16#800  ->
    [((N bsr 3) band 2#11100000) bor Tag bor 2#00001000, N band 16#FF];
encode_tag(Tag, N) ->
    encode1(Tag, to_bytes(N)).

encode1(Tag, Bytes) ->
    case iolist_size(Bytes) of
        Num when 2 =< Num, Num =< 8 ->
            [((Num - 2) bsl 5) bor 2#00011000 bor Tag | Bytes];
        Num when 8 < Num ->
            [2#11111000 bor Tag, encode_tag(?tag_u, Num - 9) | Bytes]
    end.

to_bytes(N) ->
    Bin = binary:encode_unsigned(N),
    case Bin of
        <<0:1, _/bits>> -> Bin;
        <<1:1, _/bits>> -> [0, Bin]
    end.

negative_to_bytes(N) when N >= -16#8000 -> <<N:16>>;
negative_to_bytes(N) ->
    Bytes = byte_size(binary:encode_unsigned(-N)),
    Bin = <<N:Bytes/unit:8>>,
    case Bin of
        <<0:1, _/bits>> -> [16#FF, Bin];
        <<1:1, _/bits>> -> Bin
    end.

%%--------------------------------------------------------------------
%% Transform
%%--------------------------------------------------------------------

lit_swap_atom(Old, New, Old) -> New;
lit_swap_atom(List = [_ | _], New, Old) ->
    [lit_swap_atom(E, New, Old) || E <- List];
lit_swap_atom(Tuple, New, Old) when is_tuple(Tuple) ->
    list_to_tuple(lit_swap_atom(tuple_to_list(Tuple), New, Old));
lit_swap_atom(M = #{}, New, Old) ->
    #{lit_swap_atom(K, New, Old) => lit_swap_atom(V, New, Old) || K := V <- M};
lit_swap_atom(T, _, _) -> T.

newest(#{new := New}) -> New;
newest(#{decoded := Decoded}) -> Decoded.

code_swap_atom({atom, Idx, _}, Idx, Idx1, Atom1) -> {atom, Idx1, Atom1};
code_swap_atom(List = [_ | _], Idx, Idx1, Atom1) ->
    [code_swap_atom(E, Idx, Idx1, Atom1) || E <- List];
code_swap_atom(Tuple, Idx, Idx1, Atom1) when is_tuple(Tuple) ->
    list_to_tuple(code_swap_atom(tuple_to_list(Tuple), Idx, Idx1, Atom1));
code_swap_atom(M = #{}, I, I1, A1) ->
    #{code_swap_atom(K, I, I1, A1) => code_swap_atom(V, I, I1, A1) ||
        K := V <- M};
code_swap_atom(T, _, _, _) -> T.

