% Based on the `merl_build.erl` module included in OTP with the following
% License notice:
% 
% ---------------------------------------------------------------------
% Licensed under the Apache License, Version 2.0 (the "License"); you may
% not use this file except in compliance with the License. You may obtain
% a copy of the License at <http://www.apache.org/licenses/LICENSE-2.0>
%
% Unless required by applicable law or agreed to in writing, software
% distributed under the License is distributed on an "AS IS" BASIS,
% WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
% See the License for the specific language governing permissions and
% limitations under the License.
% 
% @author Richard Carlsson 
% @copyright 2012 Richard Carlsson <carlsson.richard@gmail.com>
% ---------------------------------------------------------------------
-module(sqlc_module).
-moduledoc false.

-export([
    new/2,
    to_erl/1
]).
-export_type([
    t/0
]).

-include_lib("syntax_tools/include/merl.hrl").

-type t() :: erl_syntax:syntaxTree().


%% The syntax tree of a module with an exported function for each request.
-spec new(module(), [sqlc_definitions:request()]) -> t().
new(ModuleName, Requests) ->
    erl_syntax:form_list([
        erl_syntax:attribute(erl_syntax:atom(module), [erl_syntax:atom(ModuleName)]),
        erl_syntax:attribute(erl_syntax:atom(moduledoc), [erl_syntax:atom(false)]),
        erl_syntax:attribute(erl_syntax:atom(export), [erl_syntax:list([
            erl_syntax:arity_qualifier(erl_syntax:atom(Name), erl_syntax:integer(1)) || {_, Name, _} <- Requests
        ])]),
        ?Q("-export_type([request/0])."),
        ?Q("-type request() :: #{"
           "    name := {'@ModuleName@', atom()},"
           "    type := query | mutation,"
           "    statement := [unicode:unicode_binary() | {parameter, #{"
           "        key := {'@ModuleName@', atom(), atom()},"
           "        value := term(),"
           "        type := unicode:unicode_binary()"
           "    }}]"
           "}.")
        | [Form || Request <- Requests, Form <- [request_spec(Request), request_function(ModuleName, Request)]]
    ]).


-spec to_erl(t()) -> unicode:unicode_binary().
to_erl(Module) ->
    Text = erl_prettypr:format(Module, [
        {paper, 120},
        {ribbon, 80}
    ]),
    case unicode:characters_to_binary([Text, $\n]) of
        Binary when is_binary(Binary) -> Binary
    end.


request_spec({_, RequestName, #{parameters := RequestParameters}}) ->
    Term = erl_syntax:type_application(erl_syntax:atom(term), []),
    ParametersType = erl_syntax:revert(erl_syntax:map_type([
        erl_syntax:map_type_exact(erl_syntax:atom(Name), Term) || {Name, _Type} <- RequestParameters
    ])),
    ?Q("-spec '@RequestName@'('@_ParametersType@') -> request().").


request_function(ModuleName, {RequestType, RequestName, #{parameters := RequestParameters, statement := RequestStatement}}) ->
    Variables = #{Name => erl_syntax:variable(pascal_case(atom_to_list(Name))) || {Name, _Type} <- RequestParameters},
    Types = #{Name => erl_syntax:binary([erl_syntax:binary_field(erl_syntax:string(characters_to_list(Type)))]) || {Name, Type} <- RequestParameters},
    ParametersExpr = erl_syntax:map_expr([
        erl_syntax:map_field_exact(erl_syntax:atom(Name), maps:get(Name, Variables)) || {Name, _Type} <- RequestParameters
    ]),
    StatementExpr = erl_syntax:list([case Node of
        Fragment when is_binary(Fragment) ->
            erl_syntax:binary([erl_syntax:binary_field(erl_syntax:string(characters_to_list(Fragment)), [erl_syntax:atom(utf8)])]);
        {parameter, Name} ->
            Key = erl_syntax:abstract({ModuleName, RequestName, Name}),
            Value = maps:get(Name, Variables),
            Type = maps:get(Name, Types),
            ?Q("{parameter, #{key => _@Key, value => _@Value, type => _@Type}}")
    end || Node <- RequestStatement]),
    Clause = ?Q("(_@ParametersExpr) -> #{name => {'@ModuleName@', '@RequestName@'}, type => '@RequestType@', statement => _@StatementExpr}"),
    erl_syntax:function(erl_syntax:atom(RequestName), [Clause]).


%% `user_id` becomes `UserId`. Only an underscore followed by a letter is
%% dropped, so that distinct names give distinct variables: `a_b` becomes `AB`
%% while `a__b` becomes `A_B`.
-spec pascal_case(string()) -> string().
pascal_case([C | Rest]) when C >= $a, C =< $z ->
    [C - $a + $A | pascal_case_rest(Rest)].

pascal_case_rest([$_, C | Rest]) when C >= $a, C =< $z ->
    [C - $a + $A | pascal_case_rest(Rest)];
pascal_case_rest([C | Rest]) ->
    [C | pascal_case_rest(Rest)];
pascal_case_rest([]) ->
    [].


-spec characters_to_list(unicode:chardata()) -> string().
characters_to_list(Input) ->
    case unicode:characters_to_list(Input) of
        {error, _, _} ->
            erlang:error(badarg, [Input]);
        {incomplete, _, _} ->
            erlang:error(badarg, [Input]);
        String ->
            String
    end.


-ifdef(TEST).
-include_lib("eunit/include/eunit.hrl").

generated_module_test() ->
    M = sqlc_module_tests_generated,
    {ok, Codegen} = sqlc:string(M,
        "query by_id(:user_id uuid) as\n"
        "    select * from example.user where user_id = :user_id or parent_id = :user_id;\n"
        "\n"
        "mutation rename(:id uuid, :new_name text) as\n"
        "    update example.user set name = :new_name where user_id = :id;\n"
        "\n"
        "query greeting() as\n"
        "    select 'héllo wörld €';\n"
        "\n"
        "query similar_names(:a_b int, :a__b int, :x int, :x_ int) as\n"
        "    select :a_b, :a__b, :x, :x_;\n"
    ),
    {ok, _} = merl:compile_and_load(Codegen),
    UserId = {parameter, #{key => {M, by_id, user_id}, value => 42, type => ~"uuid"}},
    ?assertEqual(#{
        name => {M, by_id},
        type => query,
        statement => [~"select * from example.user where user_id = ", UserId, ~" or parent_id = ", UserId]
    }, M:by_id(#{user_id => 42, ignored => true})),
    ?assertEqual(#{
        name => {M, rename},
        type => mutation,
        statement => [
            ~"update example.user set name = ",
            {parameter, #{key => {M, rename, new_name}, value => ~"Alice", type => ~"text"}},
            ~" where user_id = ",
            {parameter, #{key => {M, rename, id}, value => 1, type => ~"uuid"}}
        ]
    }, M:rename(#{id => 1, new_name => ~"Alice"})),
    ?assertEqual(#{name => {M, greeting}, type => query, statement => [~"select 'héllo wörld €'"]}, M:greeting(#{})),
    ?assertMatch(
        #{statement := [_, {parameter, #{value := 1}}, _, {parameter, #{value := 2}}, _, {parameter, #{value := 3}}, _, {parameter, #{value := 4}}]},
        M:similar_names(#{a_b => 1, a__b => 2, x => 3, x_ => 4})
    ),
    ?assertError(function_clause, M:by_id(#{})).

empty_module_test() ->
    ?assertMatch({ok, _}, merl:compile_and_load(new(sqlc_module_tests_empty, []))).

to_erl_test() ->
    M = sqlc_module_tests_to_erl,
    {ok, Codegen} = sqlc:string(M, "query by_id(:user_id uuid) as\n    select * from example.user\n    where user_id = :user_id and name <> '€';"),
    Text = [_ | _] = unicode:characters_to_list(to_erl(Codegen)),
    ?assertMatch("-module(sqlc_module_tests_to_erl).\n\n-moduledoc(false).\n" ++ _, Text),
    ?assertEqual($\n, lists:last(Text)),
    {ok, _} = merl:compile_and_load(merl:quote(Text)),
    ?assertEqual(#{
        name => {M, by_id},
        type => query,
        statement => [
            ~"select * from example.user\nwhere user_id = ",
            {parameter, #{key => {M, by_id, user_id}, value => 1, type => ~"uuid"}},
            ~" and name <> '€'"
        ]
    }, M:by_id(#{user_id => 1})).

spec_test() ->
    M = 'sqlc_module_tests-spec',
    {ok, Codegen} = sqlc:string(M,
        "query by_id(:user_id uuid) as\n    select :user_id;\n\n"
        "query when(:end int, :x int) as\n    select :end, :x;\n\n"
        "query greeting() as\n    select 1;"
    ),
    Text = [_ | _] = unicode:characters_to_list(to_erl(Codegen)),
    ?assertNotEqual(nomatch, string:find(Text, "\n-export_type([request/0]).\n")),
    ?assertNotEqual(nomatch, string:find(Text, "{'sqlc_module_tests-spec', atom()}")),
    ?assertNotEqual(nomatch, string:find(Text, "{'sqlc_module_tests-spec', atom(), atom()}")),
    ?assertNotEqual(nomatch, string:find(Text, "\n-spec by_id(#{user_id := term()}) -> request().\n")),
    ?assertNotEqual(nomatch, string:find(Text, "\n-spec 'when'(#{'end' := term(), x := term()}) -> request().\n")),
    ?assertNotEqual(nomatch, string:find(Text, "\n-spec greeting(#{}) -> request().\n")),
    {ok, _} = merl:compile_and_load(merl:quote(Text)).

-endif.
