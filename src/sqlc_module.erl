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
    new/1,
    add_requests/2,
    add_request/2
]).
-export([
    to_ast/1,
    to_erl/1
]).
-export_type([
    t/0
]).

-include_lib("syntax_tools/include/merl.hrl").

-record(codegen, {
    module :: atom(),
    exports = [] :: [{atom(), integer()}],
    functions = [] :: [{atom(), nonempty_list(erl_syntax:syntaxTree())}]
}).
-type t() :: #codegen{}.


-spec new(atom()) -> #codegen{}.
new(ModuleName) when is_atom(ModuleName) ->
    #codegen{
        module = ModuleName
    }.


-spec add_requests([Request], Codegen) -> Codegen when
    Request :: sqlc_definitions:request(),
    Codegen :: #codegen{}.
add_requests([], Codegen) ->
    Codegen;
add_requests([Request | Requests], Codegen) ->
    add_requests(Requests, add_request(Request, Codegen)).


-spec add_request(Request, Codegen) -> Codegen when
    Request :: sqlc_definitions:request(),
    Codegen :: #codegen{}.
add_request({RequestType, RequestName, #{parameters := RequestParameters, statement := RequestStatement}}, #codegen{module = ModuleName} = Codegen) ->
    Parameters = [begin
        {ParameterName, #{
            key => erl_syntax:tuple([erl_syntax:atom(ModuleName), erl_syntax:atom(RequestName), erl_syntax:atom(ParameterName)]),
            type => erl_syntax:binary([erl_syntax:binary_field(erl_syntax:string(characters_to_list(ParameterType)))]),
            variable => erl_syntax:variable(pascal_case(atom_to_list(ParameterName)))
        }}
    end || {ParameterName, ParameterType} <- RequestParameters],
    ParametersExpr = gen_request_parameters_expr(Parameters),
    StatementExpr = gen_request_statement_expr(Parameters, RequestStatement),
    Clause = ?Q([
        "(_@ParametersExpr) ->",
        "   #{name => {'@ModuleName@', '@RequestName@'}, type => '@RequestType@', statement => _@StatementExpr}"
    ]),
    add_exported_function(RequestName, lists:flatten([Clause]), Codegen).


-spec gen_request_parameters_expr(Parameters) -> erl_syntax:syntaxTree() when
    Parameters :: [{atom(), parameter_info()}].
-type parameter_info() :: #{
    type := erl_syntax:syntaxTree(),
    key := erl_syntax:syntaxTree(),
    variable := erl_syntax:syntaxTree()
    % cast := erl_syntax:syntaxTree()
}.
gen_request_parameters_expr(Parameters) ->
    erl_syntax:map_expr([begin
        Key = erl_syntax:atom(ParameterName),
        erl_syntax:map_field_exact(Key, ParameterVariable)
    end || {ParameterName, #{variable := ParameterVariable}} <- Parameters]).


gen_request_statement_expr(ParametersList, RequestStatement) ->
    Parameters = maps:from_list(ParametersList),
    erl_syntax:list([case Node of
        Fragment when is_binary(Fragment) ->
            erl_syntax:binary([erl_syntax:binary_field(erl_syntax:string(characters_to_list(Fragment)), [erl_syntax:atom(utf8)])]);
        {parameter, ParameterName} ->
            #{ParameterName := #{
                key := ParameterKey,
                variable := ParameterVariable,
                type := ParameterType
            }} = Parameters,
            ?Q("{parameter, #{key => _@ParameterKey, value => _@ParameterVariable, type => _@ParameterType}}")
    end || Node <- RequestStatement]).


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


-spec add_exported_function(Name, Clauses, Codegen) -> Codegen when
    Name :: atom(),
    Clauses :: nonempty_list(erl_syntax:syntaxTree()),
    Codegen :: #codegen{}.
add_exported_function(Name, [FirstClause | _] = Clauses, #codegen{exports = Exports, functions = Functions} = Codegen) when is_atom(Name) ->
    Arity = length(erl_syntax:clause_patterns(FirstClause)),
    Codegen#codegen{
        exports = [{Name, Arity} | Exports],
        functions = [{Name, Clauses} | Functions]
    }.


-spec to_ast(t()) -> erl_syntax:syntaxTree().
to_ast(Codegen) ->
    erl_syntax:form_list(to_forms(Codegen)).


-spec to_erl(t()) -> unicode:unicode_binary().
to_erl(Codegen) ->
    Text = erl_prettypr:format(to_ast(Codegen), [
        {paper, 120},
        {ribbon, 80}
    ]),
    case unicode:characters_to_binary([Text, $\n]) of
        Binary when is_binary(Binary) -> Binary
    end.


-spec to_forms(t()) -> [erl_syntax:syntaxTree()].
to_forms(#codegen{module = ModuleName, exports = Exports, functions = Functions}) ->
    ModuleAttribute = erl_syntax:attribute(erl_syntax:atom(module), [erl_syntax:atom(ModuleName)]),
    ModuledocAttribute = erl_syntax:attribute(erl_syntax:atom(moduledoc), [erl_syntax:atom(false)]),
    ExportAttribute = erl_syntax:attribute(erl_syntax:atom(export), [erl_syntax:list([
        erl_syntax:arity_qualifier(erl_syntax:atom(Name), erl_syntax:integer(Arity))
        || {Name, Arity} <- lists:reverse(Exports)
    ])]),
    [ModuleAttribute, ModuledocAttribute, ExportAttribute | [
        erl_syntax:function(erl_syntax:atom(Name), Clauses)
        || {Name, Clauses} <- lists:reverse(Functions)
    ]].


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
    {ok, _} = merl:compile_and_load(to_ast(Codegen)),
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
    ?assertMatch({ok, _}, merl:compile_and_load(to_ast(new(sqlc_module_tests_empty)))).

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

-endif.
