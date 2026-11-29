-module(sqlc_definitions).
-moduledoc false.

-export([
    from_string/1
]).
-export_type([
    t/0,
    request/0
]).

-type t() :: [request()].
-type request() :: {query | mutation, request_name(), request_info()}.
-type request_name() :: atom().
-type request_info() :: #{
    parameters := [{atom(), parameter_type()}],
    statement := [unicode:unicode_binary() | {parameter, atom()}]
}.
-type parameter_type() :: unicode:unicode_binary().


-spec from_string(unicode:chardata()) -> {ok, t()} | {error, sqlc_error:t()}.
from_string(Input) ->
    case unicode:characters_to_list(Input) of
        String when is_list(String) ->
            case sqlc_scanner:string(String) of
                {ok, Tokens} ->
                    case sqlc_parser:parse(Tokens) of
                        {ok, Parsed} ->
                            % eqwalizer:ignore
                            {ok, Parsed};
                        {error, {{Line, Column}, _, Details}} when is_integer(Line), is_integer(Column) ->
                            {error, #{
                                type => syntax,
                                message => lists:flatten(sqlc_parser:format_error(Details)),
                                line => Line,
                                column => Column
                            }}
                    end;
                {error, {{Line, Column}, _, Details}} ->
                    {error, #{
                        type => syntax,
                        message => sqlc_scanner:format_error(Details),
                        line => Line,
                        column => Column
                    }}
            end;
        _ ->
            erlang:error(badarg, [Input])
    end.


-ifdef(TEST).
-include_lib("eunit/include/eunit.hrl").

empty_test() ->
    ?assertEqual({ok, []}, from_string("")),
    ?assertEqual({ok, []}, from_string("\n  -- nothing to see here\n\n")).

definitions_test() ->
    ?assertEqual({ok, [
        {query, by_id, #{
            parameters => [{id, ~"uuid"}],
            statement => [~"select name\nfrom example.user\nwhere user_id = ", {parameter, id}]
        }},
        {query, current_time, #{parameters => [], statement => [~"select now()"]}},
        % `returning` inside the statement is plain SQL.
        {mutation, create, #{
            parameters => [{name, ~"text"}],
            statement => [~"insert into example.user (name) values (", {parameter, name}, ~") returning *"]
        }}
    ]}, from_string(
        "query by_id(:id uuid) as\n"
        "    select name\n"
        "    from example.user\n"
        "    where user_id = :id;\n"
        "\n"
        "query current_time() as\n"
        "    select now();\n"
        "\n"
        "mutation create(:name text) as\n"
        "    insert into example.user (name) values (:name) returning *;\n"
    )).

parameter_types_test() ->
    ?assertMatch({ok, [{query, x, #{parameters := [
        {a, ~"int8"},
        {b, ~"uuid[]"},
        {c, ~"example.kind"},
        {d, ~"example.kind[]"}
    ]}}]}, from_string("query x(:a int8, :b uuid[], :c example.kind, :d example.kind[]) as\n    select :a, :b, :c, :d;")).

input_test() ->
    Expected = {ok, [{query, greet, #{parameters => [], statement => [~"select 'héllo wörld'"]}}]},
    ?assertEqual(Expected, from_string(~"query greet() as\n    select 'héllo wörld';")),
    ?assertEqual(Expected, from_string(["query greet() as\n", ~"    select 'héllo wörld';"])),
    ?assertError(badarg, from_string(<<"query greet() as\n    select '", 255, "';">>)).

error_message_test() ->
    ?assertEqual(
        {error, #{type => syntax, message => "syntax error before: \"returns\"", line => 1, column => 23}},
        from_string("query by_id(:id uuid) returns user as\n    select * from example.user where user_id = :id;")
    ),
    ?assertEqual(
        {error, #{type => syntax, message => "bad indentation in SQL statement", line => 3, column => 1}},
        from_string("query x() as\n    select 1\n  from t;")
    ).

syntax_error_test_() ->
    [{Title, ?_assertMatch({error, #{type := syntax, line := Line, column := Column}}, from_string(Input))}
        || {Title, Input, {Line, Column}} <- [
        {"`returns` clause", "mutation create(:name text) returns user as\n    insert into t (name) values (:name);", {1, 29}},
        {"unknown request kind", "select x() as\n    select 1;", {1, 1}},
        {"missing request name", "query (:id uuid) as\n    select :id;", {1, 7}},
        {"missing parameter type", "query x(:id) as\n    select :id;", {1, 12}},
        {"missing comma between parameters", "query x(:a int :b int) as\n    select :a, :b;", {1, 16}},
        {"missing `as`", "query x()\n    select 1;", {2, 12}},
        {"qualified name ending with `.`", "query x(:a example.) as\n    select :a;", {1, 20}}
    ]].

-endif.
