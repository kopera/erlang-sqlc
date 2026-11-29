-module(sqlc_analyzer).
-moduledoc false.

-export([
    verify/1
]).


-spec verify(sqlc_definitions:t()) -> ok | {error, sqlc:error()}.
verify(Requests) ->
    Names = [Name || {_, Name, _} <- Requests],
    Result = case Names -- lists:usort(Names) of
        [Duplicate | _] -> {error, {duplicate_request, Duplicate}};
        [] -> lists:foldl(fun (Request, ok) -> verify_request(Request); (_Request, Error) -> Error end, ok, Requests)
    end,
    case Result of
        ok -> ok;
        {error, Reason} -> {error, #{type => Reason, message => lists:flatten(format_error(Reason))}}
    end.


verify_request({_, Request, #{parameters := Parameters, statement := Statement}}) ->
    Declared = [Name || {Name, _Type} <- Parameters],
    Used = lists:usort([Name || {parameter, Name} <- Statement]),
    case {Declared -- lists:usort(Declared), Used -- Declared, lists:usort(Declared) -- Used} of
        {[Duplicate | _], _, _} -> {error, {duplicate_parameter, Request, Duplicate}};
        {[], [_ | _] = Missing, _} -> {error, {missing_parameters, Request, Missing}};
        {[], [], [_ | _] = Unused} -> {error, {unused_parameters, Request, Unused}};
        {[], [], []} -> ok
    end.


format_error({duplicate_request, RequestName}) ->
    io_lib:format("duplicate request `~s`", [RequestName]);
format_error({duplicate_parameter, RequestName, Name}) ->
    io_lib:format("duplicate parameter `~s` in request `~s`", [Name, RequestName]);
format_error({missing_parameters, RequestName, Missing}) ->
    io_lib:format("unknown parameters `~p` used in request ~s", [Missing, RequestName]);
format_error({unused_parameters, RequestName,  Unused}) ->
    io_lib:format("unused parameters `~p` in request ~s", [Unused, RequestName]).


-ifdef(TEST).
-include_lib("eunit/include/eunit.hrl").

valid_test() ->
    ?assertEqual(ok, verify([])),
    ?assertEqual(ok, verify([
        {query, by_id, #{parameters => [{id, ~"uuid"}], statement => [~"select ", {parameter, id}, ~" or ", {parameter, id}]}},
        {mutation, reset, #{parameters => [], statement => [~"delete from t"]}}
    ])).

missing_parameters_test() ->
    ?assertEqual(
        {error, #{type => {missing_parameters, x, [a, b]}, message => "unknown parameters `[a,b]` used in request x"}},
        verify([{query, x, #{parameters => [], statement => [{parameter, b}, {parameter, a}]}}])
    ).

unused_parameters_test() ->
    ?assertEqual(
        {error, #{type => {unused_parameters, y, [a]}, message => "unused parameters `[a]` in request y"}},
        verify([
            {query, x, #{parameters => [], statement => [~"select 1"]}},
            {query, y, #{parameters => [{a, ~"int"}], statement => [~"select 1"]}}
        ])
    ).

duplicate_request_test() ->
    % Queries and mutations share a namespace: both become functions of the generated module.
    ?assertEqual(
        {error, #{type => {duplicate_request, x}, message => "duplicate request `x`"}},
        verify([
            {query, x, #{parameters => [], statement => [~"select 1"]}},
            {mutation, x, #{parameters => [], statement => [~"delete from t"]}}
        ])
    ).

duplicate_parameter_test() ->
    ?assertEqual(
        {error, #{type => {duplicate_parameter, x, a}, message => "duplicate parameter `a` in request `x`"}},
        verify([{query, x, #{parameters => [{a, ~"int"}, {a, ~"text"}], statement => [{parameter, a}]}}])
    ).

-endif.
