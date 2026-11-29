-module(sqlc_analyzer).
-moduledoc false.

-export([
    verify/1
]).


-spec verify(sqlc_definitions:t()) -> ok | {error, sqlc_error:t()}.
verify(Definitions) ->
    maybe
        ok ?= check_duplicate_requests(Definitions, ordsets:new()),
        ok ?= check_requests(Definitions)
    else
        {error, Error} ->
            {error, sqlc_error:new(Error, lists:flatten(format_error(Error)))}
    end.


format_error({duplicate_request, RequestName}) ->
    io_lib:format("duplicate request `~s`", [RequestName]);
format_error({duplicate_parameter, RequestName, Name}) ->
    io_lib:format("duplicate parameter `~s` in request `~s`", [Name, RequestName]);
format_error({missing_parameters, RequestName, Missing}) ->
    io_lib:format("unknown parameters `~p` used in request ~s", [Missing, RequestName]);
format_error({unused_parameters, RequestName,  Unused}) ->
    io_lib:format("unused parameters `~p` in request ~s", [Unused, RequestName]).


check_duplicate_requests([{_, RequestName, _} | Requests], Seen) ->
    case ordsets:is_element(RequestName, Seen) of
        false -> check_duplicate_requests(Requests, ordsets:add_element(RequestName, Seen));
        true -> {error, {duplicate_request, RequestName}}
    end;
check_duplicate_requests([], _Seen) ->
    ok.


check_requests([]) ->
    ok;
check_requests([Request | Requests]) ->
    case check_request(Request) of
        ok -> check_requests(Requests);
        {error, _} = Error -> Error
    end.


check_request({_, RequestName, #{parameters := Parameters}} = Request) ->
    maybe
        ok ?= check_duplicate_parameters(RequestName, Parameters, ordsets:new()),
        ok ?= check_statement_parameters(Request)
    end.

check_duplicate_parameters(RequestName, [{Name, _Type} | Parameters], Seen) ->
    case ordsets:is_element(Name, Seen) of
        false -> check_duplicate_parameters(RequestName, Parameters, ordsets:add_element(Name, Seen));
        true -> {error, {duplicate_parameter, RequestName, Name}}
    end;
check_duplicate_parameters(_RequestName, [], _Seen) ->
    ok.


check_statement_parameters({_, RequestName, #{parameters := Parameters, statement := Statement}}) ->
    RequestParameterNames = ordsets:from_list([Name || {Name, _Type} <- Parameters]),
    StatementParameterNames = ordsets:from_list([Name || {parameter, Name} <- Statement]),
    maybe
        {missing, []} ?= {missing, ordsets:subtract(StatementParameterNames, RequestParameterNames)},
        {unused, []} ?= {unused, ordsets:subtract(RequestParameterNames, StatementParameterNames)},
        ok
    else
        {missing, Missing} ->
            {error, {missing_parameters, RequestName, Missing}};
        {unused, Unused} ->
            {error, {unused_parameters, RequestName, Unused}}
    end.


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
