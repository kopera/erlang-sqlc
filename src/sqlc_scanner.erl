-module(sqlc_scanner).
-moduledoc false.

-export([
    string/1,
    format_error/1
]).

-record(state, {
    line = 1,
    column = 1,
    token_start = {1, 1},
    tokens = []
}).

-define(is_whitespace(C), (is_integer(C) andalso (
           C =:= $\s
    orelse C =:= $\t
    orelse C =:= $\n
    orelse C =:= $\r
))).

-define(is_identifier_start(C), (is_integer(C) andalso (C >= $a andalso C =< $z))).
-define(is_identifier_cont(C), (?is_identifier_start(C) orelse (C =:= $_) orelse (is_integer(C) andalso (C >= $0 andalso C =< $9)))).

%% Characters that can be part of an SQL identifier, in any dialect.
-define(is_sql_identifier_char(C), (is_integer(C) andalso (
           (C >= $a andalso C =< $z)
    orelse (C >= $A andalso C =< $Z)
    orelse (C >= $0 andalso C =< $9)
    orelse C =:= $_
    orelse C =:= $$
    orelse C >= 16#80
))).
%% Whether the (reversed) statement fragment ends with an identifier character.
-define(ends_with_identifier(Acc), (Acc =/= [] andalso ?is_sql_identifier_char(hd(Acc)))).
%% Dollar quote tags follow the rules of identifiers, without `$`.
-define(is_tag_start(C), (is_integer(C) andalso ((C >= $a andalso C =< $z) orelse (C >= $A andalso C =< $Z) orelse C =:= $_))).
-define(is_tag_cont(C), (?is_tag_start(C) orelse (is_integer(C) andalso C >= $0 andalso C =< $9))).


-spec string(string()) -> {ok, [token()]} | {error, error()}.
-type token() :: {token_category(), location(), string()}.
-type token_category() ::
    '(' | ')' | '[' | ']' | ',' | ';' | '.' | query | mutation | as | identifier | parameter | fragment.
-type location() :: {Line :: pos_integer(), Column :: pos_integer()}.
-type error() :: {location(), sqlc_scanner, error_info()}.
-type error_info() ::
      {invalid_character, char()}
    | {incomplete_statement, Start :: location()}
    | {incomplete_comment, Start :: location()}
    | invalid_indentation.
string(Input) ->
    case scan(Input, #state{}) of
        {ok, #state{tokens = Tokens}} ->
            {ok, Tokens};
        {error, _} = Error ->
            Error
    end.


-spec format_error(error_info()) -> string().
format_error({invalid_character, Character}) ->
    lists:flatten(io_lib:format("illegal character ~ts", [[Character]]));
format_error({incomplete_statement, {Line, Column}}) ->
    lists:flatten(io_lib:format("incomplete SQL statement started at line: ~B column: ~B, did you forget a `;`?", [Line, Column]));
format_error({incomplete_comment, {Line, Column}}) ->
    lists:flatten(io_lib:format("incomplete comment started at line: ~B column: ~B, did you forget a `*/`?", [Line, Column]));
format_error(invalid_indentation) ->
    "bad indentation in SQL statement".


-spec scan(string(), #state{}) -> {ok, #state{}} | {error, error()}.
scan([C | _] = Input, State) when ?is_whitespace(C) ->
    skip_whitespace(Input, State, fun scan/2);
scan([$( | Rest], State) ->
    scan(Rest, token_end('(', "(", column_inc(token_start(State))));
scan([$) | Rest], State) ->
    scan(Rest, token_end(')', ")", column_inc(token_start(State))));
scan([$[ | Rest], State) ->
    scan(Rest, token_end('[', "[", column_inc(token_start(State))));
scan([$] | Rest], State) ->
    scan(Rest, token_end(']', "]", column_inc(token_start(State))));
scan([$, | Rest], State) ->
    scan(Rest, token_end(',', ",", column_inc(token_start(State))));
scan([$: | Rest], State) ->
    scan_parameter(Rest, [], column_inc(token_start(State)), fun scan/2);
scan([$-, $- | Rest], State) ->
    skip_line_comment(Rest, columns_inc(2, token_start(State)));
scan([$/, $* | Rest], State) ->
    skip_block_comment(Rest, columns_inc(2, token_start(State)));
scan([C | Rest], State) when ?is_identifier_start(C) ->
    scan_identifier(Rest, [C], column_inc(token_start(State)));
scan([C | _Rest], State) ->
    {error, make_error({invalid_character, C}, State)};
scan([], #state{tokens = Tokens} = State) ->
    {ok, State#state{tokens = lists:reverse(Tokens)}}.


-spec scan_parameter(Input, Acc, State, Cont) -> Result when
    Input :: string(),
    Acc :: string(),
    State :: #state{},
    Cont :: fun((Input, State) -> Result),
    Result :: {ok, #state{}} | {error, error()}.
scan_parameter([C | Rest], [], State, Cont) when ?is_identifier_start(C) ->
    scan_parameter(Rest, [C], column_inc(State), Cont);
scan_parameter([C | Rest], [_ | _] = Acc, State, Cont) when ?is_identifier_cont(C) ->
    scan_parameter(Rest, [C | Acc], column_inc(State), Cont);
scan_parameter([C | _Rest], [], State, _Cont) ->
    {error, make_error({invalid_character, C}, State)};
scan_parameter(Rest, Acc, State, Cont) ->
    Cont(Rest, token_end(parameter, lists:reverse(Acc), State)).


-spec scan_identifier(Input, Acc, State) -> Result when
    Input :: string(),
    Acc :: string(),
    State :: #state{},
    Result :: {ok, #state{}} | {error, error()}.
scan_identifier([C | Rest], Acc, State) when ?is_identifier_cont(C) ->
    scan_identifier(Rest, [C | Acc], column_inc(State));
scan_identifier([$. | Rest], Acc, State) ->
    Symbol = lists:reverse(Acc),
    scan(Rest, token_end('.', ".", column_inc(token_start(token_end(identifier, Symbol, State)))));
scan_identifier(Rest, Acc, State) ->
    case lists:reverse(Acc) of
        "query" = Symbol -> scan(Rest, token_end(query, Symbol, State));
        "mutation" = Symbol -> scan(Rest, token_end(mutation, Symbol, State));
        "as" = Symbol -> scan_statement(Rest, token_start(token_end(as, Symbol, State)));
        Symbol -> scan(Rest, token_end(identifier, Symbol, State))
    end.

scan_statement([C | Rest], State) when C =:= $\s; C =:= $\t ->
    scan_statement(Rest, column_inc(State));
scan_statement([$\r, $\n | Rest], State) ->
    {Indent, _} = string:take(Rest, [$\t, $\s]),
    scan_statement_line_start(Indent, Rest, [], token_start(string:length(Indent), line_inc(State)), fun scan_statement_line/4);
scan_statement([$\n | Rest], State) ->
    {Indent, _} = string:take(Rest, [$\t, $\s]),
    scan_statement_line_start(Indent, Rest, [], token_start(string:length(Indent), line_inc(State)), fun scan_statement_line/4);
scan_statement([C | _Rest], State) ->
    {error, make_error({invalid_character, C}, State)};
scan_statement([], #state{token_start = Start} = State) ->
    {error, make_error({incomplete_statement, Start}, State)}.


scan_statement_line_start(Indent, [$\r, $\n | Rest], Acc, State, Cont) -> % Unindented empty line
    scan_statement_line_start(Indent, Rest, [$\n, $\r | Acc], line_inc(State), Cont);
scan_statement_line_start(Indent, [$\n | Rest], Acc, State, Cont) -> % Unindented empty line
    scan_statement_line_start(Indent, Rest, [$\n | Acc], line_inc(State), Cont);
scan_statement_line_start(Indent, Input, Acc, State, Cont) ->
    case string:prefix(Input, Indent) of
        nomatch ->
            {error, make_error(invalid_indentation, State)};
        Rest ->
            Cont(Indent, Rest, Acc, columns_inc(string:length(Indent), State))
    end.


scan_statement_line(Indent, [$\r, $\n | Rest], Acc, State) ->
    scan_statement_line_start(Indent, Rest, [$\n, $\r | Acc], line_inc(State), fun scan_statement_line/4);
scan_statement_line(Indent, [$\n | Rest], Acc, State) ->
    scan_statement_line_start(Indent, Rest, [$\n | Acc], line_inc(State), fun scan_statement_line/4);
scan_statement_line(Indent, [$-, $- | Rest], Acc, State) ->
    scan_statement_line_comment(Indent, Rest, [$-, $- | Acc], columns_inc(2, State));
scan_statement_line(_Indent, [$; | Rest], Acc, State) ->
    Symbol = lists:reverse(Acc),
    scan(Rest, token_end(';', ";", token_start(token_end(fragment, Symbol, column_inc(State)))));
scan_statement_line(Indent, [$' | Rest], Acc, State) ->
    scan_statement_quoted(Indent, $', false, Rest, [$' | Acc], column_inc(State));
scan_statement_line(Indent, [$" | Rest], Acc, State) ->
    scan_statement_quoted(Indent, $", false, Rest, [$" | Acc], column_inc(State));
scan_statement_line(Indent, [$` | Rest], Acc, State) ->
    scan_statement_quoted(Indent, $`, false, Rest, [$` | Acc], column_inc(State));
scan_statement_line(Indent, [E, $' | Rest], Acc, State) when (E =:= $E orelse E =:= $e), not ?ends_with_identifier(Acc) -> % Escape string
    scan_statement_quoted(Indent, $', true, Rest, [$', E | Acc], columns_inc(2, State));
scan_statement_line(Indent, [$/, $* | Rest], Acc, State) ->
    scan_statement_block_comment(Indent, Rest, [$*, $/ | Acc], columns_inc(2, State));
scan_statement_line(Indent, [$$ | Rest] = Input, Acc, State) when not ?ends_with_identifier(Acc) ->
    case dollar_quote_delimiter(Rest, []) of
        {ok, Delimiter} ->
            Length = length(Delimiter),
            scan_statement_dollar_quoted(Indent, Delimiter, lists:nthtail(Length, Input), lists:reverse(Delimiter, Acc), columns_inc(Length, State));
        error ->
            scan_statement_line(Indent, Rest, [$$ | Acc], column_inc(State))
    end;
scan_statement_line(Indent, [$:, $: | Rest], Acc, State) -> % Type cast
    scan_statement_line(Indent, Rest, [$:, $: | Acc], columns_inc(2, State));
scan_statement_line(Indent, [$:, C | Rest], Acc, State) when ?is_identifier_start(C) ->
    Symbol = lists:reverse(Acc),
    scan_parameter([C | Rest], [], column_inc(token_start(token_end(fragment, Symbol, State))), fun (Rest1, State1) ->
        scan_statement_line(Indent, Rest1, [], token_start(State1))
    end);
scan_statement_line(Indent, [C | Rest], Acc, State) ->
    scan_statement_line(Indent, Rest, [C | Acc], column_inc(State));
scan_statement_line(_Indent, [], _Acc, #state{token_start = Start} = State) ->
    {error, make_error({incomplete_statement, Start}, State)}.


scan_statement_line_comment(Indent, [$\r, $\n | Rest], Acc, State) ->
    scan_statement_line_start(Indent, Rest, [$\n, $\r | Acc], line_inc(State), fun scan_statement_line/4);
scan_statement_line_comment(Indent, [$\n | Rest], Acc, State) ->
    scan_statement_line_start(Indent, Rest, [$\n | Acc], line_inc(State), fun scan_statement_line/4);
scan_statement_line_comment(Indent, [C | Rest], Acc, State) ->
    scan_statement_line_comment(Indent, Rest, [C | Acc], column_inc(State));
scan_statement_line_comment(Indent, [], Acc, State) ->
    scan_statement_line(Indent, [], Acc, column_inc(State)).


%% Quoted text: a string, a quoted identifier or, when `Escapes` is true, an
%% escape string in which a backslash escapes the next character.
scan_statement_quoted(Indent, Q, Escapes, [$\n | Rest], Acc, State) ->
    scan_statement_line_start(Indent, Rest, [$\n | Acc], line_inc(State), fun (_Indent, Rest1, Acc1, State1) ->
        scan_statement_quoted(Indent, Q, Escapes, Rest1, Acc1, State1)
    end);
scan_statement_quoted(Indent, Q, true, [$\\, C | Rest], Acc, State) when C =/= $\n ->
    scan_statement_quoted(Indent, Q, true, Rest, [C, $\\ | Acc], columns_inc(2, State));
scan_statement_quoted(Indent, Q, Escapes, [Q, Q | Rest], Acc, State) ->
    scan_statement_quoted(Indent, Q, Escapes, Rest, [Q, Q | Acc], columns_inc(2, State));
scan_statement_quoted(Indent, Q, _Escapes, [Q | Rest], Acc, State) ->
    scan_statement_line(Indent, Rest, [Q | Acc], column_inc(State));
scan_statement_quoted(Indent, Q, Escapes, [C | Rest], Acc, State) ->
    scan_statement_quoted(Indent, Q, Escapes, Rest, [C | Acc], column_inc(State));
scan_statement_quoted(Indent, _Q, _Escapes, [], Acc, State) ->
    scan_statement_line(Indent, [], Acc, State).


scan_statement_block_comment(Indent, [$*, $/ | Rest], Acc, State) ->
    scan_statement_line(Indent, Rest, [$/, $* | Acc], columns_inc(2, State));
scan_statement_block_comment(Indent, [$\n | Rest], Acc, State) ->
    scan_statement_line_start(Indent, Rest, [$\n | Acc], line_inc(State), fun (_Indent, Rest1, Acc1, State1) ->
        scan_statement_block_comment(Indent, Rest1, Acc1, State1)
    end);
scan_statement_block_comment(Indent, [C | Rest], Acc, State) ->
    scan_statement_block_comment(Indent, Rest, [C | Acc], column_inc(State));
scan_statement_block_comment(Indent, [], Acc, State) ->
    scan_statement_line(Indent, [], Acc, State).


%% The delimiter, `$$` or `$tag$`, of a dollar-quoted string, given the input
%% following its first `$`.
dollar_quote_delimiter([$$ | _], Tag) ->
    {ok, [$$ | lists:reverse(Tag, [$$])]};
dollar_quote_delimiter([C | Rest], []) when ?is_tag_start(C) ->
    dollar_quote_delimiter(Rest, [C]);
dollar_quote_delimiter([C | Rest], [_ | _] = Tag) when ?is_tag_cont(C) ->
    dollar_quote_delimiter(Rest, [C | Tag]);
dollar_quote_delimiter(_, _) ->
    error.


scan_statement_dollar_quoted(Indent, Delimiter, [$\n | Rest], Acc, State) ->
    scan_statement_line_start(Indent, Rest, [$\n | Acc], line_inc(State), fun (_Indent, Rest1, Acc1, State1) ->
        scan_statement_dollar_quoted(Indent, Delimiter, Rest1, Acc1, State1)
    end);
scan_statement_dollar_quoted(Indent, Delimiter, [C | Rest] = Input, Acc, State) ->
    case C =:= $$ andalso lists:prefix(Delimiter, Input) of
        true ->
            Length = length(Delimiter),
            scan_statement_line(Indent, lists:nthtail(Length, Input), lists:reverse(Delimiter, Acc), columns_inc(Length, State));
        false ->
            scan_statement_dollar_quoted(Indent, Delimiter, Rest, [C | Acc], column_inc(State))
    end;
scan_statement_dollar_quoted(Indent, _Delimiter, [], Acc, State) ->
    scan_statement_line(Indent, [], Acc, State).


skip_whitespace([$\n | Rest], State, Cont) ->
    skip_whitespace(Rest, line_inc(State), Cont);
skip_whitespace([C | Rest], State, Cont) when ?is_whitespace(C) ->
    skip_whitespace(Rest, column_inc(State), Cont);
skip_whitespace(Rest, State, Cont) ->
    Cont(Rest, State).


skip_line_comment([$\n | Rest], State) ->
    scan(Rest, line_inc(State));
skip_line_comment([_ | Rest], State) ->
    skip_line_comment(Rest, column_inc(State));
skip_line_comment([] = Rest, State) ->
    scan(Rest, State).


skip_block_comment([$*, $/ | Rest], State) ->
    scan(Rest, columns_inc(2, State));
skip_block_comment([$\n | Rest], State) ->
    skip_block_comment(Rest, line_inc(State));
skip_block_comment([_ | Rest], State) ->
    skip_block_comment(Rest, column_inc(State));
skip_block_comment([], #state{token_start = Start} = State) ->
    {error, make_error({incomplete_comment, Start}, State)}.


make_error(Error, _State = #state{line = Line, column = Column, tokens = _Tokens}) ->
    {{Line, Column}, ?MODULE, Error}.


token_start(State) ->
    token_start(0, State).

token_start(ColumnAdj, State = #state{line = Line, column = Column}) ->
    State#state{token_start = {Line, Column + ColumnAdj}}.


token_end(fragment, [], State) ->
    State;
token_end(Category, Symbol, State = #state{token_start = Start, tokens = Tokens}) ->
    Token = {Category, Start, Symbol},
    State#state{tokens = [Token | Tokens]}.


line_inc(State = #state{line = Line}) ->
    State#state{line = Line + 1, column = 1}.


column_inc(State) ->
    columns_inc(1, State).

columns_inc(Add, State = #state{column = Column}) when is_integer(Add), Add >= 0 ->
    State#state{column = Column + Add}.


-ifdef(TEST).
-include_lib("eunit/include/eunit.hrl").

locations_test() ->
    ?assertMatch({ok, [
        {query, {1, 1}, "query"},
        {identifier, {1, 7}, "by_id"},
        {'(', {1, 12}, "("},
        {parameter, {1, 13}, "id"},
        {identifier, {1, 17}, "example"},
        {'.', {1, 24}, "."},
        {identifier, {1, 25}, "uuid"},
        {')', {1, 29}, ")"},
        {as, {1, 31}, "as"},
        {fragment, {2, 5}, "select "},
        {parameter, {2, 12}, "id"},
        {';', {2, 16}, ";"},
        {mutation, {4, 1}, "mutation"}
        | _
    ]}, string(
        "query by_id(:id example.uuid) as\n"
        "    select :id;\n"
        "\n"
        "mutation reset() as\n"
        "    delete from t;"
    )).

header_test() ->
    {ok, Tokens} = string("mutation create(:name text, :kind example.kind, :score_v2 float8[]) as\n    select 1;"),
    ?assertEqual([
        {mutation, "mutation"}, {identifier, "create"}, {'(', "("},
        {parameter, "name"}, {identifier, "text"}, {',', ","},
        {parameter, "kind"}, {identifier, "example"}, {'.', "."}, {identifier, "kind"}, {',', ","},
        {parameter, "score_v2"}, {identifier, "float8"}, {'[', "["}, {']', "]"},
        {')', ")"}, {as, "as"}, {fragment, "select 1"}, {';', ";"}
    ], [{Category, Value} || {Category, _, Value} <- Tokens]).

comments_test() ->
    {ok, Tokens} = string(
        "-- leading comment\n"
        "query a() as\n"
        "    select 1;\n"
        "  -- comment between definitions\n"
        "/* block comment\n"
        "   between definitions */\n"
        "query b() as\n"
        "    select 2;\n"
        "-- trailing comment without a newline"
    ),
    ?assertEqual(
        ["query", "a", "(", ")", "as", "select 1", ";", "query", "b", "(", ")", "as", "select 2", ";"],
        [Value || {_, _, Value} <- Tokens]
    ).

statement_test_() ->
    Statement = fun (Body) ->
        {ok, Tokens} = string("query x() as" ++ Body),
        [{Category, Value} || {Category, _, Value} <- Tokens, Category =:= fragment orelse Category =:= parameter]
    end,
    [{Title, ?_assertEqual(Expected, Statement(Body))} || {Title, Body, Expected} <- [
        {"parameters", "\n    select * from t where a = :a and b = :b;",
            [{fragment, "select * from t where a = "}, {parameter, "a"}, {fragment, " and b = "}, {parameter, "b"}]},
        {"single parameter", "\n    :a;",
            [{parameter, "a"}]},
        {"parameter name", "\n    select :score_v2['name'];",
            [{fragment, "select "}, {parameter, "score_v2"}, {fragment, "['name']"}]},
        {"type cast", "\n    select :a::text, now()::date;",
            [{fragment, "select "}, {parameter, "a"}, {fragment, "::text, now()::date"}]},
        {"indentation", "\n    select 1\n      from t\n    where true;",
            [{fragment, "select 1\n  from t\nwhere true"}]},
        {"no indentation", "\nselect 1\nfrom t;",
            [{fragment, "select 1\nfrom t"}]},
        {"blank lines", "\n    select 1\n\n    from t;",
            [{fragment, "select 1\n\nfrom t"}]},
        {"crlf", "\r\n    select 1\r\n    from t;",
            [{fragment, "select 1\r\nfrom t"}]},
        {"comments", "\n    -- ignore ', \" and :parameter\n    select 1;",
            [{fragment, "-- ignore ', \" and :parameter\nselect 1"}]},
        {"quoted text", "\n    select ':a', \"b:c\", 'it''s :d', ';';",
            [{fragment, "select ':a', \"b:c\", 'it''s :d', ';'"}]},
        {"multi-line quoted text", "\n    select 'a\n    :b';",
            [{fragment, "select 'a\n:b'"}]},
        {"block comment", "\n    select 1 /* it's :x; */ + :a;",
            [{fragment, "select 1 /* it's :x; */ + "}, {parameter, "a"}]},
        {"multi-line block comment", "\n    /* it's\n    :x; */ select 1;",
            [{fragment, "/* it's\n:x; */ select 1"}]},
        {"escape string", "\n    select E'it\\'s :x', e'\\\\', :a;",
            [{fragment, "select E'it\\'s :x', e'\\\\', "}, {parameter, "a"}]},
        {"not an escape string", "\n    select name like'C:\\' and :a;",
            [{fragment, "select name like'C:\\' and "}, {parameter, "a"}]},
        {"dollar quotes", "\n    select $$it's :x; ok$$, $tag$ $$ :y $tag$, :a;",
            [{fragment, "select $$it's :x; ok$$, $tag$ $$ :y $tag$, "}, {parameter, "a"}]},
        {"multi-line dollar quotes", "\n    select $$a\n    :b;$$;",
            [{fragment, "select $$a\n:b;$$"}]},
        {"not dollar quotes", "\n    select v$a$b, $1, :a;",
            [{fragment, "select v$a$b, $1, "}, {parameter, "a"}]},
        {"backticks", "\n    select `a:b;` from t where `c` = :a;",
            [{fragment, "select `a:b;` from t where `c` = "}, {parameter, "a"}]}
    ]].

error_test_() ->
    [{Title, ?_assertEqual({error, {Location, sqlc_scanner, Error}}, string(Input))} || {Title, Input, Location, Error} <- [
        {"statement on the same line as `as`", "query x() as select 1;", {1, 14}, {invalid_character, $s}},
        {"missing statement", "query x() as", {1, 13}, {incomplete_statement, {1, 13}}},
        {"missing `;`", "query x() as\n    select 1", {2, 13}, {incomplete_statement, {2, 5}}},
        {"bad indentation", "query x() as\n    select 1\n  from t;", {3, 1}, invalid_indentation},
        {"bad indentation after a comment", "query x() as\n    -- comment\n  select 1;", {3, 1}, invalid_indentation},
        {"identifier starting with a digit", "query 8test() as\n  select 1;", {1, 7}, {invalid_character, $8}},
        {"uppercase identifier", "query X() as\n  select 1;", {1, 7}, {invalid_character, $X}},
        {"parameter starting with a digit", "query x(:1 int) as\n  select 1;", {1, 10}, {invalid_character, $1}},
        {"qualified name part starting with a digit", "query x(:a example.1) as\n  select 1;", {1, 20}, {invalid_character, $1}},
        {"question mark", "query x(?) as\n  select 1;", {1, 9}, {invalid_character, $?}},
        {"unterminated block comment", "/* never closed\nquery x() as\n  select 1;", {3, 12}, {incomplete_comment, {1, 1}}}
    ]].

format_error_test() ->
    ?assertEqual("illegal character X", format_error({invalid_character, $X})),
    ?assertEqual(
        "incomplete SQL statement started at line: 2 column: 5, did you forget a `;`?",
        format_error({incomplete_statement, {2, 5}})
    ),
    ?assertEqual(
        "incomplete comment started at line: 1 column: 1, did you forget a `*/`?",
        format_error({incomplete_comment, {1, 1}})
    ),
    ?assertEqual("bad indentation in SQL statement", format_error(invalid_indentation)).

-endif.
