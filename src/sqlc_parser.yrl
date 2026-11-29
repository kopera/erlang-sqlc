Header "%% @generated".

Nonterminals
    definitions
    request
    request_kind
    request_params
    request_param
    request_statement
    statement_part
    identifier_chain
    type.

Terminals
    '(' ')'
    '[' ']'
    ',' ';' '.'
    query
    mutation
    as
    identifier
    parameter
    fragment.

Rootsymbol definitions.

% ==============================================================================
% Rules
% ==============================================================================

% Definitions ------------------------------------------------------------------

definitions -> request definitions      : ['$1' | '$2'].
definitions -> '$empty'                 : [].

% Request ----------------------------------------------------------------------

request -> request_kind identifier '(' request_params ')' as request_statement ';' :
    {'$1', as_atom('$2'), #{
        parameters => '$4',
        statement => '$7'
    }}.

request_kind -> query                               : query.
request_kind -> mutation                            : mutation.

% Request Parameters -----------------------------------------------------------

request_params -> request_param ',' request_params  : ['$1' | '$3'].
request_params -> request_param                     : ['$1'].
request_params -> '$empty'                          : [].

request_param -> parameter type                     : {as_atom('$1'), '$2'}.

% Request Statement ------------------------------------------------------------

request_statement -> statement_part request_statement : ['$1' | '$2'].
request_statement -> statement_part                 : ['$1'].

statement_part -> fragment                          : as_binary_string('$1').
statement_part -> parameter                         : {parameter, as_atom('$1')}.

% Common -----------------------------------------------------------------------

type -> identifier_chain '[' ']'                    : <<('$1')/binary, "[]">>.
type -> identifier_chain                            : '$1'.

identifier_chain -> identifier                      : as_binary_string('$1').
identifier_chain -> identifier '.' identifier_chain : <<(as_binary_string('$1'))/binary, ".", ('$3')/binary>>.

Erlang code.

-moduledoc false.

-type token() :: {atom(), {pos_integer(), pos_integer()}, string()}.

-spec as_atom(token()) -> atom().
as_atom({_Category, _Location, Value}) ->
    list_to_atom(Value).

-spec as_binary_string(token()) -> binary().
as_binary_string({_Category, _Location, Value}) ->
    unicode:characters_to_binary(Value).
