-module(sqlc_error).
-moduledoc false.

-export([
    new/2
]).
-export_type([
    t/0,
    type/0
]).

-type t() :: #{
    type := syntax | type(),
    message := string(),
    line => pos_integer(),
    column => pos_integer()
}.
-type type() ::
      {duplicate_request, RequestName :: atom()}
    | {duplicate_parameter, RequestName :: atom(), ParameterName :: atom()}
    | {missing_parameters, RequestName :: atom(), [ParameterName :: atom()]}
    | {unused_parameters, RequestName :: atom(), [ParameterName :: atom()]}
    | {io, term()}.


-spec new(type(), string()) -> t().
new(Type, Message) ->
    #{
        type => Type,
        message => Message
    }.