-module(sqlc_error).
-moduledoc false.

-export([
    new/2
]).


-spec new(sqlc:error_type(), string()) -> sqlc:error().
new(Type, Message) ->
    #{
        type => Type,
        message => Message
    }.