-module(pg_void).

-behaviour(pg_types).

-export([init/1,
         encode/2,
         decode/2,
         type_spec/0]).

-include("pg_protocol.hrl").

init(_Opts) ->
    {[<<"void_send">>], []}.

%% postgres sends an empty value, not a null, for the result of a function
%% that returns void
encode(null, _) ->
    <<0:?int32>>.

decode(<<>>, _) ->
    null.

type_spec() ->
    "null".
