-module(void_tests).

-include_lib("eunit/include/eunit.hrl").
-include("pg_types.hrl").

codec_test() ->
    ?assertEqual(null, proper_lib:encode_decode(pg_void, [], null)).

%% void has to be found by its typsend like any other type
lookup_test() ->
    _ = application:load(pg_types),
    Void = #type_info{oid=2278, name = <<"void">>, typsend = <<"void_send">>,
                      elem_oid=0, comp_oids=[]},
    #{2278 := TypeInfo} = pg_types:update_map([Void], #{}, #{}),
    ?assertMatch(#type_info{module=pg_void}, TypeInfo),
    ?assertEqual(null, pg_types:decode(<<>>, TypeInfo)).
