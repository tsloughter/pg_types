-module(range_tests).

-include_lib("eunit/include/eunit.hrl").
-include("pg_types.hrl").

-define(POOL, range_tests_pool).

-define(INT4_OID, 23).
-define(NUMERIC_OID, 1700).
-define(INT4RANGE_OID, 3904).
-define(NUMRANGE_OID, 3906).

%% int4 has a fixed length (typlen 4), numeric is variable length (typlen -1),
%% so the two range types below exercise both ways a bound can be sized.
type_infos() ->
    [type_info(?INT4_OID, <<"int4send">>, 4, 0),
     type_info(?NUMERIC_OID, <<"numeric_send">>, -1, 0),
     type_info(?INT4RANGE_OID, <<"range_send">>, -1, ?INT4_OID),
     type_info(?NUMRANGE_OID, <<"range_send">>, -1, ?NUMERIC_OID)].

type_info(Oid, TypeSend, TypLen, BaseOid) ->
    #type_info{oid = Oid, pool = ?POOL, typsend = TypeSend, typlen = TypLen,
               elem_oid = 0, base_oid = BaseOid, comp_oids = []}.

range_test_() ->
    {setup,
     fun() ->
             {ok, Started} = application:ensure_all_started(pg_types),
             ok = pg_types:update(?POOL, type_infos(), #{}),
             Started
     end,
     fun(Started) ->
             [ok = application:stop(App) || App <- lists:reverse(Started)]
     end,
     [{"int4range, fixed length bounds", fun int4range_roundtrip/0},
      {"numrange, both bounds", fun numrange_roundtrip/0},
      {"numrange, unbounded lower bound", fun numrange_unbounded_lower/0},
      {"numrange, unbounded upper bound", fun numrange_unbounded_upper/0},
      {"numrange, as sent by postgres for '(3.14,)'", fun numrange_from_postgres/0},
      {"numrange, empty", fun numrange_empty/0}]}.

int4range_roundtrip() ->
    Range = {{1, 10}, {true, false}},
    ?assertEqual(Range, encode_decode(Range, ?INT4RANGE_OID)).

numrange_roundtrip() ->
    Range = {{1.5, 22.75}, {true, false}},
    ?assertEqual(Range, encode_decode(Range, ?NUMRANGE_OID)).

numrange_unbounded_lower() ->
    Range = {{unbound, 22.75}, {false, true}},
    ?assertEqual(Range, encode_decode(Range, ?NUMRANGE_OID)).

numrange_unbounded_upper() ->
    Range = {{1.5, unbound}, {true, false}},
    ?assertEqual(Range, encode_decode(Range, ?NUMRANGE_OID)).

%% Value as sent by postgres for `select '(3.14,)'::numrange`: the flags byte
%% (upper bound infinite), then the 12 byte numeric 3.14 behind its length.
numrange_from_postgres() ->
    Sent = <<16, 12:32, 2:16, 0:16, 0:16, 2:16, 3:16, 1400:16>>,
    ?assertEqual({{3.14, unbound}, {false, false}},
                 pg_types:decode(?POOL, Sent, ?NUMRANGE_OID)).

numrange_empty() ->
    ?assertEqual(empty, encode_decode(empty, ?NUMRANGE_OID)).

encode_decode(Value, Oid) ->
    <<Size:32, Encoded:Size/binary>> =
        iolist_to_binary(pg_types:encode(?POOL, Value, Oid)),
    pg_types:decode(?POOL, Encoded, Oid).
