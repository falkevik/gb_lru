-module(btree_lru_tests).

-include_lib("eunit/include/eunit.hrl").

%% Benchmark helpers preserved from the previous btree_lru_test module.
%% Exported for manual timing experiments; not exercised by eunit.
-export([create/0, create/1,
         write/1, write/2,
         read/2,
         ets_read/2, ets_write/2,
         timing_ets_read/1, timing_ets_write/1,
         timing_read/1, timing_write/1,
         bench/0, bench/1]).

%% =====================================================================
%% Benchmark helpers
%% =====================================================================

create() ->
    create(1024 * 1024 * 1024 * 1000).

create(Size) ->
    {ok, _Tab} = btree_lru:create(Size).

write(Tab) ->
    Objs = [{X, X} || X <- lists:seq(1, 10000000)],
    write(Tab, Objs).

write(Tab, [Obj | Objs]) ->
    ok = btree_lru:write(Tab, Obj),
    write(Tab, Objs);
write(_Tab, []) ->
    ok.

read(Tab, [{K, D} | Objs]) ->
    ?assertEqual({ok, {K, D}}, btree_lru:read(Tab, K)),
    read(Tab, Objs);
read(_Tab, []) ->
    ok.

timing_write(Tab) ->
    Objs = [{X, X} || X <- lists:seq(1, 10000000)],
    timer:tc(?MODULE, write, [Tab, Objs]).
timing_read(Tab) ->
    Objs = [{X, X} || X <- lists:seq(1, 10000000)],
    timer:tc(?MODULE, read, [Tab, Objs]).

timing_ets_write(Tab) ->
    Objs = [{X, X} || X <- lists:seq(1, 10000000)],
    timer:tc(?MODULE, ets_write, [Tab, Objs]).
timing_ets_read(Tab) ->
    Objs = [{X, X} || X <- lists:seq(1, 10000000)],
    timer:tc(?MODULE, ets_read, [Tab, Objs]).

ets_write(Tab, [Obj | Objs]) ->
    true = ets:insert(Tab, Obj),
    ets_write(Tab, Objs);
ets_write(_Tab, []) ->
    ok.

ets_read(Tab, [{K, D} | Objs]) ->
    ?assertEqual([{K, D}], ets:lookup(Tab, K)),
    ets_read(Tab, Objs);
ets_read(_Tab, []) ->
    ok.

%% =====================================================================
%% Benchmark: ETS vs btree_lru, working set fits entirely in cache
%% =====================================================================
%%
%% Run with e.g.
%%   rebar3 as test shell
%%   1> btree_lru_tests:bench().
%%   2> btree_lru_tests:bench(100000).
%%
%% The btree_lru is sized large enough that no entry is ever evicted,
%% so this measures pure insert/lookup overhead.

bench() ->
    bench(1000000).

bench(N) ->
    Objs = [{X, X} || X <- lists:seq(1, N)],

    %% --- ETS ---
    Ets = ets:new(bench_ets, [set, public]),
    {EtsW, ok} = timer:tc(?MODULE, ets_write, [Ets, Objs]),
    {EtsR, ok} = timer:tc(?MODULE, ets_read,  [Ets, Objs]),
    true = ets:delete(Ets),

    %% --- btree_lru (sized so nothing evicts) ---
    {ok, Lru} = btree_lru:create(N * 2),
    {LruW, ok} = timer:tc(?MODULE, write, [Lru, Objs]),
    {LruR, ok} = timer:tc(?MODULE, read,  [Lru, Objs]),
    ok = btree_lru:close(Lru),

    print_bench(N, EtsW, EtsR, LruW, LruR),
    [{n, N},
     {ets_write_us, EtsW}, {ets_read_us, EtsR},
     {lru_write_us, LruW}, {lru_read_us, LruR}].

print_bench(N, EtsW, EtsR, LruW, LruR) ->
    io:format("~n  N = ~b (all entries fit, no eviction)~n~n", [N]),
    io:format("  ~-10s  ~12s  ~12s  ~10s~n",
              ["op", "ets", "btree_lru", "ratio"]),
    io:format("  ~-10s  ~12s  ~12s  ~10s~n",
              ["----------", "------------", "------------", "----------"]),
    row("write", EtsW, LruW, N),
    row("read",  EtsR, LruR, N),
    row("total", EtsW + EtsR, LruW + LruR, N),
    io:format("~n").

row(Label, EtsUs, LruUs, N) ->
    EtsPer = EtsUs / N,
    LruPer = LruUs / N,
    Ratio  = case EtsUs of
                 0 -> 0.0;
                 _ -> LruUs / EtsUs
             end,
    io:format("  ~-10s  ~9.3f us  ~9.3f us  ~8.2fx~n",
              [Label, EtsPer, LruPer, Ratio]).

%% =====================================================================
%% EUnit fixtures
%% =====================================================================

setup() ->
    setup(1024 * 1024).

setup(MaxSize) ->
    {ok, Tab} = btree_lru:create(MaxSize),
    Tab.

cleanup(Tab) ->
    ok = btree_lru:close(Tab).

with_table(Body) ->
    {setup, fun setup/0, fun cleanup/1, Body}.

with_table(MaxSize, Body) ->
    {setup, fun () -> setup(MaxSize) end, fun cleanup/1, Body}.

%% =====================================================================
%% Basic CRUD
%% =====================================================================

write_read_test_() ->
    with_table(fun (Tab) ->
        fun () ->
            ?assertEqual(ok, btree_lru:write(Tab, k1, v1)),
            ?assertEqual({ok, {k1, v1}}, btree_lru:read(Tab, k1))
        end
    end).

read_missing_test_() ->
    with_table(fun (Tab) ->
        fun () ->
            ?assertEqual({error, invalid}, btree_lru:read(Tab, missing))
        end
    end).

%% Regression: btree_map::operator[] inserted a NULL on every miss,
%% which polluted the underlying tree (memory leak, broken first/last,
%% segfault risk in iterators). After the fix, misses must not change
%% the table at all.
read_miss_does_not_pollute_test_() ->
    with_table(fun (Tab) ->
        fun () ->
            ?assertEqual({error, empty}, btree_lru:first(Tab)),
            ?assertEqual({error, empty}, btree_lru:last(Tab)),
            [?assertEqual({error, invalid}, btree_lru:read(Tab, M))
             || M <- [a, b, c, d, e, f, g, h]],
            ?assertEqual(0, btree_lru:get_size(Tab)),
            ?assertEqual({error, empty}, btree_lru:first(Tab)),
            ?assertEqual({error, empty}, btree_lru:last(Tab))
        end
    end).

overwrite_test_() ->
    with_table(fun (Tab) ->
        fun () ->
            ok = btree_lru:write(Tab, k, v1),
            ok = btree_lru:write(Tab, k, v2),
            ok = btree_lru:write(Tab, k, v3),
            ?assertEqual({ok, {k, v3}}, btree_lru:read(Tab, k)),
            ?assertEqual(1, btree_lru:get_size(Tab))
        end
    end).

remove_test_() ->
    with_table(fun (Tab) ->
        fun () ->
            ok = btree_lru:write(Tab, k1, v1),
            ?assertEqual({ok, {k1, v1}}, btree_lru:read(Tab, k1)),
            ?assertEqual(ok, btree_lru:remove(Tab, k1)),
            ?assertEqual({error, invalid}, btree_lru:read(Tab, k1)),
            ?assertEqual(0, btree_lru:get_size(Tab))
        end
    end).

remove_missing_is_noop_test_() ->
    with_table(fun (Tab) ->
        fun () ->
            ?assertEqual(ok, btree_lru:remove(Tab, never_inserted)),
            ?assertEqual(0, btree_lru:get_size(Tab)),
            ?assertEqual({error, empty}, btree_lru:first(Tab))
        end
    end).

write_tuple_api_test_() ->
    with_table(fun (Tab) ->
        fun () ->
            %% write/2 accepts a {Key, Value} tuple.
            ?assertEqual(ok, btree_lru:write(Tab, {kt, vt})),
            ?assertEqual({ok, {kt, vt}}, btree_lru:read(Tab, kt))
        end
    end).

%% =====================================================================
%% LRU ordering: oldest / latest / next / prev
%% =====================================================================

oldest_latest_test_() ->
    with_table(fun (Tab) ->
        fun () ->
            ok = btree_lru:write(Tab, a, 1),
            ok = btree_lru:write(Tab, b, 2),
            ok = btree_lru:write(Tab, c, 3),
            ?assertEqual({c, 3}, btree_lru:latest(Tab)),
            ?assertEqual({a, 1}, btree_lru:oldest(Tab))
        end
    end).

%% Overwriting a key must move it to the head of the LRU list.
overwrite_promotes_test_() ->
    with_table(fun (Tab) ->
        fun () ->
            ok = btree_lru:write(Tab, a, 1),
            ok = btree_lru:write(Tab, b, 2),
            ok = btree_lru:write(Tab, c, 3),
            ok = btree_lru:write(Tab, a, 11),
            ?assertEqual({a, 11}, btree_lru:latest(Tab)),
            ?assertEqual({b, 2}, btree_lru:oldest(Tab))
        end
    end).

next_prev_test_() ->
    with_table(fun (Tab) ->
        fun () ->
            ok = btree_lru:write(Tab, a, 1),
            ok = btree_lru:write(Tab, b, 2),
            ok = btree_lru:write(Tab, c, 3),
            %% latest = c; next/2 walks toward older.
            ?assertEqual({b, 2}, btree_lru:next(Tab, c)),
            ?assertEqual({a, 1}, btree_lru:next(Tab, b)),
            ?assertEqual({error, invalid}, btree_lru:next(Tab, a)),
            %% prev/2 walks toward newer.
            ?assertEqual({b, 2}, btree_lru:prev(Tab, a)),
            ?assertEqual({c, 3}, btree_lru:prev(Tab, b)),
            ?assertEqual({error, invalid}, btree_lru:prev(Tab, c))
        end
    end).

next_prev_missing_key_test_() ->
    with_table(fun (Tab) ->
        fun () ->
            ok = btree_lru:write(Tab, a, 1),
            ?assertEqual({error, invalid}, btree_lru:next(Tab, no_such)),
            ?assertEqual({error, invalid}, btree_lru:prev(Tab, no_such))
        end
    end).

%% =====================================================================
%% Key-order traversal: first / last / seek / iterate_next
%% =====================================================================

first_last_in_key_order_test_() ->
    with_table(fun (Tab) ->
        fun () ->
            %% Inserted out of key order; first/last reflect btree order.
            ok = btree_lru:write(Tab, 5, e),
            ok = btree_lru:write(Tab, 1, a),
            ok = btree_lru:write(Tab, 9, i),
            ok = btree_lru:write(Tab, 3, c),
            ?assertEqual({1, a}, btree_lru:first(Tab)),
            ?assertEqual({9, i}, btree_lru:last(Tab))
        end
    end).

empty_first_last_test_() ->
    with_table(fun (Tab) ->
        fun () ->
            ?assertEqual({error, empty}, btree_lru:first(Tab)),
            ?assertEqual({error, empty}, btree_lru:last(Tab))
        end
    end).

seek_and_iterate_test_() ->
    with_table(fun (Tab) ->
        fun () ->
            [ok = btree_lru:write(Tab, K, K * 10) || K <- lists:seq(1, 5)],
            {{3, 30}, It} = btree_lru:seek(Tab, 3),
            ?assertEqual({ok, {4, 40}}, btree_lru:iterate_next(Tab, It)),
            ?assertEqual({ok, {5, 50}}, btree_lru:iterate_next(Tab, It)),
            ?assertEqual({error, invalid}, btree_lru:iterate_next(Tab, It))
        end
    end).

seek_lower_bound_test_() ->
    with_table(fun (Tab) ->
        fun () ->
            ok = btree_lru:write(Tab, 10, ten),
            ok = btree_lru:write(Tab, 20, twenty),
            ok = btree_lru:write(Tab, 30, thirty),
            %% lower_bound(15) lands on the next key >= 15.
            ?assertMatch({{20, twenty}, _}, btree_lru:seek(Tab, 15)),
            %% seek past the end is an error.
            ?assertEqual({error, invalid}, btree_lru:seek(Tab, 99))
        end
    end).

%% =====================================================================
%% Sizes and limits
%% =====================================================================

get_size_test_() ->
    with_table(fun (Tab) ->
        fun () ->
            ?assertEqual(0, btree_lru:get_size(Tab)),
            ok = btree_lru:write(Tab, a, 1),
            ?assertEqual(1, btree_lru:get_size(Tab)),
            ok = btree_lru:write(Tab, b, 2),
            ?assertEqual(2, btree_lru:get_size(Tab)),
            ok = btree_lru:write(Tab, a, 11),    %% overwrite
            ?assertEqual(2, btree_lru:get_size(Tab)),
            ok = btree_lru:remove(Tab, a),
            ?assertEqual(1, btree_lru:get_size(Tab))
        end
    end).

max_size_test_() ->
    with_table(fun (Tab) ->
        fun () ->
            ?assertEqual(1024 * 1024, btree_lru:get_max_size(Tab)),
            ?assertEqual(ok, btree_lru:set_max_size(Tab, 42)),
            ?assertEqual(42, btree_lru:get_max_size(Tab))
        end
    end).

%% =====================================================================
%% Eviction
%% =====================================================================

eviction_test_() ->
    %% write/3 uses size = 1 per entry, so max_size doubles as a count.
    with_table(3, fun (Tab) ->
        fun () ->
            ok = btree_lru:write(Tab, a, 1),
            ok = btree_lru:write(Tab, b, 2),
            ok = btree_lru:write(Tab, c, 3),
            ok = btree_lru:write(Tab, d, 4),    %% evicts a
            ?assertEqual({error, invalid}, btree_lru:read(Tab, a)),
            ?assertEqual({ok, {b, 2}}, btree_lru:read(Tab, b)),
            ?assertEqual({ok, {c, 3}}, btree_lru:read(Tab, c)),
            ?assertEqual({ok, {d, 4}}, btree_lru:read(Tab, d)),
            ?assertEqual(3, btree_lru:get_size(Tab))
        end
    end).

%% Regression: check_size used to evict at most one entry per write.
%% Inserting many entries with a tight limit must settle to max_size.
eviction_drains_to_limit_test_() ->
    with_table(3, fun (Tab) ->
        fun () ->
            [ok = btree_lru:write(Tab, K, K) || K <- lists:seq(1, 10)],
            ?assertEqual(3, btree_lru:get_size(Tab)),
            %% The three most-recent writes survive.
            ?assertEqual({ok, {10, 10}}, btree_lru:read(Tab, 10)),
            ?assertEqual({ok, {9, 9}},   btree_lru:read(Tab, 9)),
            ?assertEqual({ok, {8, 8}},   btree_lru:read(Tab, 8)),
            ?assertEqual({error, invalid}, btree_lru:read(Tab, 7))
        end
    end).

eviction_sends_lru_old_test_() ->
    with_table(2, fun (Tab) ->
        fun () ->
            ok = btree_lru:register_pid(Tab, self()),
            ok = btree_lru:write(Tab, a, 1),
            ok = btree_lru:write(Tab, b, 2),
            ok = btree_lru:write(Tab, c, 3),    %% evicts a
            receive
                {lru_old, a, 1} -> ok
            after 1000 ->
                erlang:error(timeout_waiting_for_lru_old)
            end
        end
    end).

%% =====================================================================
%% Pid registration
%% =====================================================================

register_pid_test_() ->
    with_table(fun (Tab) ->
        fun () ->
            Self = self(),
            ?assertEqual({error, invalid}, btree_lru:get_registered_pid(Tab)),
            ?assertEqual(ok, btree_lru:register_pid(Tab, Self)),
            ?assertEqual(Self, btree_lru:get_registered_pid(Tab)),
            ?assertEqual(ok, btree_lru:unregister_pid(Tab)),
            ?assertEqual({error, invalid}, btree_lru:get_registered_pid(Tab))
        end
    end).

%% =====================================================================
%% Boxed keys / values (tuples, binaries, bignums)
%% =====================================================================
%%
%% Immediate terms (small ints, atoms) hide use-after-free bugs because
%% the term word *is* the value. Boxed terms point into the per-entry
%% env, so they exercise the env lifetime handling.

boxed_key(N) -> {key, N, <<"payload-", (integer_to_binary(N))/binary>>}.
boxed_val(N) -> [N, {v, N * 1000000000000000000000}, <<N:64>>].

%% Regression: overwrite freed the env that the tree's own copy of the
%% key pointed into, leaving a dangling key in the btree.
boxed_overwrite_test_() ->
    with_table(fun (Tab) ->
        fun () ->
            Keys = [boxed_key(N) || N <- lists:seq(1, 200)],
            [ok = btree_lru:write(Tab, K, boxed_val(I))
             || I <- lists:seq(1, 5), K <- Keys],
            erlang:garbage_collect(),
            [?assertEqual({ok, {K, boxed_val(5)}}, btree_lru:read(Tab, K))
             || K <- Keys],
            ?assertEqual(200, btree_lru:get_size(Tab)),
            ?assertEqual({boxed_key(1), boxed_val(5)}, btree_lru:first(Tab))
        end
    end).

%% Regression: eviction freed the env before erasing the key from the tree.
boxed_eviction_test_() ->
    with_table(10, fun (Tab) ->
        fun () ->
            ok = btree_lru:register_pid(Tab, self()),
            [ok = btree_lru:write(Tab, boxed_key(N), boxed_val(N))
             || N <- lists:seq(1, 100)],
            ?assertEqual(10, btree_lru:get_size(Tab)),
            [?assertEqual({ok, {boxed_key(N), boxed_val(N)}},
                          btree_lru:read(Tab, boxed_key(N)))
             || N <- lists:seq(91, 100)],
            ?assertEqual({error, invalid}, btree_lru:read(Tab, boxed_key(90))),
            Evicted = [receive {lru_old, K, V} -> {K, V}
                       after 1000 -> erlang:error(timeout) end
                       || _ <- lists:seq(1, 90)],
            ?assertEqual([{boxed_key(N), boxed_val(N)} || N <- lists:seq(1, 90)],
                         Evicted)
        end
    end).

%% Regression: seek/iterate_next returned terms that lived in the entry's
%% env instead of copying them to the caller.
boxed_seek_iterate_test_() ->
    with_table(fun (Tab) ->
        fun () ->
            [ok = btree_lru:write(Tab, boxed_key(N), boxed_val(N))
             || N <- lists:seq(1, 3)],
            {KV1, It} = btree_lru:seek(Tab, boxed_key(1)),
            {ok, KV2} = btree_lru:iterate_next(Tab, It),
            %% Overwrite (frees the old envs), then check returned terms.
            [ok = btree_lru:write(Tab, boxed_key(N), x) || N <- lists:seq(1, 3)],
            erlang:garbage_collect(),
            ?assertEqual({boxed_key(1), boxed_val(1)}, KV1),
            ?assertEqual({boxed_key(2), boxed_val(2)}, KV2)
        end
    end).

%% =====================================================================
%% Iterator stability under modification
%% =====================================================================
%%
%% The iterator used to hold a raw btree iterator, which any write,
%% eviction or remove could invalidate (use-after-free). It now resumes
%% from the last key returned, so these must all behave.

iterate_across_writes_test_() ->
    with_table(fun (Tab) ->
        fun () ->
            [ok = btree_lru:write(Tab, K, K) || K <- lists:seq(10, 50, 10)],
            {{10, 10}, It} = btree_lru:seek(Tab, 10),
            %% Enough inserts to split/rebalance btree nodes.
            [ok = btree_lru:write(Tab, 1000 + K, K) || K <- lists:seq(1, 2000)],
            ok = btree_lru:write(Tab, 15, fifteen),   %% new key after position
            ok = btree_lru:write(Tab, 20, twenty),    %% overwrite next key
            ?assertEqual({ok, {15, fifteen}}, btree_lru:iterate_next(Tab, It)),
            ?assertEqual({ok, {20, twenty}}, btree_lru:iterate_next(Tab, It))
        end
    end).

iterate_after_current_key_removed_test_() ->
    with_table(fun (Tab) ->
        fun () ->
            [ok = btree_lru:write(Tab, K, K) || K <- lists:seq(1, 5)],
            {{2, 2}, It} = btree_lru:seek(Tab, 2),
            ok = btree_lru:remove(Tab, 2),
            ok = btree_lru:remove(Tab, 3),
            ?assertEqual({ok, {4, 4}}, btree_lru:iterate_next(Tab, It)),
            ?assertEqual({ok, {5, 5}}, btree_lru:iterate_next(Tab, It)),
            ?assertEqual({error, invalid}, btree_lru:iterate_next(Tab, It)),
            %% Stays exhausted.
            ?assertEqual({error, invalid}, btree_lru:iterate_next(Tab, It))
        end
    end).

iterate_across_eviction_test_() ->
    with_table(5, fun (Tab) ->
        fun () ->
            [ok = btree_lru:write(Tab, boxed_key(N), N) || N <- lists:seq(1, 5)],
            {{_, 1}, It} = btree_lru:seek(Tab, boxed_key(1)),
            %% Evicts every entry that existed when the iterator was made.
            [ok = btree_lru:write(Tab, boxed_key(N), N) || N <- lists:seq(6, 10)],
            erlang:garbage_collect(),
            Rest = iterate_all(Tab, It),
            ?assertEqual([{boxed_key(N), N} || N <- lists:seq(6, 10)], Rest)
        end
    end).

iterate_all(Tab, It) ->
    case btree_lru:iterate_next(Tab, It) of
        {ok, KV} -> [KV | iterate_all(Tab, It)];
        {error, invalid} -> []
    end.

%% =====================================================================
%% Closed tables
%% =====================================================================
%%
%% Every call on a closed table used to touch freed memory, and a second
%% close/1 freed the table twice. Now they all raise badarg, like ETS.

closed_table_test() ->
    {ok, Tab} = btree_lru:create(100),
    ok = btree_lru:write(Tab, a, 1),
    {{a, 1}, It} = btree_lru:seek(Tab, a),
    ?assertEqual(ok, btree_lru:close(Tab)),
    ?assertError(badarg, btree_lru:close(Tab)),
    ?assertError(badarg, btree_lru:write(Tab, b, 2)),
    ?assertError(badarg, btree_lru:read(Tab, a)),
    ?assertError(badarg, btree_lru:remove(Tab, a)),
    ?assertError(badarg, btree_lru:next(Tab, a)),
    ?assertError(badarg, btree_lru:prev(Tab, a)),
    ?assertError(badarg, btree_lru:seek(Tab, a)),
    ?assertError(badarg, btree_lru:iterate_next(Tab, It)),
    ?assertError(badarg, btree_lru:oldest(Tab)),
    ?assertError(badarg, btree_lru:latest(Tab)),
    ?assertError(badarg, btree_lru:first(Tab)),
    ?assertError(badarg, btree_lru:last(Tab)),
    ?assertError(badarg, btree_lru:get_size(Tab)),
    ?assertError(badarg, btree_lru:get_max_size(Tab)),
    ?assertError(badarg, btree_lru:set_max_size(Tab, 10)),
    ?assertError(badarg, btree_lru:register_pid(Tab, self())),
    ?assertError(badarg, btree_lru:unregister_pid(Tab)),
    ?assertError(badarg, btree_lru:get_registered_pid(Tab)).

%% =====================================================================
%% set_max_size evicts immediately
%% =====================================================================

set_max_size_evicts_small_test_() ->
    with_table(fun (Tab) ->
        fun () ->
            [ok = btree_lru:write(Tab, K, K) || K <- lists:seq(1, 10)],
            ok = btree_lru:set_max_size(Tab, 4),
            ?assertEqual(4, btree_lru:get_size(Tab)),
            ?assertEqual({7, 7}, btree_lru:oldest(Tab)),
            ?assertEqual({10, 10}, btree_lru:latest(Tab))
        end
    end).

%% More than one eviction batch: goes through the dirty scheduler path.
set_max_size_evicts_large_test_() ->
    with_table(fun (Tab) ->
        fun () ->
            ok = btree_lru:register_pid(Tab, self()),
            N = 5000,
            [ok = btree_lru:write(Tab, boxed_key(K), K) || K <- lists:seq(1, N)],
            ok = btree_lru:set_max_size(Tab, 10),
            ?assertEqual(10, btree_lru:get_size(Tab)),
            ?assertEqual(10, btree_lru:get_max_size(Tab)),
            ?assertEqual({boxed_key(N - 9), N - 9}, btree_lru:oldest(Tab)),
            Evicted = [receive {lru_old, _, V} -> V
                       after 1000 -> erlang:error(timeout) end
                       || _ <- lists:seq(1, N - 10)],
            ?assertEqual(lists:seq(1, N - 10), Evicted),
            %% A following write evicts exactly one entry.
            ok = btree_lru:write(Tab, boxed_key(N + 1), N + 1),
            ?assertEqual(10, btree_lru:get_size(Tab)),
            ?assertEqual({boxed_key(N - 8), N - 8}, btree_lru:oldest(Tab))
        end
    end).

%% Overwrite reuses the entry's env; interleave with other entries and
%% GC to make sure stale terms are never handed out.
overwrite_reuses_env_test_() ->
    with_table(fun (Tab) ->
        fun () ->
            [begin
                 ok = btree_lru:write(Tab, boxed_key(K rem 7), boxed_val(K)),
                 erlang:garbage_collect()
             end || K <- lists:seq(1, 500)],
            ?assertEqual(7, btree_lru:get_size(Tab)),
            [?assertEqual({ok, {boxed_key(K rem 7), boxed_val(K)}},
                          btree_lru:read(Tab, boxed_key(K rem 7)))
             || K <- lists:seq(494, 500)]
        end
    end).

%% =====================================================================
%% Second-chance eviction
%% =====================================================================
%%
%% read/2 marks an entry as used. When a marked entry reaches the tail it
%% is moved to the head (and unmarked) instead of being evicted. Reads
%% never move entries themselves.

read_gives_second_chance_test_() ->
    with_table(3, fun (Tab) ->
        fun () ->
            ok = btree_lru:write(Tab, a, 1),
            ok = btree_lru:write(Tab, b, 2),
            ok = btree_lru:write(Tab, c, 3),
            {ok, {a, 1}} = btree_lru:read(Tab, a),
            %% The read did not move anything.
            ?assertEqual({a, 1}, btree_lru:oldest(Tab)),
            ok = btree_lru:write(Tab, d, 4),   %% a spared, b evicted
            ?assertEqual({error, invalid}, btree_lru:read(Tab, b)),
            ?assertEqual({ok, {a, 1}}, btree_lru:read(Tab, a)),
            ?assertEqual({c, 3}, btree_lru:oldest(Tab)),
            ?assertEqual(3, btree_lru:get_size(Tab))
        end
    end).

second_chance_is_one_shot_test_() ->
    with_table(3, fun (Tab) ->
        fun () ->
            [ok = btree_lru:write(Tab, K, K) || K <- [a, b, c]],
            {ok, _} = btree_lru:read(Tab, a),
            ok = btree_lru:write(Tab, d, d),   %% list: a d c  (b evicted)
            ok = btree_lru:write(Tab, e, e),   %% evicts c
            ok = btree_lru:write(Tab, f, f),   %% evicts d
            ok = btree_lru:write(Tab, g, g),   %% a not read again: evicted
            ?assertEqual({error, invalid}, btree_lru:read(Tab, a)),
            [?assertMatch({ok, _}, btree_lru:read(Tab, K)) || K <- [e, f, g]]
        end
    end).

%% Only read/2 counts as use; scans and LRU walks must not protect entries.
non_read_access_does_not_protect_test_() ->
    with_table(3, fun (Tab) ->
        fun () ->
            [ok = btree_lru:write(Tab, K, K) || K <- [a, b, c]],
            _ = btree_lru:first(Tab),
            _ = btree_lru:last(Tab),
            _ = btree_lru:oldest(Tab),
            _ = btree_lru:latest(Tab),
            _ = btree_lru:next(Tab, b),
            _ = btree_lru:prev(Tab, b),
            {{a, a}, It} = btree_lru:seek(Tab, a),
            {ok, _} = btree_lru:iterate_next(Tab, It),
            ok = btree_lru:write(Tab, d, d),
            ?assertEqual({error, invalid}, btree_lru:read(Tab, a))
        end
    end).

%% Every entry read: one pass spares them all (bounded), then evicts.
all_entries_read_test_() ->
    with_table(100, fun (Tab) ->
        fun () ->
            [ok = btree_lru:write(Tab, K, K) || K <- lists:seq(1, 100)],
            [{ok, _} = btree_lru:read(Tab, K) || K <- lists:seq(1, 100)],
            [ok = btree_lru:write(Tab, K, K) || K <- lists:seq(101, 300)],
            ?assertEqual(100, btree_lru:get_size(Tab)),
            [?assertMatch({ok, _}, btree_lru:read(Tab, K))
             || K <- lists:seq(201, 300)]
        end
    end).

%% Evicted/removed nodes are recycled for new inserts; values must never
%% leak from a previous occupant.
spare_reuse_test_() ->
    with_table(5, fun (Tab) ->
        fun () ->
            ok = btree_lru:register_pid(Tab, self()),
            [begin
                 ok = btree_lru:write(Tab, boxed_key(N), boxed_val(N)),
                 N rem 3 =:= 0 andalso btree_lru:remove(Tab, boxed_key(N - 1)),
                 erlang:garbage_collect()
             end || N <- lists:seq(1, 300)],
            [?assertEqual({ok, {K, V}}, btree_lru:read(Tab, K))
             || N <- lists:seq(296, 300),
                K <- [boxed_key(N)], V <- [boxed_val(N)],
                btree_lru:read(Tab, K) =/= {error, invalid}],
            flush_lru_old()
        end
    end).

flush_lru_old() ->
    receive
        {lru_old, K, V} ->
            {key, N, _} = K,
            ?assertEqual(boxed_val(N), V),
            flush_lru_old()
    after 0 ->
        ok
    end.

%% =====================================================================
%% Concurrency: readers, writers, iterators and shrinks at the same time
%% =====================================================================
%%
%% Exercises the non-blocking lock paths (spin, then yield and retry via
%% enif_schedule_nif). Every read must see a consistent {K, V} pair.

concurrent_stress_test_() ->
    {timeout, 120,
     fun () ->
             {ok, Tab} = btree_lru:create(5000),
             Keys = 2000,
             Self = self(),
             Worker =
                 fun (Seed) ->
                         rand:seed(exsss, {Seed, Seed, Seed}),
                         stress_loop(Tab, Keys, 20000),
                         Self ! {done, self()}
                 end,
             Iterator =
                 fun () ->
                         [stress_iterate(Tab) || _ <- lists:seq(1, 50)],
                         Self ! {done, self()}
                 end,
             Shrinker =
                 fun () ->
                         [begin
                              ok = btree_lru:set_max_size(Tab, 10),
                              ok = btree_lru:set_max_size(Tab, 5000)
                          end || _ <- lists:seq(1, 20)],
                         Self ! {done, self()}
                 end,
             Pids = [spawn_link(fun () -> Worker(S) end) || S <- lists:seq(1, 8)]
                 ++ [spawn_link(Iterator), spawn_link(Shrinker)],
             [receive {done, P} -> ok end || P <- Pids],
             ?assert(btree_lru:get_size(Tab) =< 5000),
             ok = btree_lru:close(Tab)
     end}.

stress_loop(_Tab, _Keys, 0) ->
    ok;
stress_loop(Tab, Keys, N) ->
    K = rand:uniform(Keys),
    case rand:uniform(10) of
        1 -> ok = btree_lru:write(Tab, {k, K}, {v, K, <<K:64>>});
        2 -> ok = btree_lru:remove(Tab, {k, K});
        _ ->
            case btree_lru:read(Tab, {k, K}) of
                {ok, {{k, K}, {v, K, <<K:64>>}}} -> ok;
                {error, invalid} -> ok
            end
    end,
    stress_loop(Tab, Keys, N - 1).

stress_iterate(Tab) ->
    case btree_lru:seek(Tab, {k, 0}) of
        {error, invalid} -> ok;
        {{{k, K}, {v, K, _}}, It} -> stress_iterate(Tab, It, K)
    end.

stress_iterate(Tab, It, Prev) ->
    case btree_lru:iterate_next(Tab, It) of
        {ok, {{k, K}, {v, K, _}}} ->
            ?assert(K > Prev),   %% strictly increasing key order
            stress_iterate(Tab, It, K);
        {error, invalid} ->
            ok
    end.

%% =====================================================================
%% Shared arenas and compaction
%% =====================================================================
%%
%% Entries share envs ("arenas", 64 entries each). Removing/overwriting
%% leaves dead copies; mostly-dead arenas are compacted by re-copying the
%% live entries. Every surviving entry must stay intact throughout.

arena_compaction_test_() ->
    {timeout, 60,
     with_table(1000000, fun (Tab) ->
        fun () ->
            N = 5000,
            Model0 = maps:from_list([{boxed_key(K), boxed_val(K)}
                                     || K <- lists:seq(1, N)]),
            [ok = btree_lru:write(Tab, K, V) || {K, V} <- maps:to_list(Model0)],
            %% Kill 3 of every 4 entries: every arena drops below half live.
            Model1 = lists:foldl(
                       fun (K, M) ->
                               ok = btree_lru:remove(Tab, boxed_key(K)),
                               maps:remove(boxed_key(K), M)
                       end, Model0,
                       [K || K <- lists:seq(1, N), K rem 4 =/= 0]),
            %% Writes trigger compaction (one arena per write).
            Model2 = lists:foldl(
                       fun (K, M) ->
                               Key = boxed_key(K),
                               Val = {overwritten, K, <<K:128>>},
                               ok = btree_lru:write(Tab, Key, Val),
                               M#{Key => Val}
                       end, Model1,
                       [K || K <- lists:seq(1, N), K rem 8 =:= 0]),
            erlang:garbage_collect(),
            check_model(Tab, Model2),
            %% Fresh inserts after compaction, then check again.
            Model3 = lists:foldl(
                       fun (K, M) ->
                               ok = btree_lru:write(Tab, boxed_key(K), boxed_val(K)),
                               M#{boxed_key(K) => boxed_val(K)}
                       end, Model2, lists:seq(N + 1, N + 2000)),
            check_model(Tab, Model3)
        end
    end)}.

check_model(Tab, Model) ->
    ?assertEqual(maps:size(Model), btree_lru:get_size(Tab)),
    [?assertEqual({ok, {K, V}}, btree_lru:read(Tab, K))
     || {K, V} <- maps:to_list(Model)],
    %% Key-order traversal sees exactly the model, in order.
    Sorted = lists:sort(maps:to_list(Model)),
    [{FirstK, _} | _] = Sorted,
    {First, It} = btree_lru:seek(Tab, FirstK),
    ?assertEqual(Sorted, [First | iterate_all(Tab, It)]).

%% Eviction through shared arenas: messages and survivors stay correct
%% while arenas empty out and get freed or compacted.
arena_eviction_test_() ->
    with_table(100, fun (Tab) ->
        fun () ->
            ok = btree_lru:register_pid(Tab, self()),
            [begin
                 ok = btree_lru:write(Tab, boxed_key(K), boxed_val(K)),
                 %% Re-read some old entries so second chance mixes the
                 %% LRU order relative to arena order.
                 K rem 5 =:= 0 andalso btree_lru:read(Tab, boxed_key(K - 50))
             end || K <- lists:seq(1, 3000)],
            ?assertEqual(100, btree_lru:get_size(Tab)),
            Msgs = flush_lru_old_all([]),
            ?assertEqual(2900, length(Msgs)),
            [?assertEqual(boxed_val(N), V) || {{key, N, _}, V} <- Msgs],
            Survivors = [K || K <- lists:seq(1, 3000),
                              btree_lru:read(Tab, boxed_key(K)) =/= {error, invalid}],
            ?assertEqual(100, length(Survivors)),
            [?assertEqual({ok, {boxed_key(K), boxed_val(K)}},
                          btree_lru:read(Tab, boxed_key(K)))
             || K <- Survivors]
        end
    end).

flush_lru_old_all(Acc) ->
    receive
        {lru_old, K, V} -> flush_lru_old_all([{K, V} | Acc])
    after 0 ->
        lists:reverse(Acc)
    end.

%% =====================================================================
%% Hot code loading
%% =====================================================================

%% Upgrade btree_lru the way a release upgrade does: a copy of the gb_lru
%% application (ebin + priv) is put first in the code path and the module
%% is loaded from it. btree_lru:init/0 finds the NIF library through
%% code:priv_dir(gb_lru), so it opens the copy: a fresh library with zeroed
%% globals, on which the VM calls upgrade() instead of load(). Tables,
%% iterators and the registered pid created before the upgrade must keep
%% working, and new tables must work too. Then the original application is
%% made current again (a second upgrade) and everything is checked again.
%%
%% Without a working upgrade() the copied library never opens its resource
%% types, so the first call after the upgrade fails with badarg (or the VM
%% crashes on the invalid atoms).
hot_upgrade_test_() ->
    {timeout, 60, fun hot_upgrade/0}.

hot_upgrade() ->
    case {code:which(btree_lru), code:priv_dir(gb_lru)} of
        {OrigBeam, OrigPriv} when is_list(OrigBeam), is_list(OrigPriv) ->
            hot_upgrade(filename:absname(OrigBeam), OrigPriv);
        Other ->
            %% cover_compiled (no beam to reload from), or not running
            %% from a gb_lru application directory.
            ?debugFmt("skipping hot upgrade test: ~p", [Other])
    end.

hot_upgrade(OrigBeam, OrigPriv) ->
    [OrigLib | _] = nif_libs(OrigPriv),
    Tmp = make_temp_dir(),
    TmpEbin = filename:join([Tmp, "gb_lru", "ebin"]),
    TmpBeam = filename:join(TmpEbin, "btree_lru.beam"),
    TmpLib = filename:join([Tmp, "gb_lru", "priv", filename:basename(OrigLib)]),
    ok = filelib:ensure_dir(TmpBeam),
    ok = filelib:ensure_dir(TmpLib),
    {ok, _} = file:copy(OrigBeam, TmpBeam),
    {ok, _} = file:copy(OrigLib, TmpLib),

    %% State created by the original library.
    {ok, Tab} = btree_lru:create(2),
    ok = btree_lru:register_pid(Tab, self()),
    ok = btree_lru:write(Tab, k1, v1),
    ok = btree_lru:write(Tab, k2, v2),
    {{k1, v1}, It} = btree_lru:seek(Tab, k1),
    try
        %% Upgrade 1: original application -> copy in Tmp.
        true = code:add_patha(TmpEbin),
        ?assertEqual(filename:absname(filename:dirname(TmpLib)),
                     filename:absname(code:priv_dir(gb_lru))),
        upgrade_to(TmpBeam),
        ?assertEqual(TmpBeam, current_beam()),

        ?assertEqual({ok, {k1, v1}}, btree_lru:read(Tab, k1)),
        ?assertEqual({ok, {k2, v2}}, btree_lru:iterate_next(Tab, It)),
        ?assertEqual({error, invalid}, btree_lru:iterate_next(Tab, It)),
        ?assertEqual(self(), btree_lru:get_registered_pid(Tab)),
        ?assertEqual(2, btree_lru:get_size(Tab)),
        %% k1 was read (second chance), so writing k3 evicts k2.
        ok = btree_lru:write(Tab, k3, v3),
        ?assertEqual({lru_old, k2, v2}, receive_lru_old()),
        ?assertEqual({error, invalid}, btree_lru:read(Tab, k2)),

        {ok, Tab2} = btree_lru:create(10),
        ok = btree_lru:write(Tab2, a, 1),
        ?assertEqual({ok, {a, 1}}, btree_lru:read(Tab2, a)),

        %% Upgrade 2: back to the original application.
        true = code:del_path(TmpEbin),
        ?assertEqual(filename:absname(OrigPriv),
                     filename:absname(code:priv_dir(gb_lru))),
        upgrade_to(OrigBeam),
        ?assertEqual(OrigBeam, current_beam()),

        ?assertEqual({ok, {k3, v3}}, btree_lru:read(Tab, k3)),
        ?assertEqual({ok, {a, 1}}, btree_lru:read(Tab2, a)),
        ok = btree_lru:write(Tab2, b, 2),
        ?assertEqual({ok, {b, 2}}, btree_lru:read(Tab2, b)),

        ?assertEqual(ok, btree_lru:close(Tab2)),
        ?assertError(badarg, btree_lru:close(Tab2)),
        ?assertEqual(ok, btree_lru:close(Tab)),
        ?assertError(badarg, btree_lru:read(Tab, k1))
    after
        %% Make sure the original application is current again even if an
        %% assertion failed half way.
        code:del_path(TmpEbin),
        current_beam() =:= OrigBeam orelse upgrade_to(OrigBeam),
        flush_lru_old_all([]),
        _ = file:del_dir_r(Tmp)
    end.

%% Load Beam as the new current version of btree_lru. Its on_load runs
%% load_nif, which calls the library's upgrade(). The previous version
%% becomes old code and is purged, which lets the VM unload its library.
upgrade_to(Beam) ->
    ?assert(code:soft_purge(btree_lru)),
    ?assertEqual({module, btree_lru},
                 code:load_abs(filename:rootname(Beam, ".beam"))),
    ?assert(code:soft_purge(btree_lru)).

current_beam() ->
    filename:absname(code:which(btree_lru)).

%% The NIF library file in a priv directory.
nif_libs(Priv) ->
    case filelib:wildcard("btreelru_nif.{so,dylib}", Priv) of
        [] -> error({nif_library_not_found, Priv});
        Libs -> [filename:join(Priv, L) || L <- Libs]
    end.

make_temp_dir() ->
    Base = case os:getenv("TMPDIR") of
               false -> "/tmp";
               "" -> "/tmp";
               T -> T
           end,
    Dir = filename:join(Base, "btree_lru_upgrade_" ++
                            integer_to_list(erlang:unique_integer([positive]))),
    ok = file:make_dir(Dir),
    Dir.

receive_lru_old() ->
    receive
        {lru_old, _, _} = Msg -> Msg
    after 1000 ->
        timeout
    end.
