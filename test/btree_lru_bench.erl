-module(btree_lru_bench).

%% Benchmarks for btree_lru, with ETS as a reference point.
%%
%% Run with:
%%   rebar3 as test shell
%%   1> btree_lru_bench:run().
%%   2> btree_lru_bench:run(#{n => 1000000, rounds => 3}).
%%   3> btree_lru_bench:run(#{scenarios => [overwrite_boxed, shrink]}).
%%
%% Options (all optional):
%%   n         - entries per scenario                  (default 200000)
%%   rounds    - repetitions; the best time is reported (default 5)
%%   procs     - worker processes for concurrent_*     (default schedulers)
%%   impls     - [btree_lru, ets_set, ets_ordered]
%%   scenarios - subset of scenarios()
%%
%% Comparing against an older build: old_safe_scenarios() leaves out
%% overwrite_boxed, which hits a use-after-free in builds before the
%% env-lifetime fixes and can crash the VM.
%%
%% Each row is: scenario, implementation, ns per operation, Mops/s.
%% Every scenario except shrink returns rows {Scenario, Impl, Ops, Us}, so the
%% raw numbers are also available from the return value.

-export([run/0, run/1, scenarios/0, old_safe_scenarios/0]).

%% Read latency histogram (shrink scenario): bucket I counts latencies in
%% [2^(I-1), 2^I) ns, kept in shared `counters` so sampling allocates nothing.
-define(LAT_BUCKETS, 40).

scenarios() ->
    [memory,
     write_int, write_boxed,
     read_int, read_boxed, read_miss,
     overwrite_int, overwrite_boxed,
     evict, evict_notify, hit_ratio,
     iterate,
     concurrent_read, concurrent_mixed,
     shrink].

old_safe_scenarios() ->
    scenarios() -- [overwrite_boxed].

defaults() ->
    #{n => 200000,
      rounds => 5,
      procs => erlang:system_info(schedulers_online),
      impls => [btree_lru, ets_set, ets_ordered],
      scenarios => scenarios()}.

run() ->
    run(#{}).

run(Opts0) when is_map(Opts0) ->
    Opts = maps:merge(defaults(), Opts0),
    #{n := N, rounds := R, procs := P} = Opts,
    io:format("~nbtree_lru benchmark: n=~b, best of ~b rounds, procs=~b, OTP ~s~n~n",
              [N, R, P, erlang:system_info(otp_release)]),
    io:format("  ~-18s ~-12s ~12s ~12s~n", ["scenario", "impl", "ns/op", "Mops/s"]),
    io:format("  ~s~n", [lists:duplicate(57, $-)]),
    lists:flatmap(
      fun (S) ->
              Rows = scenario(S, Opts),
              lists:foreach(fun print_row/1, Rows),
              Rows
      end, maps:get(scenarios, Opts)).

%% =====================================================================
%% Scenarios
%% =====================================================================

%% Resident memory per entry after inserting n entries, measured as the OS
%% process RSS delta (btree_lru allocates outside the Erlang allocators, so
%% erlang:memory/0 would not see it). Runs first so the VM is fresh;
%% treat it as an estimate.
scenario(memory, #{n := N, impls := Impls}) ->
    KVs = kvs(int, N),
    [begin
         erlang:garbage_collect(),
         Before = rss_bytes(),
         Tab = filled(I, N * 2, KVs),
         After = rss_bytes(),
         delete(Tab),
         {memory, I, info,
          [{io_lib:format("~b entries, bytes/entry (RSS)", [N]),
            integer_to_list((After - Before) div N)}]}
     end || I <- Impls];

%% Fresh inserts, random order, no eviction.
scenario(write_int, O)   -> write_scn(write_int, int, O);
scenario(write_boxed, O) -> write_scn(write_boxed, boxed, O);

%% Lookups of keys that exist, random order.
scenario(read_int, O)    -> read_scn(read_int, int, O);
scenario(read_boxed, O)  -> read_scn(read_boxed, boxed, O);

%% Lookups of keys that do not exist.
scenario(read_miss, #{n := N, rounds := R, impls := Impls}) ->
    KVs = kvs(int, N),
    Misses = shuffle(lists:seq(N + 1, 2 * N)),
    [{read_miss, I, N,
      best(R, fun () -> filled(I, N * 2, KVs) end,
           fun (Tab) -> read_all(Tab, Misses) end,
           fun delete/1)}
     || I <- Impls];

%% Writing to keys that already exist (env reuse path).
scenario(overwrite_int, O)   -> overwrite_scn(overwrite_int, int, O);
scenario(overwrite_boxed, O) -> overwrite_scn(overwrite_boxed, boxed, O);

%% Steady-state eviction: table holds n/4, every write past that evicts one.
scenario(evict, O) ->
    evict_scn(evict, false, O);
%% Same, with a registered pid receiving {lru_old, K, V} for every eviction.
scenario(evict_notify, O) ->
    evict_scn(evict_notify, true, O);

%% Cache-aside workload on a table holding n/4 entries: half the ops read
%% a key from a hot set (half the table's size), writing it back on a miss;
%% the other half insert a never-seen-before key. Reports the hot-set hit
%% rate (what second-chance eviction improves) and the time per op.
scenario(hit_ratio, #{n := N, rounds := R}) ->
    Cap = max(4, N div 4),
    Hot = max(1, Cap div 2),
    Plan = hit_plan(N, Hot),
    Tab0 = new(btree_lru, Cap),
    {Hits, HotReads} = cache_aside(Tab0, Plan, 0, 0),
    delete(Tab0),
    Us = best(R, fun () -> new(btree_lru, Cap) end,
              fun (Tab) -> cache_aside(Tab, Plan, 0, 0) end,
              fun delete/1),
    [{hit_ratio, btree_lru, N, Us},
     {hit_ratio, btree_lru, info,
      [{io_lib:format("hot-set hit rate (cap ~b, hot ~b)", [Cap, Hot]),
        io_lib:format("~.1f%", [100 * Hits / max(1, HotReads)])}]}];

%% Full in-order traversal: seek + iterate_next vs ets:first/next + lookup.
scenario(iterate, #{n := N, rounds := R, impls := Impls}) ->
    KVs = kvs(int, N),
    [{iterate, I, N,
      best(R, fun () -> filled(I, N * 2, KVs) end,
           fun (Tab) -> N = iter_all(Tab) end,
           fun delete/1)}
     || I <- Impls, I =/= ets_set];

%% Parallel readers on a shared table.
scenario(concurrent_read, O) ->
    concurrent_scn(concurrent_read, 0, O);
%% Parallel workers, 90% reads / 10% overwrites.
scenario(concurrent_mixed, O) ->
    concurrent_scn(concurrent_mixed, 10, O);

%% Shrinking a large table: duration of set_max_size, of the next write,
%% and the worst read latency seen by concurrent readers meanwhile.
scenario(shrink, O) ->
    shrink_scn(O).

write_scn(Name, Type, #{n := N, rounds := R, impls := Impls}) ->
    KVs = shuffle(kvs(Type, N)),
    [{Name, I, N,
      best(R, fun () -> new(I, N * 2) end,
           fun (Tab) -> write_all(Tab, KVs) end,
           fun delete/1)}
     || I <- Impls].

read_scn(Name, Type, #{n := N, rounds := R, impls := Impls}) ->
    KVs = kvs(Type, N),
    Keys = shuffle([K || {K, _} <- KVs]),
    [{Name, I, N,
      best(R, fun () -> filled(I, N * 2, KVs) end,
           fun (Tab) -> read_all(Tab, Keys) end,
           fun delete/1)}
     || I <- Impls].

overwrite_scn(Name, Type, #{n := N, rounds := R, impls := Impls}) ->
    KVs = kvs(Type, N),
    NewKVs = shuffle([{K, val(I + 1)} || {I, {K, _}} <- enumerate(KVs)]),
    [{Name, I, N,
      best(R, fun () -> filled(I, N * 2, KVs) end,
           fun (Tab) -> write_all(Tab, NewKVs) end,
           fun delete/1)}
     || I <- Impls].

evict_scn(Name, Notify, #{n := N, rounds := R}) ->
    Cap = max(1, N div 4),
    Prefill = kvs(int, Cap),
    KVs = [{key(int, I), val(I)} || I <- lists:seq(Cap + 1, Cap + N)],
    Setup = fun () ->
                    Tab = {lru, T} = filled(btree_lru, Cap, Prefill),
                    Sink = case Notify of
                               true ->
                                   Pid = spawn(fun sink/0),
                                   ok = btree_lru:register_pid(T, Pid),
                                   Pid;
                               false ->
                                   undefined
                           end,
                    {Tab, Sink}
            end,
    Teardown = fun ({Tab, Sink}) ->
                       delete(Tab),
                       is_pid(Sink) andalso exit(Sink, kill),
                       ok
               end,
    [{Name, btree_lru, N,
      best(R, Setup, fun ({Tab, _}) -> write_all(Tab, KVs) end, Teardown)}].

concurrent_scn(Name, WritePct, #{n := N, rounds := R, procs := P, impls := Impls}) ->
    OpsPerProc = max(1, (2 * N) div P),
    KVs = kvs(int, N),
    Plans = [plan(Seed, OpsPerProc, N, WritePct) || Seed <- lists:seq(1, P)],
    Setup = fun (Impl) ->
                    fun () ->
                            Tab = filled(Impl, N * 2, KVs),
                            Parent = self(),
                            Pids = [spawn_link(
                                      fun () ->
                                              receive go -> ok end,
                                              run_plan(Tab, Plan),
                                              Parent ! {done, self()}
                                      end) || Plan <- Plans],
                            {Tab, Pids}
                    end
            end,
    Body = fun ({_Tab, Pids}) ->
                   [Pid ! go || Pid <- Pids],
                   [receive {done, Pid} -> ok end || Pid <- Pids],
                   ok
           end,
    [{Name, I, OpsPerProc * P,
      best(R, Setup(I), Body, fun ({Tab, _}) -> delete(Tab) end)}
     || I <- Impls].

shrink_scn(#{n := N, procs := P}) ->
    Tab = {lru, T} = filled(btree_lru, N * 2, kvs(int, N)),
    Hist = counters:new(?LAT_BUCKETS, [write_concurrency]),
    Readers = [spawn_reader(T, N, Hist) || _ <- lists:seq(1, max(1, P - 1))],
    timer:sleep(100),
    %% Baseline: the same readers with no shrink running, to show the
    %% latency spikes the machine/VM produce on their own.
    hist_reset(Hist),
    timer:sleep(250),
    Base = hist_snapshot(Hist),
    hist_reset(Hist),
    {ShrinkUs, ok} = timer:tc(fun () -> btree_lru:set_max_size(T, 10) end),
    During = hist_snapshot(Hist),
    {WriteUs, ok} = timer:tc(fun () -> btree_lru:write(T, N + 1, x) end),
    [stop_reader(Pid) || Pid <- Readers],
    Size = btree_lru:get_size(T),
    delete(Tab),
    Label = fun (What) ->
                    io_lib:format("read latency ~s, ~b readers (p50/p99/p99.9/max)",
                                  [What, length(Readers)])
            end,
    [{shrink, btree_lru, info,
      [{io_lib:format("set_max_size ~b -> 10", [N]), us(ShrinkUs)},
       {"next write", us(WriteUs)},
       {Label("without shrink"), hist_format(Base)},
       {Label("during shrink "), hist_format(During)},
       {"size afterwards", integer_to_list(Size)}]}].

%% =====================================================================
%% Table abstraction
%% =====================================================================

new(btree_lru, Max) ->
    {ok, T} = btree_lru:create(Max),
    {lru, T};
new(ets_set, _) ->
    {ets, ets:new(bench, [set, public | ets_opts()])};
new(ets_ordered, _) ->
    {ets, ets:new(bench, [ordered_set, public | ets_opts()])}.

ets_opts() ->
    [{read_concurrency, true}, {write_concurrency, true}].

filled(Impl, Max, KVs) ->
    Tab = new(Impl, Max),
    write_all(Tab, KVs),
    Tab.

delete({lru, T}) -> ok = btree_lru:close(T);
delete({ets, T}) -> true = ets:delete(T), ok.

t_write({lru, T}, K, V) -> ok = btree_lru:write(T, K, V);
t_write({ets, T}, K, V) -> true = ets:insert(T, {K, V}).

t_read({lru, T}, K) -> btree_lru:read(T, K);
t_read({ets, T}, K) -> ets:lookup(T, K).

write_all(Tab, [{K, V} | Rest]) ->
    t_write(Tab, K, V),
    write_all(Tab, Rest);
write_all(_Tab, []) ->
    ok.

read_all(Tab, [K | Rest]) ->
    _ = t_read(Tab, K),
    read_all(Tab, Rest);
read_all(_Tab, []) ->
    ok.

iter_all({lru, T}) ->
    {_FirstKV, It} = btree_lru:seek(T, key(int, 1)),
    iter_lru(T, It, 1);
iter_all({ets, T}) ->
    iter_ets(T, ets:first(T), 0).

iter_lru(T, It, Count) ->
    case btree_lru:iterate_next(T, It) of
        {ok, _KV} -> iter_lru(T, It, Count + 1);
        {error, invalid} -> Count
    end.

iter_ets(_T, '$end_of_table', Count) ->
    Count;
iter_ets(T, K, Count) ->
    _ = ets:lookup(T, K),
    iter_ets(T, ets:next(T, K), Count + 1).

run_plan(Tab, [{r, K} | Rest]) ->
    _ = t_read(Tab, K),
    run_plan(Tab, Rest);
run_plan(Tab, [{w, K} | Rest]) ->
    t_write(Tab, K, K),
    run_plan(Tab, Rest);
run_plan(_Tab, []) ->
    ok.

cache_aside(Tab, [{hot, K} | Rest], Hits, Reads) ->
    case t_read(Tab, K) of
        {ok, _} ->
            cache_aside(Tab, Rest, Hits + 1, Reads + 1);
        _ ->
            t_write(Tab, K, K),
            cache_aside(Tab, Rest, Hits, Reads + 1)
    end;
cache_aside(Tab, [{cold, K} | Rest], Hits, Reads) ->
    t_write(Tab, K, K),
    cache_aside(Tab, Rest, Hits, Reads);
cache_aside(_Tab, [], Hits, Reads) ->
    {Hits, Reads}.

hit_plan(N, Hot) ->
    S0 = rand:seed_s(exsss, {1, 2, 3}),
    {Plan, _} =
        lists:foldl(
          fun (I, {Acc, S}) ->
                  {Coin, S1} = rand:uniform_s(2, S),
                  case Coin of
                      1 ->
                          {K, S2} = rand:uniform_s(Hot, S1),
                          {[{hot, K} | Acc], S2};
                      2 ->
                          {[{cold, 1000000000 + I} | Acc], S1}
                  end
          end, {[], S0}, lists:seq(1, N)),
    lists:reverse(Plan).

%% Pre-generated random operations, so rand cost is not timed.
plan(Seed, Ops, N, WritePct) ->
    S0 = rand:seed_s(exsss, {Seed, Seed * 7919, Seed * 104729}),
    {Plan, _} =
        lists:foldl(
          fun (_, {Acc, S}) ->
                  {K, S1} = rand:uniform_s(N, S),
                  {Pct, S2} = rand:uniform_s(100, S1),
                  Op = case Pct =< WritePct of
                           true -> {w, K};
                           false -> {r, K}
                       end,
                  {[Op | Acc], S2}
          end, {[], S0}, lists:seq(1, Ops)),
    Plan.

%% =====================================================================
%% Helpers
%% =====================================================================

key(int, I)   -> I;
key(boxed, I) -> {user, I, <<"session-", (integer_to_binary(I))/binary>>}.

val(I) -> {I, <<I:256>>}.

kvs(Type, N) ->
    [{key(Type, I), val(I)} || I <- lists:seq(1, N)].

enumerate(L) ->
    lists:zip(lists:seq(1, length(L)), L).

shuffle(L) ->
    [X || {_, X} <- lists:sort([{rand:uniform(), X} || X <- L])].

%% Best (minimum) wall time in microseconds over Rounds runs.
best(Rounds, Setup, Body, Teardown) ->
    lists:min(
      [begin
           State = Setup(),
           erlang:garbage_collect(),
           {Us, _} = timer:tc(fun () -> Body(State) end),
           Teardown(State),
           Us
       end || _ <- lists:seq(1, Rounds)]).

rss_bytes() ->
    Out = os:cmd("ps -o rss= -p " ++ os:getpid()),
    list_to_integer(string:trim(Out)) * 1024.

sink() ->
    receive _ -> sink() end.

spawn_reader(T, N, Hist) ->
    spawn_link(fun () -> reader_loop(T, N, Hist) end).

reader_loop(T, N, Hist) ->
    receive
        {stop, From} -> From ! {stopped, self()}
    after 0 ->
            K = rand:uniform(N),
            T0 = erlang:monotonic_time(nanosecond),
            _ = btree_lru:read(T, K),
            D = erlang:monotonic_time(nanosecond) - T0,
            counters:add(Hist, lat_bucket(D), 1),
            reader_loop(T, N, Hist)
    end.

lat_bucket(D) when D < 2 -> 1;
lat_bucket(D) -> min(?LAT_BUCKETS, 1 + trunc(math:log2(D))).

stop_reader(Pid) ->
    Pid ! {stop, self()},
    receive {stopped, Pid} -> ok end.

hist_reset(Hist) ->
    [counters:put(Hist, I, 0) || I <- lists:seq(1, ?LAT_BUCKETS)],
    ok.

hist_snapshot(Hist) ->
    [counters:get(Hist, I) || I <- lists:seq(1, ?LAT_BUCKETS)].

%% Percentiles as bucket upper bounds ("at most"), so they are accurate to
%% a factor of 2.
hist_format(Counts) ->
    Total = lists:sum(Counts),
    case Total of
        0 ->
            "no samples";
        _ ->
            Pcts = [hist_pct(Counts, Total, P) || P <- [0.50, 0.99, 0.999]],
            Max = length(Counts) - length(lists:takewhile(fun (C) -> C =:= 0 end,
                                                          lists:reverse(Counts))),
            io_lib:format("<=~s / <=~s / <=~s / <=~s  (~b reads)",
                          [fmt_ns(1 bsl B) || B <- Pcts ++ [Max]] ++ [Total])
    end.

hist_pct(Counts, Total, P) ->
    Need = P * Total,
    hist_pct(Counts, Need, 0, 1).

hist_pct([C | Rest], Need, Acc, I) ->
    case Acc + C >= Need of
        true -> I;
        false -> hist_pct(Rest, Need, Acc + C, I + 1)
    end;
hist_pct([], _Need, _Acc, I) ->
    I - 1.

fmt_ns(Ns) when Ns < 1000 -> io_lib:format("~bns", [Ns]);
fmt_ns(Ns) when Ns < 1000000 -> io_lib:format("~.1fus", [Ns / 1000]);
fmt_ns(Ns) -> io_lib:format("~.1fms", [Ns / 1000000]).

us(Us) when Us >= 10000 -> io_lib:format("~.1f ms", [Us / 1000]);
us(Us) -> io_lib:format("~b us", [Us]).

print_row({S, Impl, info, Items}) ->
    lists:foreach(
      fun ({Label, Value}) ->
              io:format("  ~-18s ~-12s ~s: ~s~n", [S, Impl, Label, Value])
      end, Items);
print_row({S, Impl, Ops, Us}) ->
    NsOp = Us * 1000 / Ops,
    Mops = case Us of
               0 -> 0.0;
               _ -> Ops / Us
           end,
    io:format("  ~-18s ~-12s ~12.1f ~12.2f~n", [S, Impl, NsOp, Mops]).
