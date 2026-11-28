# gb_lru

An LRU cache for Erlang, implemented as a NIF: a C++ B-tree (ordered by
Erlang term order) combined with an LRU list. One table can be shared by
any number of processes.

## Features

- **Bounded size with LRU eviction.** Writing past `max_size` evicts the
  least recently used entries.
- **Second-chance eviction.** `read/2` marks an entry as used; a marked
  entry that reaches the eviction end is moved back to the front once
  instead of being evicted. Reads never reorder anything themselves.
- **Ordered access.** `first/1`, `last/1`, `seek/2` and `iterate_next/2`
  walk keys in Erlang term order, like an `ordered_set`.
- **LRU-order access.** `oldest/1`, `latest/1`, `next/2` and `prev/2` walk
  the eviction order.
- **Eviction notifications.** A registered pid receives
  `{lru_old, Key, Value}` for every evicted entry.
- **Concurrent.** Reads run in parallel; NIFs never block a scheduler
  thread on the table lock (they yield and retry instead). Large
  evictions run on a dirty scheduler, in batches, letting readers in
  between.
- **Safe iterators.** Iterators stay valid across writes, removes and
  evictions.

## Usage

```erlang
{ok, Tab} = btree_lru:create(100000),          % max 100000 entries
ok = btree_lru:write(Tab, user42, #{name => <<"Ada">>}),
{ok, {user42, #{name := <<"Ada">>}}} = btree_lru:read(Tab, user42),
{error, invalid} = btree_lru:read(Tab, nobody),

ok = btree_lru:register_pid(Tab, self()),       % get {lru_old, K, V}
ok = btree_lru:set_max_size(Tab, 1000),         % evicts down immediately

{{K, V}, It} = btree_lru:seek(Tab, user0),      % first key >= user0
{ok, {K2, V2}} = btree_lru:iterate_next(Tab, It),

ok = btree_lru:close(Tab).
```

## API

| Function | Returns |
|---|---|
| `create(MaxSize)` | `{ok, Tab}` \| `{error, max_size}` |
| `close(Tab)` | `ok` |
| `write(Tab, Key, Value)`, `write(Tab, {Key, Value})` | `ok` |
| `read(Tab, Key)` | `{ok, {Key, Value}}` \| `{error, invalid}` |
| `remove(Tab, Key)` | `ok` (also when the key is missing) |
| `first(Tab)`, `last(Tab)` | `{Key, Value}` \| `{error, empty}` |
| `seek(Tab, Key)` | `{{Key, Value}, It}` for the first key >= `Key` \| `{error, invalid}` |
| `iterate_next(Tab, It)` | `{ok, {Key, Value}}` \| `{error, invalid}` at the end |
| `oldest(Tab)`, `latest(Tab)` | `{Key, Value}` \| `{error, invalid}` |
| `next(Tab, Key)` | next entry toward the oldest \| `{error, invalid}` |
| `prev(Tab, Key)` | next entry toward the latest \| `{error, invalid}` |
| `get_size(Tab)`, `get_max_size(Tab)` | integer |
| `set_max_size(Tab, MaxSize)` | `ok` \| `{error, max_size}` |
| `register_pid(Tab, Pid)`, `unregister_pid(Tab)` | `ok` |
| `get_registered_pid(Tab)` | `Pid` \| `{error, invalid}` |

Semantics worth knowing:

- **Size is counted in entries** (each entry counts 1).
- **What counts as use:** `write/3` (insert or overwrite) moves an entry to
  the front; `read/2` sets its second-chance mark. Iteration, `first`/`last`,
  `next`/`prev` and `oldest`/`latest` do not count as use, so scans don't
  keep entries alive.
- **Key equality is Erlang term order (`==`)**, as in an `ordered_set`:
  `1` and `1.0` are the same key.
- **Iterators** resume after the last key they returned, so they see
  entries written after the iterator was created and skip removed ones.
- **`set_max_size/2`** evicts down to the new limit before returning (on a
  dirty scheduler when more than 250 entries must go).
- **Closed tables:** every call on a closed table, including a second
  `close/1`, raises `badarg`.

## Performance

`test/btree_lru_bench.erl`, 200 000 entries, best of 5 rounds. Apple
Silicon (8 cores), macOS, OTP 29, 8 schedulers. Keys are integers
(`int`) or tuples with a binary (`boxed`); values are
`{I, <<I:256>>}`. Lower is better.

| ns/op | btree_lru | ets ordered_set | ets set |
|---|---:|---:|---:|
| write (int key) | 263 | 299 | 185 |
| write (boxed key) | 543 | 462 | 254 |
| read hit (int key) | 323 | 328 | 176 |
| read hit (boxed key) | 700 | 586 | 383 |
| read miss | 107 | 95 | 98 |
| overwrite (int key) | 444 | 299 | 150 |
| overwrite (boxed key) | 1101 | 474 | 320 |
| full in-order iteration, per entry | 200 | 223 | – |
| 8 processes, reads only (aggregate) | 78 | 78 | 42 |
| 8 processes, 90% reads / 10% writes (aggregate) | 224 | 83 | 62 |
| write at capacity (one eviction per write) | 385 | – | – |
| ... with `lru_old` notifications | 775 | – | – |

Memory (process RSS growth after inserting 200 000 entries, rough):

| | btree_lru | ets ordered_set | ets set |
|---|---:|---:|---:|
| bytes per entry | 227 | 162 | 146 |

Shrinking a 200 000-entry table to 10 entries while 7 processes read
from it: the shrink takes about 180 ms on a dirty scheduler; read latency
p99 stays at about 1 µs and p99.9 at about 130 µs.

ETS has no eviction, so it is a baseline, not a drop-in alternative.
Numbers vary between machines and runs; run the benchmark yourself:

```sh
rebar3 as test shell
```
```erlang
btree_lru_bench:run().
btree_lru_bench:run(#{n => 1000000, rounds => 3}).
btree_lru_bench:run(#{scenarios => [memory, shrink]}).
```

## How it works

- **Index:** a B-tree keyed by Erlang term. Each slot holds the stored
  `{Key, Value}` term and the second-chance bit, so a read touches only
  the B-tree and the term.
- **Storage:** entries are copied into shared environments of 64 entries
  ("arenas"). Overwritten and removed copies are reclaimed when an arena
  empties, or by compacting arenas that are more than half dead.
- **LRU list:** nodes allocated from chunks; eviction walks from the
  oldest end, applying second chance.
- **Locking:** a reader/writer lock with a per-thread reader slot, so
  readers do not contend with each other. NIFs on normal schedulers never
  block on it; they yield and retry.

## Building and testing

Requires a C++17 compiler and rebar3.

```sh
rebar3 compile
rebar3 eunit
```
