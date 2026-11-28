#include <string>
#include <iostream>
#include <vector>
#include "erl_nif.h"
#include "erlterm.h"
#include "lru.h"
#include "rwlock.h"


using namespace std;

namespace { /* anonymous namespace starts */

typedef struct _obj_resource {
  bool allocated;
  void *object;
  ShardedRWLock *lock;
} object_resource;

/* Iterator state. Instead of holding a raw btree iterator (which any
 * write, eviction or remove can invalidate), we keep a private copy of
 * the last key returned and resume with upper_bound() on each step. */
typedef struct _iterator_resource {
  ErlNifMutex *mutex;     /* serializes concurrent use of one iterator */
  ErlNifEnv *env;         /* owns the copy of `key`; NULL when exhausted */
  ERL_NIF_TERM key;
} iterator_resource;

ErlNifResourceFlags resource_flags = (ErlNifResourceFlags)(ERL_NIF_RT_CREATE | ERL_NIF_RT_TAKEOVER);

ErlNifResourceType* lruResource;
ErlNifResourceType* iteratorResource;

/* atoms */
ERL_NIF_TERM atom_ok;
ERL_NIF_TERM atom_key;
ERL_NIF_TERM atom_error;
ERL_NIF_TERM atom_invalid;
ERL_NIF_TERM atom_value;
ERL_NIF_TERM atom_max_size;
ERL_NIF_TERM atom_tab;
ERL_NIF_TERM atom_lru_old;
ERL_NIF_TERM atom_empty;

void lru_dtor(ErlNifEnv* env, void *lru);
void iterator_dtor(ErlNifEnv* env, void *it);
void destroy_table(LRUBtree<ErlTerm,ErlTerm> *lru);

/* Open the resource types and create the atoms. Called from load (first
 * load) and upgrade (hot code loading). On upgrade a newly built library
 * starts with all of these globals zeroed, so it must set them up again
 * and take over the resource types from the old library; otherwise
 * tables created before the upgrade are not recognized and every call
 * would use a NULL resource type and invalid atoms. */
int init_lib(ErlNifEnv* env, ErlNifResourceFlags flags) {
    lruResource = enif_open_resource_type(env,
		    NULL,
		    "lru",
		    lru_dtor,
		    flags,
		    NULL);

    iteratorResource = enif_open_resource_type(env,
		    NULL,
		    "iterator",
		    iterator_dtor,
		    flags,
		    NULL);

    if (lruResource == NULL || iteratorResource == NULL) {
	return -1;
    }

    atom_ok	  = enif_make_atom(env, "ok");
    atom_key	  = enif_make_atom(env, "key");
    atom_error	  = enif_make_atom(env, "error");
    atom_invalid  = enif_make_atom(env, "invalid");
    atom_value    = enif_make_atom(env, "value");
    atom_max_size = enif_make_atom(env, "max_size");
    atom_tab	  = enif_make_atom(env, "tab");
    atom_lru_old  = enif_make_atom(env, "lru_old");
    atom_empty    = enif_make_atom(env, "empty");

    return 0;
}

int load(ErlNifEnv* env, void** priv_data, ERL_NIF_TERM load_info) {
    return init_lib(env, ERL_NIF_RT_CREATE);
}

/* Hot code loading. RT_TAKEOVER makes existing tables and iterators use
 * this library's destructors (and lets the old library be unloaded);
 * RT_CREATE covers an old library that never opened a type. The resource
 * layouts (object_resource, iterator_resource, LRUBtree, Store, ...) must
 * stay compatible between versions that are upgraded in place. */
int upgrade(ErlNifEnv* env, void** priv_data, void** old_priv_data,
	    ERL_NIF_TERM load_info) {
    return init_lib(env, resource_flags);
}

void lru_dtor(ErlNifEnv* env, void* _lru_btree) {
    object_resource *lru_btree = (object_resource*) _lru_btree;
    if (lru_btree->allocated)
	destroy_table((LRUBtree<ErlTerm,ErlTerm>*) lru_btree->object);
    delete lru_btree->lock;
}

void iterator_dtor(ErlNifEnv* env, void* _lru_iterator) {
    iterator_resource *it = (iterator_resource*) _lru_iterator;
    if (it->env)
	enif_free_env(it->env);
    if (it->mutex)
	enif_mutex_destroy(it->mutex);
}

/* Each entry is stored as ONE term, the tuple {Key, Value}, copied into
 * the entry's env in a single enif_make_copy (like an ETS row). The node's
 * `key` is that tuple's first element (used for btree comparisons) and its
 * `data` is the whole tuple, so every read is a single copy with no
 * result tuple to build. */
inline ERL_NIF_TERM kv_key(ErlNifEnv *env, ERL_NIF_TERM kv) {
    int arity;
    const ERL_NIF_TERM *elems;
    enif_get_tuple(env, kv, &arity, &elems);
    return elems[0];
}

inline ERL_NIF_TERM kv_value(ErlNifEnv *env, ERL_NIF_TERM kv) {
    int arity;
    const ERL_NIF_TERM *elems;
    enif_get_tuple(env, kv, &arity, &elems);
    return elems[1];
}

/* =====================================================================
 * Shared arenas
 * =====================================================================
 *
 * Instead of one ErlNifEnv per entry (an env costs several hundred bytes
 * plus a heap fragment of its own, and scatters entries across memory),
 * up to ARENA_ENTRIES entries are copied into one shared env, an "arena".
 *
 *  - New and overwritten entries are copied into the current arena; when
 *    it has had ARENA_ENTRIES placements a new one is started.
 *  - An env cannot free individual terms, so overwrite/remove/evict only
 *    mark the old copy dead (live--). An arena whose entries are all dead
 *    is freed.
 *  - An arena (other than the current one) with fewer than half its
 *    placements still live is queued for compaction: its live entries
 *    are re-copied into the current arena, the btree and nodes repointed,
 *    and the arena freed. At most one arena is compacted per mutating
 *    call, so the work per call is bounded (< ARENA_ENTRIES / 2 copies),
 *    and memory held by dead copies is bounded to about 2x the live data.
 *
 * All of this runs under the table's write lock. Readers only see terms
 * through the btree slots, which are repointed before an arena is freed.
 */

#define ARENA_ENTRIES 64

typedef LRUBtree<ErlTerm,ErlTerm> Lru;
typedef LRUNode<ErlTerm,ErlTerm> Node;

struct Arena {
    ErlNifEnv *env;
    unsigned placed;    /* entries ever copied in (live + dead) */
    unsigned live;
    bool queued;        /* waiting in Store::queue for compaction */
    Node *nodes;        /* live entries, linked via store_next/store_prev */
};

struct Store {
    Arena *current = NULL;
    std::vector<Arena*> queue;
    ErlNifEnv *scratch;  /* for building eviction messages */

    Store() : scratch(enif_alloc_env()) { }

    ~Store() {
        /* Called after the tree is gone, so every arena is empty. */
        if (current) free_arena(current);
        for (Arena *a : queue) free_arena(a);
        enif_free_env(scratch);
    }

    static Arena *new_arena() {
        Arena *a = new Arena;
        a->env = enif_alloc_env();
        a->placed = 0;
        a->live = 0;
        a->queued = false;
        a->nodes = NULL;
        return a;
    }

    static void free_arena(Arena *a) {
        enif_free_env(a->env);
        delete a;
    }

    /* An arena that is not current lost an entry (or stopped being
     * current): free it if empty, queue it if mostly dead. */
    void check_arena(Arena *a) {
        if (a == current || a->queued) return;
        if (a->live == 0) {
            free_arena(a);
        } else if (a->live * 2 < a->placed) {
            a->queued = true;
            queue.push_back(a);
        }
    }

    /* Arena to copy the next entry into. */
    Arena *arena_for_insert() {
        if (current && current->placed < ARENA_ENTRIES) {
            return current;
        }
        Arena *old = current;
        current = new_arena();
        if (old) check_arena(old);
        return current;
    }

    static void attach(Arena *a, Node *n) {
        a->placed++;
        a->live++;
        n->store_prev = NULL;
        n->store_next = a->nodes;
        if (a->nodes) a->nodes->store_prev = n;
        a->nodes = n;
    }

    static void detach(Arena *a, Node *n) {
        if (n->store_prev) n->store_prev->store_next = n->store_next;
        else a->nodes = n->store_next;
        if (n->store_next) n->store_next->store_prev = n->store_prev;
        n->store_prev = n->store_next = NULL;
        a->live--;
    }

    /* Move every live entry of `a` into the current arena and free `a`. */
    void relocate(Lru *lru, Arena *a) {
        Node *n = a->nodes;
        while (n) {
            Node *next = n->store_next;
            Arena *dest = arena_for_insert();   /* never `a`: not current */
            /* Find the slot while n->key (in `a`) is still valid. */
            Lru::iterator it = lru->bmap.find(n->key);
            ErlTerm k, v;
            v.t = enif_make_copy(dest->env, n->data.t);
            k.t = kv_key(dest->env, v.t);
            lru->repoint(it, k, v);
            detach(a, n);
            n->kvenv = dest;
            attach(dest, n);
            n = next;
        }
        free_arena(a);
    }

    /* Bounded compaction work; call after mutating operations. Compacts
     * at most `max_arenas` non-empty arenas (empty ones are just freed). */
    void compact_some(Lru *lru, unsigned max_arenas = 1) {
        while (!queue.empty() && max_arenas > 0) {
            Arena *a = queue.back();
            queue.pop_back();
            a->queued = false;
            if (a->live == 0) {
                free_arena(a);
                continue;
            }
            relocate(lru, a);
            max_arenas--;
        }
    }
};

inline Store *store_of(Lru *lru) {
    return (Store *) lru->user;
}

void destroy_table(Lru *lru) {
    Store *store = store_of(lru);
    delete lru;     /* releases every entry from its arena */
    delete store;   /* frees the remaining (empty) arenas */
}

/* LRUBtree callbacks: node->kvenv is the node's Arena. */
void node_attach(Lru *lru, Node *node) {
    Store::attach((Arena *) node->kvenv, node);
}

void node_free(Lru *lru, Node *node) {
    Arena *a = (Arena *) node->kvenv;
    if (!a) return;
    Store::detach(a, node);
    node->kvenv = NULL;
    store_of(lru)->check_arena(a);
}

/* The entry's arena is shared, so it cannot be handed to enif_send (that
 * would invalidate every term in it). Copy into a scratch env instead,
 * send from there (the message is moved, not copied again) and clear the
 * scratch env for the next one. */
void node_kickout(Lru *bt_lru, Node *node, void *currenv) {
    ErlNifEnv *env = (ErlNifEnv *) currenv;

    if (bt_lru->pid_set) {
        ErlNifEnv *menv = store_of(bt_lru)->scratch;
        ERL_NIF_TERM kv = enif_make_copy(menv, node->data.t);
        ERL_NIF_TERM msg = enif_make_tuple3(menv, atom_lru_old,
                                            kv_key(menv, kv), kv_value(menv, kv));
        enif_send(env, &bt_lru->pid, menv, msg);
        enif_clear_env(menv);
    }
}

/* Locking on normal schedulers never blocks the scheduler thread: spin
 * briefly, and if the lock is still taken, give up the timeslice and have
 * the VM call the same NIF again later (with the same arguments). */
#define LOCK_SPINS 200

typedef ERL_NIF_TERM (*nif_fun)(ErlNifEnv*, int, const ERL_NIF_TERM[]);

ERL_NIF_TERM yield_and_retry(ErlNifEnv* env, const char *name, nif_fun fun,
			     int argc, const ERL_NIF_TERM argv[]) {
    enif_consume_timeslice(env, 100);
    return enif_schedule_nif(env, name, 0, fun, argc, argv);
}

#define READ_LOCK_OR_YIELD(fun) \
    ReadGuard guard(*lru->lock, LOCK_SPINS); \
    if (!guard.owns()) return yield_and_retry(env, #fun, fun, argc, argv); \
    if (!lru->allocated) return enif_make_badarg(env)

#define WRITE_LOCK_OR_YIELD(fun) \
    WriteGuard guard(*lru->lock, LOCK_SPINS); \
    if (!guard.owns()) return yield_and_retry(env, #fun, fun, argc, argv); \
    if (!lru->allocated) return enif_make_badarg(env)

ERL_NIF_TERM next(ErlNifEnv* env, int argc, const ERL_NIF_TERM argv[]) {
    object_resource *lru;
    LRUBtree<ErlTerm,ErlTerm> *bt_lru;
    LRUNode<ErlTerm,ErlTerm> *node;
    ErlTerm key;

    if (argc != 2) {
	return enif_make_badarg(env);
    }

    if (!enif_get_resource(env, argv[0], lruResource, (void **) &lru)) {
	return enif_make_badarg(env);
    }
    READ_LOCK_OR_YIELD(next);

    bt_lru = (LRUBtree<ErlTerm,ErlTerm> *) lru->object;
    
    key.t = argv[1];
    node = bt_lru->get(key);
    
    if (!node) 
	return enif_make_tuple2(env, atom_error, atom_invalid);
    
    node = node->next;
    if (!node) 
	return enif_make_tuple2(env, atom_error, atom_invalid);

    /* data is the stored {Key, Value} tuple: a single copy. */
    return enif_make_copy(env, node->data.t);
}

ERL_NIF_TERM prev(ErlNifEnv* env, int argc, const ERL_NIF_TERM argv[]) {
    object_resource *lru;
    LRUBtree<ErlTerm,ErlTerm> *bt_lru;
    LRUNode<ErlTerm,ErlTerm> *node;
    ErlTerm key;

    if (argc != 2) {
	return enif_make_badarg(env);
    }

    if (!enif_get_resource(env, argv[0], lruResource, (void **) &lru)) {
	return enif_make_badarg(env);
    }
    
    READ_LOCK_OR_YIELD(prev);

    bt_lru = (LRUBtree<ErlTerm,ErlTerm> *) lru->object;
    
    key.t = argv[1];
    node = bt_lru->get(key);
    
    if (!node) {
        return enif_make_tuple2(env, atom_error, atom_invalid);
    }
    
    node = node->prev;
    if (!node) {
        return enif_make_tuple2(env, atom_error, atom_invalid);
    }

    /* data is the stored {Key, Value} tuple: a single copy. */
    return enif_make_copy(env, node->data.t);
}

ERL_NIF_TERM create(ErlNifEnv* env, int argc, const ERL_NIF_TERM argv[]) {
    unsigned long max_size;
    object_resource *lru;
    LRUBtree<ErlTerm,ErlTerm> *bt_lru;
    ERL_NIF_TERM lru_term;

    /* get max_size */
    if (enif_get_ulong(env, argv[0], &max_size) < 1){
        return enif_make_tuple2(env, atom_error, atom_max_size);
    }
    
    bt_lru = new LRUBtree<ErlTerm,ErlTerm>(max_size, node_free, node_kickout, node_attach);
    bt_lru->user = new Store;
    
    lru = (object_resource *) enif_alloc_resource(lruResource, sizeof(object_resource));
    lru->object = bt_lru;
    lru->allocated = true;
    lru->lock = new ShardedRWLock;
   
    lru_term = enif_make_resource(env, lru);
    enif_release_resource(lru);

    return enif_make_tuple2(env, atom_ok, lru_term);

}

ERL_NIF_TERM seek(ErlNifEnv* env, int argc, const ERL_NIF_TERM argv[]) {
    object_resource *lru;
    iterator_resource *it;
    LRUBtree<ErlTerm,ErlTerm> *bt_lru;
    LRUBtree<ErlTerm,ErlTerm>::iterator bt_it;
    ErlTerm key;
    ERL_NIF_TERM it_term;
    ERL_NIF_TERM kv;

    if (!enif_get_resource(env, argv[0], lruResource, (void **) &lru)) {
        return enif_make_badarg(env);
    }

    key.t = argv[1];

    READ_LOCK_OR_YIELD(seek);
    bt_lru = (LRUBtree<ErlTerm,ErlTerm> *)lru->object;
    
    bt_it = bt_lru->bmap.lower_bound(key);
    if ( bt_it == bt_lru->bmap.end() ) {
        return enif_make_tuple2(env, atom_error, atom_invalid);
    }

    it = (iterator_resource *) enif_alloc_resource(iteratorResource, sizeof(iterator_resource));
    it->mutex = enif_mutex_create((char *) "btreelru_iterator");
    it->env = enif_alloc_env();
    it->key = enif_make_copy(it->env, bt_it->first.t);

    it_term = enif_make_resource(env, it);
    enif_release_resource(it);
    kv = enif_make_copy(env, bt_it->second.data.t);

    return enif_make_tuple2(env, kv, it_term);

}

ERL_NIF_TERM iterate_next(ErlNifEnv* env, int argc, const ERL_NIF_TERM argv[]) {
    object_resource *lru;
    iterator_resource *it;
    LRUBtree<ErlTerm,ErlTerm> *bt_lru;
    LRUBtree<ErlTerm,ErlTerm>::iterator bt_it;
    ErlTerm key;
    ERL_NIF_TERM kv;
    ERL_NIF_TERM next_key;

    if (!enif_get_resource(env, argv[0], lruResource, (void **) &lru)) {
        return enif_make_badarg(env);
    }

    if (!enif_get_resource(env, argv[1], iteratorResource, (void **) &it)) {
        return enif_make_badarg(env);
    }

    /* Lock order: table first, then the iterator. Neither ever blocks
     * the scheduler thread; on contention we yield and retry. */
    READ_LOCK_OR_YIELD(iterate_next);
    if (enif_mutex_trylock(it->mutex) != 0) {
        return yield_and_retry(env, "iterate_next", iterate_next, argc, argv);
    }

    if (it->env == NULL) {
        enif_mutex_unlock(it->mutex);
        return enif_make_tuple2(env, atom_error, atom_invalid);
    }

    bt_lru = (LRUBtree<ErlTerm,ErlTerm> *)lru->object;

    /* Resume after the last key returned; works even if that key
     * has since been removed, evicted or overwritten. */
    key.t = it->key;
    bt_it = bt_lru->bmap.upper_bound(key);

    if (bt_it == bt_lru->bmap.end()) {
        enif_free_env(it->env);
        it->env = NULL;
        enif_mutex_unlock(it->mutex);
        return enif_make_tuple2(env, atom_error, atom_invalid);
    }

    kv = enif_make_copy(env, bt_it->second.data.t);
    next_key = kv_key(env, kv);

    /* Remember the new position. */
    enif_clear_env(it->env);
    it->key = enif_make_copy(it->env, next_key);
    enif_mutex_unlock(it->mutex);

    return enif_make_tuple2(env, atom_ok, kv);
}

ERL_NIF_TERM close(ErlNifEnv* env, int argc, const ERL_NIF_TERM argv[]) {
    object_resource *lru;
    LRUBtree<ErlTerm,ErlTerm> *bt_lru;
    
    if (argc != 1) {
	    return enif_make_badarg(env);
    }

    if (!enif_get_resource(env, argv[0], lruResource, (void **) &lru)) {
	    return enif_make_badarg(env);
    }

    {
        WriteGuard guard(*lru->lock, -1);  /* dirty scheduler: may block */
        if (!lru->allocated) return enif_make_badarg(env);  /* already closed */
        bt_lru = (LRUBtree<ErlTerm,ErlTerm> *)lru->object;
        lru->allocated = false;
        lru->object = NULL;
    }
    /* Free outside the lock: other callers now see a closed table and
     * fail fast instead of waiting for a possibly huge teardown. */
    destroy_table(bt_lru);
    
    return atom_ok;
}

ERL_NIF_TERM read(ErlNifEnv* env, int argc, const ERL_NIF_TERM argv[]) {
    object_resource *lru;
    LRUBtree<ErlTerm,ErlTerm> *bt_lru;
    LRUSlot<ErlTerm,ErlTerm> *slot;
    ErlTerm key;
    ERL_NIF_TERM kv;

    if (argc != 2) {
	    return enif_make_badarg(env);
    }

    if (!enif_get_resource(env, argv[0], lruResource, (void **) &lru)) {
	    return enif_make_badarg(env);
    }
    
    READ_LOCK_OR_YIELD(read);

    bt_lru = (LRUBtree<ErlTerm,ErlTerm> *) lru->object;
    
    key.t = argv[1];
    /* Touches only the btree leaf and the stored term, never the LRUNode. */
    slot = bt_lru->find_slot(key);
    
    if (!slot)
        return enif_make_tuple2(env, atom_error, atom_invalid);

    /* Second-chance mark; only read/2 counts as use (iteration, first/last,
     * next/prev and oldest/latest do not, so scans don't protect entries). */
    slot->set_referenced();

    kv = enif_make_copy(env, slot->data.t);  /* stored {Key, Value}: one copy */

    return enif_make_tuple2(env, atom_ok, kv);
}

ERL_NIF_TERM remove(ErlNifEnv* env, int argc, const ERL_NIF_TERM argv[]) {
    object_resource *lru;
    LRUBtree<ErlTerm,ErlTerm> *bt_lru;
    ErlTerm key;

    if (argc != 2) {
	    return enif_make_badarg(env);
    }

    if (!enif_get_resource(env, argv[0], lruResource, (void **) &lru)) {
	    return enif_make_badarg(env);
    }
    WRITE_LOCK_OR_YIELD(remove);

    bt_lru = (LRUBtree<ErlTerm,ErlTerm> *) lru->object;
    
    key.t = argv[1];
    bt_lru->erase(key);
    store_of(bt_lru)->compact_some(bt_lru);

    return atom_ok;
}

ERL_NIF_TERM oldest(ErlNifEnv* env, int argc, const ERL_NIF_TERM argv[]) {
    object_resource *lru;
    LRUBtree<ErlTerm,ErlTerm> *bt_lru;
    LRUNode<ErlTerm,ErlTerm> *node;
    
    if (argc != 1) {
        return enif_make_badarg(env);
    }

    if (!enif_get_resource(env, argv[0], lruResource, (void **) &lru)) {
        return enif_make_badarg(env);
    }
    
    READ_LOCK_OR_YIELD(oldest);
    bt_lru = (LRUBtree<ErlTerm,ErlTerm> *) lru->object;

    node = bt_lru->getOldest();
    
    if (!node) 
	    return enif_make_tuple2(env, atom_error, atom_invalid);

    return enif_make_copy(env, node->data.t);  /* stored {Key, Value} */
}

ERL_NIF_TERM latest(ErlNifEnv* env, int argc, const ERL_NIF_TERM argv[]) {
    object_resource *lru;
    LRUBtree<ErlTerm,ErlTerm> *bt_lru;
    LRUNode<ErlTerm,ErlTerm> *node;
    
    if (argc != 1) {
        return enif_make_badarg(env);
    }

    if (!enif_get_resource(env, argv[0], lruResource, (void **) &lru)) {
        return enif_make_badarg(env);
    }
    READ_LOCK_OR_YIELD(latest);

    bt_lru = (LRUBtree<ErlTerm,ErlTerm> *) lru->object;
    // last is "last in" in the lru
    node = bt_lru->getLatest();
    
    if (!node) {
        return enif_make_tuple2(env, atom_error, atom_invalid); 
    } 

    return enif_make_copy(env, node->data.t);  /* stored {Key, Value} */
}

ERL_NIF_TERM last(ErlNifEnv* env, int argc, const ERL_NIF_TERM argv[]) {
    object_resource *lru;
    LRUBtree<ErlTerm,ErlTerm> *bt_lru;

    if (argc != 1) {
        return enif_make_badarg(env);
    }

    if (!enif_get_resource(env, argv[0], lruResource, (void **) &lru)) {
        return enif_make_badarg(env);
    }
    
    READ_LOCK_OR_YIELD(last);
    bt_lru = (LRUBtree<ErlTerm,ErlTerm> *) lru->object;

    if (bt_lru->bmap.empty()) {
        return enif_make_tuple2(env, atom_error, atom_empty);
    }

    return enif_make_copy(env, bt_lru->bmap.rbegin()->second.data.t);
}

ERL_NIF_TERM first(ErlNifEnv* env, int argc, const ERL_NIF_TERM argv[]) {
    object_resource *lru;
    LRUBtree<ErlTerm,ErlTerm> *bt_lru;

    if (argc != 1) {
        return enif_make_badarg(env);
    }

    if (!enif_get_resource(env, argv[0], lruResource, (void **) &lru)) {
	    return enif_make_badarg(env);
    }
    
    READ_LOCK_OR_YIELD(first);

    bt_lru = (LRUBtree<ErlTerm,ErlTerm> *) lru->object;

    if (bt_lru->bmap.empty()) {
        return enif_make_tuple2(env, atom_error, atom_empty);
    }
    
    return enif_make_copy(env, bt_lru->bmap.begin()->second.data.t);
}

ERL_NIF_TERM write(ErlNifEnv* env, int argc, const ERL_NIF_TERM argv[]) {
    object_resource *lru;
    LRUBtree<ErlTerm,ErlTerm> *bt_lru;
    ErlTerm key;
    ErlTerm value;
    size_t size;
    LRUBtree<ErlTerm,ErlTerm>::iterator it;
    Store *store;
    Arena *arena;

    if (argc != 3) {
        return enif_make_badarg(env);
    }

    if (!enif_get_resource(env, argv[0], lruResource, (void **) &lru)) {
        return enif_make_badarg(env);
    }
    WRITE_LOCK_OR_YIELD(write);
    bt_lru = (LRUBtree<ErlTerm, ErlTerm> *) lru->object;

    /* size based on entries (not enif_size_term of key + value) */
    size = 1;

    /* Single tree search, using the caller's term for the comparison. */
    key.t = argv[1];
    it = bt_lru->bmap.lower_bound(key);
    bool exists = bt_lru->is_match(it, key);

    /* Copy {Key, Value} into the current shared arena (one copy). For an
     * overwrite, replace() releases the old copy from its arena; the
     * tree's key is repointed to the new copy before anything can free
     * the old one. Nothing here changes the tree, so `it` stays valid. */
    store = store_of(bt_lru);
    arena = store->arena_for_insert();
    value.t = enif_make_copy(arena->env, enif_make_tuple2(env, argv[1], argv[2]));
    key.t   = kv_key(arena->env, value.t);

    if (exists) {
        bt_lru->replace(it, key, value, arena, env, size);
    } else {
        bt_lru->insert(it, key, value, arena, env, size);
    }
    store->compact_some(bt_lru);

    return atom_ok;
}

ERL_NIF_TERM register_pid(ErlNifEnv* env, int argc, const ERL_NIF_TERM argv[]) {
    object_resource *lru;
    LRUBtree<ErlTerm,ErlTerm> *bt_lru;

    if (argc != 2) {
        return enif_make_badarg(env);
    }

    if (!enif_get_resource(env, argv[0], lruResource, (void **) &lru))
        return enif_make_badarg(env);

    WRITE_LOCK_OR_YIELD(register_pid);
    bt_lru = (LRUBtree<ErlTerm,ErlTerm> *) lru->object;
    
    if (!enif_get_local_pid(env, argv[1], &(bt_lru->pid))) {
        return enif_make_badarg(env);
    }
    bt_lru->pid_set = true;

    return atom_ok;
}

ERL_NIF_TERM unregister_pid(ErlNifEnv* env, int argc, const ERL_NIF_TERM argv[]) {
    object_resource *lru;
    LRUBtree<ErlTerm,ErlTerm> *bt_lru;

    if (argc != 1) {
	    return enif_make_badarg(env);
    }

    if (!enif_get_resource(env, argv[0], lruResource, (void **) &lru)) {
	    return enif_make_badarg(env);
    }
    WRITE_LOCK_OR_YIELD(unregister_pid);
    bt_lru = (LRUBtree<ErlTerm,ErlTerm> *) lru->object;
    
    bt_lru->pid_set = false;

    return atom_ok;
}

ERL_NIF_TERM get_registered_pid(ErlNifEnv* env, int argc, const ERL_NIF_TERM argv[]) {
    object_resource *lru;
    LRUBtree<ErlTerm,ErlTerm> *bt_lru;

    if (argc != 1) {
	    return enif_make_badarg(env);
    }

    if (!enif_get_resource(env, argv[0], lruResource, (void **) &lru)) {
	    return enif_make_badarg(env);
    }
    READ_LOCK_OR_YIELD(get_registered_pid);

    bt_lru = (LRUBtree<ErlTerm,ErlTerm> *) lru->object;

    if (!bt_lru->pid_set) {
        return enif_make_tuple2(env, atom_error, atom_invalid);
    }

    return enif_make_pid(env, &(bt_lru->pid));
}

ERL_NIF_TERM get_size(ErlNifEnv* env, int argc, const ERL_NIF_TERM argv[]) {
    object_resource *lru;
    LRUBtree<ErlTerm,ErlTerm> *bt_lru;
    unsigned long size;

    if (argc != 1) {
	    return enif_make_badarg(env);
    }

    if (!enif_get_resource(env, argv[0], lruResource, (void **) &lru)) {
	    return enif_make_badarg(env);
    }
    READ_LOCK_OR_YIELD(get_size);
    bt_lru = (LRUBtree<ErlTerm,ErlTerm> *) lru->object;
    size = bt_lru->getSize();

    return enif_make_ulong(env, size);
}

ERL_NIF_TERM get_max_size(ErlNifEnv* env, int argc, const ERL_NIF_TERM argv[]) {
    object_resource *lru;
    LRUBtree<ErlTerm,ErlTerm> *bt_lru;
    unsigned long max_size;

    if (argc != 1) {
	    return enif_make_badarg(env);
    }

    if (!enif_get_resource(env, argv[0], lruResource, (void **) &lru)) {
	    return enif_make_badarg(env);
    }
    
    READ_LOCK_OR_YIELD(get_max_size);
    bt_lru = (LRUBtree<ErlTerm,ErlTerm> *) lru->object;
    max_size = bt_lru->getMaxSize();

    return enif_make_ulong(env, max_size);
}

/* Max evictions done while holding the lock in one go (and the most
 * set_max_size will evict on a normal scheduler). */
#define EVICTION_BATCH 250

/* Pause between batches when others were turned away during one, so the
 * readers/writers that yielded get rescheduled and take the lock before
 * this thread grabs it again. */
#define SHRINK_BACKOFF_US 100

/* Compaction during set_max_size: at most one non-empty arena per batch
 * (bounded extra lock hold, < ARENA_ENTRIES / 2 copies). Empty queued
 * arenas are freed along the way at no copying cost; any partly-live ones
 * left over are compacted by later writes/removes, one per call. */

/* Runs on a dirty CPU scheduler: sets the limit and evicts down to it
 * (in batches, see below) before returning to the caller, so later writes
 * never inherit an eviction backlog. */
ERL_NIF_TERM set_max_size_dirty(ErlNifEnv* env, int argc, const ERL_NIF_TERM argv[]) {
    object_resource *lru;
    unsigned long max_size;
    LRUBtree<ErlTerm,ErlTerm> *bt_lru;

    if (!enif_get_resource(env, argv[0], lruResource, (void **) &lru) ||
        !enif_get_ulong(env, argv[1], &max_size)) {
	    return enif_make_badarg(env);
    }
    /* Lower the limit by at most EVICTION_BATCH entries per call, then
     * release the lock and reschedule ourselves, so readers and writers
     * get in between batches (re-locking in a loop would let this thread
     * grab the lock again before anyone else got a turn). Each
     * intermediate limit is <= the current size, so a write in between
     * still evicts at most one entry. */
    {
        WriteGuard guard(*lru->lock, -1);  /* dirty scheduler: may block */
        if (!lru->allocated) return enif_make_badarg(env);
        bt_lru = (LRUBtree<ErlTerm,ErlTerm> *) lru->object;
        unsigned long size = bt_lru->getSize();
        if (size <= max_size || size - max_size <= EVICTION_BATCH) {
            bt_lru->setMaxSize(max_size, env);
            store_of(bt_lru)->compact_some(bt_lru, 1);
            return atom_ok;
        }
        bt_lru->setMaxSize(size - EVICTION_BATCH, env);
        store_of(bt_lru)->compact_some(bt_lru, 1);
    }
    /* Lock released. If anyone gave up waiting for it during this batch,
     * let them in first (sleeping is fine on a dirty scheduler). */
    if (lru->lock->take_turned_away() > 0) {
        std::this_thread::sleep_for(std::chrono::microseconds(SHRINK_BACKOFF_US));
    }
    return enif_schedule_nif(env, "set_max_size", ERL_NIF_DIRTY_JOB_CPU_BOUND,
                             set_max_size_dirty, argc, argv);
}

ERL_NIF_TERM set_max_size(ErlNifEnv* env, int argc, const ERL_NIF_TERM argv[]) {
    object_resource *lru;
    unsigned long max_size;
    LRUBtree<ErlTerm,ErlTerm> *bt_lru;

    if (argc != 2) {
	    return enif_make_badarg(env);
    }

    if (!enif_get_resource(env, argv[0], lruResource, (void **) &lru)) {
	    return enif_make_badarg(env);
    }
    /* get max_size */
    if (enif_get_ulong(env, argv[1], &max_size) < 1){
	    return enif_make_tuple2(env, atom_error, atom_max_size);
    }
    {
        WRITE_LOCK_OR_YIELD(set_max_size);
        bt_lru = (LRUBtree<ErlTerm,ErlTerm> *) lru->object;
        /* Size is counted in entries (write/3 uses size 1), so the excess
         * is the number of evictions needed. Small backlogs are handled
         * inline; big ones go to a dirty scheduler. */
        if (bt_lru->getSize() <= max_size ||
            bt_lru->getSize() - max_size <= EVICTION_BATCH) {
            bt_lru->setMaxSize(max_size, env);
            store_of(bt_lru)->compact_some(bt_lru, 1);
            return atom_ok;
        }
    }
    return enif_schedule_nif(env, "set_max_size", ERL_NIF_DIRTY_JOB_CPU_BOUND,
                             set_max_size_dirty, argc, argv);
}

ErlNifFunc nif_funcs[] = {
    {"create", 1, create},
    {"close", 1, close, ERL_NIF_DIRTY_JOB_IO_BOUND},
    {"register_pid", 2, register_pid},
    {"unregister_pid", 1, unregister_pid},
    {"get_registered_pid", 1, get_registered_pid},
    {"get_size", 1, get_size},
    {"get_max_size", 1, get_max_size},
    {"set_max_size", 2, set_max_size},
    {"oldest", 1, oldest},
    {"latest", 1, latest},
    {"last", 1, last},
    {"first", 1, first},
    {"read", 2, read},
    {"next", 2, next},
    {"prev", 2, prev},
    {"seek", 2, seek},
    {"iterate_next", 2, iterate_next},
    {"remove", 2, remove},
    {"write", 3, write}
};
} /* anonymouse namespace ends */


ERL_NIF_INIT(btree_lru, nif_funcs, load, NULL, upgrade, NULL)
