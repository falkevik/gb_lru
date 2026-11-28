#include "btree_map.h"
#include <algorithm>
#include <iostream>
#include <atomic>
#include <vector>
#include <new>
#include <cstdint>
#include "murmurhash2.h"
#include "binary.h"
#include "erl_nif.h"

// extend std::hash to understand Binary type
namespace std { 
    template <> 
    struct hash<Binary> 
    {
	size_t operator()(const Binary& b) const 
	{ 
	    return MurmurHash2(b.bin, b.size, 4242);
    }
    };
}

template <typename K, typename V>
struct LRUNode
{
    K key;
    V data;
    // Opaque handle to where key/data are stored (the NIF: the shared
    // arena env holding the terms). Managed via node_attach/node_free.
    void *kvenv;
    LRUNode<K,V> *prev;
    LRUNode<K,V> *next;
    // Links in the list of nodes sharing the same kvenv (for the owner of
    // the storage, e.g. to relocate entries when compacting an arena).
    LRUNode<K,V> *store_prev;
    LRUNode<K,V> *store_next;
    size_t size;
    LRUNode(void *kvenv = NULL, size_t size=0)
	: kvenv(kvenv), prev(NULL), next(NULL),
	  store_prev(NULL), store_next(NULL), size(size) { }

    void printChain() {
	LRUNode<K,V>* node;
	int i=11;
	std::cout << "(";
	for(node = this; node && i; node = node->next, i--) {
	  std::cout << node->key << " -> ";
	}
	if (node) { 
	    std::cout << " loop detection end ";
	} else {
	    std::cout << " end ";
	}
	std::cout << ")" << std::endl;
    }

    void printNextPrevKey() {
	std::cout << "(";
	printNextKey();
	printPrevKey();
	std::cout << ")";
    }

    void printNextKey() {
	if (next) {
	    std::cout << "next key " << next->key << " ";
	}
    }

    void printPrevKey() {
	if (prev) {
	    std::cout << "prev key " << prev->key << " ";
	}
    }
};

// Value stored in the btree next to each key.
//
// A lookup should touch as little memory as possible: the btree leaf it
// lands in, then the stored term. So the slot carries the data itself
// (for the NIF: the {Key, Value} term) and the second-chance bit, and
// reads never dereference the LRUNode at all. The node (LRU links, kvenv,
// size) is only touched by writes, eviction and LRU-order walks.
//
// The second-chance bit lives in bit 0 of the node pointer (nodes are at
// least pointer aligned). Readers set it under the shared lock, so it is
// accessed with atomic builtins; the btree only moves slots under the
// exclusive lock, when no reader is inside.
template <typename K, typename V>
struct LRUSlot
{
    uintptr_t tagged;   // LRUNode<K,V>* | referenced bit
    V data;

    LRUSlot() : tagged(0), data() { }
    LRUSlot(LRUNode<K,V> *node, const V &data)
	: tagged((uintptr_t) node), data(data) { }

    LRUNode<K,V>* node() const {
	return (LRUNode<K,V>*) (__atomic_load_n(&tagged, __ATOMIC_RELAXED) & ~(uintptr_t) 1);
    }
    bool referenced() const {
	return __atomic_load_n(&tagged, __ATOMIC_RELAXED) & 1;
    }
    // Only writes when the bit is clear, so a hot entry read on many cores
    // keeps its cache line shared.
    void set_referenced() {
	if (!referenced()) {
	    __atomic_fetch_or(&tagged, (uintptr_t) 1, __ATOMIC_RELAXED);
	}
    }
    void clear_referenced() {
	__atomic_fetch_and(&tagged, ~(uintptr_t) 1, __ATOMIC_RELAXED);
    }
};

// Allocates LRUNodes from 1024-node chunks instead of one malloc each:
// fewer allocator calls, nodes packed densely (better cache/TLB use for
// eviction and LRU walks). Freed nodes go on a free list and are reused;
// chunks are returned to the system when the table is destroyed.
template <typename K, typename V>
class LRUNodePool
{
    static const size_t CHUNK = 1024;
    std::vector<void*> chunks;
    size_t used_in_chunk = CHUNK;
    void *free_list = NULL;   // linked through the first word of each node

  public:
    LRUNodePool() = default;
    LRUNodePool(const LRUNodePool &) = delete;
    LRUNodePool &operator=(const LRUNodePool &) = delete;

    LRUNode<K,V>* alloc(void *kvenv, size_t size) {
	void *mem;
	if (free_list) {
	    mem = free_list;
	    free_list = *(void**) mem;
	} else {
	    if (used_in_chunk == CHUNK) {
		chunks.push_back(::operator new(sizeof(LRUNode<K,V>) * CHUNK));
		used_in_chunk = 0;
	    }
	    mem = (char*) chunks.back() + sizeof(LRUNode<K,V>) * used_in_chunk++;
	}
	return new (mem) LRUNode<K,V>(kvenv, size);
    }

    void release(LRUNode<K,V> *node) {
	node->~LRUNode<K,V>();
	*(void**) node = free_list;
	free_list = node;
    }

    ~LRUNodePool() {
	for (void *c : chunks) {
	    ::operator delete(c);
	}
    }
};

template <class K,class V>
class LRUBtree {
    private:
    LRUNode<K,V> *oldest;
    LRUNode<K,V> *latest;
    unsigned long size;
    unsigned long max_size;
    void (*node_free)(LRUBtree<K,V> *lru, LRUNode<K,V> *node);
    void (*node_kickout)(LRUBtree<K,V> *lru, LRUNode<K,V> *node, void *call_env);
    void (*node_attach)(LRUBtree<K,V> *lru, LRUNode<K,V> *node);
    typedef btree::btree_map<K, LRUSlot<K,V> > LRUBtree_map;

    LRUNodePool<K,V> pool;

    // Max entries given a second chance per eviction pass. Bounds the work
    // a single write can do when many old entries have been read.
    static const unsigned MAX_SECOND_CHANCES = 64;
    
    public:
    LRUBtree_map bmap;
    bool pid_set = false;
    ErlNifPid pid;
    void *user = NULL;   // owner's state (the NIF: its arena store)
    typedef typename LRUBtree_map::iterator iterator;
    typedef typename LRUBtree_map::reverse_iterator reverse_iterator;
    
    void printLatest() {
	if (latest) {
	    std::cout << " latest " << latest->key;
	} else {
	    std::cout << " no data in lru ";
	}
    }

    private:
    // Unlink node from the LRU list (does not touch bmap or kvenv).
    void unlink(LRUNode<K,V> *node) {
	if (node->next) {
	    node->next->prev = node->prev;
	}
	if (node->prev) {
	    node->prev->next = node->next;
	}
	if (node == oldest) {
	    oldest = node->prev;
	}
	if (node == latest) {
	    latest = node->next;
	}
	node->next = NULL;
	node->prev = NULL;
    }

    // Link node as most-recently-used (head of list).
    void link_latest(LRUNode<K,V> *node) {
	node->next = latest;
	node->prev = NULL;
	if (latest) {
	    latest->prev = node;
	}
	latest = node;
	if (!oldest) {
	    oldest = node;
	}
    }

    void free_node(LRUNode<K,V> *node) {
	if (node_free) {
	    node_free(this, node);
	}
	pool.release(node);
    }

    // Dispose of a node that is already out of bmap and the list.
    void retire(LRUNode<K,V> *node) {
	free_node(node);
    }
    
    void printOldest() {
	if(oldest) {
	    std::cout << " oldest " << oldest->key;
	} else {
	    std::cout << " no data in lru ";
	}
    }
 
    void check_size(void *call_env) {
	unsigned second_chances = 0;
	while (size > max_size && oldest) {
	    LRUNode<K,V> *evicted = oldest;
	    // One tree lookup per candidate; the key lives in kvenv and is
	    // still valid here.
	    iterator it = bmap.find(evicted->key);
	    // Second chance (CLOCK): an entry read since it was last at the
	    // tail moves to the head instead of being evicted. Reads never
	    // move anything themselves, so they stay under the shared lock.
	    if (evicted != latest && second_chances < MAX_SECOND_CHANCES &&
		it->second.referenced()) {
		it->second.clear_referenced();
		unlink(evicted);
		link_latest(evicted);
		second_chances++;
		continue;
	    }
	    bmap.erase(it);
	    unlink(evicted);
	    size -= evicted->size;
	    // node_kickout may hand kvenv over to enif_send, which
	    // invalidates the terms in it; nothing reads them afterwards.
	    if (node_kickout)
		node_kickout(this, evicted, call_env);
	    retire(evicted);
	}
    }
    
#define SIZE_100MB 100*1024*1024
    public:
    LRUBtree(unsigned long max_size = SIZE_100MB,
	     void (*node_free)(LRUBtree<K,V> *lru, LRUNode<K,V> *node) = NULL,
	     void (*node_kickout)(LRUBtree<K,V> *lru, LRUNode<K,V> *node, void *call_env) = NULL,
	     void (*node_attach)(LRUBtree<K,V> *lru, LRUNode<K,V> *node) = NULL)
	: oldest(NULL), latest(NULL), size(0), max_size(max_size), node_free(node_free),
	  node_kickout(node_kickout), node_attach(node_attach) { }

    ~LRUBtree() {
	LRUNode<K,V> *node = latest;
	while (node) {
	    LRUNode<K,V> *next = node->next;
	    free_node(node);
	    node = next;
	}
	// pool's destructor returns the chunks.
    }

    void printSize() {
	std::cout << "size " << size << std::endl;
    }
   
    unsigned long getSize() {
	return size;
    }

    unsigned long getMaxSize() {
	return max_size;
    }

    void setMaxSize(unsigned long max_size) {
	this->max_size = max_size;
    }

    // Set the limit and evict down to it right away.
    void setMaxSize(unsigned long max_size, void *call_env) {
	this->max_size = max_size;
	check_size(call_env);
    }

    void erase(const K &key) {
	auto it = bmap.find(key);
	if (it == bmap.end()) return;
	LRUNode<K,V> *node = it->second.node();
	// Erase from the tree before freeing kvenv (the tree key lives there).
	bmap.erase(it);
	unlink(node);
	size -= node->size;
	retire(node);
    }

    // True if `it` (from bmap.lower_bound(key)) points at `key` itself.
    bool is_match(iterator it, const K &key) {
	// This btree version has no key_comp(); its comparator is the
	// stateless std::less<K>, so a default-constructed one is equivalent.
	typename LRUBtree_map::key_compare key_less;
	return it != bmap.end() && !key_less(key, it->first);
    }

    // Overwrite the existing entry at `it` and make it most-recently-used.
    // The old key/data are released (node_free) and the new ones, stored
    // in `kvenv`, attached (node_attach); `kvenv` may be the same storage.
    void replace(iterator it, const K &key, const V &data,
		 void *kvenv = NULL, void *call_env = NULL, size_t size = 1) {
	LRUNode<K,V> *node = it->second.node();
	// The key stored in the tree points into the node's old kvenv, so
	// repoint it at the new (equal) key. Ordering is unchanged, and the
	// btree stores keys as mutable pairs, so this is safe.
	const_cast<K&>(it->first) = key;
	it->second.data = data;
	it->second.clear_referenced();  // moving to the head anyway
	if (node_free) {
	    node_free(this, node);  // release the old key/data
	}
	this->size -= node->size;
	this->size += size;
	node->key = key;
	node->data = data;
	node->kvenv = kvenv;
	node->size = size;
	if (node_attach) {
	    node_attach(this, node);
	}
	if (node != latest) {
	    unlink(node);
	    link_latest(node);
	}
	check_size(call_env);
    }

    // Insert a new key. `hint` must be bmap.lower_bound(key), which makes
    // the insert O(1) amortized instead of a second tree search.
    void insert(iterator hint, const K &key, const V &data,
		void *kvenv = NULL, void *call_env = NULL, size_t size = 1) {
	LRUNode<K,V> *node = pool.alloc(kvenv, size);
	node->key = key;
	node->data = data;
	if (node_attach) {
	    node_attach(this, node);
	}
	bmap.insert(hint, std::make_pair(key, LRUSlot<K,V>(node, data)));
	this->size += size;
	link_latest(node);
	check_size(call_env);
    }

    inline void put(const K &key, const V &data,
	     void *kvenv = NULL, void *call_env = NULL,
	     size_t size = 1) {
	iterator it = bmap.lower_bound(key);
	if (is_match(it, key)) {
	    replace(it, key, data, kvenv, call_env, size);
	} else {
	    insert(it, key, data, kvenv, call_env, size);
	}
    }

    // Point the entry at `it` to a new copy of its key and data (equal
    // key, same value) without touching LRU order or size. Used to move
    // entries between storage areas, e.g. when compacting.
    void repoint(iterator it, const K &key, const V &data) {
	LRUNode<K,V> *node = it->second.node();
	const_cast<K&>(it->first) = key;
	it->second.data = data;
	node->key = key;
	node->data = data;
    }

    // Lookup returning the btree slot (data + second-chance bit), or NULL.
    // Reads should use this: it does not touch the LRUNode.
    LRUSlot<K,V>* find_slot(const K &key) {
	auto it = bmap.find(key);
	if (it == bmap.end()) return NULL;
	return &it->second;
    }

    LRUNode<K,V>* get(const K &key) {
	LRUSlot<K,V> *slot = find_slot(key);
	return slot ? slot->node() : NULL;
    }

    LRUNode<K,V>* getOldest() {
      return oldest;
    }
    
    LRUNode<K,V>* getLatest() {
      return latest;
    }
    
    LRUNode<K,V>* getNext(LRUNode<K,V> *node) {
	return node->next;
    }
    
    LRUNode<K,V>* getPrev(LRUNode<K,V> *node) {
	return node->prev;
	
    }
};
