#ifndef BTREELRU_RWLOCK_H
#define BTREELRU_RWLOCK_H

/* Reader-scalable reader/writer lock.
 *
 * std::shared_mutex keeps one reader count that every reader updates, so
 * on many cores the readers fight over that cache line (and on macOS it is
 * pthread_rwlock, which scales poorly). Here each thread has its own
 * cache-line-padded reader counter ("slot"), like ERTS's "frequent read"
 * rwlocks used by ETS read_concurrency.
 *
 *  Reader:  increment own slot, then check `writer_active`.
 *           If a writer is active: decrement and back off.
 *  Writer:  take writer_gate (one writer at a time), set `writer_active`,
 *           then wait until every slot in use drains to 0.
 *
 * Both sides use seq_cst for the "store mine, then load theirs" steps, so
 * either the reader sees writer_active or the writer sees the reader's
 * count (Dekker). `writer_active` is only written by writers, so readers
 * keep it in their caches as a shared, read-only line.
 *
 * Writers only wait on slots that some thread has actually used, recorded
 * in `used` (one bit per slot). A table used by one process costs a writer
 * one slot check, not NSLOTS. A thread registers its slot before its first
 * increment; the same Dekker argument covers registration.
 *
 * The try_* variants never block. NIFs on normal schedulers use them and
 * yield/reschedule on failure, so a scheduler thread is never parked
 * waiting for the lock. Dirty NIFs may use the blocking lock(). Failed
 * attempts are counted so a long background writer (the dirty shrink) can
 * notice it is starving others and step aside.
 */

#include <atomic>
#include <chrono>
#include <cstdint>
#include <mutex>
#include <thread>

#if defined(__x86_64__) || defined(__i386__)
#include <immintrin.h>
#define BTREELRU_CPU_RELAX() _mm_pause()
#elif defined(__aarch64__) || defined(__arm__)
#define BTREELRU_CPU_RELAX() __asm__ __volatile__("yield")
#else
#define BTREELRU_CPU_RELAX() do { } while (0)
#endif

class ShardedRWLock {
public:
    /* One bit per slot in `used`. More threads than slots just share. */
    static const unsigned NSLOTS = 64;

private:
    struct alignas(128) Slot {
        std::atomic<int32_t> readers{0};
    };

    Slot slots[NSLOTS];
    alignas(128) std::atomic<uint64_t> used{0};
    alignas(128) std::atomic<int> writer_active{0};
    alignas(128) std::atomic<uint32_t> turned_away{0};
    std::mutex writer_gate;

    static unsigned my_slot() {
        static std::atomic<unsigned> next{0};
        thread_local unsigned slot =
            next.fetch_add(1, std::memory_order_relaxed) % NSLOTS;
        return slot;
    }

    void wait_for_readers() {
        uint64_t mask = used.load(std::memory_order_seq_cst);
        while (mask) {
            unsigned i = (unsigned) __builtin_ctzll(mask);
            mask &= mask - 1;
            unsigned n = 0;
            while (slots[i].readers.load(std::memory_order_acquire) != 0) {
                if (++n < 1000) {
                    BTREELRU_CPU_RELAX();
                } else {
                    std::this_thread::yield();
                }
            }
        }
    }

    void acquired_gate() {
        writer_active.store(1, std::memory_order_seq_cst);
        wait_for_readers();
    }

public:
    ShardedRWLock() = default;
    ShardedRWLock(const ShardedRWLock &) = delete;
    ShardedRWLock &operator=(const ShardedRWLock &) = delete;

    /* Returns the slot index to pass to unlock_shared, or -1 if a writer
     * held the lock for the whole spin budget. */
    int try_lock_shared(unsigned spins) {
        unsigned idx = my_slot();
        uint64_t bit = (uint64_t) 1 << idx;
        if (!(used.load(std::memory_order_relaxed) & bit)) {
            used.fetch_or(bit, std::memory_order_seq_cst);
        }
        Slot &s = slots[idx];
        for (unsigned i = 0; ; i++) {
            s.readers.fetch_add(1, std::memory_order_seq_cst);
            if (!writer_active.load(std::memory_order_seq_cst)) {
                return (int) idx;
            }
            s.readers.fetch_sub(1, std::memory_order_release);
            /* Wait (read-only) for the writer to finish. */
            while (writer_active.load(std::memory_order_relaxed)) {
                if (i++ >= spins) {
                    turned_away.fetch_add(1, std::memory_order_relaxed);
                    return -1;
                }
                BTREELRU_CPU_RELAX();
            }
        }
    }

    void unlock_shared(int idx) {
        slots[idx].readers.fetch_sub(1, std::memory_order_release);
    }

    bool try_lock(unsigned spins) {
        for (unsigned i = 0; ; i++) {
            if (writer_gate.try_lock()) {
                acquired_gate();
                return true;
            }
            if (i >= spins) {
                turned_away.fetch_add(1, std::memory_order_relaxed);
                return false;
            }
            BTREELRU_CPU_RELAX();
        }
    }

    void lock() {
        writer_gate.lock();
        acquired_gate();
    }

    void unlock() {
        writer_active.store(0, std::memory_order_release);
        writer_gate.unlock();
    }

    /* Number of lock attempts that gave up (and yielded) since the last
     * call. Used by long background writers to decide to back off. */
    uint32_t take_turned_away() {
        return turned_away.exchange(0, std::memory_order_relaxed);
    }
};

class ReadGuard {
    ShardedRWLock &lock_;
    int idx_;
public:
    ReadGuard(ShardedRWLock &lock, unsigned spins)
        : lock_(lock), idx_(lock.try_lock_shared(spins)) { }
    ~ReadGuard() { if (idx_ >= 0) lock_.unlock_shared(idx_); }
    bool owns() const { return idx_ >= 0; }
    ReadGuard(const ReadGuard &) = delete;
    ReadGuard &operator=(const ReadGuard &) = delete;
};

class WriteGuard {
    ShardedRWLock &lock_;
    bool owned_;
public:
    /* spins < 0: block until acquired (dirty schedulers only). */
    WriteGuard(ShardedRWLock &lock, int spins)
        : lock_(lock), owned_(false) {
        if (spins < 0) {
            lock_.lock();
            owned_ = true;
        } else {
            owned_ = lock_.try_lock((unsigned) spins);
        }
    }
    ~WriteGuard() { if (owned_) lock_.unlock(); }
    bool owns() const { return owned_; }
    WriteGuard(const WriteGuard &) = delete;
    WriteGuard &operator=(const WriteGuard &) = delete;
};

#endif
