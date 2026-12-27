# cache-protocol

Lispy **CLOS** cache API for [cl-stack](https://github.com/egao1980/cl-stack) — get / put (`:ttl` seconds) / delete / incr / CAS. Colocated in-memory TTL + LRU backend and a `memoize` / `defmemo` helper for tests and the personal profile.

| System | Role | Repo |
|--------|------|------|
| `cache-protocol` (`stack-cache`) | Protocol + `in-memory-ttl-cache` | this repo |
| `cache-protocol/telemetry` (`stack-cache-telemetry`) | `cache-stats` as metrics | this repo |
| `cache-backend-redis` | RESP3 / Valkey | [`egao1980/cache-backend-redis`](https://github.com/egao1980/cache-backend-redis) |

```lisp
(asdf:load-system "cache-protocol")

(let ((c (stack-cache:make-in-memory-ttl-cache)))
  (stack-cache:cache-put c "k" "v" :ttl 60)
  (stack-cache:cache-get c "k")
  (stack-cache:cache-incr c "n")
  (stack-cache:cache-cas c "k" "v" "v2"))
```

`in-memory-ttl-cache` behaves like Redis where the protocol says so:

- **TTL** is seconds as a real (`:ttl 1/2` and `:ttl 0.25` work). An entry is gone once its TTL has elapsed. Expiry arithmetic is exact: a float TTL is `rationalize`d and a float clock reading is taken as a rational, so a single-float `:ttl 0.5` stays 0.5 s on a Unix-time clock or after months of uptime. The default clock (`monotonic-seconds`) reads `CLOCK_MONOTONIC` on SBCL for Linux and `CLOCK_MONOTONIC_RAW` on SBCL for macOS, to the nanosecond (`+monotonic-tick+`), and does not follow wall-clock steps; elsewhere it is `get-internal-real-time`. (SBCL's `get-internal-real-time` reads `CLOCK_MONOTONIC_COARSE` on Linux, 1-4 ms steps, so it is not used there.) A positive TTL counts from the end of the clock tick in which the put ran, so with the default clock an entry is never gone before its TTL has elapsed, as with `cachetools` on `time.monotonic` or Redis `PX`; it outlives the TTL by at most two ticks. A TTL of 0 or less is gone at once. A float `+inf` TTL never expires and `-inf` expires at once, as in `cachetools`; a NaN signals `cache-error`. Pass `:clock` (a function returning seconds, taken as exact) to drive time in tests.
- **Atomic.** Every operation runs under one recursive bt2 lock, so `cache-incr` loses no updates and of several threads racing `cache-cas` on the same expected value exactly one wins. Share one cache between threads freely.
- `cache-incr` keeps the entry's TTL (Redis `INCR`), counts a missing key from 0, and accepts integers or integer text in Redis `string2ll` form (`"-12"`, `"0"`; not `"007"`, `"-0"`, `"+1"`). Values and results stay in `(signed-byte 64)`, as on Redis. Anything else, or an overflow, signals `cache-error`.
- `cache-cas` with expected `nil` matches a missing (or expired) key: create-if-absent. A mismatch signals `cache-cas-mismatch` with restart `use-value`.

## Bounds, eviction, stats

```lisp
(stack-cache:make-in-memory-ttl-cache
 :max-entries 1000                       ; LRU bound on entry count
 :max-weight (* 64 1024 1024)            ; LRU bound on total weight
 :weigher (lambda (k v) (declare (ignore k)) (length v))
 :on-evict (lambda (k v reason) ...))    ; reason :size or :expired
```

- Every put (`cache-put`, `cache-incr`, `cache-cas`) and `cache-stats` first drops all expired entries, as cachetools `TTLCache` does on set and `len`. So `:entries` / `:weight` count live entries only, and `:expirations` / `on-evict :expired` fire once per dropped entry. An expiry-ordered heap keeps this O(1) when nothing has expired and O(log n) per expired entry. `cache-get` drops only the key it reads.
- A put that would pass a bound then drops the least recently used entries (`cache-get` hits and puts count as use). Same choices as cachetools `LRUCache` / `TTLCache` 8.0.5, overwrite with a heavier value included.
- One entry over the bound alone signals `cache-entry-too-large` (cachetools' "value too large"); nothing changes. Restart `continue` skips the store.
- `on-evict` runs after the lock is released, so it may use the cache.
- `cache-get` returns a second value, `t` when the key was present.
- `(cache-stats c)` → `(:hits :misses :evictions :expirations :entries :weight)`; `cache-reset-stats` zeroes the counters. `cache-backend-redis` 0.6.0 gives `(:hits :misses)`, counted in the client. A backend without counters returns `nil`.

## Metrics

`cache-protocol/telemetry` (0.5.0) puts `cache-stats` on the metrics page of [telemetry-protocol](https://github.com/egao1980/telemetry-protocol). It is a system of its own, so a cache alone does not load telemetry-protocol.

```lisp
(asdf:load-system "cache-protocol/telemetry")

(defvar *caches* (stack-cache-telemetry:make-cache-collector))
(stack-telemetry:register-collector stack-telemetry:*telemetry-backend* *caches*) ; an aggregating backend
(stack-cache-telemetry:watch-cache *caches* "users" *user-cache*)
;; cache_hits_total{cache="users"} 2.0
```

- Counters `cache_hits`, `cache_misses`, `cache_evictions`, `cache_expirations`; gauges `cache_entries`, `cache_weight`. One label, `cache`: the name you gave.
- **No key and no value of a cache is in the metrics.** They can be private. The name is visible to whoever reads the page.
- The numbers are read when the page is, so an operation on the cache costs nothing more. That read drops expired entries, as every `cache-stats` does, and calls `on-evict` for them.
- One collector for all caches. It keeps a cache alive until `unwatch-cache`.
- A store whose `cache-stats` is `nil` is left out. A Redis cache (cache-backend-redis 0.6.0) shows its hits and misses; the rest is the server's.

## Memoize

```lisp
(stack-cache:defmemo (fib :max-entries 128) (n)
  (if (< n 2) n (+ (fib (- n 1)) (fib (- n 2)))))

(stack-cache:memoize #'fetch :cache redis-cache :key #'princ-to-string :ttl 60)
;; → (values wrapper cache)
```

- `memoize` and `defmemo` signal `cache-error` up front when `cache-preserves-values-p` is false. With Redis, use cache-backend-redis 0.5.1 or later and choose a serializer that preserves your result types.
- Existing Lisp stores default to true. Backends that coerce results to text must specialize `cache-preserves-values-p` to return `nil` in that mode.
- `:key` maps the arguments to the cache key (default `list`). `:ttl` goes to `cache-put`.
- `defmemo` options: `:cache` (a form), or `:max-entries` / `:max-weight` / `:weigher` / `:on-evict` for its own in-memory cache (default unbounded). `(memo-cache 'fib)` returns it.
- A too-large result is returned, not stored (as `cachetools.cached`). A `nil` result is cached only by stores that return `cache-get`'s second value.
- Thread-safe; concurrent misses on one key may each call the function.

Parity: `tests/parity/record_cachetools.py` records 69 seeded runs (cachetools `LRUCache` / `TTLCache`, `functools.lru_cache`, `cachetools.cached`) into `tests/parity/cachetools.sexp`; `tests/parity-test.lisp` replays them and compares every result, hits, misses, evictions and final LRU contents, and for the `TTLCache` len cases `:entries` and `:expirations` after each put against `len(cache)` and the entries `expire()` purged. 69 of 69 agree.

Conditions: `cache-error` (slots `key`, `message`) → `cache-cas-mismatch` (`expected`, `actual`), `cache-entry-too-large` (`weight`, `max-entries`, `max-weight`), `cache-connection-error` (`cause`; signalled by network backends).

## License

MIT — see [LICENSE](LICENSE).
