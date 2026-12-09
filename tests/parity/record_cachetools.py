"""Record cachetools / functools reference runs for the cache-protocol parity tests.

Run from the repo root:
  uv run --with cachetools==8.0.5 python tests/parity/record_cachetools.py > tests/parity/cachetools.sexp

Seeded, so a rerun gives the same file. Each case is one plist:
  kinds :lru / :ttl   -- ops on LRUCache / TTLCache, per-op results,
                         hit / miss / eviction counts, final contents LRU -> MRU
  kinds :memo-lru / :memo-ttl -- functools.lru_cache / cachetools.cached(TTLCache):
                         per-call computed-or-not, hits, misses, final size
  kinds :ttl-len / :memo-ttl-len -- as :ttl / :memo-ttl, and each put (call)
                         also records len(cache) and the running count of
                         entries TTLCache.expire() purged (cache-protocol #8)
"""

import functools
import random
import sys

import cachetools
from cachetools import LRUCache, TTLCache


def sx(x):
    if x is None:
        return "nil"
    if isinstance(x, bool):
        return "t" if x else "nil"
    if isinstance(x, str):
        return x  # keywords are written as ":name"
    if isinstance(x, int):
        return str(x)
    if isinstance(x, (list, tuple)):
        return "(" + " ".join(sx(e) for e in x) + ")"
    raise TypeError(x)


class Clock:
    def __init__(self):
        self.now = 1000

    def __call__(self):
        return self.now


def counting(cls):
    class Counted(cls):
        evictions = 0

        def popitem(self):
            Counted.evictions += 1
            return super().popitem()

    Counted.evictions = 0
    return Counted


def counting_ttl():
    class Counted(TTLCache):
        evictions = 0
        expirations = 0

        def popitem(self):
            Counted.evictions += 1
            return super().popitem()

        def expire(self, time=None):
            gone = super().expire(time)
            Counted.expirations += len(gone)
            return gone

    return Counted


def lru_order(cache):
    if isinstance(cache, TTLCache):
        return list(cache._TTLCache__links)
    return list(cache._LRUCache__order)


def run_store(rng, kind, maxsize, weighted, ttl, nops, nkeys, maxweight):
    clock = Clock()
    if kind == ":lru":
        cls = counting(LRUCache)
        cache = cls(maxsize, getsizeof=(lambda v: v) if weighted else None)
    elif kind == ":ttl-len":
        cls = counting_ttl()
        cache = cls(maxsize, ttl, timer=clock)
    else:
        cls = counting(TTLCache)
        cache = cls(maxsize, ttl, timer=clock)
    ops, hits, misses = [], 0, 0
    for _ in range(nops):
        r = rng.random()
        k = rng.randrange(nkeys)
        if r < 0.45:
            if k in cache:
                hits += 1
                ops.append([":get", k, cache.get(k)])
            else:
                misses += 1
                ops.append([":get", k, None])
        elif r < 0.85:
            v = rng.randint(1, maxweight) if weighted else rng.randint(1, 999)
            try:
                cache[k] = v
                if kind == ":ttl-len":
                    ops.append([":put", k, v, ":ok", len(cache), cls.expirations])
                else:
                    ops.append([":put", k, v, ":ok"])
            except ValueError:
                ops.append([":put", k, v, ":too-large"])
        elif r < 0.93 or kind == ":lru":
            ops.append([":del", k, cache.pop(k, None) is not None])
        else:
            dt = rng.randint(1, ttl or 1)
            clock.now += dt
            ops.append([":tick", dt])
    if kind != ":lru":
        cache.expire()
    contents = [[k, cache[k]] for k in lru_order(cache) if k in cache]
    res = {"ops": ops, "hits": hits, "misses": misses,
           "evictions": cls.evictions, "contents": contents}
    if kind == ":ttl-len":
        res["size"] = len(cache)
        res["expirations"] = cls.expirations
    return res


def run_memo(rng, kind, maxsize, ttl, ncalls, nargs):
    clock = Clock()
    computed = []

    def f(x):
        computed.append(x)
        return x * 7 + 1

    if kind == ":memo-lru":
        g = functools.lru_cache(maxsize=maxsize)(f)
    elif kind == ":memo-ttl-len":
        cls = counting_ttl()
        g = cachetools.cached(cls(maxsize, ttl, timer=clock))(f)
    else:
        g = cachetools.cached(TTLCache(maxsize, ttl, timer=clock))(f)
    calls = []
    for _ in range(ncalls):
        if kind != ":memo-lru" and rng.random() < 0.1:
            dt = rng.randint(1, ttl)
            clock.now += dt
            calls.append([":tick", dt])
            continue
        x = rng.randrange(nargs)
        before = len(computed)
        y = g(x)
        if kind == ":memo-ttl-len":
            calls.append([":call", x, y, len(computed) > before,
                          len(g.cache), cls.expirations])
        else:
            calls.append([":call", x, y, len(computed) > before])
    n = sum(1 for c in calls if c[0] == ":call")
    misses = sum(1 for c in calls if c[0] == ":call" and c[3])
    if kind == ":memo-lru":
        info = g.cache_info()
        assert (info.hits, info.misses) == (n - misses, misses)
        size = info.currsize
    else:
        g.cache.expire()
        size = len(list(g.cache))
    res = {"ops": calls, "hits": n - misses, "misses": misses, "size": size}
    if kind == ":memo-ttl-len":
        res["expirations"] = cls.expirations
    return res


def run_memo_script(kind, maxsize, ttl, script):
    """run_memo on a fixed script of [":call", x] / [":tick", dt] steps."""
    steps = iter(script)

    class Scripted:
        def __init__(self):
            self.step = None

        def random(self):
            self.step = next(steps)
            return 0.0 if self.step[0] == ":tick" else 1.0

        def randint(self, a, b):
            return self.step[1]

        def randrange(self, n):
            return self.step[1]

    return run_memo(Scripted(), kind, maxsize, ttl, len(script), None)


def main():
    rng = random.Random(20261208)
    out = sys.stdout
    out.write(f";;; cachetools {cachetools.__version__}, python "
              f"{sys.version.split()[0]}; generated by record_cachetools.py\n")
    plans = (
        [(":lru", dict(maxsize=m, weighted=False, ttl=None))
         for m in (1, 2, 3, 4, 5, 8, 8, 16, 16, 32, 3, 6)]
        + [(":lru", dict(maxsize=m, weighted=True, ttl=None))
           for m in (5, 6, 8, 10, 12, 15, 20, 20, 30, 40, 7, 9)]
        + [(":ttl", dict(maxsize=m, weighted=False, ttl=t))
           for m, t in ((2, 3), (3, 5), (4, 2), (4, 7), (5, 10), (8, 4),
                        (8, 12), (16, 6), (16, 20), (3, 1), (6, 8), (10, 15))]
    )
    for i, (kind, p) in enumerate(plans):
        m = p["maxsize"]
        nkeys = max(3, 2 * (m if not p["weighted"] else m // 3 + 2))
        res = run_store(rng, kind, m, p["weighted"], p["ttl"], 200, nkeys,
                        maxweight=m + 2)
        case = [":name", f'"{kind[1:]}-{i:02d}"', ":kind", kind,
                ":max-entries", None if p["weighted"] else m,
                ":max-weight", m if p["weighted"] else None,
                ":ttl", p["ttl"]]
        for k in ("hits", "misses", "evictions", "contents", "ops"):
            case += [":" + k, res[k]]
        out.write(sx(case) + "\n")
    memo = ([(":memo-lru", m, None) for m in (1, 2, 4, 8, 16, 3, 5, 32)]
            + [(":memo-ttl", m, t) for m, t in ((2, 3), (4, 5), (8, 4), (8, 10),
                                                 (16, 6), (3, 2), (5, 7), (32, 9))])
    for i, (kind, m, t) in enumerate(memo):
        res = run_memo(rng, kind, m, t, 200, 2 * m + 2)
        case = [":name", f'"{kind[1:]}-{i:02d}"', ":kind", kind,
                ":max-entries", m, ":max-weight", None, ":ttl", t]
        for k in ("hits", "misses", "size", "ops"):
            case += [":" + k, res[k]]
        out.write(sx(case) + "\n")
    # cache-protocol #8: len after each set, purge counts. New seed, so the
    # cases above stay as frozen.
    rng = random.Random(20261209)
    for i, (m, t) in enumerate(((3, 2), (2, 3), (4, 5), (5, 2), (8, 4), (8, 10),
                                (16, 3), (3, 1), (6, 6), (10, 7))):
        res = run_store(rng, ":ttl-len", m, False, t, 200, 2 * m, maxweight=m + 2)
        case = [":name", f'"ttl-len-{i:02d}"', ":kind", ":ttl-len",
                ":max-entries", m, ":max-weight", None, ":ttl", t]
        for k in ("hits", "misses", "evictions", "size", "expirations",
                  "contents", "ops"):
            case += [":" + k, res[k]]
        out.write(sx(case) + "\n")
    # The cache-ttl demo: fill 3 keys, sleep past the TTL, call one again.
    demo = [":name", '"memo-ttl-len-demo"', ":kind", ":memo-ttl-len",
            ":max-entries", 3, ":max-weight", None, ":ttl", 2]
    demo_ops = [[":call", 1], [":call", 2], [":call", 3], [":tick", 3],
                [":call", 1]]
    res = run_memo_script(":memo-ttl-len", 3, 2, demo_ops)
    for k in ("hits", "misses", "size", "expirations", "ops"):
        demo += [":" + k, res[k]]
    out.write(sx(demo) + "\n")
    for i, (m, t) in enumerate(((2, 3), (3, 2), (4, 5), (8, 4), (16, 6), (5, 1))):
        res = run_memo(rng, ":memo-ttl-len", m, t, 200, 2 * m + 2)
        case = [":name", f'"memo-ttl-len-{i:02d}"', ":kind", ":memo-ttl-len",
                ":max-entries", m, ":max-weight", None, ":ttl", t]
        for k in ("hits", "misses", "size", "expirations", "ops"):
            case += [":" + k, res[k]]
        out.write(sx(case) + "\n")


if __name__ == "__main__":
    main()
