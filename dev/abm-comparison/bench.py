# bench(label, run): `run(seed)` builds one model and steps it. Prints "label,ms":
# the median of 100 seeded runs, after one untimed run.
import random, time

def bench(label, run, n=100):
    seeds = random.Random(42)
    run(1)
    t = []
    for _ in range(n):
        seed = seeds.randint(1, 10000)
        t0 = time.perf_counter()
        run(seed)
        t.append(time.perf_counter() - t0)
    print(f"{label},{sorted(t)[n // 2 + n % 2 - 1] * 1e3:.3f}")
