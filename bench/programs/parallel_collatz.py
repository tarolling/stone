import sys
from multiprocessing import Pool

PARTS = 64


def chain(n):
    steps = 0
    while n != 1:
        if n % 2 == 0:
            n //= 2
        else:
            n = 3 * n + 1
        steps += 1
    return steps


def longest(bounds):
    """The longest chain of the starts from lo up to hi, and its first start."""
    lo, hi = bounds
    best = 0
    best_start = 0
    for start in range(lo, hi):
        steps = chain(start)
        if steps > best:
            best = steps
            best_start = start
    return best, best_start


def main():
    limit = int(sys.argv[1])
    size = (limit + PARTS - 1) // PARTS
    parts = [(max(p * size, 1), min((p + 1) * size, limit)) for p in range(PARTS)]
    with Pool() as pool:
        found = pool.map(longest, parts)
    best = 0
    best_start = 0
    for steps, start in found:
        if steps > best:
            best = steps
            best_start = start
    print(best_start)


if __name__ == "__main__":
    main()
