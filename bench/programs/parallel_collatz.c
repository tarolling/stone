#include <pthread.h>
#include <stdatomic.h>
#include <stdio.h>
#include <stdlib.h>
#include <unistd.h>

#define PARTS 64

static long limit, size;
static long best[PARTS], best_start[PARTS];
static atomic_long next_part;

static long chain(long n) {
    long steps = 0;
    while (n != 1) {
        if (n % 2 == 0)
            n /= 2;
        else
            n = 3 * n + 1;
        steps++;
    }
    return steps;
}

/* each thread takes the next part until none is left */
static void *work(void *unused) {
    (void)unused;
    for (;;) {
        long p = atomic_fetch_add(&next_part, 1);
        if (p >= PARTS)
            return NULL;
        long lo = p * size < 1 ? 1 : p * size;
        long hi = (p + 1) * size > limit ? limit : (p + 1) * size;
        long b = 0, bs = 0;
        for (long start = lo; start < hi; start++) {
            long steps = chain(start);
            if (steps > b) {
                b = steps;
                bs = start;
            }
        }
        best[p] = b;
        best_start[p] = bs;
    }
}

int main(int argc, char **argv) {
    (void)argc;
    limit = atol(argv[1]);
    size = (limit + PARTS - 1) / PARTS;
    long threads = sysconf(_SC_NPROCESSORS_ONLN);
    pthread_t *ids = malloc(threads * sizeof *ids);
    for (long i = 0; i < threads; i++)
        pthread_create(&ids[i], NULL, work, NULL);
    for (long i = 0; i < threads; i++)
        pthread_join(ids[i], NULL);
    long b = 0, bs = 0;
    for (int p = 0; p < PARTS; p++) {
        if (best[p] > b) {
            b = best[p];
            bs = best_start[p];
        }
    }
    printf("%ld\n", bs);
    free(ids);
    return 0;
}
