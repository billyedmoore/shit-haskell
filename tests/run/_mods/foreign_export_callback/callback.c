#include <stdint.h>

/* The Haskell functions the program exports. */
extern int hs_square(int);
extern double scale(double, int64_t);
extern void hs_log(int64_t);
extern int64_t hs_deep(int64_t);
extern void *hs_advance(void *, int64_t);
extern unsigned char hs_is_even(int64_t);

int c_sum_squares(int n) {
    int s = 0;
    for (int i = 1; i <= n; i++) s += hs_square(i);
    return s;
}

double c_scale_twice(double x) { return scale(scale(x, 3), 2); }

void c_log_each(int64_t n) {
    for (int64_t i = 0; i < n; i++) hs_log(i);
}

/* Haskell -> C -> Haskell -> C ... */
int64_t c_deep(int64_t n) { return hs_deep(n); }

int64_t c_advance_diff(char *p) { return (char *)hs_advance(p, 5) - p; }

int c_count_even(int64_t n) {
    int k = 0;
    for (int64_t i = 0; i < n; i++) k += hs_is_even(i) ? 1 : 0;
    return k;
}
