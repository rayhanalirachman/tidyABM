/*
 * Long-double reductions for tidyABM's Rust engine (migration phase 2).
 *
 * R documents that sum() accumulates in a long double where the platform has a
 * wider one and that mean() refines its first estimate with a second pass. Rust
 * has no long double, so these few loops are written in C and called from Rust.
 * Where long double is a plain double (arm64 macOS and Windows) they reduce to
 * ordinary double loops. Written for tidyABM from that documented behaviour and
 * checked against R by differential tests (tests/testthat/test-rust-reduce.R); no
 * code here comes from R's sources.
 *
 * Every loop adds left to right, the order the result depends on. No R headers:
 * NA handling that needs R's NA bit patterns stays on the Rust side.
 */
#include <float.h>
#include <math.h>
#include <stddef.h>
#include <stdlib.h>

typedef long double ldouble;

/* sizeof(long double) of the compiler that built the package (8 or 16 bytes). */
int tidyabm_ld_bytes(void) { return (int) sizeof(ldouble); }

/* x != x is true only for NaN, which includes R's NA_real_. */
static int is_nan(double v) { return v != v; }

static int is_finite(ldouble v) { return v == v && v - v == 0; }

/* The mean of nothing: 0/0 computed at run time, so its NaN has the hardware's
   sign bit (set on x86_64, clear on arm64), as R's mean() of an empty vector.
   volatile stops the compiler folding it into a NaN constant of its own choice. */
static double empty_mean(void) {
    volatile ldouble zero = 0;
    return (double) (zero / zero);
}

/* sum(x, na.rm = narm) of a double vector. */
double tidyabm_ld_sum(const double *x, ptrdiff_t n, int narm) {
    ldouble s = 0;
    for (ptrdiff_t i = 0; i < n; i++)
        if (!narm || !is_nan(x[i])) s += x[i];
    return (double) s;
}

/* prod(x, na.rm = narm) of a double vector (integers arrive as doubles). */
double tidyabm_ld_prod(const double *x, ptrdiff_t n, int narm) {
    ldouble s = 1;
    for (ptrdiff_t i = 0; i < n; i++)
        if (!narm || !is_nan(x[i])) s *= x[i];
    return (double) s;
}

/*
 * mean(x) of a double vector without NA removal (mean.default removes them first).
 * n may be 0.
 * The first pass is sum / n, corrected by the mean of the residuals when finite.
 * When the sum overflows although the mean would not, both passes are redone on
 * values divided by n first. (The scaled variant was singled out by differential
 * tests against R: 300 of 300 overflowing vectors identical.)
 */
double tidyabm_ld_mean(const double *x, ptrdiff_t n) {
    ldouble s = 0, t = 0;
    if (n == 0) return empty_mean();
    for (ptrdiff_t i = 0; i < n; i++) s += x[i];
    s /= n;
    if (is_finite(s)) {
        for (ptrdiff_t i = 0; i < n; i++) t += x[i] - s;
        return (double) (s + t / n);
    }
    s = 0;
    for (ptrdiff_t i = 0; i < n; i++) s += x[i] / n;
    if (is_finite(s)) {
        for (ptrdiff_t i = 0; i < n; i++) t += (x[i] - s) / n;
        s += t;
    }
    return (double) s;
}

/* mean(x) of an integer vector known to hold no NA (n may be 0). */
double tidyabm_ld_mean_int(const int *x, ptrdiff_t n) {
    if (n == 0) return empty_mean();
    ldouble s = 0;
    for (ptrdiff_t i = 0; i < n; i++) s += x[i];
    return (double) (s / n);
}

/* cumsum(x) of a double vector into out. */
void tidyabm_ld_cumsum(const double *x, double *out, ptrdiff_t n) {
    ldouble s = 0;
    for (ptrdiff_t i = 0; i < n; i++) {
        s += x[i];
        out[i] = (double) s;
    }
}

/* cumprod(x) of a double vector into out. */
void tidyabm_ld_cumprod(const double *x, double *out, ptrdiff_t n) {
    ldouble s = 1;
    for (ptrdiff_t i = 0; i < n; i++) {
        s *= x[i];
        out[i] = (double) s;
    }
}

/* The first pass of a mean, then the mean of the residuals where it is finite;
   kept as a double. */
static double two_pass_mean(const double *x, ptrdiff_t n) {
    ldouble s = 0, t = 0;
    for (ptrdiff_t i = 0; i < n; i++) s += x[i];
    s /= n;
    if (!is_finite((double) s)) return (double) s;
    for (ptrdiff_t i = 0; i < n; i++) t += x[i] - s;
    return (double) (s + t / n);
}

/*
 * var(x) and var(x, y) of vectors without NaN, n >= 2: the products of the
 * deviations from the two means accumulated and divided by n - 1 (the denominator
 * ?var gives). The last bit depends on which multiplies are fused with their add.
 * R for Apple silicon (differential tests, R 4.6.1) rounds each product on its own
 * for the first 8 * (n / 8) rows and fuses the rest, which is spelled out so that it
 * does not depend on the flags this file is built with (pkgload builds with -O0).
 * Elsewhere the deviations from the (double) means and their products are long
 * double, the form that gives R's values on x86_64 (R 4.6.2); where long double is
 * a double this is the plain loop, built with R's own flags.
 */
double tidyabm_ld_cov(const double *x, const double *y, ptrdiff_t n) {
#if defined(__APPLE__) && defined(__aarch64__)
#pragma STDC FP_CONTRACT OFF
#endif
    double mx = two_pass_mean(x, n), my = x == y ? mx : two_pass_mean(y, n);
    ldouble s = 0;
#if defined(__APPLE__) && defined(__aarch64__)
    ptrdiff_t whole = n - n % 8;
    for (ptrdiff_t i = 0; i < whole; i++) {
        double p = (x[i] - mx) * (y[i] - my);
        s += p;
    }
    for (ptrdiff_t i = whole; i < n; i++) s = fma(x[i] - mx, y[i] - my, (double) s);
#else
    for (ptrdiff_t i = 0; i < n; i++) s += (x[i] - (ldouble) mx) * (y[i] - (ldouble) my);
#endif
    return (double) (s / (n - 1));
}

/*
 * var(x, na.rm = TRUE): the same over the values of x that are not NaN, skipped
 * where they stand (as R does even when none is missing; every multiply then fused
 * on Apple silicon). At least 2 of them.
 */
double tidyabm_ld_cov_narm(const double *x, ptrdiff_t n) {
    ldouble s = 0, t = 0, ss = 0;
    ptrdiff_t m = 0;
    for (ptrdiff_t i = 0; i < n; i++)
        if (!is_nan(x[i])) {
            s += x[i];
            m++;
        }
    s /= m;
    if (is_finite((double) s)) {
        for (ptrdiff_t i = 0; i < n; i++)
            if (!is_nan(x[i])) t += x[i] - s;
        s += t / m;
    }
    double mu = (double) s;
    for (ptrdiff_t i = 0; i < n; i++)
        if (!is_nan(x[i])) {
#if defined(__APPLE__) && defined(__aarch64__)
            ss = fma(x[i] - mu, x[i] - mu, (double) ss);
#else
            ss += (x[i] - (ldouble) mu) * (x[i] - (ldouble) mu);
#endif
        }
    return (double) (ss / (m - 1));
}

/*
 * %% and %/% of doubles (?Arithmetic: x == (x %% y) + y * (x %/% y), the sign of the
 * remainder that of y), the corner cases found by differential tests against R.
 */
/* a - floor(a / b) * b, brought into range by a second such step; *lost is set
   where R's %% warns of lost accuracy (a finite quotient beyond 1 / DBL_EPSILON). */
static inline double rem_step(double a, double b, int *lost) {
    double q = a / b;
    *lost |= (fabs(q) * DBL_EPSILON > 1) & (fabs(q) <= DBL_MAX);
    double f = floor(q);
    ldouble t = (ldouble) a - (ldouble) f * (ldouble) b;
    ldouble g = floorl(t / b);
    return (double) (t - g * b);
}

static inline double one_mod(double a, double b, int *lost) {
    if (b == 0) return NAN;
    if (fabs(b) * DBL_EPSILON > 1 && is_finite(a) && fabs(a) <= fabs(b))
        return fabs(a) == fabs(b) ? 0 : ((a < 0 && b > 0) || (b < 0 && a > 0)) ? a + b : a;
    return rem_step(a, b, lost);
}

static inline double one_div(double a, double b) {
    double q = a / b;
    if (b == 0 || !(fabs(q) * DBL_EPSILON <= 1)) return q;
    if (fabs(q) < 1) return (q < 0 || (a < 0 && b > 0) || (a > 0 && b < 0)) ? -1 : 0;
    double f = floor(q);
    ldouble t = (ldouble) a - (ldouble) f * (ldouble) b;
    ldouble g = floorl(t / b);
    return (double) (f + g);
}

/* x and y have length 1 or n. Returns 1 where R's %% warns of lost accuracy. */
int tidyabm_mod(const double *x, ptrdiff_t nx, const double *y, ptrdiff_t ny,
                double *out, ptrdiff_t n, int div) {
    int lost = 0;
    ptrdiff_t sx = nx != 1, sy = ny != 1;
    if (div)
        for (ptrdiff_t i = 0; i < n; i++) out[i] = one_div(x[i * sx], y[i * sy]);
    else if (sx && !sy && y[0] != 0 && fabs(y[0]) * DBL_EPSILON <= 1) {
        /* one ordinary divisor: a loop without branches */
        double b = y[0];
        for (ptrdiff_t i = 0; i < n; i++) out[i] = rem_step(x[i], b, &lost);
    } else
        for (ptrdiff_t i = 0; i < n; i++)
            out[i] = one_mod(x[i * sx], y[i * sy], &lost);
    return lost;
}

/*
 * Per-group sums, each group summed like sum(x[g == k]) (input order, long double):
 * g holds 1-based group codes in 1..ngroups, out has ngroups slots. Returns 0, or
 * -1 when out of memory, -2 for a code outside 1..ngroups.
 */
int tidyabm_ld_group_sum(const double *x, const int *g, ptrdiff_t n, double *out,
                         int ngroups, int narm) {
    if (ngroups < 1) return 0;
    ldouble *acc = calloc((size_t) ngroups, sizeof(ldouble));
    if (acc == NULL) return -1;
    for (ptrdiff_t i = 0; i < n; i++) {
        if (g[i] < 1 || g[i] > ngroups) {
            free(acc);
            return -2;
        }
        if (!narm || !is_nan(x[i])) acc[g[i] - 1] += x[i];
    }
    for (int k = 0; k < ngroups; k++) out[k] = (double) acc[k];
    free(acc);
    return 0;
}

/*
 * Batched per-segment sum (is_mean == 0) or mean (is_mean != 0) for chunked
 * neighbour reductions: segment s covers x[a..seg_end[s]] and writes to
 * out[seg_agent[s]]. Matches tidyabm_ld_sum / tidyabm_ld_mean bit for bit.
 */
void tidyabm_ld_seg_agg(const double *x, const size_t *seg_agent, const size_t *seg_end,
                        ptrdiff_t nseg, double *out, int narm, int is_mean) {
    size_t a = 0;
    for (ptrdiff_t s = 0; s < nseg; s++) {
        size_t b = seg_end[s];
        size_t dst = seg_agent[s];
        if (!is_mean) {
            ldouble acc = 0;
            if (!narm) {
                for (size_t k = a; k < b; k++) acc += x[k];
            } else {
                for (size_t k = a; k < b; k++) {
                    double v = x[k];
                    if (!is_nan(v)) acc += v;
                }
            }
            out[dst] = (double) acc;
        } else if (!narm) {
            out[dst] = tidyabm_ld_mean(x + a, (ptrdiff_t) (b - a));
        } else {
            ldouble m = 0, t = 0;
            ptrdiff_t cnt = 0;
            for (size_t k = a; k < b; k++) {
                double v = x[k];
                if (!is_nan(v)) {
                    m += v;
                    cnt++;
                }
            }
            if (cnt == 0) {
                out[dst] = empty_mean();
            } else {
                m /= cnt;
                if (is_finite(m)) {
                    for (size_t k = a; k < b; k++) {
                        double v = x[k];
                        if (!is_nan(v)) t += v - m;
                    }
                    out[dst] = (double) (m + t / cnt);
                } else {
                    m = 0;
                    for (size_t k = a; k < b; k++) {
                        double v = x[k];
                        if (!is_nan(v)) m += v / cnt;
                    }
                    if (is_finite(m)) {
                        for (size_t k = a; k < b; k++) {
                            double v = x[k];
                            if (!is_nan(v)) t += (v - m) / cnt;
                        }
                        m += t;
                    }
                    out[dst] = (double) m;
                }
            }
        }
        a = b;
    }
}
