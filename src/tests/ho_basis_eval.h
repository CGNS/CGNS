/*
 * Reference basis evaluator for CPEX-0045 high-order interpolation.
 *
 * Test-side code, not library API: it evaluates the interpolation a file
 * describes, from what the file stores, so the Compliance Tests of the CPEX
 * can be applied to a written file.
 *
 *  - Lagrange (ParametricLagrange, IsoParametric): the basis is built from
 *    the stored control points.  The function space is identified from the
 *    basic element shape, the degree p and the stored point count: the
 *    complete space of the shape, or one of the admitted incomplete spaces
 *    (QUAD and HEXA edge serendipity, HEXA face serendipity, PENTA_15,
 *    PYRA_13).  With V_ij = psi_j(u_i), lambda_i(u) = sum_j (V^-1)_ji psi_j(u).
 *    The generators psi_j are products of Legendre polynomials over an
 *    exponent set that is downward closed in each coordinate, so they span
 *    the same space as the monomials of the CPEX while keeping V well
 *    conditioned.  The pyramid uses the rational space
 *    span{ (u/(1-z))^i (v/(1-z))^j (1-z)^K : max(i,j) <= K <= p },
 *    z = (1+w)/2, of Bergot, Cohen and Durufle; PYRA_13 drops (2,2,2).
 *    Space-time: psi_j(u) * P_h(tau), h = 0..q, with tau the last row of
 *    the stored points.
 *  - Modal (ParametricMonomialsPascal, CartesianMonomialsPascal): the Pascal
 *    traversal of the CPEX, space-time index h*C(p+d,d)+k.
 *  - Cartesian: barycentre of the principal vertices or the recorded
 *    ExpansionOrigin, recorded CharacteristicLength (rank 1 or 2), tau from
 *    the recorded TimeSlab.
 *
 * Reference domains: BAR/QUAD/HEXA [-1,1]^d; TRI u,v >= -1, u+v <= 0;
 * TETRA u,v,w >= -1, u+v+w <= -1; PENTA = TRI x [-1,1];
 * PYRA -1 <= w <= 1, |u|,|v| <= (1-w)/2.
 */
#ifndef HO_BASIS_EVAL_H
#define HO_BASIS_EVAL_H

#include <math.h>
#include <stdlib.h>
#include <string.h>

enum { HOE_BAR = 1, HOE_TRI, HOE_QUAD, HOE_TETRA, HOE_PYRA, HOE_PENTA, HOE_HEXA };
enum { HOE_COMPLETE = 0, HOE_EDGE = 1, HOE_FACE = 2 };

#define HOE_MAXN 256

static int hoe_dim(int shape)
{
    switch (shape) {
    case HOE_BAR: return 1;
    case HOE_TRI: case HOE_QUAD: return 2;
    default: return 3;
    }
}

static const char *hoe_shape_name(int shape)
{
    static const char *nm[] = {"?", "BAR", "TRI", "QUAD", "TETRA", "PYRA", "PENTA", "HEXA"};
    return (shape >= HOE_BAR && shape <= HOE_HEXA) ? nm[shape] : nm[0];
}

/* Number of principal vertices: the node count of the linear element. */
static int hoe_nprincipal(int shape)
{
    static const int nv[] = {0, 2, 3, 4, 4, 5, 6, 8};
    return (shape >= HOE_BAR && shape <= HOE_HEXA) ? nv[shape] : 0;
}

/* ------------------------------------------------------------------ */
/* Function spaces                                                     */
/* ------------------------------------------------------------------ */

typedef struct {
    int shape, p, kind, n;
    int e[HOE_MAXN][3];
} hoe_space;

static void hoe_add(hoe_space *s, int i, int j, int k)
{
    s->e[s->n][0] = i;
    s->e[s->n][1] = j;
    s->e[s->n][2] = k;
    s->n++;
}

/* Fill the exponent set of (shape, p, kind).  Returns its dimension, or 0
 * where the CPEX defines no such space. */
static int hoe_space_build(hoe_space *s, int shape, int p, int kind)
{
    int i, j, k, lo;

    memset(s, 0, sizeof(*s));
    s->shape = shape;
    s->p = p;
    s->kind = kind;
    if (p < 0 || p > 4) return 0;
    if (p <= 1) kind = s->kind = HOE_COMPLETE;
    if (kind != HOE_COMPLETE) {
        int ok = (shape == HOE_QUAD && kind == HOE_EDGE) ||
                 (shape == HOE_HEXA) ||
                 ((shape == HOE_PENTA || shape == HOE_PYRA) &&
                  kind == HOE_EDGE && p == 2);
        if (!ok) return 0;
    }
    switch (shape) {
    case HOE_BAR:
        for (i = 0; i <= p; i++) hoe_add(s, i, 0, 0);
        break;
    case HOE_QUAD:
        for (j = 0; j <= p; j++)
            for (i = 0; i <= p; i++)
                if (kind == HOE_COMPLETE || i <= 1 || j <= 1) hoe_add(s, i, j, 0);
        break;
    case HOE_HEXA:
        for (k = 0; k <= p; k++)
            for (j = 0; j <= p; j++)
                for (i = 0; i <= p; i++) {
                    lo = (i <= 1) + (j <= 1) + (k <= 1);
                    if (kind == HOE_COMPLETE || (kind == HOE_EDGE && lo >= 2) ||
                        (kind == HOE_FACE && lo >= 1))
                        hoe_add(s, i, j, k);
                }
        break;
    case HOE_TRI:
        for (j = 0; j <= p; j++)
            for (i = 0; i + j <= p; i++) hoe_add(s, i, j, 0);
        break;
    case HOE_TETRA:
        for (k = 0; k <= p; k++)
            for (j = 0; j + k <= p; j++)
                for (i = 0; i + j + k <= p; i++) hoe_add(s, i, j, k);
        break;
    case HOE_PENTA:
        for (k = 0; k <= p; k++)
            for (j = 0; j <= p; j++)
                for (i = 0; i + j <= p; i++)
                    if (kind == HOE_COMPLETE || k <= 1 || i + j <= 1)
                        hoe_add(s, i, j, k);
        break;
    case HOE_PYRA:
        /* (i, j, K): (u/(1-z))^i (v/(1-z))^j (1-z)^K, max(i,j) <= K <= p */
        for (k = 0; k <= p; k++)
            for (j = 0; j <= k; j++)
                for (i = 0; i <= k; i++)
                    if (kind == HOE_COMPLETE || !(i == 2 && j == 2 && k == 2))
                        hoe_add(s, i, j, k);
        break;
    default:
        return 0;
    }
    return s->n;
}

/* Dimension of the space, without building it; 0 where undefined. */
static int hoe_space_dim(int shape, int p, int kind)
{
    hoe_space s;
    return hoe_space_build(&s, shape, p, kind);
}

/* Legendre polynomials P_0..P_n at x. */
static void hoe_legendre(int n, double x, double *P)
{
    int k;
    P[0] = 1.0;
    if (n >= 1) P[1] = x;
    for (k = 1; k < n; k++)
        P[k + 1] = ((2.0 * k + 1.0) * x * P[k] - k * P[k - 1]) / (k + 1.0);
}

/* Generators of the space at u (dim coordinates). */
static void hoe_space_eval(const hoe_space *s, const double *u, double *psi)
{
    double Pu[8], Pv[8], Pw[8];
    int m, d = hoe_dim(s->shape);

    if (s->shape == HOE_PYRA) {
        const double om = 1.0 - 0.5 * (1.0 + u[2]); /* 1 - zeta */
        const int apex = om < 1e-14;
        const double a = apex ? 0.0 : u[0] / om, b = apex ? 0.0 : u[1] / om;
        hoe_legendre(s->p, a, Pu);
        hoe_legendre(s->p, b, Pv);
        for (m = 0; m < s->n; m++) {
            if (apex) psi[m] = (s->e[m][2] == 0) ? 1.0 : 0.0;
            else psi[m] = Pu[s->e[m][0]] * Pv[s->e[m][1]] * pow(om, s->e[m][2]);
        }
        return;
    }
    hoe_legendre(s->p, u[0], Pu);
    if (d > 1) hoe_legendre(s->p, u[1], Pv); else Pv[0] = 1.0;
    if (d > 2) hoe_legendre(s->p, u[2], Pw); else Pw[0] = 1.0;
    for (m = 0; m < s->n; m++)
        psi[m] = Pu[s->e[m][0]] * Pv[s->e[m][1]] * Pw[s->e[m][2]];
}

/* Whether u lies in the closed reference domain, within tol. */
static int hoe_in_domain(int shape, const double *u, double tol)
{
    int k, d = hoe_dim(shape);
    double h;
    for (k = 0; k < d; k++)
        if (u[k] < -1.0 - tol || u[k] > 1.0 + tol) return 0;
    switch (shape) {
    case HOE_TRI: case HOE_PENTA: return u[0] + u[1] <= tol;
    case HOE_TETRA: return u[0] + u[1] + u[2] <= -1.0 + tol;
    case HOE_PYRA:
        h = 0.5 * (1.0 - u[2]);
        return fabs(u[0]) <= h + tol && fabs(u[1]) <= h + tol;
    default: return 1;
    }
}

/* ------------------------------------------------------------------ */
/* Equispaced node sets                                                */
/* ------------------------------------------------------------------ */

/* The equispaced node set on which the space (shape, p, kind) is
 * unisolvent.  pts holds dim coordinates per point, point-major; returns
 * the count.  The CPEX implies no point order; this one is lattice order. */
static int hoe_equispaced(int shape, int p, int kind, double *pts)
{
    int i, j, k, n = 0, d = hoe_dim(shape), on;
    double z, om;

    if (p <= 1) kind = HOE_COMPLETE;
#define HOE_PUT(a, b, c) do { pts[n * d] = (a); if (d > 1) pts[n * d + 1] = (b); \
                              if (d > 2) pts[n * d + 2] = (c); n++; } while (0)
#define HOE_X(i, q) ((q) ? -1.0 + 2.0 * (double)(i) / (double)(q) : 0.0)
    switch (shape) {
    case HOE_BAR:
        for (i = 0; i <= p; i++) HOE_PUT(HOE_X(i, p), 0, 0);
        break;
    case HOE_QUAD:
        for (j = 0; j <= p; j++)
            for (i = 0; i <= p; i++) {
                on = (i == 0 || i == p) + (j == 0 || j == p);
                if (kind == HOE_COMPLETE || on >= 1) HOE_PUT(HOE_X(i, p), HOE_X(j, p), 0);
            }
        break;
    case HOE_HEXA:
        for (k = 0; k <= p; k++)
            for (j = 0; j <= p; j++)
                for (i = 0; i <= p; i++) {
                    on = (i == 0 || i == p) + (j == 0 || j == p) + (k == 0 || k == p);
                    if (kind == HOE_COMPLETE || (kind == HOE_EDGE && on >= 2) ||
                        (kind == HOE_FACE && on >= 1))
                        HOE_PUT(HOE_X(i, p), HOE_X(j, p), HOE_X(k, p));
                }
        break;
    case HOE_TRI:
        for (j = 0; j <= p; j++)
            for (i = 0; i + j <= p; i++) HOE_PUT(HOE_X(i, p), HOE_X(j, p), 0);
        break;
    case HOE_TETRA:
        for (k = 0; k <= p; k++)
            for (j = 0; j + k <= p; j++)
                for (i = 0; i + j + k <= p; i++)
                    HOE_PUT(HOE_X(i, p), HOE_X(j, p), HOE_X(k, p));
        break;
    case HOE_PENTA:
        for (k = 0; k <= p; k++)
            for (j = 0; j <= p; j++)
                for (i = 0; i + j <= p; i++) {
                    /* PENTA_15: the six-node triangles at w = -1, +1 and the
                     * three vertical mid-edge nodes */
                    if (kind == HOE_EDGE && k == 1 &&
                        !((i == 0 && j == 0) || (i == p && j == 0) || (i == 0 && j == p)))
                        continue;
                    HOE_PUT(HOE_X(i, p), HOE_X(j, p), HOE_X(k, p));
                }
        break;
    case HOE_PYRA:
        /* layer k at zeta = k/p carries the (p-k+1)^2 lattice of its square */
        for (k = 0; k <= p; k++) {
            int m = p - k;
            z = (double)k / (double)p;
            om = 1.0 - z;
            for (j = 0; j <= m; j++)
                for (i = 0; i <= m; i++) {
                    if (kind == HOE_EDGE && k == 0 && i == 1 && j == 1) continue; /* PYRA_13 */
                    HOE_PUT(om * HOE_X(i, m), om * HOE_X(j, m), 2.0 * z - 1.0);
                }
        }
        break;
    default:
        return 0;
    }
#undef HOE_PUT
#undef HOE_X
    return n;
}

/* ------------------------------------------------------------------ */
/* Dense LU with partial pivoting                                      */
/* ------------------------------------------------------------------ */

/* Factor the n x n row-major matrix A in place.  Returns 0, or 1 if a
 * pivot is below tiny * (largest entry of A). */
static int hoe_lu(int n, double *A, int *piv)
{
    int i, j, k, r;
    double amax = 0.0, t;

    for (i = 0; i < n * n; i++)
        if (fabs(A[i]) > amax) amax = fabs(A[i]);
    for (k = 0; k < n; k++) {
        r = k;
        for (i = k + 1; i < n; i++)
            if (fabs(A[i * n + k]) > fabs(A[r * n + k])) r = i;
        piv[k] = r;
        if (fabs(A[r * n + k]) <= 1e-13 * amax) return 1;
        if (r != k)
            for (j = 0; j < n; j++) {
                t = A[k * n + j]; A[k * n + j] = A[r * n + j]; A[r * n + j] = t;
            }
        for (i = k + 1; i < n; i++) {
            A[i * n + k] /= A[k * n + k];
            for (j = k + 1; j < n; j++) A[i * n + j] -= A[i * n + k] * A[k * n + j];
        }
    }
    return 0;
}

static void hoe_lu_solve(int n, const double *LU, const int *piv, double *b)
{
    int i, j;
    double t;
    for (i = 0; i < n; i++)
        if (piv[i] != i) { t = b[i]; b[i] = b[piv[i]]; b[piv[i]] = t; }
    for (i = 0; i < n; i++)
        for (j = 0; j < i; j++) b[i] -= LU[i * n + j] * b[j];
    for (i = n - 1; i >= 0; i--) {
        for (j = i + 1; j < n; j++) b[i] -= LU[i * n + j] * b[j];
        b[i] /= LU[i * n + i];
    }
}

/* ------------------------------------------------------------------ */
/* Lagrange basis from stored control points                           */
/* ------------------------------------------------------------------ */

typedef struct {
    hoe_space s;
    int q, ns, n, d;  /* temporal degree, spatial count, total count, dim */
    double *LU;       /* n x n, factor of V^T */
    int piv[HOE_MAXN];
} hoe_lagrange;

/* Identify the space from (shape, p, q, npts): npts/(q+1) must be the
 * dimension of the complete space or of an admitted incomplete one.
 * Returns the kind, or -1. */
static int hoe_identify(int shape, int p, int q, int npts)
{
    int ns, kind;
    if (q < 0 || npts <= 0 || npts % (q + 1)) return -1;
    ns = npts / (q + 1);
    for (kind = HOE_COMPLETE; kind <= HOE_FACE; kind++)
        if (hoe_space_dim(shape, p, kind) == ns) return kind;
    return -1;
}

static void hoe_lagrange_free(hoe_lagrange *L)
{
    free(L->LU);
    L->LU = NULL;
}

/* Generators of the (space-)time space at (u, tau). */
static void hoe_lagrange_gen(const hoe_lagrange *L, const double *u, double tau, double *psi)
{
    double sp[HOE_MAXN], Pt[8];
    int h, j;
    hoe_space_eval(&L->s, u, sp);
    hoe_legendre(L->q, tau, Pt);
    for (h = 0; h <= L->q; h++)
        for (j = 0; j < L->ns; j++) psi[h * L->ns + j] = sp[j] * Pt[h];
}

/* Build the basis from npts stored points.  cols[c] is the c-th row of
 * LagrangeControlPoints (u, v, w as the dimension needs, then tau when
 * q > 0), each npts long.  Returns 0, or 1 when no space matches the count
 * or the points are not unisolvent for it. */
static int hoe_lagrange_init(hoe_lagrange *L, int shape, int p, int q, int npts,
                             const double *const *cols)
{
    int i, j, c, kind = hoe_identify(shape, p, q, npts);
    double u[3] = {0, 0, 0}, tau, psi[HOE_MAXN];

    memset(L, 0, sizeof(*L));
    if (kind < 0 || npts > HOE_MAXN) return 1;
    hoe_space_build(&L->s, shape, p, kind);
    L->q = q;
    L->ns = L->s.n;
    L->n = npts;
    L->d = hoe_dim(shape);
    L->LU = (double *)malloc((size_t)npts * npts * sizeof(double));
    if (!L->LU) return 1;
    for (i = 0; i < npts; i++) {
        for (c = 0; c < L->d; c++) u[c] = cols[c][i];
        tau = q ? cols[L->d][i] : 0.0;
        hoe_lagrange_gen(L, u, tau, psi);
        for (j = 0; j < npts; j++) L->LU[j * npts + i] = psi[j]; /* V^T */
    }
    if (hoe_lu(npts, L->LU, L->piv)) {
        hoe_lagrange_free(L);
        return 1;
    }
    return 0;
}

/* lambda_1..lambda_N at (u, tau): solves V^T lambda = psi(u, tau). */
static void hoe_lagrange_eval(const hoe_lagrange *L, const double *u, double tau, double *lam)
{
    hoe_lagrange_gen(L, u, tau, lam);
    hoe_lu_solve(L->n, L->LU, L->piv, lam);
}

/* ------------------------------------------------------------------ */
/* Modal Pascal bases                                                  */
/* ------------------------------------------------------------------ */

static int hoe_binom(int n, int k)
{
    int i, r = 1;
    if (k < 0 || k > n) return 0;
    for (i = 1; i <= k; i++) r = r * (n - k + i) / i;
    return r;
}

/* Spatial Pascal count C(p+d, d). */
static int hoe_pascal_count(int d, int p) { return hoe_binom(p + d, d); }

/* Exponents of the k-th spatial monomial of the CPEX traversal. */
static int hoe_pascal_exponents(int d, int p, int idx, int *ex)
{
    int i, j, k, n = 0;
    ex[0] = ex[1] = ex[2] = 0;
    for (i = 0; i <= p; i++) {
        if (d == 1) {
            if (n++ == idx) { ex[0] = i; return 0; }
            continue;
        }
        for (j = 0; j <= i; j++) {
            if (d == 2) {
                if (n++ == idx) { ex[0] = i - j; ex[1] = j; return 0; }
                continue;
            }
            for (k = 0; k <= i - j; k++)
                if (n++ == idx) { ex[0] = i - j - k; ex[1] = k; ex[2] = j; return 0; }
        }
    }
    return 1;
}

/* Index of the spatial monomial with exponents ex, or -1. */
static int hoe_pascal_index(int d, int p, const int *ex)
{
    int m, e[3], n = hoe_pascal_count(d, p);
    for (m = 0; m < n; m++) {
        hoe_pascal_exponents(d, p, m, e);
        if (e[0] == ex[0] && (d < 2 || e[1] == ex[1]) && (d < 3 || e[2] == ex[2])) return m;
    }
    return -1;
}

/* All C(p+d,d)*(q+1) space-time monomials at (x, tau), CPEX order:
 * index h*C(p+d,d) + k is tau^h times spatial monomial k. */
static int hoe_pascal_eval(int d, int p, int q, const double *x, double tau, double *phi)
{
    int h, m, c, e[3], n = hoe_pascal_count(d, p);
    double v, th = 1.0;
    for (h = 0; h <= q; h++) {
        for (m = 0; m < n; m++) {
            hoe_pascal_exponents(d, p, m, e);
            v = th;
            for (c = 0; c < d; c++) v *= pow(x[c], e[c]);
            phi[h * n + m] = v;
        }
        th *= tau;
    }
    return n * (q + 1);
}

/* Sum of coefficients times the modal basis at (x, tau). */
static double hoe_modal_value(int d, int p, int q, const double *coef, const double *x, double tau)
{
    double phi[HOE_MAXN], f = 0.0;
    int m, n = hoe_pascal_eval(d, p, q, x, tau, phi);
    for (m = 0; m < n; m++) f += coef[m] * phi[m];
    return f;
}

/* ------------------------------------------------------------------ */
/* Cartesian element frame and time                                    */
/* ------------------------------------------------------------------ */

/* Barycentre R^e: mean of the first nprin nodes of the element.  X holds
 * the element's node coordinates, phys per node. */
static void hoe_barycentre(int phys, int nprin, const double *X, double *R)
{
    int i, c;
    for (c = 0; c < phys; c++) {
        R[c] = 0.0;
        for (i = 0; i < nprin; i++) R[c] += X[i * phys + c];
        R[c] /= nprin;
    }
}

/* Half extent along each axis over the first nprin nodes, the per-axis
 * choice the CPEX recommends.  A writer records what it used; a reader
 * never calls this. */
static void hoe_half_extent(int phys, int nprin, const double *X, double *h)
{
    int i, c;
    double lo, hi;
    for (c = 0; c < phys; c++) {
        lo = hi = X[c];
        for (i = 1; i < nprin; i++) {
            if (X[i * phys + c] < lo) lo = X[i * phys + c];
            if (X[i * phys + c] > hi) hi = X[i * phys + c];
        }
        h[c] = 0.5 * (hi - lo);
    }
}

/* Normalised element-local coordinates of the physical point P: origin R,
 * recorded factors h (nscale 1: isotropic h[0]; nscale phys: per axis). */
static void hoe_cartesian(int phys, const double *P, const double *R,
                          int nscale, const double *h, double *xi)
{
    int c;
    for (c = 0; c < phys; c++) xi[c] = (P[c] - R[c]) / (nscale == 1 ? h[0] : h[c]);
}

/* Parametric time of physical time T in the recorded slab [T_n, T_n+1]. */
static double hoe_tau(double T, const double *slab)
{
    return (2.0 * T - (slab[0] + slab[1])) / (slab[1] - slab[0]);
}

#endif /* HO_BASIS_EVAL_H */
