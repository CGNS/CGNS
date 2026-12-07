/*
 * test_distribution_nodes.c -- CPEX-0045 ControlPointDistribution fixtures at
 * the degrees where the named family is fully pinned down.
 *
 * test_distribution.c covers WarpAndBlend only up to p=3, and its negative
 * cases there are a [0,1]-vs-bi-unit domain error, an O(1) displacement.  On
 * the triangle at p=3 the only interior node is the centroid, and on the
 * tetrahedron there is no interior node below p=4, so the blending parameter
 * alpha has no effect at those degrees.  p=4 is the first degree at which it
 * matters: the unoptimised warp (alpha=0) moves interior nodes by ~7.2e-5 on
 * the triangle and ~7.9e-5 on the tetrahedron relative to the tabulated
 * alpha_opt (0.1001 and 0.1002), well above the 1e-8 comparison tolerance.
 * A checker that ignored alpha, or used the wrong table entry, would accept
 * the alpha=0 sets; these fixtures catch that.
 *
 * It also covers GaussLegendre, which had no fixture: the nodes are the
 * tensor product of the p+1 roots of P_{p+1} (no endpoints).  The negative
 * case stores the GLL nodes -- same count, endpoints included -- under the
 * GaussLegendre name.
 *
 * The WarpAndBlend coordinates were generated offline by an independent port
 * of Hesthaven & Warburton's Nodes2D/Nodes3D (Warpfactor, WarpShiftFace3D;
 * "Nodal Discontinuous Galerkin Methods", 2008) mapped to the bi-unit
 * reference simplex with their xytors/xyztorst, and are printed here at full
 * double precision (%.17g).  The alpha_opt triangle set reproduces
 * test_distribution.c's wb_tri4 table to round-off.
 *
 * Files written (expectations asserted by cgnscheck_* tests in CMakeLists.txt):
 *   test_dist_wb_p4_rev.cgns        TRI   p=4 alpha_opt, reversed order   pass
 *   test_dist_wb_p4_a0.cgns         TRI   p=4 alpha=0                     flag
 *   test_dist_wbtet_p4.cgns         TETRA p=4 alpha_opt                   pass
 *   test_dist_wbtet_p4_a0.cgns      TETRA p=4 alpha=0                     flag
 *   test_dist_gl_quad_p3.cgns       QUAD  p=3 roots of P_4                pass
 *   test_dist_gl_hexa_p2.cgns       HEXA  p=2 roots of P_3                pass
 *   test_dist_gl_quad_p3_gll.cgns   QUAD  p=3 GLL nodes named GL          flag
 */

#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <math.h>
#include "cgnslib.h"

static int failures = 0;

static int check(int err, const char *what)
{
    if (err) {
        fprintf(stderr, "ERROR in %s: %s\n", what, cg_get_error());
        failures++;
        return 1;
    }
    return 0;
}

/* ---- Warp & Blend, p = 4, bi-unit reference simplex ---------------- */
/* TRI: vertices (-1,-1), (1,-1), (-1,1); 15 nodes.                      */
/* TETRA: vertices (-1,-1,-1), (1,-1,-1), (-1,1,-1), (-1,-1,1); 35 nodes. */
static const double wb_tri4_a0_u[15] = {
    -1, -0.65465367070797753, 0,
    0.65465367070797709, 1, -1,
    -0.55155122356932573, 0.10310244713865144, 0.6546536707079772,
    -1, -0.55155122356932562, 0,
    -1, -0.65465367070797709, -1};
static const double wb_tri4_a0_v[15] = {
    -1, -1, -1,
    -1, -1, -0.65465367070797709,
    -0.55155122356932573, -0.55155122356932584, -0.65465367070797742,
    0, 0.10310244713865147, 0,
    0.65465367070797753, 0.65465367070797709, 1};
static const double wb_tri4_opt_u[15] = {
    -1, -0.65465367070797753, 0,
    0.65465367070797709, 1, -1,
    -0.55158350755530572, 0.10316701511061119, 0.6546536707079772,
    -1, -0.5515835075553055, 0,
    -1, -0.65465367070797709, -1};
static const double wb_tri4_opt_v[15] = {
    -1, -1, -1,
    -1, -1, -0.65465367070797709,
    -0.5515835075553055, -0.55158350755530572, -0.65465367070797742,
    0, 0.10316701511061122, 0,
    0.65465367070797753, 0.65465367070797709, 1};
static const double wb_tet4_a0_u[35] = {
    -1, -0.65465367070797731, -2.5888207661615107e-17,
    0.65465367070797731, 0.99999999999999989, -0.99999999999999989,
    -0.55155122356932573, 0.10310244713865149, 0.65465367070797709,
    -1, -0.55155122356932573, -3.2561289344201257e-17,
    -1, -0.65465367070797742, -0.99999999999999989,
    -1, -0.55155122356932584, 0.10310244713865149,
    0.65465367070797742, -1, -0.5,
    0.10310244713865147, -1.0000000000000002, -0.55155122356932584,
    -1, -1, -0.55155122356932584,
    -2.5888207661615107e-17, -1.0000000000000002, -0.55155122356932584,
    -1, -1, -0.65465367070797742,
    -1, -1};
static const double wb_tet4_a0_v[35] = {
    -1, -1, -1,
    -1, -1, -0.65465367070797709,
    -0.55155122356932584, -0.55155122356932584, -0.65465367070797709,
    -2.1294888181698658e-17, 0.10310244713865151, -2.1294888181698658e-17,
    0.65465367070797742, 0.65465367070797742, 0.99999999999999978,
    -1, -1, -1,
    -1, -0.55155122356932562, -0.5,
    -0.55155122356932562, 0.10310244713865153, 0.10310244713865153,
    0.65465367070797709, -1, -1,
    -1, -0.55155122356932573, -0.55155122356932573,
    0, -0.99999999999999978, -0.99999999999999978,
    -0.65465367070797742, -1};
static const double wb_tet4_a0_w[35] = {
    -0.99999999999999989, -0.99999999999999989, -0.99999999999999989,
    -0.99999999999999989, -0.99999999999999989, -0.99999999999999989,
    -0.99999999999999989, -0.99999999999999989, -0.99999999999999989,
    -0.99999999999999989, -0.99999999999999989, -0.99999999999999989,
    -0.99999999999999989, -0.99999999999999989, -0.99999999999999989,
    -0.65465367070797742, -0.55155122356932573, -0.55155122356932573,
    -0.65465367070797742, -0.55155122356932573, -0.49999999999999994,
    -0.55155122356932573, -0.55155122356932573, -0.55155122356932573,
    -0.65465367070797709, 0, 0.10310244713865155,
    0, 0.10310244713865155, 0.10310244713865155,
    0, 0.65465367070797709, 0.65465367070797709,
    0.65465367070797742, 1};
static const double wb_tet4_opt_u[35] = {
    -1, -0.65465367070797731, -2.5888207661615107e-17,
    0.65465367070797731, 0.99999999999999989, -0.99999999999999989,
    -0.55158357209099362, 0.10316714418198714, 0.65465367070797709,
    -1, -0.55158357209099362, -3.2561289344201257e-17,
    -1, -0.65465367070797742, -0.99999999999999989,
    -1, -0.55158357209099362, 0.10316714418198716,
    0.65465367070797742, -1, -0.5,
    0.10316714418198721, -0.99999999999999989, -0.55158357209099351,
    -1, -1, -0.55158357209099362,
    -2.5888207661615107e-17, -1, -0.55158357209099362,
    -1, -1, -0.65465367070797742,
    -1, -1};
static const double wb_tet4_opt_v[35] = {
    -1, -1, -1,
    -1, -1, -0.65465367070797709,
    -0.55158357209099351, -0.55158357209099351, -0.65465367070797709,
    -2.1294888181698658e-17, 0.10316714418198714, -2.1294888181698658e-17,
    0.65465367070797742, 0.65465367070797742, 0.99999999999999978,
    -1, -1, -1,
    -1, -0.55158357209099362, -0.5,
    -0.55158357209099362, 0.10316714418198711, 0.10316714418198711,
    0.65465367070797709, -1, -1,
    -1, -0.55158357209099351, -0.55158357209099351,
    0, -0.99999999999999978, -0.99999999999999978,
    -0.65465367070797742, -1};
static const double wb_tet4_opt_w[35] = {
    -0.99999999999999989, -0.99999999999999989, -0.99999999999999989,
    -0.99999999999999989, -0.99999999999999989, -0.99999999999999989,
    -0.99999999999999989, -0.99999999999999989, -0.99999999999999989,
    -0.99999999999999989, -0.99999999999999989, -0.99999999999999989,
    -0.99999999999999989, -0.99999999999999989, -0.99999999999999989,
    -0.65465367070797742, -0.55158357209099351, -0.55158357209099351,
    -0.65465367070797742, -0.55158357209099351, -0.49999999999999994,
    -0.55158357209099351, -0.55158357209099351, -0.55158357209099351,
    -0.65465367070797709, 0, 0.10316714418198718,
    0, 0.10316714418198718, 0.10316714418198718,
    0, 0.65465367070797709, 0.65465367070797709,
    0.65465367070797742, 1};

/* Largest distance from a point of set a to its nearest point in set b. */
static double set_distance(int n, int dim, const double *au, const double *av,
                           const double *aw, const double *bu, const double *bv,
                           const double *bw)
{
    double worst = 0.0;
    int i, j;
    for (i = 0; i < n; i++) {
        double best = -1.0;
        for (j = 0; j < n; j++) {
            double d = (au[i]-bu[j])*(au[i]-bu[j]) + (av[i]-bv[j])*(av[i]-bv[j]);
            if (dim > 2) d += (aw[i]-bw[j])*(aw[i]-bw[j]);
            if (best < 0.0 || d < best) best = d;
        }
        if (sqrt(best) > worst) worst = sqrt(best);
    }
    return worst;
}

/* Every point lies in the closed bi-unit simplex. */
static int in_simplex(int n, int dim, const double *u, const double *v,
                      const double *w)
{
    const double eps = 1.0e-12;
    int i;
    for (i = 0; i < n; i++) {
        double s = u[i] + v[i] + (dim > 2 ? w[i] : 0.0);
        if (u[i] < -1.0-eps || v[i] < -1.0-eps) return 0;
        if (dim > 2 && w[i] < -1.0-eps) return 0;
        if (s > (dim > 2 ? -1.0 : 0.0) + eps) return 0;
    }
    return 1;
}

static int write_simplex(const char *file, int dim, int p, int npts,
                         const double *u, const double *v, const double *w,
                         int reverse)
{
    double au[35], av[35], aw[35];
    int fn, B, F, si, i;

    for (i = 0; i < npts; i++) {
        int k = reverse ? npts-1-i : i;
        au[i] = u[k]; av[i] = v[k]; aw[i] = (dim > 2) ? w[k] : 0.0;
    }
    if (check(cg_open(file, CG_MODE_WRITE, &fn), file)) return 1;
    if (check(cg_base_write(fn, "Base", dim, dim, &B), "base")) return 1;
    if (check(cg_family_write(fn, B, "Fam", &F), "family")) return 1;
    if (check(cg_solution_interpolation_write(fn, B, F, dim > 2 ? "Tet" : "Tri",
              dim > 2 ? CGNS_ENUMV(TETRA_4) : CGNS_ENUMV(TRI_3), p, 0,
              CGNS_ENUMV(ParametricLagrange), &si), "sol interp")) return 1;
    if (check(cg_solution_interpolation_points_write(fn, B, F, si, npts,
              au, av, dim > 2 ? aw : NULL, NULL), "sol points")) return 1;
    if (check(cg_solution_interpolation_distribution_write(fn, B, F, si,
              CGNS_ENUMV(WarpAndBlend)), "distribution")) return 1;
    return check(cg_close(fn), "close");
}

/* Tensor-product lattice of the 1D nodes x[0..p], named dist. */
static int write_tensor(const char *file, int dim, int p, const double *x,
                        CGNS_ENUMT(ControlPointDistribution_t) dist)
{
    double qu[64], qv[64], qw[64];
    int fn, B, F, si, a, b, c, n = 0, nc = (dim > 2) ? p+1 : 1;

    for (c = 0; c < nc; c++)
        for (b = 0; b <= p; b++)
            for (a = 0; a <= p; a++) {
                qu[n] = x[a]; qv[n] = x[b]; qw[n] = (dim > 2) ? x[c] : 0.0; n++;
            }
    if (check(cg_open(file, CG_MODE_WRITE, &fn), file)) return 1;
    if (check(cg_base_write(fn, "Base", dim, dim, &B), "base")) return 1;
    if (check(cg_family_write(fn, B, "Fam", &F), "family")) return 1;
    if (check(cg_solution_interpolation_write(fn, B, F, dim > 2 ? "Hex" : "Quad",
              dim > 2 ? CGNS_ENUMV(HEXA_8) : CGNS_ENUMV(QUAD_4), p, 0,
              CGNS_ENUMV(ParametricLagrange), &si), "sol interp")) return 1;
    if (check(cg_solution_interpolation_points_write(fn, B, F, si, n,
              qu, qv, dim > 2 ? qw : NULL, NULL), "sol points")) return 1;
    if (check(cg_solution_interpolation_distribution_write(fn, B, F, si, dist),
              "distribution")) return 1;
    return check(cg_close(fn), "close");
}

/* Legendre P_n(x) by the three-term recurrence. */
static double legendre(int n, double x)
{
    double p0 = 1.0, p1 = x;
    int k;
    if (n == 0) return 1.0;
    for (k = 2; k <= n; k++) {
        double pk = ((2.0*k-1.0)*x*p1 - (k-1.0)*p0)/k;
        p0 = p1; p1 = pk;
    }
    return p1;
}

int main(void)
{
    double d;
    /* Closed forms, not a root finder: the roots of P_3 are 0, +-sqrt(3/5);
     * those of P_4 are +-sqrt(3/7 -+ (2/7) sqrt(6/5)). */
    const double g3 = sqrt(3.0/5.0);
    const double g4a = sqrt(3.0/7.0 - 2.0/7.0*sqrt(6.0/5.0));
    const double g4b = sqrt(3.0/7.0 + 2.0/7.0*sqrt(6.0/5.0));
    const double gl2[3] = { -g3, 0.0, g3 };              /* p=2: roots of P_3 */
    const double gl3[4] = { -g4b, -g4a, g4a, g4b };      /* p=3: roots of P_4 */
    const double gll3[4] = { -1.0, -1.0/sqrt(5.0), 1.0/sqrt(5.0), 1.0 };
    int i;

    printf("CPEX-0045 ControlPointDistribution at p=4 (WarpAndBlend) and GaussLegendre\n");

    /* Guard the embedded tables before writing anything from them: a typo
     * in a 17-digit literal would otherwise surface only as a confusing
     * cgnscheck result. */
    for (i = 0; i < 4; i++)
        if (fabs(legendre(4, gl3[i])) > 1.0e-14) {
            fprintf(stderr, "ERROR: gl3[%d] is not a root of P_4\n", i);
            failures++;
        }
    for (i = 0; i < 3; i++)
        if (fabs(legendre(3, gl2[i])) > 1.0e-14) {
            fprintf(stderr, "ERROR: gl2[%d] is not a root of P_3\n", i);
            failures++;
        }
    if (!in_simplex(15, 2, wb_tri4_opt_u, wb_tri4_opt_v, NULL) ||
        !in_simplex(15, 2, wb_tri4_a0_u, wb_tri4_a0_v, NULL) ||
        !in_simplex(35, 3, wb_tet4_opt_u, wb_tet4_opt_v, wb_tet4_opt_w) ||
        !in_simplex(35, 3, wb_tet4_a0_u, wb_tet4_a0_v, wb_tet4_a0_w)) {
        fprintf(stderr, "ERROR: a Warp&Blend table leaves the bi-unit simplex\n");
        failures++;
    }
    /* The negative fixtures are only meaningful if alpha moves the set by
     * far more than the 1e-8 tolerance, yet little enough that it is the
     * same construction rather than an unrelated set. */
    d = set_distance(15, 2, wb_tri4_a0_u, wb_tri4_a0_v, NULL,
                     wb_tri4_opt_u, wb_tri4_opt_v, NULL);
    printf("  TRI   p=4: alpha=0 vs alpha_opt set distance %.3e\n", d);
    if (d < 5.0e-5 || d > 1.0e-4) {
        fprintf(stderr, "ERROR: TRI alpha displacement %g outside [5e-5,1e-4]\n", d);
        failures++;
    }
    d = set_distance(35, 3, wb_tet4_a0_u, wb_tet4_a0_v, wb_tet4_a0_w,
                     wb_tet4_opt_u, wb_tet4_opt_v, wb_tet4_opt_w);
    printf("  TETRA p=4: alpha=0 vs alpha_opt set distance %.3e\n", d);
    if (d < 5.0e-5 || d > 1.0e-4) {
        fprintf(stderr, "ERROR: TETRA alpha displacement %g outside [5e-5,1e-4]\n", d);
        failures++;
    }
    if (failures) return 1;

    if (write_simplex("test_dist_wb_p4_rev.cgns", 2, 4, 15,
                      wb_tri4_opt_u, wb_tri4_opt_v, NULL, 1)) return 1;
    if (write_simplex("test_dist_wb_p4_a0.cgns", 2, 4, 15,
                      wb_tri4_a0_u, wb_tri4_a0_v, NULL, 0)) return 1;
    if (write_simplex("test_dist_wbtet_p4.cgns", 3, 4, 35,
                      wb_tet4_opt_u, wb_tet4_opt_v, wb_tet4_opt_w, 0)) return 1;
    if (write_simplex("test_dist_wbtet_p4_a0.cgns", 3, 4, 35,
                      wb_tet4_a0_u, wb_tet4_a0_v, wb_tet4_a0_w, 0)) return 1;
    printf("  wrote 4 WarpAndBlend p=4 files  OK\n");

    if (write_tensor("test_dist_gl_quad_p3.cgns", 2, 3, gl3,
                     CGNS_ENUMV(GaussLegendre))) return 1;
    if (write_tensor("test_dist_gl_hexa_p2.cgns", 3, 2, gl2,
                     CGNS_ENUMV(GaussLegendre))) return 1;
    if (write_tensor("test_dist_gl_quad_p3_gll.cgns", 2, 3, gll3,
                     CGNS_ENUMV(GaussLegendre))) return 1;
    printf("  wrote 3 GaussLegendre files  OK\n");

    if (failures) {
        fprintf(stderr, "\n%d failure(s)\n", failures);
        return 1;
    }
    printf("all cases passed\n");
    return 0;
}
