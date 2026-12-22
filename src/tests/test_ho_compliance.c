/*
 * CPEX-0045 Compliance Tests, applied to written files.
 *
 * Every test writes a file through the library, reopens it and evaluates the
 * interpolation it describes with the reference evaluator of ho_basis_eval.h,
 * using only what the file stores (control points, coefficients, node
 * coordinates, CharacteristicLength, ExpansionOrigin, TimeSlab).
 *
 *  1. Partition of unity and Kronecker delta, tolerance 1e-12, for every
 *     fixed-topology shape at 1 <= p <= 4 and every admitted incomplete
 *     space, on the solution side and for every mesh tag; the reference
 *     points of the CPEX; P_p reproduction where the CPEX says the space
 *     contains P_p, and its absence (u^2 v^2) for the edge spaces at p = 4;
 *     a non-equispaced set, built from the stored coordinates.
 *  2. Modal coefficient ordering, parametric and Cartesian (normalised,
 *     physical about the barycentre, physical about the global origin).
 *  3. Geometry reconstruction of a curved QUAD_9, tolerance 1e-10.
 *  4. Numerical stability at extents 1e6 and 1e-6, rank-1 and rank-2
 *     CharacteristicLength, relative tolerance 1e-12.
 *  5. Anisotropic conditioning, aspect ratio 1e4.
 *  6. Time-major ordering (Lagrange and modal) and TimeSlab.
 *  7. Principal vertices of a curved QUAD_9.
 *  8. Recorded origin (ExpansionOrigin) on a non-parallelogram QUAD.
 *
 * Tests 4, 7 and 8 also confirm that the check would catch a reader that
 * recomputes the factors or the origin.
 */
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <math.h>
#include "cgnslib.h"
#include "ho_basis_eval.h"

#ifndef CGNS_ENUMV
#define CGNS_ENUMV(e) e
#define CGNS_ENUMT(e) e
#endif

static int nfail = 0, npass = 0;

#define CHECK(cond, ...) do { if (cond) npass++; else { nfail++; \
    printf("  FAIL: "); printf(__VA_ARGS__); printf("\n"); } } while (0)
#define REQUIRE(call) do { if ((call) != CG_OK) { \
    printf("FATAL %s:%d: %s\n  %s\n", __FILE__, __LINE__, #call, cg_get_error()); \
    exit(1); } } while (0)

static double rnd(unsigned *s)
{
    *s = *s * 1103515245u + 12345u;
    return ((*s >> 8) & 0xffffff) / (double)0xffffff;
}

static int shape_of(CGNS_ENUMT(ElementType_t) et)
{
    switch (et) {
    case CGNS_ENUMV(BAR_2): return HOE_BAR;
    case CGNS_ENUMV(TRI_3): return HOE_TRI;
    case CGNS_ENUMV(QUAD_4): return HOE_QUAD;
    case CGNS_ENUMV(TETRA_4): return HOE_TETRA;
    case CGNS_ENUMV(PYRA_5): return HOE_PYRA;
    case CGNS_ENUMV(PENTA_6): return HOE_PENTA;
    case CGNS_ENUMV(HEXA_8): return HOE_HEXA;
    default: return 0;
    }
}

static CGNS_ENUMT(ElementType_t) basic_of(int shape)
{
    static const CGNS_ENUMT(ElementType_t) b[] = {
        CGNS_ENUMV(ElementTypeNull), CGNS_ENUMV(BAR_2), CGNS_ENUMV(TRI_3),
        CGNS_ENUMV(QUAD_4), CGNS_ENUMV(TETRA_4), CGNS_ENUMV(PYRA_5),
        CGNS_ENUMV(PENTA_6), CGNS_ENUMV(HEXA_8)};
    return b[shape];
}

/* ================================================================== */
/* 1. Lagrange: partition of unity, Kronecker delta, reproduction      */
/* ================================================================== */

#define NUL CGNS_ENUMV(ElementTypeNull)
static const struct {
    int shape, p, kind;
    CGNS_ENUMT(ElementType_t) tag;
} lcase[] = {
    {HOE_BAR, 1, 0, CGNS_ENUMV(BAR_2)},   {HOE_BAR, 2, 0, CGNS_ENUMV(BAR_3)},
    {HOE_BAR, 3, 0, CGNS_ENUMV(BAR_4)},   {HOE_BAR, 4, 0, CGNS_ENUMV(BAR_5)},
    {HOE_TRI, 1, 0, CGNS_ENUMV(TRI_3)},   {HOE_TRI, 2, 0, CGNS_ENUMV(TRI_6)},
    {HOE_TRI, 3, 0, CGNS_ENUMV(TRI_10)},  {HOE_TRI, 4, 0, CGNS_ENUMV(TRI_15)},
    {HOE_QUAD, 1, 0, CGNS_ENUMV(QUAD_4)}, {HOE_QUAD, 2, 0, CGNS_ENUMV(QUAD_9)},
    {HOE_QUAD, 3, 0, CGNS_ENUMV(QUAD_16)}, {HOE_QUAD, 4, 0, CGNS_ENUMV(QUAD_25)},
    {HOE_QUAD, 2, HOE_EDGE, CGNS_ENUMV(QUAD_8)},
    {HOE_QUAD, 3, HOE_EDGE, CGNS_ENUMV(QUAD_12)},
    {HOE_QUAD, 4, HOE_EDGE, CGNS_ENUMV(QUAD_P4_16)},
    {HOE_TETRA, 1, 0, CGNS_ENUMV(TETRA_4)}, {HOE_TETRA, 2, 0, CGNS_ENUMV(TETRA_10)},
    {HOE_TETRA, 3, 0, CGNS_ENUMV(TETRA_20)}, {HOE_TETRA, 4, 0, CGNS_ENUMV(TETRA_35)},
    {HOE_PYRA, 1, 0, CGNS_ENUMV(PYRA_5)}, {HOE_PYRA, 2, 0, CGNS_ENUMV(PYRA_14)},
    {HOE_PYRA, 3, 0, CGNS_ENUMV(PYRA_30)}, {HOE_PYRA, 4, 0, CGNS_ENUMV(PYRA_55)},
    {HOE_PYRA, 2, HOE_EDGE, CGNS_ENUMV(PYRA_13)},
    {HOE_PENTA, 1, 0, CGNS_ENUMV(PENTA_6)}, {HOE_PENTA, 2, 0, CGNS_ENUMV(PENTA_18)},
    {HOE_PENTA, 3, 0, CGNS_ENUMV(PENTA_40)}, {HOE_PENTA, 4, 0, CGNS_ENUMV(PENTA_75)},
    {HOE_PENTA, 2, HOE_EDGE, CGNS_ENUMV(PENTA_15)},
    {HOE_HEXA, 1, 0, CGNS_ENUMV(HEXA_8)}, {HOE_HEXA, 2, 0, CGNS_ENUMV(HEXA_27)},
    {HOE_HEXA, 3, 0, CGNS_ENUMV(HEXA_64)}, {HOE_HEXA, 4, 0, CGNS_ENUMV(HEXA_125)},
    {HOE_HEXA, 2, HOE_EDGE, CGNS_ENUMV(HEXA_20)},
    {HOE_HEXA, 3, HOE_EDGE, CGNS_ENUMV(HEXA_32)},
    {HOE_HEXA, 4, HOE_EDGE, CGNS_ENUMV(HEXA_44)},
    {HOE_HEXA, 2, HOE_FACE, NUL},
    {HOE_HEXA, 3, HOE_FACE, CGNS_ENUMV(HEXA_56)},
    {HOE_HEXA, 4, HOE_FACE, CGNS_ENUMV(HEXA_98)},
};
#define NLCASE ((int)(sizeof(lcase) / sizeof(lcase[0])))
#define FILE_LAG "ho_compliance_lagrange.cgns"

/* The non-equispaced case: QUAD p=3 on the tensor Gauss-Lobatto set. */
static int gll_quad3(double *pts)
{
    double g[4] = {-1.0, -1.0 / sqrt(5.0), 1.0 / sqrt(5.0), 1.0};
    int i, j, n = 0;
    for (j = 0; j < 4; j++)
        for (i = 0; i < 4; i++) { pts[2 * n] = g[i]; pts[2 * n + 1] = g[j]; n++; }
    return n;
}

static void split_cols(int n, int d, const double *pts, double *pu, double *pv, double *pw)
{
    int i;
    for (i = 0; i < n; i++) {
        pu[i] = pts[i * d];
        pv[i] = d > 1 ? pts[i * d + 1] : 0.0;
        pw[i] = d > 2 ? pts[i * d + 2] : 0.0;
    }
}

static void write_lagrange_file(void)
{
    int fn, B, F, si, ei, c, n, d;
    char nm[33];
    double pts[3 * HOE_MAXN], pu[HOE_MAXN], pv[HOE_MAXN], pw[HOE_MAXN];

    REQUIRE(cg_open(FILE_LAG, CG_MODE_WRITE, &fn));
    REQUIRE(cg_base_write(fn, "Ref", 3, 3, &B));
    for (c = 0; c <= NLCASE; c++) {
        int shape = c < NLCASE ? lcase[c].shape : HOE_QUAD;
        int p = c < NLCASE ? lcase[c].p : 3;
        d = hoe_dim(shape);
        n = c < NLCASE ? hoe_equispaced(shape, p, lcase[c].kind, pts) : gll_quad3(pts);
        split_cols(n, d, pts, pu, pv, pw);
        snprintf(nm, sizeof(nm), "F%02d", c);
        REQUIRE(cg_family_write(fn, B, nm, &F));
        REQUIRE(cg_solution_interpolation_write(fn, B, F, "Sol", basic_of(shape), p, 0,
                                                CGNS_ENUMV(ParametricLagrange), &si));
        REQUIRE(cg_solution_interpolation_points_write(fn, B, F, si, n, pu, pv, pw, NULL));
        if (c < NLCASE && lcase[c].tag != NUL) {
            REQUIRE(cg_element_interpolation_write(fn, B, F, "Mesh", lcase[c].tag, &ei));
            REQUIRE(cg_element_interpolation_points_write(fn, B, F, ei, pu, pv, pw));
        }
    }
    REQUIRE(cg_close(fn));
}

/* A polynomial of total degree <= p with no zero coefficient. */
static double poly_pp(int d, int p, const double *u)
{
    int i, j, k;
    double f = 0.0;
    for (k = 0; k <= (d > 2 ? p : 0); k++)
        for (j = 0; j + k <= (d > 1 ? p : 0); j++)
            for (i = 0; i + j + k <= p; i++)
                f += pow(u[0], i) * (d > 1 ? pow(u[1], j) : 1.0) *
                     (d > 2 ? pow(u[2], k) : 1.0) / (1.0 + i + 2.0 * j + 3.0 * k);
    return f;
}

static double poly_u2v2(int d, int p, const double *u)
{
    (void)d; (void)p;
    return u[0] * u[0] * u[1] * u[1];
}

typedef double (*poly_fn)(int, int, const double *);

/* Interpolate g at the stored points and return the largest error over
 * random interior points. */
static double reproduce(const hoe_lagrange *L, int shape, const double *const *cols, poly_fn g)
{
    double lam[HOE_MAXN], gi[HOE_MAXN], u[3] = {0, 0, 0}, x, err = 0.0;
    int i, c, t, d = hoe_dim(shape);
    unsigned seed = 7u;

    for (i = 0; i < L->n; i++) {
        for (c = 0; c < d; c++) u[c] = cols[c][i];
        gi[i] = g(d, L->s.p, u);
    }
    for (t = 0; t < 40;) {
        for (c = 0; c < d; c++) u[c] = 2.0 * rnd(&seed) - 1.0;
        if (!hoe_in_domain(shape, u, -1e-6)) continue;
        t++;
        hoe_lagrange_eval(L, u, 0.0, lam);
        x = 0.0;
        for (i = 0; i < L->n; i++) x += gi[i] * lam[i];
        if (fabs(x - g(d, L->s.p, u)) > err) err = fabs(x - g(d, L->s.p, u));
    }
    return err;
}

/* Partition of unity at random interior points and the reference point of
 * the CPEX, Kronecker delta at every stored point. */
static void lagrange_checks(const char *what, int shape, int p, int npts,
                            const double *const *cols)
{
    static const struct { int shape; double u[3]; } ref[] = {
        {HOE_QUAD, {0.3, -0.7, 0}}, {HOE_HEXA, {0.5, -0.5, 0.2}},
        {HOE_TRI, {-0.5, -0.3, 0}}, {HOE_TETRA, {-0.6, -0.5, -0.4}}};
    hoe_lagrange L;
    double lam[HOE_MAXN], u[3] = {0, 0, 0}, s, pou = 0.0, kd = 0.0, rep;
    int i, j, c, t, d = hoe_dim(shape);
    unsigned seed = 12345u;

    if (hoe_lagrange_init(&L, shape, p, 0, npts, cols)) {
        CHECK(0, "%s: no space for %s p=%d with %d points, or not unisolvent",
              what, hoe_shape_name(shape), p, npts);
        return;
    }
    for (t = 0; t < 50;) {
        for (c = 0; c < d; c++) u[c] = 2.0 * rnd(&seed) - 1.0;
        if (!hoe_in_domain(shape, u, -1e-6)) continue;
        t++;
        hoe_lagrange_eval(&L, u, 0.0, lam);
        for (s = 0.0, i = 0; i < npts; i++) s += lam[i];
        if (fabs(s - 1.0) > pou) pou = fabs(s - 1.0);
    }
    if (p == 2)
        for (t = 0; t < 4; t++)
            if (ref[t].shape == shape) {
                CHECK(hoe_in_domain(shape, ref[t].u, -1e-6),
                      "%s: reference point strictly interior", what);
                hoe_lagrange_eval(&L, ref[t].u, 0.0, lam);
                for (s = 0.0, i = 0; i < npts; i++) s += lam[i];
                CHECK(fabs(s - 1.0) <= 1e-12, "%s: partition of unity at the CPEX "
                      "reference point, error %.2e", what, fabs(s - 1.0));
            }
    for (j = 0; j < npts; j++) {
        for (c = 0; c < d; c++) u[c] = cols[c][j];
        hoe_lagrange_eval(&L, u, 0.0, lam);
        for (i = 0; i < npts; i++)
            if (fabs(lam[i] - (i == j)) > kd) kd = fabs(lam[i] - (i == j));
    }
    CHECK(pou <= 1e-12, "%s: partition of unity, error %.2e", what, pou);
    CHECK(kd <= 1e-12, "%s: Kronecker delta, error %.2e", what, kd);

    /* The CPEX: every space contains P_p, except the QUAD and HEXA edge
     * spaces at p = 4, which miss u^2 v^2. */
    rep = -1.0;
    if ((shape == HOE_QUAD || shape == HOE_HEXA) && L.s.kind == HOE_EDGE && p == 4) {
        double miss = reproduce(&L, shape, cols, poly_u2v2);
        CHECK(miss > 1e-3, "%s: u^2 v^2 not in the edge space at p=4 (error %.2e)",
              what, miss);
    } else {
        rep = reproduce(&L, shape, cols, poly_pp);
        CHECK(rep <= 1e-11, "%s: reproduces P_%d, error %.2e", what, p, rep);
    }
    printf("  %-26s N=%3d  PoU %.1e  delta %.1e%s", what, npts, pou, kd,
           rep >= 0.0 ? "  P_p " : "\n");
    if (rep >= 0.0) printf("%.1e\n", rep);
    hoe_lagrange_free(&L);
}

static void test_lagrange(void)
{
    int fn, nf, f, ns, ne, sn, en, os, ot, npts, shape, c, k, nmesh = 0;
    char nm[33], what[64];
    CGNS_ENUMT(ElementType_t) et;
    CGNS_ENUMT(InterpolationType_t) it;
    double pu[HOE_MAXN], pv[HOE_MAXN], pw[HOE_MAXN], pt[HOE_MAXN];
    const double *cols[4] = {pu, pv, pw, pt};

    printf("\n1. Lagrange: partition of unity, Kronecker delta (1e-12)\n");
    write_lagrange_file();
    REQUIRE(cg_open(FILE_LAG, CG_MODE_READ, &fn));
    REQUIRE(cg_nfamilies(fn, 1, &nf));
    CHECK(nf == NLCASE + 1, "one family per case");
    for (f = 1; f <= nf; f++) {
        REQUIRE(cg_nsolution_interpolation_read(fn, 1, f, &ns));
        for (sn = 1; sn <= ns; sn++) {
            REQUIRE(cg_solution_interpolation_read(fn, 1, f, sn, nm, &et, &os, &ot, &it));
            REQUIRE(cg_solution_interpolation_npoints_read(fn, 1, f, sn, &npts));
            REQUIRE(cg_solution_interpolation_points_read(fn, 1, f, sn, pu, pv, pw, pt));
            shape = shape_of(et);
            CHECK(it == CGNS_ENUMV(ParametricLagrange) && ot == 0 && shape,
                  "family %d: solution node read back", f);
            snprintf(what, sizeof(what), "sol %s p=%d%s", hoe_shape_name(shape), os,
                     f == nf ? " GLL" : "");
            lagrange_checks(what, shape, os, npts, cols);
        }
        REQUIRE(cg_nelement_interpolation_read(fn, 1, f, &ne));
        for (en = 1; en <= ne; en++) {
            REQUIRE(cg_element_interpolation_read(fn, 1, f, en, nm, &et));
            REQUIRE(cg_element_interpolation_type_read(fn, 1, f, en, &it));
            REQUIRE(cg_element_interpolation_points_read(fn, 1, f, en, pu, pv, pw));
            for (c = -1, k = 0; k < NLCASE; k++)
                if (lcase[k].tag == et) c = k;
            CHECK(c >= 0 && it == CGNS_ENUMV(ParametricLagrange),
                  "family %d: mesh node %s read back", f, cg_ElementTypeName(et));
            if (c < 0) continue;
            REQUIRE(cg_npe(et, &npts));
            snprintf(what, sizeof(what), "mesh %s", cg_ElementTypeName(et));
            lagrange_checks(what, lcase[c].shape, lcase[c].p, npts, cols);
            nmesh++;
        }
    }
    CHECK(nmesh == NLCASE - 1, "every tagged space checked on the mesh side (%d)", nmesh);
    REQUIRE(cg_close(fn));
}

/* ================================================================== */
/* 2-D zones for the modal, geometry and time tests                    */
/* ================================================================== */

/* One zone with nelem disconnected elements of type et (npe nodes each,
 * X holds x,y per node), named family, returns Z and F. */
static void write_zone2(int fn, int B, const char *zname, CGNS_ENUMT(ElementType_t) et,
                        int npe, int nelem, const double *X, int *Z, int *F)
{
    cgsize_t sz[3], conn[64];
    double x[64], y[64];
    int i, C, S, nn = npe * nelem;
    char fam[33];

    for (i = 0; i < nn; i++) { x[i] = X[2 * i]; y[i] = X[2 * i + 1]; conn[i] = i + 1; }
    sz[0] = nn; sz[1] = nelem; sz[2] = 0;
    REQUIRE(cg_zone_write(fn, B, zname, sz, CGNS_ENUMV(Unstructured), Z));
    REQUIRE(cg_coord_write(fn, B, *Z, CGNS_ENUMV(RealDouble), "CoordinateX", x, &C));
    REQUIRE(cg_coord_write(fn, B, *Z, CGNS_ENUMV(RealDouble), "CoordinateY", y, &C));
    REQUIRE(cg_section_write(fn, B, *Z, "Elem", et, 1, nelem, 0, conn, &S));
    snprintf(fam, sizeof(fam), "Fam_%s", zname);
    REQUIRE(cg_family_write(fn, B, fam, F));
    REQUIRE(cg_goto(fn, B, "Zone_t", *Z, NULL));
    REQUIRE(cg_famname_write(fam));
}

/* A high-order FlowSolution_t holding one field "f". */
static int write_ho_solution(int fn, int B, int Z, const char *name, int p, int q,
                             const double *f)
{
    int S, fi;
    REQUIRE(cg_sol_write(fn, B, Z, name, CGNS_ENUMV(InterpolationPoints), &S));
    REQUIRE(cg_sol_interpolation_degree_write(fn, B, Z, S, p, q));
    REQUIRE(cg_field_write(fn, B, Z, S, CGNS_ENUMV(RealDouble), "f", f, &fi));
    return S;
}

/* Node coordinates of element 1 of zone Z, in connectivity order. */
static int read_element_nodes(int fn, int B, int Z, double *X)
{
    cgsize_t conn[64], s, e, rmin = 1, rmax;
    char nm[33];
    CGNS_ENUMT(ElementType_t) et;
    double x[64], y[64];
    int nb, pf, npe, i, nn;
    cgsize_t sz[3];

    REQUIRE(cg_zone_read(fn, B, Z, nm, sz));
    rmax = sz[0];
    nn = (int)sz[0];
    REQUIRE(cg_coord_read(fn, B, Z, "CoordinateX", CGNS_ENUMV(RealDouble), &rmin, &rmax, x));
    REQUIRE(cg_coord_read(fn, B, Z, "CoordinateY", CGNS_ENUMV(RealDouble), &rmin, &rmax, y));
    REQUIRE(cg_section_read(fn, B, Z, 1, nm, &et, &s, &e, &nb, &pf));
    REQUIRE(cg_elements_read(fn, B, Z, 1, conn, NULL));
    REQUIRE(cg_npe(et, &npe));
    for (i = 0; i < npe && conn[i] <= nn; i++) {
        X[2 * i] = x[conn[i] - 1];
        X[2 * i + 1] = y[conn[i] - 1];
    }
    return npe;
}

/* Zone and solution indices by name: index order is not assumed. */
static int zone_idx(int fn, int B, const char *name)
{
    int nz, z;
    char nm[33];
    cgsize_t sz[3];
    REQUIRE(cg_nzones(fn, B, &nz));
    for (z = 1; z <= nz; z++) {
        REQUIRE(cg_zone_read(fn, B, z, nm, sz));
        if (strcmp(nm, name) == 0) return z;
    }
    printf("FATAL: zone %s not found\n", name);
    exit(1);
}

static int sol_idx(int fn, int B, int Z, const char *name)
{
    int ns, s;
    char nm[33];
    CGNS_ENUMT(GridLocation_t) loc;
    REQUIRE(cg_nsols(fn, B, Z, &ns));
    for (s = 1; s <= ns; s++) {
        REQUIRE(cg_sol_info(fn, B, Z, s, nm, &loc));
        if (strcmp(nm, name) == 0) return s;
    }
    printf("FATAL: solution %s not found\n", name);
    exit(1);
}

static void read_field(int fn, int B, int Z, int S, int n, double *f)
{
    cgsize_t rmin = 1, rmax = n;
    REQUIRE(cg_field_read(fn, B, Z, S, "f", CGNS_ENUMV(RealDouble), &rmin, &rmax, f));
}

/* The Cartesian frame of element 1 as a reader must build it: recorded
 * factors, recorded origin when present, else the principal-vertex mean. */
static int read_frame(int fn, int B, int Z, int S, const char *zname, const char *sname,
                      int nprin, const double *X, double *R, double *h, int *has_origin)
{
    int nscale, na, a, dd;
    cgsize_t ne, dv[12];
    char path[128], an[33];
    CGNS_ENUMT(DataType_t) dt;

    REQUIRE(cg_sol_characteristic_length_read(fn, B, Z, S, &nscale, &ne, h));
    hoe_barycentre(2, nprin, X, R);
    *has_origin = 0;
    snprintf(path, sizeof(path), "/Base2/%s/%s/InterpolationMetadata", zname, sname);
    REQUIRE(cg_gopath(fn, path));
    REQUIRE(cg_narrays(&na));
    for (a = 1; a <= na; a++) {
        REQUIRE(cg_array_info(a, an, &dt, &dd, dv));
        if (strcmp(an, "ExpansionOrigin") == 0) {
            REQUIRE(cg_array_read_as(a, CGNS_ENUMV(RealDouble), R));
            *has_origin = 1;
        }
    }
    return nscale;
}

/* Least-squares-free fit: the coefficients of g in the space-time Pascal
 * basis, from N = C(p+2,2)(q+1) unisolvent samples. */
static void fit_modal(int p, int q, double (*g)(const double *, double),
                      const double *scale, double *c)
{
    int n = hoe_pascal_count(2, p) * (q + 1), i, j, piv[HOE_MAXN];
    double A[HOE_MAXN * 8], x[3], tau, phi[HOE_MAXN];
    unsigned seed = 99u;

    for (i = 0; i < n; i++) {
        x[0] = 2.0 * rnd(&seed) - 1.0;
        x[1] = 2.0 * rnd(&seed) - 1.0;
        tau = q ? 2.0 * rnd(&seed) - 1.0 : 0.0;
        hoe_pascal_eval(2, p, q, x, tau, phi);
        for (j = 0; j < n; j++) A[i * n + j] = phi[j];
        x[0] *= scale[0];
        x[1] *= scale[1];
        c[i] = g(x, tau);
    }
    hoe_lu(n, A, piv);
    hoe_lu_solve(n, A, piv, c);
}

/* ================================================================== */
/* 2. Modal coefficient ordering                                       */
/* ================================================================== */

static double XC, YC;
static double g_u2v(const double *x, double t) { (void)t; return x[0] * x[0] + x[1]; }
/* physical, about the global origin: x = XC + dx */
static double g_glob(const double *x, double t)
{
    (void)t;
    return (XC + x[0]) * (XC + x[0]) + (YC + x[1]);
}

#define FILE_MOD "ho_compliance_modal.cgns"

static void test_modal_ordering(void)
{
    /* rectangle [1,5] x [2,3]: barycentre (3, 2.5), half extents (2, 0.5) */
    double X[8] = {1, 2, 5, 2, 5, 3, 1, 3}, one[2] = {1, 1}, hx[2] = {2.0, 0.5};
    double cp[6], cn[6], cb[6], cg[6], f[6], R[2], h[2], xi[2], u[2] = {0.3, -0.7};
    int fn, B, Z1, Z2, F, si, S, i, ho, ex[3] = {2, 0, 0}, ey[3] = {0, 1, 0};
    int i20 = hoe_pascal_index(2, 2, ex), i01 = hoe_pascal_index(2, 2, ey), ok;

    printf("\n2. Modal coefficient ordering\n");
    CHECK(hoe_pascal_count(2, 2) == 6, "QUAD p=2 has 6 Pascal coefficients");
    CHECK(i20 == 3 && i01 == 2, "u^2 at index 3 and v at index 2 (0-based): %d %d", i20, i01);

    fit_modal(2, 0, g_u2v, one, cp);  /* parametric u^2 + v */
    fit_modal(2, 0, g_u2v, one, cn);  /* normalised xi^2 + eta */
    fit_modal(2, 0, g_u2v, hx, cb);   /* (x-xc)^2 + (y-yc): xi scaled by h */
    XC = 3.0; YC = 2.5;
    fit_modal(2, 0, g_glob, hx, cg);  /* x^2 + y */
    for (ok = 1, i = 0; i < 6; i++)
        ok &= fabs(cp[i] - (i == 2 || i == 3)) < 1e-12;
    CHECK(ok, "parametric f=u^2+v: unit coefficients at 3 and 2, zero elsewhere");
    for (ok = 1, i = 0; i < 6; i++)
        ok &= fabs(cb[i] - (i == 3 ? 4.0 : i == 2 ? 0.5 : 0.0)) < 1e-12;
    CHECK(ok, "Cartesian physical about the barycentre: c[xi^2]=hx^2=4, c[eta]=hy=0.5");
    for (ok = 1, i = 0; i < 6; i++)
        ok &= fabs(cg[i] - (i == 0 ? 11.5 : i == 1 ? 12.0 : i == 2 ? 0.5 : i == 3 ? 4.0 : 0.0))
              < 1e-11;
    CHECK(ok, "Cartesian x^2+y about the global origin: c[1]=xc^2+yc, c[xi]=2 xc hx, "
              "c[eta]=hy, c[xi^2]=hx^2");

    REQUIRE(cg_open(FILE_MOD, CG_MODE_WRITE, &fn));
    REQUIRE(cg_base_write(fn, "Base2", 2, 2, &B));
    write_zone2(fn, B, "Par", CGNS_ENUMV(QUAD_4), 4, 1, X, &Z1, &F);
    REQUIRE(cg_solution_interpolation_write(fn, B, F, "S", CGNS_ENUMV(QUAD_4), 2, 0,
                                            CGNS_ENUMV(ParametricMonomialsPascal), &si));
    write_ho_solution(fn, B, Z1, "FS", 2, 0, cp);
    write_zone2(fn, B, "Car", CGNS_ENUMV(QUAD_4), 4, 1, X, &Z2, &F);
    REQUIRE(cg_solution_interpolation_write(fn, B, F, "S", CGNS_ENUMV(QUAD_4), 2, 0,
                                            CGNS_ENUMV(CartesianMonomialsPascal), &si));
    S = write_ho_solution(fn, B, Z2, "FS", 2, 0, cb);
    REQUIRE(cg_sol_characteristic_length_write(fn, B, Z2, S, 2, 1, hx));
    REQUIRE(cg_close(fn));

    REQUIRE(cg_open(FILE_MOD, CG_MODE_READ, &fn));
    Z1 = zone_idx(fn, 1, "Par");
    Z2 = zone_idx(fn, 1, "Car");
    read_field(fn, 1, Z1, 1, 6, f);
    CHECK(fabs(hoe_modal_value(2, 2, 0, f, u, 0.0) - (0.09 - 0.7)) < 1e-14,
          "parametric coefficients read back evaluate u^2+v at (0.3,-0.7)");
    read_field(fn, 1, Z2, 1, 6, f);
    read_element_nodes(fn, 1, Z2, X);
    read_frame(fn, 1, Z2, 1, "Car", "FS", 4, X, R, h, &ho);
    for (ok = 1, i = 0; i < 4; i++) {
        hoe_cartesian(2, X + 2 * i, R, 2, h, xi);
        ok &= fabs(hoe_modal_value(2, 2, 0, f, xi, 0.0) -
                   ((X[2 * i] - 3.0) * (X[2 * i] - 3.0) + (X[2 * i + 1] - 2.5))) < 1e-13;
    }
    CHECK(ok, "Cartesian coefficients read back reproduce (x-xc)^2+(y-yc) at the vertices");
    REQUIRE(cg_close(fn));
    (void)cn;
}

/* ================================================================== */
/* 3. Geometry reconstruction and 7. principal vertices (QUAD_9)       */
/* ================================================================== */

#define FILE_Q9 "ho_compliance_quad9.cgns"

static void test_quad9(void)
{
    /* CGNS QUAD_9 order: corners, mid-sides, centre; mid-sides and centre
     * displaced */
    double X[18] = {0, 0, 2, 0, 2, 2, 0, 2, 1, -0.3, 2.4, 1, 1, 2.2, -0.2, 1, 1.3, 0.8};
    double pu[9] = {-1, 1, 1, -1, 0, 1, 0, -1, 0}, pv[9] = {-1, -1, 1, 1, -1, 0, 1, 0, 0};
    double pw[9] = {0}, h[2] = {1.0, 1.0}, c[3] = {0, 1, 0}, f[3], R[2], R9[2], hb[2];
    double Xr[18], qu[9], qv[9], qw[9], lam[9], u[3] = {0, 0, 0}, g[2] = {0, 0}, xi[2], e9 = 0;
    const double *cols[3] = {qu, qv, qw};
    int fn, B, Z, F, ei, si, i, npe, ho, ok;
    hoe_lagrange L;

    printf("\n3. Geometry reconstruction / 7. principal vertices (QUAD_9)\n");
    REQUIRE(cg_open(FILE_Q9, CG_MODE_WRITE, &fn));
    REQUIRE(cg_base_write(fn, "Base2", 2, 2, &B));
    write_zone2(fn, B, "Q9", CGNS_ENUMV(QUAD_9), 9, 1, X, &Z, &F);
    REQUIRE(cg_element_interpolation_write(fn, B, F, "Mesh", CGNS_ENUMV(QUAD_9), &ei));
    REQUIRE(cg_element_interpolation_points_write(fn, B, F, ei, pu, pv, pw));
    REQUIRE(cg_solution_interpolation_write(fn, B, F, "S", CGNS_ENUMV(QUAD_4), 1, 0,
                                            CGNS_ENUMV(CartesianMonomialsPascal), &si));
    i = write_ho_solution(fn, B, Z, "FS", 1, 0, c);   /* f = xi */
    REQUIRE(cg_sol_characteristic_length_write(fn, B, Z, i, 2, 1, h));
    REQUIRE(cg_close(fn));

    REQUIRE(cg_open(FILE_Q9, CG_MODE_READ, &fn));
    npe = read_element_nodes(fn, 1, 1, Xr);
    REQUIRE(cg_element_interpolation_points_read(fn, 1, 1, 1, qu, qv, qw));
    CHECK(npe == 9 && hoe_lagrange_init(&L, HOE_QUAD, 2, 0, 9, cols) == 0,
          "QUAD_9 basis built from the stored points");
    hoe_lagrange_eval(&L, u, 0.0, lam);
    for (i = 0; i < 9; i++) { g[0] += lam[i] * Xr[2 * i]; g[1] += lam[i] * Xr[2 * i + 1]; }
    CHECK(fabs(g[0] - 1.3) <= 1e-10 && fabs(g[1] - 0.8) <= 1e-10,
          "geometry at (0,0) is the displaced centre (%.15g, %.15g)", g[0], g[1]);
    hoe_lagrange_free(&L);

    read_field(fn, 1, 1, 1, 3, f);
    read_frame(fn, 1, 1, 1, "Q9", "FS", hoe_nprincipal(HOE_QUAD), Xr, R, hb, &ho);
    hoe_barycentre(2, 9, Xr, R9);
    CHECK(R[0] == 1.0 && R[1] == 1.0, "barycentre from the four corners is (1,1)");
    for (ok = 1, i = 0; i < 4; i++) {
        hoe_cartesian(2, Xr + 2 * i, R, 2, hb, xi);
        ok &= fabs(hoe_modal_value(2, 1, 0, f, xi, 0.0) - (Xr[2 * i] - 1.0)) < 1e-14;
        hoe_cartesian(2, Xr + 2 * i, R9, 2, hb, xi);
        if (fabs(hoe_modal_value(2, 1, 0, f, xi, 0.0) - (Xr[2 * i] - 1.0)) > e9)
            e9 = fabs(hoe_modal_value(2, 1, 0, f, xi, 0.0) - (Xr[2 * i] - 1.0));
    }
    CHECK(ok, "f = xi reproduced at the corners with the four-corner barycentre");
    CHECK(e9 > 1e-3, "a nine-node barycentre is detected (error %.3g)", e9);
    REQUIRE(cg_close(fn));
}

/* ================================================================== */
/* 4. Numerical stability and 5. anisotropic conditioning              */
/* ================================================================== */

#define FILE_STAB "ho_compliance_stability.cgns"

static void test_stability(void)
{
    static const double base[8] = {0, 0, 2, 0.1, 2.2, 1.5, -0.1, 1.3};
    double scales[2] = {1e6, 1e-6}, X[8], Xr[8], R[2], h[2], hiso, hr[2], xi[2], fw[4];
    double c[6] = {0}, f[6], err, rel, bad;
    int fn, B, Z, F, si, S, k, i, n, ho, nscale, e[3];
    char zn[33];

    printf("\n4. Numerical stability (extents 1e6, 1e-6; rank 1 and rank 2)\n");
    e[0] = 2; e[1] = 0; e[2] = 0; c[hoe_pascal_index(2, 2, e)] = 1.0;
    e[0] = 1; e[1] = 1; c[hoe_pascal_index(2, 2, e)] = 1.0;
    e[0] = 0; e[1] = 1; c[hoe_pascal_index(2, 2, e)] = 1.0;

    REQUIRE(cg_open(FILE_STAB, CG_MODE_WRITE, &fn));
    REQUIRE(cg_base_write(fn, "Base2", 2, 2, &B));
    for (k = 0; k < 2; k++) {
        for (i = 0; i < 8; i++) X[i] = scales[k] * (base[i] + (i % 2 ? 7.0 : 5.0));
        snprintf(zn, sizeof(zn), "Z%d", k);
        write_zone2(fn, B, zn, CGNS_ENUMV(QUAD_4), 4, 1, X, &Z, &F);
        REQUIRE(cg_solution_interpolation_write(fn, B, F, "S", CGNS_ENUMV(QUAD_4), 2, 0,
                                                CGNS_ENUMV(CartesianMonomialsPascal), &si));
        hoe_half_extent(2, 4, X, h);
        hiso = h[0] > h[1] ? h[0] : h[1];
        S = write_ho_solution(fn, B, Z, "Iso", 2, 0, c);
        REQUIRE(cg_sol_characteristic_length_write(fn, B, Z, S, 1, 1, &hiso));
        S = write_ho_solution(fn, B, Z, "Axis", 2, 0, c);
        REQUIRE(cg_sol_characteristic_length_write(fn, B, Z, S, 2, 1, h));
    }
    /* 5. aspect ratio 1e4 */
    {
        double A[8] = {3e4, -2, 4e4, -2, 4e4, -1, 3e4, -1};
        write_zone2(fn, B, "Aniso", CGNS_ENUMV(QUAD_4), 4, 1, A, &Z, &F);
        REQUIRE(cg_solution_interpolation_write(fn, B, F, "S", CGNS_ENUMV(QUAD_4), 2, 0,
                                                CGNS_ENUMV(CartesianMonomialsPascal), &si));
        hoe_half_extent(2, 4, A, h);
        S = write_ho_solution(fn, B, Z, "Axis", 2, 0, c);
        REQUIRE(cg_sol_characteristic_length_write(fn, B, Z, S, 2, 1, h));
    }
    REQUIRE(cg_close(fn));

    REQUIRE(cg_open(FILE_STAB, CG_MODE_READ, &fn));
    for (k = 0; k < 2; k++) {
        for (i = 1; i <= 2; i++) {
            const char *sn = i == 1 ? "Iso" : "Axis";
            snprintf(zn, sizeof(zn), "Z%d", k);
            Z = zone_idx(fn, 1, zn);
            S = sol_idx(fn, 1, Z, sn);
            read_element_nodes(fn, 1, Z, Xr);
            read_field(fn, 1, Z, S, 6, f);
            nscale = read_frame(fn, 1, Z, S, zn, sn, 4, Xr, R, hr, &ho);
            S = i;   /* 1: isotropic, 2: per-axis */
            /* f evaluated independently from the writer's coordinates */
            for (n = 0; n < 8; n++) X[n] = scales[k] * (base[n] + (n % 2 ? 7.0 : 5.0));
            hoe_half_extent(2, 4, X, h);
            hiso = h[0] > h[1] ? h[0] : h[1];
            for (err = 0.0, bad = 0.0, n = 0; n < 4; n++) {
                double dx = X[2 * n] - 0.25 * (X[0] + X[2] + X[4] + X[6]);
                double dy = X[2 * n + 1] - 0.25 * (X[1] + X[3] + X[5] + X[7]);
                double a = dx / (S == 1 ? hiso : h[0]), b = dy / (S == 1 ? hiso : h[1]);
                fw[n] = a * a + a * b + b;
                hoe_cartesian(2, Xr + 2 * n, R, nscale, hr, xi);
                rel = fabs(hoe_modal_value(2, 2, 0, f, xi, 0.0) - fw[n]) / fabs(fw[n]);
                if (rel > err) err = rel;
                /* a reader that recomputes the factors as the full extent */
                {
                    double hb[2] = {2.0 * hr[0], 2.0 * (nscale == 1 ? hr[0] : hr[1])};
                    hoe_cartesian(2, Xr + 2 * n, R, 2, hb, xi);
                    rel = fabs(hoe_modal_value(2, 2, 0, f, xi, 0.0) - fw[n]) / fabs(fw[n]);
                    if (rel > bad) bad = rel;
                }
            }
            CHECK(nscale == (S == 1 ? 1 : 2), "rank of CharacteristicLength read back");
            CHECK(err <= 1e-12, "extent %.0e, %s: vertices reproduce f, rel %.2e",
                  scales[k], S == 1 ? "isotropic" : "per-axis", err);
            CHECK(bad > 1e-3, "extent %.0e, %s: recomputed factors detected (rel %.2g)",
                  scales[k], S == 1 ? "isotropic" : "per-axis", bad);
            printf("  extent %.0e %-9s rel %.1e\n", scales[k],
                   S == 1 ? "isotropic" : "per-axis", err);
        }
    }

    printf("\n5. Anisotropic conditioning (aspect 1e4)\n");
    {
        double A[8] = {3e4, -2, 4e4, -2, 4e4, -1, 3e4, -1}, hw[2], m = 0.0, my = 0.0;
        hoe_half_extent(2, 4, A, hw);
        Z = zone_idx(fn, 1, "Aniso");
        read_element_nodes(fn, 1, Z, Xr);
        nscale = read_frame(fn, 1, Z, 1, "Aniso", "Axis", 4, Xr, R, hr, &ho);
        CHECK(nscale == 2 && hr[0] == hw[0] && hr[1] == hw[1],
              "per-axis CharacteristicLength round-trips exactly (%g, %g)", hr[0], hr[1]);
        for (n = 0; n < 4; n++) {
            hoe_cartesian(2, Xr + 2 * n, R, 2, hr, xi);
            if (fabs(xi[0]) > m) m = fabs(xi[0]);
            if (fabs(xi[1]) > m) m = fabs(xi[1]);
            hoe_cartesian(2, Xr + 2 * n, R, 1, hr, xi);  /* isotropic, long axis */
            if (fabs(xi[1]) > my) my = fabs(xi[1]);
        }
        CHECK(fabs(m - 1.0) < 1e-12, "normalised coordinates in [-1,1] (max %.15g)", m);
        printf("  per-axis max |xi| %.3g; one isotropic factor would leave |eta| <= %.1e\n",
               m, my);
    }
    REQUIRE(cg_close(fn));
}

/* ================================================================== */
/* 6. Time-major ordering and TimeSlab                                 */
/* ================================================================== */

#define FILE_TIME "ho_compliance_time.cgns"

static double g_time(double u, double v, double T)
{
    return 1.0 + u + 2.0 * v + 3.0 * u * v + T * (0.5 + u);
}
static double g_tu(const double *x, double t) { return t * x[0] + 2.0 * x[1]; }

static void test_time(void)
{
    double X[8] = {0, 0, 1, 0, 1, 1, 0, 1}, slab[2] = {2.0, 3.0}, sr[2], one[2] = {1, 1};
    double pu[8], pv[8], pw[8], pt[8], f[8], cm[6], lam[8], u[3] = {0.2, -0.6, 0};
    double Ts[3] = {2.0, 3.0, 2.25}, val;
    const double *cols[3] = {pu, pv, pt};   /* u, v, then the time row */
    static const double cu[4] = {-1, 1, 1, -1}, cv[4] = {-1, -1, 1, 1};
    int fn, B, Z, F, si, S, i, k, ok;
    hoe_lagrange L;

    printf("\n6. Time-major ordering and TimeSlab\n");
    for (i = 0; i < 8; i++) {
        pu[i] = cu[i % 4];
        pv[i] = cv[i % 4];
        pw[i] = 0.0;
        pt[i] = i < 4 ? -1.0 : 1.0;
        f[i] = g_time(pu[i], pv[i], 2.5 + 0.5 * pt[i]);
    }
    fit_modal(1, 1, g_tu, one, cm);
    REQUIRE(cg_open(FILE_TIME, CG_MODE_WRITE, &fn));
    REQUIRE(cg_base_write(fn, "Base2", 2, 2, &B));
    write_zone2(fn, B, "Lag", CGNS_ENUMV(QUAD_4), 4, 1, X, &Z, &F);
    REQUIRE(cg_solution_interpolation_write(fn, B, F, "S", CGNS_ENUMV(QUAD_4), 1, 1,
                                            CGNS_ENUMV(ParametricLagrange), &si));
    REQUIRE(cg_solution_interpolation_points_write(fn, B, F, si, 8, pu, pv, pw, pt));
    S = write_ho_solution(fn, B, Z, "FS", 1, 1, f);
    REQUIRE(cg_sol_time_slab_write(fn, B, Z, S, slab));
    write_zone2(fn, B, "Mod", CGNS_ENUMV(QUAD_4), 4, 1, X, &Z, &F);
    REQUIRE(cg_solution_interpolation_write(fn, B, F, "S", CGNS_ENUMV(QUAD_4), 1, 1,
                                            CGNS_ENUMV(ParametricMonomialsPascal), &si));
    S = write_ho_solution(fn, B, Z, "FS", 1, 1, cm);
    REQUIRE(cg_sol_time_slab_write(fn, B, Z, S, slab));
    REQUIRE(cg_close(fn));

    REQUIRE(cg_open(FILE_TIME, CG_MODE_READ, &fn));
    Z = zone_idx(fn, 1, "Lag");
    S = zone_idx(fn, 1, "Mod");
    memset(pt, 0, sizeof(pt));
    REQUIRE(cg_solution_interpolation_npoints_read(fn, 1, 1, 1, &k));
    REQUIRE(cg_solution_interpolation_points_read(fn, 1, 1, 1, pu, pv, pw, pt));
    CHECK(k == 8, "q=1 QUAD p=1 holds 4 x 2 = 8 points");
    CHECK(pt[0] == pt[1] && pt[1] == pt[2] && pt[2] == pt[3] && pt[4] == pt[5] &&
          pt[5] == pt[6] && pt[6] == pt[7] && pt[3] != pt[4],
          "time row constant over each run of four");
    REQUIRE(cg_sol_time_slab_read(fn, 1, Z, 1, sr));
    CHECK(sr[0] == 2.0 && sr[1] == 3.0, "TimeSlab [2,3] read back");
    CHECK(hoe_tau(2.0, sr) == -1.0 && hoe_tau(3.0, sr) == 1.0, "tau(2) = -1, tau(3) = +1");
    read_field(fn, 1, Z, 1, 8, f);
    CHECK(hoe_lagrange_init(&L, HOE_QUAD, 1, 1, 8, cols) == 0, "space-time basis built");
    for (ok = 1, k = 0; k < 3; k++) {
        hoe_lagrange_eval(&L, u, hoe_tau(Ts[k], sr), lam);
        for (val = 0.0, i = 0; i < 8; i++) val += lam[i] * f[i];
        ok &= fabs(val - g_time(u[0], u[1], Ts[k])) < 1e-13;
    }
    CHECK(ok, "Lagrange solution at T = 2, 3, 2.25 is g at that physical time");
    hoe_lagrange_free(&L);

    {
        int ex[3] = {1, 0, 0}, iu = hoe_pascal_index(2, 1, ex);
        CHECK(iu == 1 && fabs(cm[1 * hoe_pascal_count(2, 1) + iu] - 1.0) < 1e-12 &&
              fabs(cm[2] - 2.0) < 1e-12,
              "modal: tau*u at index h*C(p+d,d)+k = 4, v at 2");
        read_field(fn, 1, S, 1, 6, cm);
        REQUIRE(cg_sol_time_slab_read(fn, 1, S, 1, sr));
        val = hoe_modal_value(2, 1, 1, cm, u, hoe_tau(2.25, sr));
        CHECK(fabs(val - g_tu(u, hoe_tau(2.25, sr))) < 1e-14,
              "modal coefficients read back evaluate tau*u+2v at T=2.25");
    }
    REQUIRE(cg_close(fn));
}

/* ================================================================== */
/* 8. Recorded origin                                                  */
/* ================================================================== */

#define FILE_ORG "ho_compliance_origin.cgns"

static double g_lin(double x, double y) { return 1.0 + 2.0 * x - 3.0 * y; }

/* Mean of g over the bilinear quadrilateral X, by 3x3 Gauss quadrature. */
static double cell_mean(const double *X)
{
    static const double gp[3] = {-0.774596669241483377, 0.0, 0.774596669241483377};
    static const double gw[3] = {5.0 / 9.0, 8.0 / 9.0, 5.0 / 9.0};
    double I = 0.0, A = 0.0, N[4], Nu[4], Nv[4], x, y, xu, xv, yu, yv, J;
    int a, b, i;
    for (a = 0; a < 3; a++)
        for (b = 0; b < 3; b++) {
            double u = gp[a], v = gp[b];
            N[0] = .25 * (1 - u) * (1 - v); N[1] = .25 * (1 + u) * (1 - v);
            N[2] = .25 * (1 + u) * (1 + v); N[3] = .25 * (1 - u) * (1 + v);
            Nu[0] = -.25 * (1 - v); Nu[1] = .25 * (1 - v); Nu[2] = .25 * (1 + v); Nu[3] = -.25 * (1 + v);
            Nv[0] = -.25 * (1 - u); Nv[1] = -.25 * (1 + u); Nv[2] = .25 * (1 + u); Nv[3] = .25 * (1 - u);
            x = y = xu = xv = yu = yv = 0.0;
            for (i = 0; i < 4; i++) {
                x += N[i] * X[2 * i]; y += N[i] * X[2 * i + 1];
                xu += Nu[i] * X[2 * i]; xv += Nv[i] * X[2 * i];
                yu += Nu[i] * X[2 * i + 1]; yv += Nv[i] * X[2 * i + 1];
            }
            J = xu * yv - xv * yu;
            I += gw[a] * gw[b] * J * g_lin(x, y);
            A += gw[a] * gw[b] * J;
        }
    return I / A;
}

static void test_origin(void)
{
    double X[8] = {0, 0, 4, 0, 3, 2, 0, 3}, Xr[8], h[2], R[2], hr[2], C[2], c[3], f[3];
    double A2 = 0.0, cx = 0.0, cy = 0.0, xi[2], err = 0.0, bad = 0.0, Rv[2], mean;
    int fn, B, Z, F, si, S, i, ho;
    cgsize_t d2[2] = {2, 1};

    printf("\n8. Recorded origin (ExpansionOrigin)\n");
    for (i = 0; i < 4; i++) {   /* polygon centroid */
        double x0 = X[2 * i], y0 = X[2 * i + 1], x1 = X[(2 * i + 2) % 8], y1 = X[(2 * i + 3) % 8];
        double cr = x0 * y1 - x1 * y0;
        A2 += cr; cx += (x0 + x1) * cr; cy += (y0 + y1) * cr;
    }
    C[0] = cx / (3.0 * A2);
    C[1] = cy / (3.0 * A2);
    hoe_half_extent(2, 4, X, h);
    c[0] = g_lin(C[0], C[1]);
    c[1] = 2.0 * h[0];
    c[2] = -3.0 * h[1];

    REQUIRE(cg_open(FILE_ORG, CG_MODE_WRITE, &fn));
    REQUIRE(cg_base_write(fn, "Base2", 2, 2, &B));
    write_zone2(fn, B, "Org", CGNS_ENUMV(QUAD_4), 4, 1, X, &Z, &F);
    REQUIRE(cg_solution_interpolation_write(fn, B, F, "S", CGNS_ENUMV(QUAD_4), 1, 0,
                                            CGNS_ENUMV(CartesianMonomialsPascal), &si));
    S = write_ho_solution(fn, B, Z, "FS", 1, 0, c);
    REQUIRE(cg_sol_characteristic_length_write(fn, B, Z, S, 2, 1, h));
    REQUIRE(cg_gopath(fn, "/Base2/Org/FS/InterpolationMetadata"));
    REQUIRE(cg_array_write("ExpansionOrigin", CGNS_ENUMV(RealDouble), 2, d2, C));
    REQUIRE(cg_close(fn));

    REQUIRE(cg_open(FILE_ORG, CG_MODE_READ, &fn));
    read_element_nodes(fn, 1, 1, Xr);
    read_field(fn, 1, 1, 1, 3, f);
    read_frame(fn, 1, 1, 1, "Org", "FS", 4, Xr, R, hr, &ho);
    hoe_barycentre(2, 4, Xr, Rv);
    mean = cell_mean(Xr);
    CHECK(ho && R[0] == C[0] && R[1] == C[1], "ExpansionOrigin read back as the origin");
    CHECK(fabs(Rv[0] - C[0]) > 1e-3, "the centroid differs from the vertex mean");
    CHECK(fabs(f[0] - mean) <= 1e-12 * fabs(mean),
          "coefficient 0 is the cell mean of f (%.15g vs %.15g)", f[0], mean);
    for (i = 0; i < 4; i++) {
        double fv = g_lin(Xr[2 * i], Xr[2 * i + 1]), r;
        hoe_cartesian(2, Xr + 2 * i, R, 2, hr, xi);
        r = fabs(hoe_modal_value(2, 1, 0, f, xi, 0.0) - fv) / fabs(fv);
        if (r > err) err = r;
        hoe_cartesian(2, Xr + 2 * i, Rv, 2, hr, xi);
        r = fabs(hoe_modal_value(2, 1, 0, f, xi, 0.0) - fv) / fabs(fv);
        if (r > bad) bad = r;
    }
    CHECK(err <= 1e-12, "vertices reproduce f with the recorded origin, rel %.2e", err);
    CHECK(bad > 1e-3, "a reader using the vertex mean is detected (rel %.2g)", bad);
    REQUIRE(cg_close(fn));
}

int main(void)
{
    test_lagrange();
    test_modal_ordering();
    test_quad9();
    test_stability();
    test_time();
    test_origin();
    printf("\n%d checks passed, %d failed\n", npass, nfail);
    return nfail ? 1 : 0;
}
