/*
 * test_worked_example.c -- CPEX-0045 v4 §"A complete worked example"
 * (sec:worked-example) compiled and checked.
 *
 * write_example() transcribes the spec's C listing verbatim, in its order.
 * The listing starts with an open file, a base B and a zone Z that already
 * has coordinates and a QUAD_9 section, and it never fills pu/pv or
 * density36; every line supplying one of those is marked "ELIDED" -- nothing
 * else was added or changed.
 *
 * verify_example() then reopens the file and checks every shape, count and
 * value the section states for the tree, through the MLL and, for the raw
 * on-disk payloads the tree diagram quotes, through cgio.  The produced file
 * is run through "cgnscheck -s" by the cgnscheck_worked_example_strict test
 * in CMakeLists.txt, which must report no ERROR.
 */

#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <math.h>
#include "cgnslib.h"
#include "cgns_io.h"

#define FNAME "test_worked_example.cgns"

/* The listing is written with unscoped enumeration names.  In a build with
 * CGNS_ENABLE_SCOPING the library spells them CG_<name>, so map the ones the
 * listing uses and leave the listing itself untouched. */
#ifdef CGNS_SCOPE_ENUMS
# define QUAD_9               CG_QUAD_9
# define GaussLobattoLegendre CG_GaussLobattoLegendre
# define ParametricLagrange   CG_ParametricLagrange
# define InterpolationPoints  CG_InterpolationPoints
# define RealDouble           CG_RealDouble
#endif

static int failures = 0;
static int listing_errors = 0;

/* The listing ignores every return code, so errors raised inside it are
 * counted through the library's error callback instead. */
static void count_errors(int is_error, char *msg)
{
    if (is_error) {
        fprintf(stderr, "ERROR raised inside the spec listing: %s\n", msg);
        listing_errors++;
    } else
        fprintf(stderr, "warning inside the spec listing: %s\n", msg);
}

static void fail(const char *what)
{
    fprintf(stderr, "ERROR: %s\n", what);
    failures++;
}

#define CHK(call) do { if ((call) != CG_OK) { \
        fprintf(stderr, "ERROR: %s failed: %s\n", #call, cg_get_error()); \
        return 1; } } while (0)

/* ------------------------------------------------------------------ */

static int write_example(void)
{
    /* ELIDED: the listing assumes fn, B and Z exist and density36 is filled. */
    int fn, B, Z, sec, cx, i, j, c;
    double x[25], y[25], density36[36];
    cgsize_t zsize[3] = { 25, 4, 0 };
    cgsize_t conn[36];

    /* ---- spec listing, verbatim, starts ---- */
int fam, ei, si, S, F;
double pu[9], pv[9];   /* GLL tensor product on [-1,1]^2 */
    /* ---- spec listing pauses ---- */

    /* ELIDED: the GLL nodes at p=2 are {-1, 0, 1}; listed in the QUAD_9
     * node order (corners, edge midpoints, centre). */
    {
        static const double u9[9] = { -1, 1, 1, -1,  0, 1, 0, -1,  0 };
        static const double v9[9] = { -1, -1, 1, 1, -1, 0, 1,  0,  0 };
        for (i = 0; i < 9; i++) { pu[i] = u9[i]; pv[i] = v9[i]; }
    }

    /* ELIDED: open, base (CellDimension 2, PhysDim 2), and Zone1 with 25
     * vertices, 4 cells.  The 5x5 vertex grid is bent in y so the quadratic
     * cells really are curved. */
    CHK(cg_open(FNAME, CG_MODE_WRITE, &fn));
    CHK(cg_base_write(fn, "Base", 2, 2, &B));
    CHK(cg_zone_write(fn, B, "Zone1", zsize, CGNS_ENUMV(Unstructured), &Z));
    for (j = 0; j < 5; j++)
        for (i = 0; i < 5; i++) {
            x[j*5+i] = 0.5*i;
            y[j*5+i] = 0.5*j + 0.1*sin(0.5*i*3.14159265358979323846/2.0);
        }
    CHK(cg_coord_write(fn, B, Z, CGNS_ENUMV(RealDouble), "CoordinateX", x, &cx));
    CHK(cg_coord_write(fn, B, Z, CGNS_ENUMV(RealDouble), "CoordinateY", y, &cx));
    /* ELIDED: "Cells", 4 QUAD_9 on the 2x2 macro grid. */
    c = 0;
    for (j = 0; j < 2; j++)
        for (i = 0; i < 2; i++) {
            int b = (2*j)*5 + 2*i + 1;            /* 1-based lower-left vertex */
            int n[9];
            n[0] = b;      n[1] = b + 2;   n[2] = b + 12;  n[3] = b + 10;
            n[4] = b + 1;  n[5] = b + 7;   n[6] = b + 11;  n[7] = b + 5;
            n[8] = b + 6;
            for (cx = 0; cx < 9; cx++) conn[c++] = n[cx];
        }
    CHK(cg_section_write(fn, B, Z, "Cells", CGNS_ENUMV(QUAD_9), 1, 4, 0, conn, &sec));
    /* ELIDED: a nodal field, 9 values per cell, cell-major. */
    for (i = 0; i < 36; i++) density36[i] = 1.0 + 0.01*i;

    /* ELIDED: count errors the listing would otherwise discard. */
    cg_configure(CG_CONFIG_ERROR, (void *)count_errors);

    /* ---- spec listing, verbatim, resumes ---- */
cg_family_write(fn, B, "HighOrderFamily", &fam);

/* Mesh basis: quadratic QUAD, control points given explicitly */
cg_element_interpolation_write(fn, B, fam, "QUAD9_Mesh", QUAD_9, &ei);
cg_element_interpolation_points_write(fn, B, fam, ei, pu, pv, NULL);
cg_element_interpolation_distribution_write(fn, B, fam, ei,
                                            GaussLobattoLegendre);

/* Solution basis: degree 2, steady, nodal.  Pass QUAD_9 or QUAD_4 --
   the library normalises the stored tag to QUAD_4 either way. */
cg_solution_interpolation_write(fn, B, fam, "QUAD_P2_Sol",
                                QUAD_9, /*os=*/2, /*ot=*/0,
                                ParametricLagrange, &si);
/* 9 = the control-point count.  It is stated, not derived: (QUAD_4, p=2)
   covers both the complete space of 9 and the serendipity space of 8. */
cg_solution_interpolation_points_write(fn, B, fam, si, 9, pu, pv, NULL, NULL);
cg_solution_interpolation_distribution_write(fn, B, fam, si,
                                             GaussLobattoLegendre);

/* Bind the zone to the family, then write the solution */
cg_goto(fn, B, "Zone_t", Z, "end");
cg_famname_write("HighOrderFamily");

cg_sol_write(fn, B, Z, "Solution", InterpolationPoints, &S);
cg_sol_interpolation_degree_write(fn, B, Z, S, 2, 0);   /* before the field */
cg_field_write(fn, B, Z, S, RealDouble, "Density", density36, &F);
    /* ---- spec listing ends ---- */

    cg_configure(CG_CONFIG_ERROR, NULL);
    if (listing_errors) {
        fprintf(stderr, "ERROR: %d library error(s) inside the spec listing\n",
                listing_errors);
        failures++;
    }
    CHK(cg_close(fn));
    return 0;
}

/* ------------------------------------------------------------------ */

/* Raw node checks through cgio: data type, rank, dims, and I4 payload. */
static void check_node(int cgio, double root, const char *path,
                       const char *label, const char *dtype, int ndim,
                       const cgsize_t *dims, const int *ival)
{
    double id;
    char got[CGIO_MAX_NAME_LENGTH+1], msg[512];
    int nd, k;
    cgsize_t d[CGIO_MAX_DIMENSIONS];

    if (cgio_get_node_id(cgio, root, path, &id)) {
        snprintf(msg, sizeof msg, "%s: node not found", path);
        fail(msg);
        return;
    }
    if (label && (cgio_get_label(cgio, id, got) || strcmp(got, label))) {
        snprintf(msg, sizeof msg, "%s: label '%s', spec says '%s'", path, got, label);
        fail(msg);
    }
    if (dtype && (cgio_get_data_type(cgio, id, got) || strcmp(got, dtype))) {
        snprintf(msg, sizeof msg, "%s: data type '%s', spec says '%s'", path, got, dtype);
        fail(msg);
    }
    if (ndim < 0) return;
    if (cgio_get_dimensions(cgio, id, &nd, d) || nd != ndim) {
        snprintf(msg, sizeof msg, "%s: rank %d, spec says %d", path, nd, ndim);
        fail(msg);
        return;
    }
    for (k = 0; k < nd; k++)
        if (d[k] != dims[k]) {
            snprintf(msg, sizeof msg, "%s: dim[%d] = %ld, spec says %ld", path, k,
                     (long)d[k], (long)dims[k]);
            fail(msg);
        }
    if (ival) {
        int buf[64], n = 1;
        for (k = 0; k < nd; k++) n *= (int)d[k];
        if (n > 64 || cgio_read_all_data_type(cgio, id, "I4", buf)) {
            snprintf(msg, sizeof msg, "%s: cannot read I4 payload", path);
            fail(msg);
            return;
        }
        for (k = 0; k < n; k++)
            if (buf[k] != ival[k]) {
                snprintf(msg, sizeof msg, "%s: value[%d] = %d, spec says %d",
                         path, k, buf[k], ival[k]);
                fail(msg);
            }
    }
}

/* C1 payload equals the expected string. */
static void check_string(int cgio, double root, const char *path,
                         const char *label, const char *want)
{
    double id;
    char buf[64], got[CGIO_MAX_NAME_LENGTH+1], msg[512];
    int nd;
    cgsize_t d[CGIO_MAX_DIMENSIONS];

    if (cgio_get_node_id(cgio, root, path, &id)) {
        snprintf(msg, sizeof msg, "%s: node not found", path);
        fail(msg);
        return;
    }
    if (cgio_get_label(cgio, id, got) || strcmp(got, label)) {
        snprintf(msg, sizeof msg, "%s: label '%s', spec says '%s'", path, got, label);
        fail(msg);
    }
    if (cgio_get_data_type(cgio, id, got) || strcmp(got, "C1") ||
        cgio_get_dimensions(cgio, id, &nd, d) || nd != 1 ||
        d[0] >= (cgsize_t)sizeof buf ||
        cgio_read_all_data_type(cgio, id, "C1", buf)) {
        snprintf(msg, sizeof msg, "%s: not a readable C1 string", path);
        fail(msg);
        return;
    }
    buf[d[0]] = '\0';
    if (strcmp(buf, want)) {
        snprintf(msg, sizeof msg, "%s: '%s', spec says '%s'", path, buf, want);
        fail(msg);
    }
}

static int verify_example(void)
{
    int fn, cgio, nb, nz, nf, ne, ns, nsec, nsol, nfld, ncoord, i;
    int cdim, pdim, os, ot, sd, td, npts, nbndry, parent;
    double root, id;
    char name[CGIO_MAX_NAME_LENGTH+1], fam[CGIO_MAX_NAME_LENGTH+1];
    cgsize_t zsize[3], start, end;
    CGNS_ENUMT(ElementType_t) et;
    CGNS_ENUMT(InterpolationType_t) it;
    CGNS_ENUMT(ControlPointDistribution_t) cpd;
    CGNS_ENUMT(GridLocation_t) loc;
    CGNS_ENUMT(ZoneType_t) zt;
    double pu[9], pv[9], su[9], sv[9], dens[36];

    CHK(cg_open(FNAME, CG_MODE_READ, &fn));

    /* CGNSBase_t "Base" [2, 2] */
    CHK(cg_nbases(fn, &nb));
    if (nb != 1) fail("expected one base");
    CHK(cg_base_read(fn, 1, name, &cdim, &pdim));
    if (strcmp(name, "Base") || cdim != 2 || pdim != 2) fail("base is not \"Base\" [2,2]");

    /* Family_t "HighOrderFamily" with one of each interpolation node */
    CHK(cg_nfamilies(fn, 1, &nf));
    if (nf != 1) fail("expected one family");
    CHK(cg_family_read(fn, 1, 1, fam, &nb, &nz));
    if (strcmp(fam, "HighOrderFamily")) fail("family is not \"HighOrderFamily\"");

    CHK(cg_nelement_interpolation_read(fn, 1, 1, &ne));
    if (ne != 1) fail("expected one ElementInterpolation_t");
    CHK(cg_element_interpolation_read(fn, 1, 1, 1, name, &et));
    if (strcmp(name, "QUAD9_Mesh") || et != CGNS_ENUMV(QUAD_9))
        fail("ElementInterpolation_t is not \"QUAD9_Mesh\" keyed on QUAD_9");
    CHK(cg_element_interpolation_type_read(fn, 1, 1, 1, &it));
    if (it != CGNS_ENUMV(ParametricLagrange))
        fail("ElementInterpolation_t with control points must read as ParametricLagrange");
    CHK(cg_element_interpolation_points_read(fn, 1, 1, 1, pu, pv, NULL));
    CHK(cg_element_interpolation_distribution_read(fn, 1, 1, 1, &cpd));
    if (cpd != CGNS_ENUMV(GaussLobattoLegendre))
        fail("ElementInterpolation_t distribution is not GaussLobattoLegendre");

    CHK(cg_nsolution_interpolation_read(fn, 1, 1, &ns));
    if (ns != 1) fail("expected one SolutionInterpolation_t");
    CHK(cg_solution_interpolation_read(fn, 1, 1, 1, name, &et, &os, &ot, &it));
    /* "The SolutionInterpolation_t payload stores QUAD_4, not QUAD_9" */
    if (strcmp(name, "QUAD_P2_Sol") || et != CGNS_ENUMV(QUAD_4) || os != 2 ||
        ot != 0 || it != CGNS_ENUMV(ParametricLagrange))
        fail("SolutionInterpolation_t is not \"QUAD_P2_Sol\" [QUAD_4, 2, 0] ParametricLagrange");
    CHK(cg_solution_interpolation_npoints_read(fn, 1, 1, 1, &npts));
    if (npts != 9) fail("SolutionInterpolation_t control-point count is not 9");
    CHK(cg_solution_interpolation_points_read(fn, 1, 1, 1, su, sv, NULL, NULL));
    CHK(cg_solution_interpolation_distribution_read(fn, 1, 1, 1, &cpd));
    if (cpd != CGNS_ENUMV(GaussLobattoLegendre))
        fail("SolutionInterpolation_t distribution is not GaussLobattoLegendre");
    /* "same shape and, here, the same contents" */
    for (i = 0; i < 9; i++)
        if (pu[i] != su[i] || pv[i] != sv[i])
            fail("the two LagrangeControlPoints arrays differ");

    /* Zone_t "Zone1" Unstructured [25, 4, 0] */
    CHK(cg_nzones(fn, 1, &nz));
    if (nz != 1) fail("expected one zone");
    CHK(cg_zone_read(fn, 1, 1, name, zsize));
    CHK(cg_zone_type(fn, 1, 1, &zt));
    if (strcmp(name, "Zone1") || zt != CGNS_ENUMV(Unstructured) ||
        zsize[0] != 25 || zsize[1] != 4 || zsize[2] != 0)
        fail("zone is not \"Zone1\" Unstructured [25,4,0]");
    CHK(cg_goto(fn, 1, "Zone_t", 1, NULL));
    CHK(cg_famname_read(fam));
    if (strcmp(fam, "HighOrderFamily")) fail("zone FamilyName is not \"HighOrderFamily\"");
    CHK(cg_ncoords(fn, 1, 1, &ncoord));
    if (ncoord != 2) fail("expected CoordinateX and CoordinateY only");

    /* Elements_t "Cells" [QUAD_9, 0], range [1,4], connectivity [36] */
    CHK(cg_nsections(fn, 1, 1, &nsec));
    if (nsec != 1) fail("expected one section");
    CHK(cg_section_read(fn, 1, 1, 1, name, &et, &start, &end, &nbndry, &parent));
    if (strcmp(name, "Cells") || et != CGNS_ENUMV(QUAD_9) || start != 1 ||
        end != 4 || nbndry != 0)
        fail("section is not \"Cells\" QUAD_9 [1,4]");

    /* FlowSolution_t "Solution": InterpolationPoints, degrees [2,0],
     * Density of length L = 4 x 9 = 36 */
    CHK(cg_nsols(fn, 1, 1, &nsol));
    if (nsol != 1) fail("expected one FlowSolution_t");
    CHK(cg_sol_info(fn, 1, 1, 1, name, &loc));
    if (strcmp(name, "Solution") || loc != CGNS_ENUMV(InterpolationPoints))
        fail("FlowSolution_t is not \"Solution\" at InterpolationPoints");
    CHK(cg_sol_interpolation_degree_read(fn, 1, 1, 1, &sd, &td));
    if (sd != 2 || td != 0) fail("InterpolationDegrees is not [2,0]");
    CHK(cg_nfields(fn, 1, 1, 1, &nfld));
    if (nfld != 1) fail("expected one field");
    {
        cgsize_t r1 = 1, r2 = 36;
        CHK(cg_field_read(fn, 1, 1, 1, "Density", CGNS_ENUMV(RealDouble),
                          &r1, &r2, dens));
        for (i = 0; i < 36; i++)
            if (fabs(dens[i] - (1.0 + 0.01*i)) > 1.0e-15) {
                fail("Density round-trip");
                break;
            }
    }

    /* Raw layout, as drawn in the tree. */
    CHK(cg_get_cgio(fn, &cgio));
    CHK(cg_root_id(fn, &root));
    {
        const cgsize_t d1 = 1, d2 = 2, d3 = 3, d36 = 36, d25 = 25;
        const cgsize_t d29[2] = { 2, 9 }, dz[2] = { 1, 3 };
        const int base_v[2] = { 2, 2 };
        const int ei_v[1] = { CGNS_ENUMV(QUAD_9) };
        const int si_v[3] = { CGNS_ENUMV(QUAD_4), 2, 0 };
        const int zone_v[3] = { 25, 4, 0 };
        const int sec_v[2] = { CGNS_ENUMV(QUAD_9), 0 };
        const int rng_v[2] = { 1, 4 };
        const int deg_v[2] = { 2, 0 };

        check_node(cgio, root, "/Base", "CGNSBase_t", "I4", 1, &d2, base_v);
        check_node(cgio, root, "/Base/HighOrderFamily", "Family_t", NULL, -1, NULL, NULL);
        check_node(cgio, root, "/Base/HighOrderFamily/QUAD9_Mesh",
                   "ElementInterpolation_t", "I4", 1, &d1, ei_v);
        check_node(cgio, root, "/Base/HighOrderFamily/QUAD9_Mesh/LagrangeControlPoints",
                   "DataArray_t", "R8", 2, d29, NULL);
        check_string(cgio, root, "/Base/HighOrderFamily/QUAD9_Mesh/ControlPointDistribution",
                     "ControlPointDistribution_t", "GaussLobattoLegendre");
        check_node(cgio, root, "/Base/HighOrderFamily/QUAD_P2_Sol",
                   "SolutionInterpolation_t", "I4", 1, &d3, si_v);
        check_string(cgio, root, "/Base/HighOrderFamily/QUAD_P2_Sol/InterpolationType",
                     "InterpolationType_t", "ParametricLagrange");
        check_node(cgio, root, "/Base/HighOrderFamily/QUAD_P2_Sol/LagrangeControlPoints",
                   "DataArray_t", "R8", 2, d29, NULL);
        check_string(cgio, root, "/Base/HighOrderFamily/QUAD_P2_Sol/ControlPointDistribution",
                     "ControlPointDistribution_t", "GaussLobattoLegendre");
        /* The tree draws the zone payload as I4 "[25, 4, 0]"; on disk it is
         * the usual IndexDimension x 3 array, rank 2 [1, 3], and its type
         * follows cgsize_t (I8 in a CGNS_ENABLE_64BIT build). */
        check_node(cgio, root, "/Base/Zone1", "Zone_t",
                   sizeof(cgsize_t) == 8 ? "I8" : "I4", 2, dz, zone_v);
        check_string(cgio, root, "/Base/Zone1/FamilyName", "FamilyName_t",
                     "HighOrderFamily");
        check_node(cgio, root, "/Base/Zone1/GridCoordinates/CoordinateX",
                   "DataArray_t", "R8", 1, &d25, NULL);
        check_node(cgio, root, "/Base/Zone1/GridCoordinates/CoordinateY",
                   "DataArray_t", "R8", 1, &d25, NULL);
        check_node(cgio, root, "/Base/Zone1/Cells", "Elements_t", "I4", 1, &d2, sec_v);
        check_node(cgio, root, "/Base/Zone1/Cells/ElementRange", "IndexRange_t",
                   NULL, 1, &d2, rng_v);
        check_node(cgio, root, "/Base/Zone1/Cells/ElementConnectivity",
                   "DataArray_t", NULL, 1, &d36, NULL);
        check_string(cgio, root, "/Base/Zone1/Solution/GridLocation",
                     "GridLocation_t", "InterpolationPoints");
        check_node(cgio, root, "/Base/Zone1/Solution/InterpolationDegrees",
                   "IndexArray_t", "I4", 1, &d2, deg_v);
        check_node(cgio, root, "/Base/Zone1/Solution/Density",
                   "DataArray_t", "R8", 1, &d36, NULL);
        /* "there is no InterpolationMetadata container" */
        if (cgio_get_node_id(cgio, root, "/Base/Zone1/Solution/InterpolationMetadata",
                             &id) == CG_OK)
            fail("an InterpolationMetadata container was written");
    }

    CHK(cg_close(fn));
    return 0;
}

int main(void)
{
    printf("CPEX-0045 v4 worked example (sec:worked-example)\n");
    if (write_example()) return 1;
    printf("  spec listing compiled and wrote %s\n", FNAME);
    if (verify_example()) return 1;
    if (failures) {
        fprintf(stderr, "\n%d failure(s)\n", failures);
        return 1;
    }
    printf("  every shape and count stated in the section verified  OK\n");
    return 0;
}
