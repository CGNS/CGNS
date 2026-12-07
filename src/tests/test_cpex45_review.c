/*
 * Regression coverage for CPEX-0045 library fixes:
 *
 *  1. A variable-degree block (point set) is sized over the listed elements
 *     only; sizing the whole zone first used to disable validation for a
 *     conforming file.
 *  2. A withdrawn MonomialCoefficients child of a SolutionInterpolation_t is
 *     rejected on read, like any name other than LagrangeControlPoints.
 *  3. A SolutionInterpolation_t with InterpolationType UserDefined disables
 *     field-length validation on read and is rejected on field write.
 *  4. IsoParametric: TemporalDegree must be 0 on write; the family-level points
 *     read and npoints read resolve the mesh node, ignore a disagreeing degree
 *     with a warning in either direction,
 *     and report CG_NODE_NOT_FOUND where only the standard layout applies.
 *  5. InterpolationPoints is rejected on a Structured zone by cg_sol_write
 *     and on read.
 *  6. CharacteristicLength is written only for CartesianMonomialsPascal, and
 *     create refuses an existing array of a different shape.
 *  7. Degree-of-freedom representability is enforced on write.
 *  8. DataSize() keys on InterpolationDegrees: a CellCenter point-set block
 *     with degrees is sized by N_DOFs, not by its point count.
 *  9. A SolutionInterpolation_t stored with a high-order tag (pre-adoption
 *     drafts) is read as its basic tag; count/find/write all use the basic
 *     key, and a collision after normalisation is rejected on open.
 * 10. CharacteristicLength directly under a FlowSolution_t that carries
 *     InterpolationDegrees is rejected on read and on field write; on an
 *     ordinary solution it stays an ordinary field.
 * 11. ZoneSubRegion_t rejects GridLocation InterpolationPoints on write and
 *     on read.
 * 12. Polygonal/polyhedral cells: NFACE_n (3-D) and NGON_n (2-D) carry a
 *     CartesianMonomialsPascal basis with N_DOFs = C(p+d,d)*(q+1); whole-zone,
 *     PointRange and PointList sizing; CharacteristicLength round-trip; a
 *     degree with no basis is unsizable, not a crash.
 * 13. Tags that cannot key an interpolation node: NGON_n/NFACE_n with any
 *     other InterpolationType, ElementInterpolation_t on NGON_n/NFACE_n, and
 *     MIXED/NODE anywhere -- on write, on read, and in the size helpers.
 * 14. API review: points write refused for UserDefined; ranged
 *     CharacteristicLength write before create leaves no empty container;
 *     numElements checked against |E| on create and write; UserDefined
 *     ControlPointDistribution accepted; InterpolationMetadata on an ordinary
 *     solution is user data; InterpolationDegrees on a Vertex solution is
 *     rejected on read.
 * 15. LagrangeControlPoints is required on ParametricLagrange (field write
 *     refused naming the cause, file rejected on open); the Lagrange spaces a
 *     point count may identify -- complete, or the admitted serendipity spaces
 *     (QUAD 4p, HEXA 12p-4 and (p+1)^3-(p-1)^3, PENTA 15 and PYRA 13 at p=2)
 *     -- on the solution side (write and read) and as mesh tags.
 * 16. IsoParametric does not resolve for an element whose tag is incomplete
 *     with no defined space (TRI_9): the missing-basis path -- field write
 *     refused naming the cause, the file still opens; a TRI_10 element
 *     resolves to its 10 nodes.
 * 17. InterpolationMetadata holds CharacteristicLength, ExpansionOrigin and
 *     TimeSlab.  TimeSlab: written only where TemporalDegree > 0, bounds
 *     ordered, container created or reused, round-trip, CG_NODE_NOT_FOUND
 *     where absent, malformed nodes rejected on open.  ExpansionOrigin:
 *     written with cg_array_write, round-trip, rejected on open without
 *     CharacteristicLength or with another shape.  InterpolationDegrees on a
 *     Structured zone is ignored on read.
 * 18. A PointRange high-order block is sized in a single write session and
 *     after a zone of another IndexDimension was read; a modal node whose
 *     degree-of-freedom count is not representable is rejected on open;
 *     CharacteristicLength covers the cells of a point set, not its indices;
 *     InterpolationPoints is refused on a BC_t; a ControlPointDistribution on
 *     a node without control points is ignored.  Also writes the files the
 *     cgnscheck_cpex45_chk_* tests read.
 */
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include "cgnslib.h"
#include "ho_test_points.h"
#include "cgns_io.h"

#ifndef CGNS_ENUMV
#define CGNS_ENUMV(e) e
#define CGNS_ENUMT(e) e
#endif

static int nfail = 0;

#define CHECK(cond, msg) do { \
    if (!(cond)) { \
        fprintf(stderr, "FAIL line %d: %s (%s)\n", __LINE__, msg, cg_get_error()); \
        nfail++; \
    } } while (0)

#define REQUIRE(call) do { \
    if (call) { \
        fprintf(stderr, "line %d: %s failed: %s\n", __LINE__, #call, cg_get_error()); \
        exit(1); \
    } } while (0)

/* A 3-D zone with one HEXA_8 (element 1) and one TETRA_4 (element 2), bound to
 * family "Fam". */
static void write_hex_tet_zone(int fn, int *B, int *Z, int *F)
{
    cgsize_t sz[3] = {12, 2, 0};
    cgsize_t hex[8] = {1, 2, 3, 4, 5, 6, 7, 8};
    cgsize_t tet[4] = {9, 10, 11, 12};
    double x[12], y[12], z[12];
    int k, C, S;

    for (k = 0; k < 12; k++) {
        x[k] = (double)(k % 2);
        y[k] = (double)((k / 2) % 2);
        z[k] = (double)(k / 4);
    }
    REQUIRE(cg_base_write(fn, "Base", 3, 3, B));
    REQUIRE(cg_zone_write(fn, *B, "Zone", sz, CGNS_ENUMV(Unstructured), Z));
    REQUIRE(cg_coord_write(fn, *B, *Z, CGNS_ENUMV(RealDouble), "CoordinateX", x, &C));
    REQUIRE(cg_coord_write(fn, *B, *Z, CGNS_ENUMV(RealDouble), "CoordinateY", y, &C));
    REQUIRE(cg_coord_write(fn, *B, *Z, CGNS_ENUMV(RealDouble), "CoordinateZ", z, &C));
    REQUIRE(cg_section_write(fn, *B, *Z, "Hex", CGNS_ENUMV(HEXA_8), 1, 1, 0, hex, &S));
    REQUIRE(cg_section_write(fn, *B, *Z, "Tet", CGNS_ENUMV(TETRA_4), 2, 2, 0, tet, &S));
    REQUIRE(cg_family_write(fn, *B, "Fam", F));
    REQUIRE(cg_goto(fn, *B, "Zone_t", *Z, NULL));
    REQUIRE(cg_famname_write("Fam"));
}

/* Add a DataArray_t of n doubles under the node at path, below the library. */
static void inject_array(int fn, const char *path, const char *name, int n)
{
    int cgio;
    double root, parent, id;
    cgsize_t dim = n;
    double *buf = (double *)calloc((size_t)n, sizeof(double));

    REQUIRE(cg_get_cgio(fn, &cgio));
    REQUIRE(cg_root_id(fn, &root));
    if (cgio_get_node_id(cgio, root, path, &parent) ||
        cgio_create_node(cgio, parent, name, &id) ||
        cgio_set_label(cgio, id, "DataArray_t") ||
        cgio_set_dimensions(cgio, id, "R8", 1, &dim) ||
        cgio_write_all_data(cgio, id, buf)) {
        fprintf(stderr, "inject %s/%s failed\n", path, name);
        exit(1);
    }
    free(buf);
}

/* 1. Variable degree. */
static void test_variable_degree_read(void)
{
    int fn, B, Z, F, S, Fld, si;
    cgsize_t tet_elem = 2;
    double data[20] = {0};

    REQUIRE(cg_open("cpex45_vardeg.cgns", CG_MODE_WRITE, &fn));
    write_hex_tet_zone(fn, &B, &Z, &F);
    /* Only the TETRA carries degree 3; no (HEXA_8, 3, 0) node exists. */
    REQUIRE(cgt_sol_lagrange_write(fn, B, F, "TetP3", CGNS_ENUMV(TETRA_4),
                                            3, 0, &si));
    REQUIRE(cg_sol_ptset_write(fn, B, Z, "FS_Tet", CGNS_ENUMV(InterpolationPoints),
                               CGNS_ENUMV(PointList), 1, &tet_elem, &S));
    REQUIRE(cg_sol_interpolation_degree_write(fn, B, Z, S, 3, 0));
    REQUIRE(cg_field_write(fn, B, Z, S, CGNS_ENUMV(RealDouble), "Density", data, &Fld));
    REQUIRE(cg_close(fn));

    REQUIRE(cg_open("cpex45_vardeg.cgns", CG_MODE_READ, &fn));
    {
        int dd; cgsize_t dv[3];
        CHECK(cg_sol_size(fn, 1, 1, 1, &dd, dv) == CG_OK && dd == 1 && dv[0] == 20,
              "variable-degree TETRA_4 block at p=3 sizes to 20");
    }
    REQUIRE(cg_close(fn));

    /* Validation must be live: a field of the wrong length is now rejected.
     * Before the fix the whole-zone pass failed on the HEXA, which turned
     * checking off and let this file open. */
    REQUIRE(cg_open("cpex45_vardeg.cgns", CG_MODE_MODIFY, &fn));
    inject_array(fn, "/Base/Zone/FS_Tet", "Wrong", 7);
    REQUIRE(cg_close(fn));
    CHECK(cg_open("cpex45_vardeg.cgns", CG_MODE_READ, &fn) != CG_OK,
          "mis-sized variable-degree field is rejected on open");
}

/* 2. MonomialCoefficients is rejected on read. */
static void test_monomial_coefficients_ignored(void)
{
    int fn, B, Z, F, si;

    REQUIRE(cg_open("cpex45_monocoef.cgns", CG_MODE_WRITE, &fn));
    write_hex_tet_zone(fn, &B, &Z, &F);
    REQUIRE(cg_solution_interpolation_write(fn, B, F, "TetModal", CGNS_ENUMV(TETRA_4),
                                            2, 0, CGNS_ENUMV(ParametricMonomialsPascal), &si));
    REQUIRE(cg_close(fn));
    REQUIRE(cg_open("cpex45_monocoef.cgns", CG_MODE_MODIFY, &fn));
    inject_array(fn, "/Base/Fam/TetModal", "MonomialCoefficients", 10);
    REQUIRE(cg_close(fn));

    CHECK(cg_open("cpex45_monocoef.cgns", CG_MODE_READ, &fn) != CG_OK,
          "file with withdrawn MonomialCoefficients is rejected");
}

/* 3. UserDefined InterpolationType. */
static void test_userdefined_type(void)
{
    int fn, B, Z, F, S, Fld, si;
    double data[64] = {0};

    REQUIRE(cg_open("cpex45_userdef.cgns", CG_MODE_WRITE, &fn));
    write_hex_tet_zone(fn, &B, &Z, &F);
    REQUIRE(cg_solution_interpolation_write(fn, B, F, "HexUD", CGNS_ENUMV(HEXA_8),
                                            2, 0, CGNS_ENUMV(InterpolationTypeUserDefined), &si));
    REQUIRE(cg_solution_interpolation_write(fn, B, F, "TetUD", CGNS_ENUMV(TETRA_4),
                                            2, 0, CGNS_ENUMV(InterpolationTypeUserDefined), &si));
    REQUIRE(cg_sol_write(fn, B, Z, "FS", CGNS_ENUMV(InterpolationPoints), &S));
    REQUIRE(cg_sol_interpolation_degree_write(fn, B, Z, S, 2, 0));
    CHECK(cg_field_write(fn, B, Z, S, CGNS_ENUMV(RealDouble), "Density", data, &Fld) != CG_OK,
          "field write is rejected when the basis is UserDefined");
    REQUIRE(cg_close(fn));

    /* A field placed below the library has no derivable length: open with
     * validation disabled rather than fail. */
    REQUIRE(cg_open("cpex45_userdef.cgns", CG_MODE_MODIFY, &fn));
    inject_array(fn, "/Base/Zone/FS", "Density", 37);
    REQUIRE(cg_close(fn));
    CHECK(cg_open("cpex45_userdef.cgns", CG_MODE_READ, &fn) == CG_OK,
          "UserDefined basis does not make the file unreadable");
    cg_close(fn);
}

/* 4. IsoParametric. */
static void test_isoparametric(void)
{
    int fn, B, Z, F, F2, en, s1, s2, s3, sh, np;
    /* TETRA_10 standard nodes on the bi-unit reference tetrahedron. */
    double pu[10] = {-1, 1, -1, -1, 0, 0, -1, -1, 0, -1};
    double pv[10] = {-1, -1, 1, -1, -1, 0, 0, -1, -1, 0};
    double pw[10] = {-1, -1, -1, 1, -1, -1, -1, 0, 0, 0};
    double ru[20], rv[20], rw[20];

    REQUIRE(cg_open("cpex45_iso.cgns", CG_MODE_WRITE, &fn));
    write_hex_tet_zone(fn, &B, &Z, &F);
    REQUIRE(cg_element_interpolation_write(fn, B, F, "Tet10", CGNS_ENUMV(TETRA_10), &en));
    REQUIRE(cg_element_interpolation_points_write(fn, B, F, en, pu, pv, pw));
    CHECK(cg_solution_interpolation_write(fn, B, F, "IsoT1", CGNS_ENUMV(TETRA_4), 2, 1,
                                          CGNS_ENUMV(IsoParametric), &s1) != CG_OK,
          "IsoParametric with TemporalDegree 1 is rejected");
    REQUIRE(cg_solution_interpolation_write(fn, B, F, "IsoP2", CGNS_ENUMV(TETRA_4), 2, 0,
                                            CGNS_ENUMV(IsoParametric), &s1));
    REQUIRE(cg_solution_interpolation_write(fn, B, F, "IsoP3", CGNS_ENUMV(TETRA_4), 3, 0,
                                            CGNS_ENUMV(IsoParametric), &s2));
    REQUIRE(cg_solution_interpolation_write(fn, B, F, "IsoP1", CGNS_ENUMV(TETRA_4), 1, 0,
                                            CGNS_ENUMV(IsoParametric), &s3));
    REQUIRE(cg_solution_interpolation_write(fn, B, F, "IsoHex", CGNS_ENUMV(HEXA_8), 1, 0,
                                            CGNS_ENUMV(IsoParametric), &sh));
    /* A second family with two mesh nodes of the TETRA family. */
    REQUIRE(cg_family_write(fn, B, "Fam2", &F2));
    REQUIRE(cg_element_interpolation_write(fn, B, F2, "Tet10", CGNS_ENUMV(TETRA_10), &en));
    REQUIRE(cg_element_interpolation_points_write(fn, B, F2, en, pu, pv, pw));
    REQUIRE(cg_element_isoparametric_write(fn, B, F2, "Tet4", CGNS_ENUMV(TETRA_4), &en));
    REQUIRE(cg_solution_interpolation_write(fn, B, F2, "IsoAmb", CGNS_ENUMV(TETRA_4), 2, 0,
                                            CGNS_ENUMV(IsoParametric), &s1));
    REQUIRE(cg_close(fn));

    REQUIRE(cg_open("cpex45_iso.cgns", CG_MODE_READ, &fn));
    /* Indices follow write order: IsoP2=1, IsoP3=2, IsoP1=3, IsoHex=4. */
    CHECK(cg_solution_interpolation_npoints_read(fn, 1, 1, 1, &np) == CG_OK && np == 10,
          "npoints of IsoParametric resolves to the mesh node (10)");
    CHECK(cg_solution_interpolation_points_read(fn, 1, 1, 1, ru, rv, rw, NULL) == CG_OK &&
          ru[1] == 1.0 && rw[3] == 1.0, "matching degree returns mesh points");
    CHECK(cg_solution_interpolation_points_read(fn, 1, 1, 2, ru, rv, rw, NULL) == CG_OK &&
          ru[1] == 1.0, "disagreeing degree (mesh smaller) is ignored, mesh points returned");
    CHECK(cg_solution_interpolation_npoints_read(fn, 1, 1, 2, &np) == CG_OK && np == 10,
          "npoints ignores the disagreeing degree");
    CHECK(cg_solution_interpolation_points_read(fn, 1, 1, 3, ru, rv, rw, NULL) == CG_OK &&
          ru[1] == 1.0, "disagreeing degree (mesh larger) is ignored, mesh points returned");
    CHECK(cg_solution_interpolation_npoints_read(fn, 1, 1, 3, &np) == CG_OK && np == 10,
          "npoints returns the mesh node's count when the degree is too low");
    CHECK(cg_solution_interpolation_points_read(fn, 1, 1, 4, ru, rv, rw, NULL) == CG_NODE_NOT_FOUND,
          "no mesh node: standard layout, CG_NODE_NOT_FOUND");
    CHECK(cg_solution_interpolation_npoints_read(fn, 1, 1, 4, &np) == CG_NODE_NOT_FOUND,
          "no mesh node: npoints CG_NODE_NOT_FOUND");
    CHECK(cg_solution_interpolation_points_read(fn, 1, 2, 1, ru, rv, rw, NULL) == CG_ERROR,
          "two mesh nodes share the basic tag: ambiguous");
    CHECK(cg_solution_interpolation_npoints_read(fn, 1, 2, 1, &np) == CG_ERROR,
          "two mesh nodes share the basic tag: npoints ambiguous");
    cg_close(fn);
}

/* 5. Structured zone: refused on write, and on read. */
static void test_structured_rejected(void)
{
    int fn, B, Z, S, cgio;
    cgsize_t sz[9] = {3, 3, 3, 2, 2, 2, 0, 0, 0};
    double root, id;
    const char *loc = "InterpolationPoints";
    cgsize_t len = (cgsize_t)strlen(loc);

    REQUIRE(cg_open("cpex45_struct.cgns", CG_MODE_WRITE, &fn));
    REQUIRE(cg_base_write(fn, "Base", 3, 3, &B));
    REQUIRE(cg_zone_write(fn, B, "Zone", sz, CGNS_ENUMV(Structured), &Z));
    CHECK(cg_sol_write(fn, B, Z, "FS", CGNS_ENUMV(InterpolationPoints), &S) != CG_OK,
          "InterpolationPoints rejected on a Structured zone");
    REQUIRE(cg_sol_write(fn, B, Z, "FS_CC", CGNS_ENUMV(CellCenter), &S));
    REQUIRE(cg_close(fn));

    /* The same layout built below the library. */
    REQUIRE(cg_open("cpex45_struct.cgns", CG_MODE_MODIFY, &fn));
    REQUIRE(cg_get_cgio(fn, &cgio));
    REQUIRE(cg_root_id(fn, &root));
    if (cgio_get_node_id(cgio, root, "/Base/Zone/FS_CC/GridLocation", &id) ||
        cgio_set_dimensions(cgio, id, "C1", 1, &len) ||
        cgio_write_all_data(cgio, id, loc)) {
        fprintf(stderr, "rewrite GridLocation failed\n");
        exit(1);
    }
    REQUIRE(cg_close(fn));
    CHECK(cg_open("cpex45_struct.cgns", CG_MODE_READ, &fn) != CG_OK &&
          strstr(cg_get_error(), "Structured") != NULL,
          "InterpolationPoints on a Structured zone rejected on read");
}

/* 6. CharacteristicLength. */
static void test_characteristic_length(void)
{
    int fn, B, Z, F, S1, S2, si;
    double h[2] = {1.0, 2.0};

    REQUIRE(cg_open("cpex45_charlen.cgns", CG_MODE_WRITE, &fn));
    write_hex_tet_zone(fn, &B, &Z, &F);
    REQUIRE(cgt_sol_lagrange_write(fn, B, F, "HexL", CGNS_ENUMV(HEXA_8), 1, 0, &si));
    REQUIRE(cgt_sol_lagrange_write(fn, B, F, "TetL", CGNS_ENUMV(TETRA_4), 1, 0, &si));
    REQUIRE(cg_solution_interpolation_write(fn, B, F, "HexC", CGNS_ENUMV(HEXA_8), 2, 0,
                                            CGNS_ENUMV(CartesianMonomialsPascal), &si));
    REQUIRE(cg_solution_interpolation_write(fn, B, F, "TetC", CGNS_ENUMV(TETRA_4), 2, 0,
                                            CGNS_ENUMV(CartesianMonomialsPascal), &si));
    REQUIRE(cg_sol_write(fn, B, Z, "FS_L", CGNS_ENUMV(InterpolationPoints), &S1));
    REQUIRE(cg_sol_interpolation_degree_write(fn, B, Z, S1, 1, 0));
    CHECK(cg_sol_characteristic_length_write(fn, B, Z, S1, 1, 2, h) != CG_OK,
          "CharacteristicLength rejected for a Lagrange basis");
    CHECK(cg_sol_characteristic_length_create(fn, B, Z, S1, 1, 2) != CG_OK,
          "CharacteristicLength create rejected for a Lagrange basis");

    REQUIRE(cg_sol_write(fn, B, Z, "FS_C", CGNS_ENUMV(InterpolationPoints), &S2));
    REQUIRE(cg_sol_interpolation_degree_write(fn, B, Z, S2, 2, 0));
    CHECK(cg_sol_characteristic_length_create(fn, B, Z, S2, 1, 2) == CG_OK,
          "CharacteristicLength create for CartesianMonomialsPascal");
    CHECK(cg_sol_characteristic_length_create(fn, B, Z, S2, 1, 2) == CG_OK,
          "repeated create with the same shape is idempotent");
    CHECK(cg_sol_characteristic_length_create(fn, B, Z, S2, 3, 2) != CG_OK,
          "create with a different shape is refused");
    cg_close(fn);
}

/* 7. Representability. */
static void test_representability(void)
{
    int fn, B, Z, F, S, si;

    REQUIRE(cg_open("cpex45_repr.cgns", CG_MODE_WRITE, &fn));
    write_hex_tet_zone(fn, &B, &Z, &F);
    CHECK(cg_solution_interpolation_write(fn, B, F, "Huge", CGNS_ENUMV(HEXA_8), 1000, 1000,
                                          CGNS_ENUMV(ParametricLagrange), &si) != CG_OK,
          "(HEXA_8, 1000, 1000) Lagrange rejected: count overflows int");
    CHECK(cg_solution_interpolation_write(fn, B, F, "HugeM", CGNS_ENUMV(TETRA_4), 1000, 1000,
                                          CGNS_ENUMV(ParametricMonomialsPascal), &si) != CG_OK,
          "(TETRA_4, 1000, 1000) modal rejected: count overflows int");
    REQUIRE(cg_sol_write(fn, B, Z, "FS", CGNS_ENUMV(InterpolationPoints), &S));
    CHECK(cg_sol_interpolation_degree_write(fn, B, Z, S, 1000, 1000) != CG_OK,
          "degree (1000, 1000) rejected on a 3-D zone");
    CHECK(cg_sol_interpolation_degree_write(fn, B, Z, S, 150, 20) == CG_OK,
          "degree (150, 20) is representable and accepted");
    cg_close(fn);
}

/* 8. CellCenter point-set block with InterpolationDegrees. */
static void test_cellcenter_degrees(void)
{
    int fn, B, Z, F, S, Fld, si;
    cgsize_t tet_elem = 2;
    double data[10] = {0};

    REQUIRE(cg_open("cpex45_cc.cgns", CG_MODE_WRITE, &fn));
    write_hex_tet_zone(fn, &B, &Z, &F);
    REQUIRE(cgt_sol_lagrange_write(fn, B, F, "TetP2", CGNS_ENUMV(TETRA_4),
                                            2, 0, &si));
    REQUIRE(cg_sol_ptset_write(fn, B, Z, "FS_CC", CGNS_ENUMV(CellCenter),
                               CGNS_ENUMV(PointList), 1, &tet_elem, &S));
    REQUIRE(cg_sol_interpolation_degree_write(fn, B, Z, S, 2, 0));
    REQUIRE(cg_field_write(fn, B, Z, S, CGNS_ENUMV(RealDouble), "Density", data, &Fld));
    REQUIRE(cg_close(fn));

    REQUIRE(cg_open("cpex45_cc.cgns", CG_MODE_READ, &fn));
    {
        int dd; cgsize_t dv[3];
        CHECK(cg_sol_size(fn, 1, 1, 1, &dd, dv) == CG_OK && dd == 1 && dv[0] == 10,
              "CellCenter block with degrees is sized by N_DOFs (10), not by point count");
    }
    cg_close(fn);
}


/* Overwrite the I4 payload of a node, below the library. */
static void set_i4(int fn, const char *path, int n, const int *vals)
{
    int cgio;
    double root, id;
    cgsize_t dim = n;

    REQUIRE(cg_get_cgio(fn, &cgio));
    REQUIRE(cg_root_id(fn, &root));
    if (cgio_get_node_id(cgio, root, path, &id) ||
        cgio_set_dimensions(cgio, id, "I4", 1, &dim) ||
        cgio_write_all_data(cgio, id, vals)) {
        fprintf(stderr, "set_i4 %s failed\n", path);
        exit(1);
    }
}

/* 9. Stored high-order tag on a SolutionInterpolation_t. */
static void test_stored_highorder_tag(void)
{
    int fn, B, Z, F, si, ns, os, ot, cnt, sn;
    char name[33];
    CGNS_ENUMT(ElementType_t) et;
    CGNS_ENUMT(InterpolationType_t) it;
    int tet10[3] = {(int)CGNS_ENUMV(TETRA_10), 2, 0};

    REQUIRE(cg_open("cpex45_hotag.cgns", CG_MODE_WRITE, &fn));
    write_hex_tet_zone(fn, &B, &Z, &F);
    REQUIRE(cgt_sol_lagrange_write(fn, B, F, "TetP2", CGNS_ENUMV(TETRA_4),
                                            2, 0, &si));
    REQUIRE(cgt_sol_lagrange_write(fn, B, F, "HexP1", CGNS_ENUMV(HEXA_8),
                                            1, 0, &si));
    REQUIRE(cg_close(fn));
    /* What a pre-adoption writer stored: the high-order tag itself. */
    REQUIRE(cg_open("cpex45_hotag.cgns", CG_MODE_MODIFY, &fn));
    set_i4(fn, "/Base/Fam/TetP2", 3, tet10);
    REQUIRE(cg_close(fn));

    REQUIRE(cg_open("cpex45_hotag.cgns", CG_MODE_READ, &fn));
    CHECK(cg_solution_interpolation_read(fn, 1, 1, 1, name, &et, &os, &ot, &it) == CG_OK &&
          et == CGNS_ENUMV(TETRA_4) && os == 2 && ot == 0,
          "stored TETRA_10 tag is read back as TETRA_4");
    CHECK(cg_solution_lagrange_interpolation_count(fn, 1, 1, CGNS_ENUMV(TETRA_10), 2, 0, &cnt)
          == CG_OK && cnt == 1, "count(TETRA_10,2,0) finds the node");
    CHECK(cg_solution_lagrange_interpolation_count(fn, 1, 1, CGNS_ENUMV(TETRA_4), 2, 0, &cnt)
          == CG_OK && cnt == 1, "count(TETRA_4,2,0) finds the node");
    CHECK(cg_solution_lagrange_interpolation_count(fn, 1, 1, CGNS_ENUMV(TETRA_10), 3, 0, &cnt)
          == CG_OK && cnt == 0, "count at another degree is 0");
    CHECK(cg_solution_interpolation_find(fn, 1, 1, CGNS_ENUMV(TETRA_10), 2, 0, &sn, &it)
          == CG_OK && sn == 1, "find(TETRA_10,2,0) resolves the node");
    CHECK(cg_solution_interpolation_find(fn, 1, 1, CGNS_ENUMV(TETRA_4), 2, 0, &sn, &it)
          == CG_OK && sn == 1, "find(TETRA_4,2,0) resolves the node");
    cg_close(fn);

    /* count normalises before comparing, so it agrees with the writer's
     * duplicate rule: a count of 1 means a write of the same key replaces. */
    REQUIRE(cg_open("cpex45_hotag.cgns", CG_MODE_MODIFY, &fn));
    CHECK(cg_solution_lagrange_interpolation_count(fn, 1, 1, CGNS_ENUMV(TETRA_10), 2, 0, &cnt)
          == CG_OK && cnt == 1, "count(TETRA_10,2,0) is 1 in modify mode");
    CHECK(cgt_sol_lagrange_write(fn, 1, 1, "TetP2", CGNS_ENUMV(TETRA_10), 2, 0, &si) == CG_OK &&
          si == 1, "write of the same key replaces node 1");
    CHECK(cg_nsolution_interpolation_read(fn, 1, 1, &ns) == CG_OK && ns == 2,
          "replacement does not add a node");
    REQUIRE(cg_close(fn));

    /* Two nodes that collide only after normalisation: rejected on open,
     * as the writer rejects the same key in CG_MODE_WRITE. */
    REQUIRE(cg_open("cpex45_hotag_dup.cgns", CG_MODE_WRITE, &fn));
    write_hex_tet_zone(fn, &B, &Z, &F);
    REQUIRE(cgt_sol_lagrange_write(fn, B, F, "TetA", CGNS_ENUMV(TETRA_4),
                                            2, 0, &si));
    /* Modal, so it carries no point set whose count would no longer match
     * once its degree is rewritten below. */
    REQUIRE(cg_solution_interpolation_write(fn, B, F, "TetB", CGNS_ENUMV(TETRA_4),
                                            3, 0, CGNS_ENUMV(ParametricMonomialsPascal), &si));
    CHECK(cg_solution_interpolation_write(fn, B, F, "TetC", CGNS_ENUMV(TETRA_10),
                                          2, 0, CGNS_ENUMV(ParametricLagrange), &si) != CG_OK,
          "writer rejects (TETRA_10,2,0) next to (TETRA_4,2,0)");
    REQUIRE(cg_close(fn));
    REQUIRE(cg_open("cpex45_hotag_dup.cgns", CG_MODE_MODIFY, &fn));
    set_i4(fn, "/Base/Fam/TetB", 3, tet10);
    REQUIRE(cg_close(fn));
    CHECK(cg_open("cpex45_hotag_dup.cgns", CG_MODE_READ, &fn) != CG_OK &&
          strstr(cg_get_error(), "TetA") != NULL && strstr(cg_get_error(), "TetB") != NULL,
          "(TETRA_4,2,0) and stored (TETRA_10,2,0) collide on open");
}

/* 10. CharacteristicLength directly under FlowSolution_t. */
static void test_charlen_under_flowsolution(void)
{
    int fn, B, Z, F, S, Sv, Fld, si;
    cgsize_t tet_elem = 2, r1 = 1;
    double one = 1.0, vtx[12] = {0};

    REQUIRE(cg_open("cpex45_charlen_v3.cgns", CG_MODE_WRITE, &fn));
    write_hex_tet_zone(fn, &B, &Z, &F);
    REQUIRE(cg_solution_interpolation_write(fn, B, F, "TetP0", CGNS_ENUMV(TETRA_4),
                                            0, 0, CGNS_ENUMV(CartesianMonomialsPascal), &si));
    REQUIRE(cg_sol_ptset_write(fn, B, Z, "FS_HO", CGNS_ENUMV(InterpolationPoints),
                               CGNS_ENUMV(PointList), 1, &tet_elem, &S));
    REQUIRE(cg_sol_interpolation_degree_write(fn, B, Z, S, 0, 0));
    CHECK(cg_field_write(fn, B, Z, S, CGNS_ENUMV(RealDouble), "CharacteristicLength",
                         &one, &Fld) != CG_OK &&
          strstr(cg_get_error(), "InterpolationMetadata") != NULL,
          "cg_field_write of CharacteristicLength on a high-order solution is rejected");
    CHECK(cg_field_partial_write(fn, B, Z, S, CGNS_ENUMV(RealDouble), "CharacteristicLength",
                                 &r1, &r1, &one, &Fld) != CG_OK &&
          strstr(cg_get_error(), "InterpolationMetadata") != NULL,
          "cg_field_partial_write of CharacteristicLength on a high-order solution is rejected");
    REQUIRE(cg_field_write(fn, B, Z, S, CGNS_ENUMV(RealDouble), "Density", &one, &Fld));

    /* An ordinary solution may hold a user field of that name. */
    REQUIRE(cg_sol_write(fn, B, Z, "FS_Vertex", CGNS_ENUMV(Vertex), &Sv));
    CHECK(cg_field_write(fn, B, Z, Sv, CGNS_ENUMV(RealDouble), "CharacteristicLength",
                         vtx, &Fld) == CG_OK,
          "CharacteristicLength is an ordinary field on a non-high-order solution");
    REQUIRE(cg_close(fn));

    CHECK(cg_open("cpex45_charlen_v3.cgns", CG_MODE_READ, &fn) == CG_OK,
          "file with an ordinary CharacteristicLength field opens");
    cg_close(fn);

    /* The v3 layout, built below the library.  One factor per element at
     * degree 0 is exactly the field length (N_DOFs = 1), so only the name
     * rule can catch it. */
    REQUIRE(cg_open("cpex45_charlen_v3.cgns", CG_MODE_MODIFY, &fn));
    inject_array(fn, "/Base/Zone/FS_HO", "CharacteristicLength", 1);
    REQUIRE(cg_close(fn));
    CHECK(cg_open("cpex45_charlen_v3.cgns", CG_MODE_READ, &fn) != CG_OK &&
          strstr(cg_get_error(), "InterpolationMetadata") != NULL &&
          strstr(cg_get_error(), "FS_HO") != NULL,
          "v3 CharacteristicLength under a high-order FlowSolution_t is rejected on open");
}

/* 11. ZoneSubRegion_t with InterpolationPoints. */
static void test_subreg_interpolation_points(void)
{
    int fn, B, Z, F, R, cgio;
    cgsize_t elem = 1;
    double root, reg, id;
    const char *loc = "InterpolationPoints";
    cgsize_t len = (cgsize_t)strlen(loc);

    REQUIRE(cg_open("cpex45_subreg.cgns", CG_MODE_WRITE, &fn));
    write_hex_tet_zone(fn, &B, &Z, &F);
    CHECK(cg_subreg_ptset_write(fn, B, Z, "SR_IP", 3, CGNS_ENUMV(InterpolationPoints),
                                CGNS_ENUMV(PointList), 1, &elem, &R) != CG_OK,
          "ZoneSubRegion_t with InterpolationPoints rejected on write");
    REQUIRE(cg_subreg_ptset_write(fn, B, Z, "SR", 3, CGNS_ENUMV(Vertex),
                                  CGNS_ENUMV(PointList), 1, &elem, &R));
    REQUIRE(cg_close(fn));

    REQUIRE(cg_open("cpex45_subreg.cgns", CG_MODE_MODIFY, &fn));
    REQUIRE(cg_get_cgio(fn, &cgio));
    REQUIRE(cg_root_id(fn, &root));
    if (cgio_get_node_id(cgio, root, "/Base/Zone/SR", &reg) ||
        cgio_create_node(cgio, reg, "GridLocation", &id) ||
        cgio_set_label(cgio, id, "GridLocation_t") ||
        cgio_set_dimensions(cgio, id, "C1", 1, &len) ||
        cgio_write_all_data(cgio, id, loc)) {
        fprintf(stderr, "inject GridLocation failed\n");
        exit(1);
    }
    REQUIRE(cg_close(fn));
    CHECK(cg_open("cpex45_subreg.cgns", CG_MODE_READ, &fn) != CG_OK &&
          strstr(cg_get_error(), "InterpolationPoints") != NULL,
          "ZoneSubRegion_t with InterpolationPoints rejected on read");
}


/* A 3-D zone of two unit hexahedra written as polyhedra: 11 NGON_n faces
 * (elements 1-11) and 2 NFACE_n cells (elements 12-13), bound to "Fam". */
static void write_polyhedral_zone(int fn, int *B, int *Z, int *F)
{
    cgsize_t sz[3] = {12, 2, 0};
#define V(i, j, k) (1 + (i) + 3 * (j) + 6 * (k))
    cgsize_t faces[44] = {
        V(0,0,0), V(0,1,0), V(0,1,1), V(0,0,1),     /* 1: x=0 */
        V(1,0,0), V(1,1,0), V(1,1,1), V(1,0,1),     /* 2: x=1, shared */
        V(2,0,0), V(2,1,0), V(2,1,1), V(2,0,1),     /* 3: x=2 */
        V(0,0,0), V(1,0,0), V(1,0,1), V(0,0,1),     /* 4: y=0, cell 1 */
        V(1,0,0), V(2,0,0), V(2,0,1), V(1,0,1),     /* 5: y=0, cell 2 */
        V(0,1,0), V(1,1,0), V(1,1,1), V(0,1,1),     /* 6: y=1, cell 1 */
        V(1,1,0), V(2,1,0), V(2,1,1), V(1,1,1),     /* 7: y=1, cell 2 */
        V(0,0,0), V(1,0,0), V(1,1,0), V(0,1,0),     /* 8: z=0, cell 1 */
        V(1,0,0), V(2,0,0), V(2,1,0), V(1,1,0),     /* 9: z=0, cell 2 */
        V(0,0,1), V(1,0,1), V(1,1,1), V(0,1,1),     /* 10: z=1, cell 1 */
        V(1,0,1), V(2,0,1), V(2,1,1), V(1,1,1)};    /* 11: z=1, cell 2 */
#undef V
    cgsize_t foff[12], cells[12] = {1, 2, 4, 6, 8, 10, -2, 3, 5, 7, 9, 11};
    cgsize_t coff[3] = {0, 6, 12};
    double x[12], y[12], z[12];
    int k, C, S;

    for (k = 0; k < 12; k++) {
        x[k] = (double)(k % 3);
        y[k] = (double)((k / 3) % 2);
        z[k] = (double)(k / 6);
    }
    for (k = 0; k < 12; k++) foff[k] = 4 * k;
    REQUIRE(cg_base_write(fn, "Base", 3, 3, B));
    REQUIRE(cg_zone_write(fn, *B, "Zone", sz, CGNS_ENUMV(Unstructured), Z));
    REQUIRE(cg_coord_write(fn, *B, *Z, CGNS_ENUMV(RealDouble), "CoordinateX", x, &C));
    REQUIRE(cg_coord_write(fn, *B, *Z, CGNS_ENUMV(RealDouble), "CoordinateY", y, &C));
    REQUIRE(cg_coord_write(fn, *B, *Z, CGNS_ENUMV(RealDouble), "CoordinateZ", z, &C));
    REQUIRE(cg_poly_section_write(fn, *B, *Z, "Faces", CGNS_ENUMV(NGON_n), 1, 11, 0,
                                  faces, foff, &S));
    REQUIRE(cg_poly_section_write(fn, *B, *Z, "Cells", CGNS_ENUMV(NFACE_n), 12, 13, 0,
                                  cells, coff, &S));
    REQUIRE(cg_family_write(fn, *B, "Fam", F));
    REQUIRE(cg_goto(fn, *B, "Zone_t", *Z, NULL));
    REQUIRE(cg_famname_write("Fam"));
}

/* 12. Polygonal and polyhedral cells. */
static void test_polygonal_cells(void)
{
    int fn, B, Z, F, S, Sr, Sl, Sbad, Fld, si, nscale, dd, k;
    cgsize_t dv[3], ne, rng[2] = {12, 13}, cell2 = 13, rmin = 1, rmax = 8;
    double d8[8], back8[8], h[6] = {0.5, 0.5, 0.5, 0.5, 0.5, 0.5}, hb[6];

    for (k = 0; k < 8; k++) d8[k] = 1.0 + k;

    /* ---- 3-D: NFACE_n cells, NGON_n faces excluded from the cell set */
    REQUIRE(cg_open("cpex45_nface.cgns", CG_MODE_WRITE, &fn));
    write_polyhedral_zone(fn, &B, &Z, &F);
    REQUIRE(cg_solution_interpolation_write(fn, B, F, "PolyP1", CGNS_ENUMV(NFACE_n),
                                            1, 0, CGNS_ENUMV(CartesianMonomialsPascal), &si));
    REQUIRE(cg_sol_write(fn, B, Z, "FS", CGNS_ENUMV(InterpolationPoints), &S));
    REQUIRE(cg_sol_interpolation_degree_write(fn, B, Z, S, 1, 0));
    REQUIRE(cg_field_write(fn, B, Z, S, CGNS_ENUMV(RealDouble), "Density", d8, &Fld));
    REQUIRE(cg_sol_characteristic_length_write(fn, B, Z, S, 3, 2, h));

    REQUIRE(cg_sol_ptset_write(fn, B, Z, "FS_Range", CGNS_ENUMV(InterpolationPoints),
                               CGNS_ENUMV(PointRange), 2, rng, &Sr));
    REQUIRE(cg_sol_interpolation_degree_write(fn, B, Z, Sr, 1, 0));
    REQUIRE(cg_sol_ptset_write(fn, B, Z, "FS_List", CGNS_ENUMV(InterpolationPoints),
                               CGNS_ENUMV(PointList), 1, &cell2, &Sl));
    REQUIRE(cg_sol_interpolation_degree_write(fn, B, Z, Sl, 1, 0));
    REQUIRE(cg_field_write(fn, B, Z, Sl, CGNS_ENUMV(RealDouble), "Density", d8, &Fld));

    /* No (NFACE_n, 2, 0) node: the length is underivable, the write refused. */
    REQUIRE(cg_sol_write(fn, B, Z, "FS_P2", CGNS_ENUMV(InterpolationPoints), &Sbad));
    REQUIRE(cg_sol_interpolation_degree_write(fn, B, Z, Sbad, 2, 0));
    CHECK(cg_field_write(fn, B, Z, Sbad, CGNS_ENUMV(RealDouble), "Density", d8, &Fld)
          != CG_OK, "no basis resolves for NFACE_n at p=2: field write refused");
    REQUIRE(cg_close(fn));

    REQUIRE(cg_open("cpex45_nface.cgns", CG_MODE_READ, &fn));
    CHECK(cg_sol_size(fn, 1, 1, S, &dd, dv) == CG_OK && dd == 1 && dv[0] == 8,
          "NFACE_n at p=1: 2 cells x C(4,3) = 8, NGON_n faces excluded");
    CHECK(cg_sol_size(fn, 1, 1, Sr, &dd, dv) == CG_OK && dv[0] == 8,
          "PointRange over both NFACE_n cells sizes to 8");
    CHECK(cg_sol_size(fn, 1, 1, Sl, &dd, dv) == CG_OK && dv[0] == 4,
          "PointList of one NFACE_n cell sizes to 4");
    CHECK(cg_field_read(fn, 1, 1, 1, "Density", CGNS_ENUMV(RealDouble), &rmin, &rmax,
                        back8) == CG_OK && back8[0] == 1.0 && back8[7] == 8.0,
          "NFACE_n field round-trip");
    CHECK(cg_sol_characteristic_length_read(fn, 1, 1, 1, &nscale, &ne, hb) == CG_OK &&
          nscale == 3 && ne == 2 && hb[5] == 0.5,
          "per-axis CharacteristicLength over NFACE_n cells round-trip");
    cg_close(fn);

    /* ---- 2-D: NGON_n sections are the cells */
    {
        cgsize_t sz2[3] = {6, 2, 0};
        cgsize_t quads[8] = {1, 2, 5, 4, 2, 3, 6, 5}, qoff[3] = {0, 4, 8};
        double x[6] = {0, 1, 2, 0, 1, 2}, y[6] = {0, 0, 0, 1, 1, 1}, d12[12] = {0};
        int C, Se;

        REQUIRE(cg_open("cpex45_ngon2d.cgns", CG_MODE_WRITE, &fn));
        REQUIRE(cg_base_write(fn, "Base", 2, 2, &B));
        REQUIRE(cg_zone_write(fn, B, "Zone", sz2, CGNS_ENUMV(Unstructured), &Z));
        REQUIRE(cg_coord_write(fn, B, Z, CGNS_ENUMV(RealDouble), "CoordinateX", x, &C));
        REQUIRE(cg_coord_write(fn, B, Z, CGNS_ENUMV(RealDouble), "CoordinateY", y, &C));
        REQUIRE(cg_poly_section_write(fn, B, Z, "Cells", CGNS_ENUMV(NGON_n), 1, 2, 0,
                                      quads, qoff, &Se));
        REQUIRE(cg_family_write(fn, B, "Fam", &F));
        REQUIRE(cg_goto(fn, B, "Zone_t", Z, NULL));
        REQUIRE(cg_famname_write("Fam"));
        REQUIRE(cg_solution_interpolation_write(fn, B, F, "PolyP2", CGNS_ENUMV(NGON_n),
                                                2, 0, CGNS_ENUMV(CartesianMonomialsPascal), &si));
        REQUIRE(cg_sol_write(fn, B, Z, "FS", CGNS_ENUMV(InterpolationPoints), &S));
        REQUIRE(cg_sol_interpolation_degree_write(fn, B, Z, S, 2, 0));
        REQUIRE(cg_field_write(fn, B, Z, S, CGNS_ENUMV(RealDouble), "Density", d12, &Fld));
        REQUIRE(cg_close(fn));
        CHECK(cg_open("cpex45_ngon2d.cgns", CG_MODE_READ, &fn) == CG_OK,
              "2-D NGON_n high-order file opens");
        CHECK(cg_sol_size(fn, 1, 1, S, &dd, dv) == CG_OK && dv[0] == 12,
              "NGON_n cells at p=2: 2 x C(4,2) = 12");
        cg_close(fn);
    }
}

/* Rewrite the InterpolationType string of a SolutionInterpolation_t. */
static void set_interp_type(int fn, const char *path, const char *name)
{
    int cgio;
    double root, id;
    cgsize_t len = (cgsize_t)strlen(name);

    REQUIRE(cg_get_cgio(fn, &cgio));
    REQUIRE(cg_root_id(fn, &root));
    if (cgio_get_node_id(cgio, root, path, &id) ||
        cgio_set_dimensions(cgio, id, "C1", 1, &len) ||
        cgio_write_all_data(cgio, id, name)) {
        fprintf(stderr, "set_interp_type %s failed\n", path);
        exit(1);
    }
}

/* 13. Tags that cannot key an interpolation node. */
static void test_interp_key_rejected(void)
{
    int fn, B, Z, F, si, en, sz;
    int ngon[1] = {(int)CGNS_ENUMV(NGON_n)};
    int mixed[3] = {(int)CGNS_ENUMV(MIXED), 1, 0};

    REQUIRE(cg_open("cpex45_badkey.cgns", CG_MODE_WRITE, &fn));
    write_polyhedral_zone(fn, &B, &Z, &F);
    CHECK(cg_solution_interpolation_write(fn, B, F, "L", CGNS_ENUMV(NFACE_n), 1, 0,
              CGNS_ENUMV(ParametricLagrange), &si) != CG_OK,
          "ParametricLagrange keyed NFACE_n rejected");
    CHECK(cg_solution_interpolation_write(fn, B, F, "M", CGNS_ENUMV(NGON_n), 1, 0,
              CGNS_ENUMV(ParametricMonomialsPascal), &si) != CG_OK,
          "ParametricMonomialsPascal keyed NGON_n rejected");
    CHECK(cg_solution_interpolation_write(fn, B, F, "I", CGNS_ENUMV(NFACE_n), 1, 0,
              CGNS_ENUMV(IsoParametric), &si) != CG_OK,
          "IsoParametric keyed NFACE_n rejected");
    CHECK(cg_solution_interpolation_write(fn, B, F, "U", CGNS_ENUMV(NFACE_n), 1, 0,
              CGNS_ENUMV(InterpolationTypeUserDefined), &si) != CG_OK,
          "UserDefined keyed NFACE_n rejected");
    CHECK(cg_solution_interpolation_write(fn, B, F, "Mx", CGNS_ENUMV(MIXED), 1, 0,
              CGNS_ENUMV(CartesianMonomialsPascal), &si) != CG_OK,
          "SolutionInterpolation_t keyed MIXED rejected");
    CHECK(cg_solution_interpolation_write(fn, B, F, "Nd", CGNS_ENUMV(NODE), 1, 0,
              CGNS_ENUMV(CartesianMonomialsPascal), &si) != CG_OK,
          "SolutionInterpolation_t keyed NODE rejected");
    CHECK(cg_element_interpolation_write(fn, B, F, "Eg", CGNS_ENUMV(NGON_n), &en) != CG_OK,
          "ElementInterpolation_t keyed NGON_n rejected");
    CHECK(cg_element_isoparametric_write(fn, B, F, "Ef", CGNS_ENUMV(NFACE_n), &en) != CG_OK,
          "isoparametric ElementInterpolation_t keyed NFACE_n rejected");
    CHECK(cg_element_interpolation_write(fn, B, F, "Em", CGNS_ENUMV(MIXED), &en) != CG_OK,
          "ElementInterpolation_t keyed MIXED rejected");
    CHECK(cg_element_interpolation_write(fn, B, F, "En", CGNS_ENUMV(NODE), &en) != CG_OK,
          "ElementInterpolation_t keyed NODE rejected");
    /* Valid nodes, corrupted below the library for the read checks. */
    REQUIRE(cg_solution_interpolation_write(fn, B, F, "PolyC", CGNS_ENUMV(NFACE_n), 1, 0,
                                            CGNS_ENUMV(CartesianMonomialsPascal), &si));
    REQUIRE(cg_close(fn));

    /* Size helpers: a clean error, never a count. */
    CHECK(cg_element_lagrange_interpolation_size(CGNS_ENUMV(NGON_n), &sz) != CG_OK,
          "Lagrange size of NGON_n is an error");
    CHECK(cg_element_lagrange_interpolation_size(CGNS_ENUMV(NODE), &sz) != CG_OK,
          "Lagrange size of NODE is an error");
    CHECK(cg_solution_lagrange_interpolation_size(CGNS_ENUMV(NFACE_n), 1, 0, &sz) != CG_OK,
          "solution Lagrange size of NFACE_n is an error");
    CHECK(cg_npe_ho(CGNS_ENUMV(NGON_n), 2, &sz) != CG_OK, "cg_npe_ho(NGON_n) is an error");
    CHECK(cg_npe_ho(CGNS_ENUMV(MIXED), 2, &sz) != CG_OK, "cg_npe_ho(MIXED) is an error");
    CHECK(cg_solution_monomial_size(CGNS_ENUMV(NFACE_n), 1, 0, &sz) == CG_OK && sz == 4,
          "monomial size of NFACE_n at p=1 is 4");
    CHECK(cg_solution_monomial_size(CGNS_ENUMV(NGON_n), 2, 1, &sz) == CG_OK && sz == 12,
          "monomial size of NGON_n at (2,1) is 12");
    CHECK(cg_solution_monomial_size(CGNS_ENUMV(MIXED), 1, 0, &sz) != CG_OK,
          "monomial size of MIXED is an error");
    CHECK(cg_solution_monomial_size(CGNS_ENUMV(NODE), 1, 0, &sz) != CG_OK,
          "monomial size of NODE is an error");

    /* Read: NFACE_n with a non-Cartesian type. */
    REQUIRE(cg_open("cpex45_badkey.cgns", CG_MODE_MODIFY, &fn));
    set_interp_type(fn, "/Base/Fam/PolyC/InterpolationType", "ParametricLagrange");
    REQUIRE(cg_close(fn));
    CHECK(cg_open("cpex45_badkey.cgns", CG_MODE_READ, &fn) != CG_OK &&
          strstr(cg_get_error(), "PolyC") != NULL,
          "NFACE_n SolutionInterpolation_t with ParametricLagrange rejected on read");

    /* Read: SolutionInterpolation_t keyed MIXED; ElementInterpolation_t
     * keyed NGON_n. */
    {
        int fn2;
        REQUIRE(cg_open("cpex45_badkey2.cgns", CG_MODE_WRITE, &fn2));
        write_polyhedral_zone(fn2, &B, &Z, &F);
        REQUIRE(cgt_sol_lagrange_write(fn2, B, F, "S", CGNS_ENUMV(HEXA_8), 1, 0, &si));
        REQUIRE(cg_element_interpolation_write(fn2, B, F, "E", CGNS_ENUMV(QUAD_9), &en));
        REQUIRE(cg_close(fn2));

        REQUIRE(cg_open("cpex45_badkey2.cgns", CG_MODE_MODIFY, &fn2));
        set_i4(fn2, "/Base/Fam/S", 3, mixed);
        REQUIRE(cg_close(fn2));
        CHECK(cg_open("cpex45_badkey2.cgns", CG_MODE_READ, &fn2) != CG_OK,
              "SolutionInterpolation_t keyed MIXED rejected on read");

        REQUIRE(cg_open("cpex45_badkey3.cgns", CG_MODE_WRITE, &fn2));
        write_polyhedral_zone(fn2, &B, &Z, &F);
        REQUIRE(cg_element_interpolation_write(fn2, B, F, "E", CGNS_ENUMV(QUAD_9), &en));
        REQUIRE(cg_close(fn2));
        REQUIRE(cg_open("cpex45_badkey3.cgns", CG_MODE_MODIFY, &fn2));
        set_i4(fn2, "/Base/Fam/E", 1, ngon);
        REQUIRE(cg_close(fn2));
        CHECK(cg_open("cpex45_badkey3.cgns", CG_MODE_READ, &fn2) != CG_OK &&
              strstr(cg_get_error(), "NGON_n") != NULL,
              "ElementInterpolation_t keyed NGON_n rejected on read");
    }
}


/* 14. Final API review fixes. */
static void test_api_review(void)
{
    int fn, B, Z, F, S, Sp, Sv, si, en, Fld, cgio;
    cgsize_t tet_elem = 2;
    double h1[1] = {1.0}, h2[2] = {1.0, 2.0}, vtx[12] = {0};
    double pu[4] = {-1, 1, -1, -1}, pv[4] = {-1, -1, 1, -1}, pw[4] = {-1, -1, -1, 1};
    double root, id;
    CGNS_ENUMT(ControlPointDistribution_t) dist;

    REQUIRE(cg_open("cpex45_api.cgns", CG_MODE_WRITE, &fn));
    write_hex_tet_zone(fn, &B, &Z, &F);

    /* 1: only ParametricLagrange carries LagrangeControlPoints. */
    REQUIRE(cg_solution_interpolation_write(fn, B, F, "UD", CGNS_ENUMV(TETRA_4), 1, 0,
                                            CGNS_ENUMV(InterpolationTypeUserDefined), &si));
    CHECK(cg_solution_interpolation_points_write(fn, B, F, si, 4, pu, pv, pw, NULL) != CG_OK,
          "LagrangeControlPoints refused for a UserDefined SolutionInterpolation_t");

    /* 5: UserDefined distribution accepted, Null refused. */
    REQUIRE(cg_element_interpolation_write(fn, B, F, "Tet4", CGNS_ENUMV(TETRA_4), &en));
    REQUIRE(cg_element_interpolation_points_write(fn, B, F, en, pu, pv, pw));
    CHECK(cg_element_interpolation_distribution_write(fn, B, F, en,
              CGNS_ENUMV(ControlPointDistributionNull)) != CG_OK,
          "ControlPointDistribution Null refused");
    CHECK(cg_element_interpolation_distribution_write(fn, B, F, en,
              CGNS_ENUMV(ControlPointDistributionUserDefined)) == CG_OK,
          "ControlPointDistribution UserDefined accepted (e.g. Fekete points)");

    /* 2 and 4: a whole-zone block over HEXA_8 + TETRA_4, |E| = 2, and a
     * point-set block over the TETRA, |E| = 1. */
    REQUIRE(cg_solution_interpolation_write(fn, B, F, "HexC", CGNS_ENUMV(HEXA_8), 0, 0,
                                            CGNS_ENUMV(CartesianMonomialsPascal), &si));
    REQUIRE(cg_solution_interpolation_write(fn, B, F, "TetC", CGNS_ENUMV(TETRA_4), 0, 0,
                                            CGNS_ENUMV(CartesianMonomialsPascal), &si));
    REQUIRE(cg_sol_write(fn, B, Z, "FS", CGNS_ENUMV(InterpolationPoints), &S));
    REQUIRE(cg_sol_interpolation_degree_write(fn, B, Z, S, 0, 0));
    CHECK(cg_sol_characteristic_length_partial_write(fn, B, Z, S, 1, 2, 1, 1, h1) != CG_OK &&
          strstr(cg_get_error(), "cg_sol_characteristic_length_create") != NULL,
          "ranged write before create names create");
    CHECK(cg_sol_characteristic_length_create(fn, B, Z, S, 1, 3) != CG_OK,
          "create with numElements 3 for a 2-cell block refused");
    CHECK(cg_sol_characteristic_length_write(fn, B, Z, S, 1, 1, h1) != CG_OK,
          "write with numElements 1 for a 2-cell block refused");
    REQUIRE(cg_sol_ptset_write(fn, B, Z, "FS_Tet", CGNS_ENUMV(InterpolationPoints),
                               CGNS_ENUMV(PointList), 1, &tet_elem, &Sp));
    REQUIRE(cg_sol_interpolation_degree_write(fn, B, Z, Sp, 0, 0));
    CHECK(cg_sol_characteristic_length_write(fn, B, Z, Sp, 1, 2, h2) != CG_OK,
          "write with numElements 2 for a 1-element point set refused");
    CHECK(cg_sol_characteristic_length_write(fn, B, Z, Sp, 1, 1, h1) == CG_OK,
          "write with numElements 1 for a 1-element point set accepted");

    /* 6: on an ordinary solution, a UserDefinedData_t named
     * InterpolationMetadata is just user data. */
    REQUIRE(cg_sol_write(fn, B, Z, "FS_Vertex", CGNS_ENUMV(Vertex), &Sv));
    REQUIRE(cg_field_write(fn, B, Z, Sv, CGNS_ENUMV(RealDouble), "Pressure", vtx, &Fld));
    REQUIRE(cg_goto(fn, B, "Zone_t", Z, "FlowSolution_t", Sv, NULL));
    REQUIRE(cg_user_data_write("InterpolationMetadata"));
    REQUIRE(cg_goto(fn, B, "Zone_t", Z, "FlowSolution_t", Sv,
                    "UserDefinedData_t", 1, NULL));
    {
        cgsize_t d = 1;
        REQUIRE(cg_array_write("Anything", CGNS_ENUMV(RealDouble), 1, &d, h1));
    }
    REQUIRE(cg_close(fn));

    /* 2 (continued): the refused ranged write left no empty container, and
     * the whole file opens. */
    CHECK(cg_open("cpex45_api.cgns", CG_MODE_READ, &fn) == CG_OK,
          "file opens: no empty InterpolationMetadata, ordinary user data accepted");
    CHECK(cg_element_interpolation_distribution_read(fn, 1, 1, 1, &dist) == CG_OK &&
          dist == CGNS_ENUMV(ControlPointDistributionUserDefined),
          "UserDefined distribution read back");
    cg_close(fn);

    /* 7: InterpolationDegrees on a Vertex solution, built below the library. */
    REQUIRE(cg_open("cpex45_api.cgns", CG_MODE_MODIFY, &fn));
    REQUIRE(cg_get_cgio(fn, &cgio));
    REQUIRE(cg_root_id(fn, &root));
    {
        const char *vtxname = "Vertex";
        cgsize_t len = (cgsize_t)strlen(vtxname);
        if (cgio_get_node_id(cgio, root, "/Base/Zone/FS/GridLocation", &id) ||
            cgio_set_dimensions(cgio, id, "C1", 1, &len) ||
            cgio_write_all_data(cgio, id, vtxname)) {
            fprintf(stderr, "rewrite GridLocation failed\n");
            exit(1);
        }
    }
    REQUIRE(cg_close(fn));
    CHECK(cg_open("cpex45_api.cgns", CG_MODE_READ, &fn) != CG_OK &&
          strstr(cg_get_error(), "InterpolationDegrees") != NULL,
          "InterpolationDegrees on a Vertex FlowSolution_t rejected on read");
}


/* 15. Required control points and admitted Lagrange spaces. */
static void test_lagrange_spaces(void)
{
    int fn, B, Z, F, S, Sp, si, sq, st, en, Fld, cgio, dd, k;
    cgsize_t hex_elem = 1, dv[3];
    double d[64] = {0}, root, id;
    /* One node per (type, p) per family, so the two HEXA spaces at the same
     * degree go to different families (f = 1 or 2). */
    struct { CGNS_ENUMT(ElementType_t) et; int p, n, f; const char *name; } ok[] = {
        {CGNS_ENUMV(QUAD_4),  2,  8, 1, "Q8"},  {CGNS_ENUMV(QUAD_4),  4, 16, 1, "Q16s"},
        {CGNS_ENUMV(HEXA_8),  2, 26, 2, "H26"}, {CGNS_ENUMV(HEXA_8),  3, 32, 1, "H32"},
        {CGNS_ENUMV(HEXA_8),  3, 56, 2, "H56"}, {CGNS_ENUMV(HEXA_8),  4, 44, 1, "H44"},
        {CGNS_ENUMV(HEXA_8),  4, 98, 2, "H98"}, {CGNS_ENUMV(PENTA_6), 2, 15, 1, "P15"},
        {CGNS_ENUMV(PYRA_5),  2, 13, 1, "Y13"}};
    int F2;
    struct { CGNS_ENUMT(ElementType_t) et; int p, n; const char *name; } bad[] = {
        {CGNS_ENUMV(QUAD_4),  2,  7, "Q7"},  {CGNS_ENUMV(TETRA_4), 3, 16, "T16"},
        {CGNS_ENUMV(PENTA_6), 3, 24, "P24"}, {CGNS_ENUMV(PYRA_5),  3, 21, "Y21"},
        {CGNS_ENUMV(TRI_3),   3,  9, "T9"}};
    CGNS_ENUMT(ElementType_t) mesh_ok[] = {
        CGNS_ENUMV(QUAD_8), CGNS_ENUMV(QUAD_12), CGNS_ENUMV(QUAD_P4_16),
        CGNS_ENUMV(HEXA_20), CGNS_ENUMV(HEXA_32), CGNS_ENUMV(HEXA_44),
        CGNS_ENUMV(HEXA_56), CGNS_ENUMV(HEXA_98), CGNS_ENUMV(PENTA_15),
        CGNS_ENUMV(PYRA_13), CGNS_ENUMV(TRI_10), CGNS_ENUMV(PYRA_30)};
    CGNS_ENUMT(ElementType_t) mesh_bad[] = {
        CGNS_ENUMV(TRI_9), CGNS_ENUMV(TRI_12), CGNS_ENUMV(TETRA_16),
        CGNS_ENUMV(TETRA_22), CGNS_ENUMV(TETRA_34), CGNS_ENUMV(PENTA_24),
        CGNS_ENUMV(PENTA_33), CGNS_ENUMV(PENTA_38), CGNS_ENUMV(PENTA_66),
        CGNS_ENUMV(PYRA_21), CGNS_ENUMV(PYRA_29), CGNS_ENUMV(PYRA_P4_29),
        CGNS_ENUMV(PYRA_50)};
    int tri9[1] = {(int)CGNS_ENUMV(TRI_9)};

    /* ---- A: required LagrangeControlPoints */
    REQUIRE(cg_open("cpex45_nopts.cgns", CG_MODE_WRITE, &fn));
    write_hex_tet_zone(fn, &B, &Z, &F);
    REQUIRE(cg_solution_interpolation_write(fn, B, F, "HexL", CGNS_ENUMV(HEXA_8), 1, 0,
                                            CGNS_ENUMV(ParametricLagrange), &si));
    REQUIRE(cg_sol_ptset_write(fn, B, Z, "FS_Hex", CGNS_ENUMV(InterpolationPoints),
                               CGNS_ENUMV(PointList), 1, &hex_elem, &S));
    REQUIRE(cg_sol_interpolation_degree_write(fn, B, Z, S, 1, 0));
    CHECK(cg_field_write(fn, B, Z, S, CGNS_ENUMV(RealDouble), "Density", d, &Fld) != CG_OK,
          "field write refused while the ParametricLagrange node has no points");
    REQUIRE(cg_close(fn));
    CHECK(cg_open("cpex45_nopts.cgns", CG_MODE_READ, &fn) != CG_OK &&
          strstr(cg_get_error(), "HexL") != NULL &&
          strstr(cg_get_error(), "LagrangeControlPoints") != NULL,
          "ParametricLagrange node without LagrangeControlPoints rejected on open");

    /* ---- B: solution side */
    REQUIRE(cg_open("cpex45_spaces.cgns", CG_MODE_WRITE, &fn));
    write_hex_tet_zone(fn, &B, &Z, &F);
    REQUIRE(cg_family_write(fn, B, "Fam2", &F2));
    for (k = 0; k < (int)(sizeof(ok) / sizeof(ok[0])); k++) {
        int f = ok[k].f == 1 ? F : F2;
        REQUIRE(cg_solution_interpolation_write(fn, B, f, ok[k].name, ok[k].et, ok[k].p, 0,
                                                CGNS_ENUMV(ParametricLagrange), &sq));
        CHECK(cgt_sol_lagrange_points(fn, B, f, sq, ok[k].et, ok[k].p, 0, ok[k].n) == CG_OK,
              ok[k].name);
    }
    {
        /* Refused counts, in a scratch file: each node is left without
         * points, so that file is never reopened. */
        int fs, Bs, Zs, Fs;
        REQUIRE(cg_open("cpex45_badcounts.cgns", CG_MODE_WRITE, &fs));
        write_hex_tet_zone(fs, &Bs, &Zs, &Fs);
        for (k = 0; k < (int)(sizeof(bad) / sizeof(bad[0])); k++) {
            REQUIRE(cg_solution_interpolation_write(fs, Bs, Fs, bad[k].name, bad[k].et,
                        bad[k].p, 0, CGNS_ENUMV(ParametricLagrange), &sq));
            CHECK(cgt_sol_lagrange_points(fs, Bs, Fs, sq, bad[k].et, bad[k].p, 0,
                                          bad[k].n) != CG_OK, bad[k].name);
        }
        cg_close(fs);
    }
    /* HEXA edge serendipity at p=2 also sizes the field: 20 DOFs per hexa. */
    REQUIRE(cg_solution_interpolation_write(fn, B, F, "H20", CGNS_ENUMV(HEXA_8), 2, 0,
                                            CGNS_ENUMV(ParametricLagrange), &st));
    REQUIRE(cgt_sol_lagrange_points(fn, B, F, st, CGNS_ENUMV(HEXA_8), 2, 0, 20));
    REQUIRE(cg_sol_ptset_write(fn, B, Z, "FS_H20", CGNS_ENUMV(InterpolationPoints),
                               CGNS_ENUMV(PointList), 1, &hex_elem, &Sp));
    REQUIRE(cg_sol_interpolation_degree_write(fn, B, Z, Sp, 2, 0));
    REQUIRE(cg_field_write(fn, B, Z, Sp, CGNS_ENUMV(RealDouble), "Density", d, &Fld));
    REQUIRE(cg_close(fn));

    REQUIRE(cg_open("cpex45_spaces.cgns", CG_MODE_READ, &fn));
    CHECK(cg_sol_size(fn, 1, 1, Sp, &dd, dv) == CG_OK && dv[0] == 20,
          "HEXA edge serendipity at p=2 sizes the field to 20");
    cg_close(fn);

    /* Reader: a non-admitted count built below the library (TETRA p=3, 16). */
    REQUIRE(cg_open("cpex45_spaces.cgns", CG_MODE_MODIFY, &fn));
    REQUIRE(cg_solution_interpolation_write(fn, 1, 1, "T20", CGNS_ENUMV(TETRA_4), 3, 0,
                                            CGNS_ENUMV(ParametricLagrange), &st));
    REQUIRE(cgt_sol_lagrange_points(fn, 1, 1, st, CGNS_ENUMV(TETRA_4), 3, 0, 0));
    REQUIRE(cg_close(fn));
    REQUIRE(cg_open("cpex45_spaces.cgns", CG_MODE_MODIFY, &fn));
    REQUIRE(cg_get_cgio(fn, &cgio));
    REQUIRE(cg_root_id(fn, &root));
    {
        cgsize_t dims[2] = {3, 16};
        double pts[48] = {0};
        if (cgio_get_node_id(cgio, root, "/Base/Fam/T20/LagrangeControlPoints", &id) ||
            cgio_set_dimensions(cgio, id, "R8", 2, dims) ||
            cgio_write_all_data(cgio, id, pts)) {
            fprintf(stderr, "rewrite LagrangeControlPoints failed\n");
            exit(1);
        }
    }
    REQUIRE(cg_close(fn));
    CHECK(cg_open("cpex45_spaces.cgns", CG_MODE_READ, &fn) != CG_OK &&
          strstr(cg_get_error(), "T20") != NULL,
          "TETRA p=3 with 16 points rejected on read");

    /* ---- cgnscheck fixture: incomplete sets carrying a named distribution.
     * cgnscheck must report the comparison as not performed, never as a
     * mismatch (CTest cgnscheck_cpex45_serendip_*). */
    REQUIRE(cg_open("cpex45_serendip_dist.cgns", CG_MODE_WRITE, &fn));
    write_hex_tet_zone(fn, &B, &Z, &F);
    {
        /* QUAD_8 nodes, vertices first. */
        double qu[8] = {-1, 1, 1, -1, 0, 1, 0, -1};
        double qv[8] = {-1, -1, 1, 1, -1, 0, 1, 0};
        REQUIRE(cg_element_interpolation_write(fn, B, F, "Q8mesh", CGNS_ENUMV(QUAD_8), &en));
        REQUIRE(cg_element_interpolation_points_write(fn, B, F, en, qu, qv, NULL));
        REQUIRE(cg_element_interpolation_distribution_write(fn, B, F, en,
                    CGNS_ENUMV(Equidistant)));
        REQUIRE(cg_solution_interpolation_write(fn, B, F, "Q8sol", CGNS_ENUMV(QUAD_4), 2, 0,
                                                CGNS_ENUMV(ParametricLagrange), &sq));
        REQUIRE(cg_solution_interpolation_points_write(fn, B, F, sq, 8, qu, qv, NULL, NULL));
        REQUIRE(cg_solution_interpolation_distribution_write(fn, B, F, sq,
                    CGNS_ENUMV(Equidistant)));
    }
    REQUIRE(cg_close(fn));

    /* ---- B: mesh side */
    REQUIRE(cg_open("cpex45_meshtags.cgns", CG_MODE_WRITE, &fn));
    write_hex_tet_zone(fn, &B, &Z, &F);
    for (k = 0; k < (int)(sizeof(mesh_ok) / sizeof(mesh_ok[0])); k++) {
        char nm[33];
        snprintf(nm, sizeof(nm), "ok%d", k);
        CHECK(cg_element_interpolation_write(fn, B, F, nm, mesh_ok[k], &en) == CG_OK,
              cg_ElementTypeName(mesh_ok[k]));
    }
    for (k = 0; k < (int)(sizeof(mesh_bad) / sizeof(mesh_bad[0])); k++) {
        CHECK(cg_element_interpolation_write(fn, B, F, "bad", mesh_bad[k], &en) != CG_OK,
              cg_ElementTypeName(mesh_bad[k]));
    }
    REQUIRE(cg_close(fn));
    CHECK(cg_open("cpex45_meshtags.cgns", CG_MODE_READ, &fn) == CG_OK,
          "admitted incomplete mesh tags open");
    cg_close(fn);
    /* Reader: retag ok10 (TRI_10) as TRI_9 below the library. */
    REQUIRE(cg_open("cpex45_meshtags.cgns", CG_MODE_MODIFY, &fn));
    set_i4(fn, "/Base/Fam/ok10", 1, tri9);
    REQUIRE(cg_close(fn));
    CHECK(cg_open("cpex45_meshtags.cgns", CG_MODE_READ, &fn) != CG_OK &&
          strstr(cg_get_error(), "TRI_9") != NULL,
          "ElementInterpolation_t keyed TRI_9 rejected on read");
}


/* 16. IsoParametric on an incomplete tag with no defined space. */
static void test_iso_undefined_tag(void)
{
    int fn, B, Z, F, S, Fld, si, C, sec, dd;
    cgsize_t sz[3] = {10, 1, 0}, dv[3];
    cgsize_t tri9[9] = {1, 2, 3, 4, 5, 6, 7, 8, 9};
    cgsize_t tri10[10] = {1, 2, 3, 4, 5, 6, 7, 8, 9, 10};
    double x[10] = {0, 1, 0, .33, .67, .67, .33, 0, 0, .33};
    double y[10] = {0, 0, 1, 0, 0, .33, .67, .67, .33, .33};
    double d[10] = {0};

    REQUIRE(cg_open("cpex45_iso_tri9.cgns", CG_MODE_WRITE, &fn));
    REQUIRE(cg_base_write(fn, "Base", 2, 2, &B));
    REQUIRE(cg_zone_write(fn, B, "Zone", sz, CGNS_ENUMV(Unstructured), &Z));
    REQUIRE(cg_coord_write(fn, B, Z, CGNS_ENUMV(RealDouble), "CoordinateX", x, &C));
    REQUIRE(cg_coord_write(fn, B, Z, CGNS_ENUMV(RealDouble), "CoordinateY", y, &C));
    REQUIRE(cg_section_write(fn, B, Z, "Tri9", CGNS_ENUMV(TRI_9), 1, 1, 0, tri9, &sec));
    REQUIRE(cg_family_write(fn, B, "Fam", &F));
    REQUIRE(cg_goto(fn, B, "Zone_t", Z, NULL));
    REQUIRE(cg_famname_write("Fam"));
    REQUIRE(cg_solution_interpolation_write(fn, B, F, "IsoP3", CGNS_ENUMV(TRI_3), 3, 0,
                                            CGNS_ENUMV(IsoParametric), &si));
    REQUIRE(cg_sol_write(fn, B, Z, "FS", CGNS_ENUMV(InterpolationPoints), &S));
    REQUIRE(cg_sol_interpolation_degree_write(fn, B, Z, S, 3, 0));
    CHECK(cg_field_write(fn, B, Z, S, CGNS_ENUMV(RealDouble), "Density", d, &Fld) != CG_OK &&
          strstr(cg_get_error(), "TRI_9") != NULL,
          "IsoParametric on TRI_9: field write refused, naming TRI_9");
    REQUIRE(cg_close(fn));
    /* Missing-basis path on read: the file opens (lengths not validated). */
    CHECK(cg_open("cpex45_iso_tri9.cgns", CG_MODE_READ, &fn) == CG_OK,
          "file with IsoParametric on TRI_9 still opens");
    cg_close(fn);

    /* The complete tag resolves: TRI_10 at p=3 has 10 DOFs. */
    REQUIRE(cg_open("cpex45_iso_tri10.cgns", CG_MODE_WRITE, &fn));
    REQUIRE(cg_base_write(fn, "Base", 2, 2, &B));
    REQUIRE(cg_zone_write(fn, B, "Zone", sz, CGNS_ENUMV(Unstructured), &Z));
    REQUIRE(cg_coord_write(fn, B, Z, CGNS_ENUMV(RealDouble), "CoordinateX", x, &C));
    REQUIRE(cg_coord_write(fn, B, Z, CGNS_ENUMV(RealDouble), "CoordinateY", y, &C));
    REQUIRE(cg_section_write(fn, B, Z, "Tri10", CGNS_ENUMV(TRI_10), 1, 1, 0, tri10, &sec));
    REQUIRE(cg_family_write(fn, B, "Fam", &F));
    REQUIRE(cg_goto(fn, B, "Zone_t", Z, NULL));
    REQUIRE(cg_famname_write("Fam"));
    REQUIRE(cg_solution_interpolation_write(fn, B, F, "IsoP3", CGNS_ENUMV(TRI_3), 3, 0,
                                            CGNS_ENUMV(IsoParametric), &si));
    REQUIRE(cg_sol_write(fn, B, Z, "FS", CGNS_ENUMV(InterpolationPoints), &S));
    REQUIRE(cg_sol_interpolation_degree_write(fn, B, Z, S, 3, 0));
    REQUIRE(cg_field_write(fn, B, Z, S, CGNS_ENUMV(RealDouble), "Density", d, &Fld));
    REQUIRE(cg_close(fn));
    REQUIRE(cg_open("cpex45_iso_tri10.cgns", CG_MODE_READ, &fn));
    CHECK(cg_sol_size(fn, 1, 1, 1, &dd, dv) == CG_OK && dv[0] == 10,
          "IsoParametric on TRI_10 sizes to 10");
    cg_close(fn);
}

/* 17. TimeSlab, ExpansionOrigin, and InterpolationDegrees on a Structured
 * zone. */

/* Hex+tet zone with a CartesianMonomialsPascal basis at (2,q), one solution
 * "FS" at those degrees, and one time step at time t that names it.  slab and
 * h may be NULL to leave TimeSlab or CharacteristicLength out. */
static void write_slab_file(const char *fname, int q, const double *slab,
                            const double *h, double t)
{
    int fn, B, Z, F, S, si;
    cgsize_t one = 1, d2[2] = {32, 1};
    char ptr[33];

    REQUIRE(cg_open(fname, CG_MODE_WRITE, &fn));
    write_hex_tet_zone(fn, &B, &Z, &F);
    REQUIRE(cg_solution_interpolation_write(fn, B, F, "HexC", CGNS_ENUMV(HEXA_8), 2, q,
                                            CGNS_ENUMV(CartesianMonomialsPascal), &si));
    REQUIRE(cg_solution_interpolation_write(fn, B, F, "TetC", CGNS_ENUMV(TETRA_4), 2, q,
                                            CGNS_ENUMV(CartesianMonomialsPascal), &si));
    REQUIRE(cg_sol_write(fn, B, Z, "FS", CGNS_ENUMV(InterpolationPoints), &S));
    REQUIRE(cg_sol_interpolation_degree_write(fn, B, Z, S, 2, q));
    if (slab) REQUIRE(cg_sol_time_slab_write(fn, B, Z, S, slab));
    if (h) REQUIRE(cg_sol_characteristic_length_write(fn, B, Z, S, 1, 2, h));

    REQUIRE(cg_simulation_type_write(fn, B, CGNS_ENUMV(TimeAccurate)));
    REQUIRE(cg_biter_write(fn, B, "BaseIter", 1));
    REQUIRE(cg_goto(fn, B, "BaseIterativeData_t", 1, NULL));
    REQUIRE(cg_array_write("TimeValues", CGNS_ENUMV(RealDouble), 1, &one, &t));
    REQUIRE(cg_ziter_write(fn, B, Z, "ZoneIter"));
    REQUIRE(cg_goto(fn, B, "Zone_t", Z, "ZoneIterativeData_t", 1, NULL));
    memset(ptr, ' ', 32);
    memcpy(ptr, "FS", 2);
    ptr[32] = 0;
    REQUIRE(cg_array_write("FlowSolutionPointers", CGNS_ENUMV(Character), 2, d2, ptr));
    REQUIRE(cg_close(fn));
}

static void test_time_slab_and_origin(void)
{
    int fn, B, Z, F, S0, S1, si, nf, nscale, na, cgio;
    cgsize_t ne, d2[2] = {3, 2}, sz[9] = {3, 3, 3, 2, 2, 2, 0, 0, 0};
    double slab[2] = {2.0, 3.0}, bad[2] = {3.0, 2.0}, back[2] = {0, 0};
    double h[2] = {1.0, 2.0}, org[6] = {.1, .2, .3, .4, .5, .6}, ob[6];
    double root, parent, id;
    int deg[2] = {2, 1}, p, q;
    cgsize_t two = 2;

    /* ---- writer preconditions and round-trip */
    REQUIRE(cg_open("cpex45_slab.cgns", CG_MODE_WRITE, &fn));
    write_hex_tet_zone(fn, &B, &Z, &F);
    REQUIRE(cg_solution_interpolation_write(fn, B, F, "HexC0", CGNS_ENUMV(HEXA_8), 2, 0,
                                            CGNS_ENUMV(CartesianMonomialsPascal), &si));
    REQUIRE(cg_solution_interpolation_write(fn, B, F, "TetC0", CGNS_ENUMV(TETRA_4), 2, 0,
                                            CGNS_ENUMV(CartesianMonomialsPascal), &si));
    REQUIRE(cg_solution_interpolation_write(fn, B, F, "HexC1", CGNS_ENUMV(HEXA_8), 2, 1,
                                            CGNS_ENUMV(CartesianMonomialsPascal), &si));
    REQUIRE(cg_solution_interpolation_write(fn, B, F, "TetC1", CGNS_ENUMV(TETRA_4), 2, 1,
                                            CGNS_ENUMV(CartesianMonomialsPascal), &si));
    REQUIRE(cg_sol_write(fn, B, Z, "FS_plain", CGNS_ENUMV(Vertex), &S0));
    CHECK(cg_sol_time_slab_write(fn, B, Z, S0, slab) != CG_OK,
          "TimeSlab refused without InterpolationDegrees");
    REQUIRE(cg_sol_write(fn, B, Z, "FS_q0", CGNS_ENUMV(InterpolationPoints), &S0));
    REQUIRE(cg_sol_interpolation_degree_write(fn, B, Z, S0, 2, 0));
    CHECK(cg_sol_time_slab_write(fn, B, Z, S0, slab) != CG_OK,
          "TimeSlab refused where TemporalDegree is 0");
    REQUIRE(cg_sol_characteristic_length_write(fn, B, Z, S0, 1, 2, h));

    REQUIRE(cg_sol_write(fn, B, Z, "FS_q1", CGNS_ENUMV(InterpolationPoints), &S1));
    REQUIRE(cg_sol_interpolation_degree_write(fn, B, Z, S1, 2, 1));
    CHECK(cg_sol_time_slab_write(fn, B, Z, S1, bad) != CG_OK,
          "TimeSlab with T_n >= T_n+1 refused");
    CHECK(cg_sol_time_slab_write(fn, B, Z, S1, NULL) != CG_OK,
          "TimeSlab with a NULL pointer refused");
    CHECK(cg_sol_time_slab_write(fn, B, Z, S1, slab) == CG_OK,
          "TimeSlab written, creating the container");
    CHECK(cg_sol_time_slab_write(fn, B, Z, S1, slab) != CG_OK,
          "second TimeSlab refused in write mode");
    CHECK(cg_sol_characteristic_length_write(fn, B, Z, S1, 1, 2, h) == CG_OK,
          "CharacteristicLength written into the existing container");
    CHECK(cg_goto(fn, B, "Zone_t", Z, "FlowSolution_t", S1,
                  "UserDefinedData_t", 1, NULL) == CG_OK &&
          cg_array_write("ExpansionOrigin", CGNS_ENUMV(RealDouble), 2, d2, org) == CG_OK,
          "ExpansionOrigin written with cg_array_write");
    REQUIRE(cg_close(fn));

    CHECK(cg_open("cpex45_slab.cgns", CG_MODE_READ, &fn) == CG_OK,
          "file with all three metadata arrays opens");
    CHECK(cg_sol_time_slab_read(fn, 1, 1, 3, back) == CG_OK &&
          back[0] == 2.0 && back[1] == 3.0, "TimeSlab round-trip");
    CHECK(cg_sol_time_slab_read(fn, 1, 1, 2, back) == CG_NODE_NOT_FOUND,
          "TimeSlab absent: CG_NODE_NOT_FOUND (container present)");
    CHECK(cg_sol_time_slab_read(fn, 1, 1, 1, back) == CG_NODE_NOT_FOUND,
          "TimeSlab absent: CG_NODE_NOT_FOUND (no container)");
    CHECK(cg_nfields(fn, 1, 1, 3, &nf) == CG_OK && nf == 0,
          "metadata arrays are not solution fields");
    CHECK(cg_sol_characteristic_length_read(fn, 1, 1, 3, &nscale, &ne, NULL) == CG_OK &&
          nscale == 1 && ne == 2, "CharacteristicLength beside the other arrays");
    CHECK(cg_goto(fn, 1, "Zone_t", 1, "FlowSolution_t", 3,
                  "UserDefinedData_t", 1, NULL) == CG_OK &&
          cg_narrays(&na) == CG_OK && na == 3, "container holds three arrays");
    {
        int a, found = 0;
        char name[33];
        CGNS_ENUMT(DataType_t) dt;
        int nd;
        cgsize_t dv[12];
        for (a = 1; a <= na; a++) {
            if (cg_array_info(a, name, &dt, &nd, dv)) break;
            if (strcmp(name, "ExpansionOrigin")) continue;
            found = (nd == 2 && dv[0] == 3 && dv[1] == 2 &&
                     cg_array_read(a, ob) == CG_OK && ob[0] == .1 && ob[5] == .6);
        }
        CHECK(found, "ExpansionOrigin round-trip");
    }
    cg_close(fn);

    /* ---- replace in modify mode */
    REQUIRE(cg_open("cpex45_slab.cgns", CG_MODE_MODIFY, &fn));
    slab[1] = 4.0;
    CHECK(cg_sol_time_slab_write(fn, 1, 1, 3, slab) == CG_OK &&
          cg_sol_time_slab_read(fn, 1, 1, 3, back) == CG_OK && back[1] == 4.0,
          "TimeSlab replaced in modify mode");
    slab[1] = 3.0;
    REQUIRE(cg_sol_time_slab_write(fn, 1, 1, 3, slab));
    REQUIRE(cg_close(fn));

    /* ---- malformed nodes, built below the library */
    write_slab_file("cpex45_slab_bad1.cgns", 1, slab, NULL, 2.5);
    CHECK(cg_open("cpex45_slab_bad1.cgns", CG_MODE_READ, &fn) == CG_OK,
          "container holding TimeSlab alone opens");
    cg_close(fn);
    REQUIRE(cg_open("cpex45_slab_bad1.cgns", CG_MODE_MODIFY, &fn));
    inject_array(fn, "/Base/Zone/FS/InterpolationMetadata", "ExpansionOrigin", 6);
    REQUIRE(cg_close(fn));
    CHECK(cg_open("cpex45_slab_bad1.cgns", CG_MODE_READ, &fn) != CG_OK &&
          strstr(cg_get_error(), "requires CharacteristicLength") != NULL,
          "ExpansionOrigin without CharacteristicLength rejected on open");

    write_slab_file("cpex45_slab_bad2.cgns", 1, slab, h, 2.5);
    REQUIRE(cg_open("cpex45_slab_bad2.cgns", CG_MODE_MODIFY, &fn));
    inject_array(fn, "/Base/Zone/FS/InterpolationMetadata", "ExpansionOrigin", 6);
    REQUIRE(cg_close(fn));
    CHECK(cg_open("cpex45_slab_bad2.cgns", CG_MODE_READ, &fn) != CG_OK &&
          strstr(cg_get_error(), "rank 2") != NULL,
          "ExpansionOrigin of rank 1 rejected on open");

    write_slab_file("cpex45_slab_bad3.cgns", 1, NULL, h, 2.5);
    REQUIRE(cg_open("cpex45_slab_bad3.cgns", CG_MODE_MODIFY, &fn));
    inject_array(fn, "/Base/Zone/FS/InterpolationMetadata", "TimeSlab", 3);
    REQUIRE(cg_close(fn));
    CHECK(cg_open("cpex45_slab_bad3.cgns", CG_MODE_READ, &fn) != CG_OK &&
          strstr(cg_get_error(), "length 2") != NULL,
          "TimeSlab of length 3 rejected on open");

    write_slab_file("cpex45_slab_bad4.cgns", 1, NULL, h, 2.5);
    REQUIRE(cg_open("cpex45_slab_bad4.cgns", CG_MODE_MODIFY, &fn));
    inject_array(fn, "/Base/Zone/FS/InterpolationMetadata", "TimeSlab", 2);
    REQUIRE(cg_close(fn));
    CHECK(cg_open("cpex45_slab_bad4.cgns", CG_MODE_READ, &fn) != CG_OK &&
          strstr(cg_get_error(), "less than") != NULL,
          "TimeSlab [0,0] rejected on open");

    write_slab_file("cpex45_slab_bad5.cgns", 1, slab, h, 2.5);
    REQUIRE(cg_open("cpex45_slab_bad5.cgns", CG_MODE_MODIFY, &fn));
    inject_array(fn, "/Base/Zone/FS/InterpolationMetadata", "Other", 2);
    REQUIRE(cg_close(fn));
    CHECK(cg_open("cpex45_slab_bad5.cgns", CG_MODE_READ, &fn) != CG_OK &&
          strstr(cg_get_error(), "may not contain") != NULL,
          "any other array in the container rejected on open");

    /* ---- files for cgnscheck: conforming, step outside the slab, no slab */
    write_slab_file("cpex45_slab_ok.cgns", 1, slab, h, 2.5);
    write_slab_file("cpex45_slab_outside.cgns", 1, slab, h, 5.0);
    write_slab_file("cpex45_slab_missing.cgns", 1, NULL, h, 2.5);

    /* ---- InterpolationDegrees on a Structured zone is ignored */
    REQUIRE(cg_open("cpex45_struct_deg.cgns", CG_MODE_WRITE, &fn));
    REQUIRE(cg_base_write(fn, "Base", 3, 3, &B));
    REQUIRE(cg_zone_write(fn, B, "Zone", sz, CGNS_ENUMV(Structured), &Z));
    REQUIRE(cg_sol_write(fn, B, Z, "FS", CGNS_ENUMV(Vertex), &S0));
    CHECK(cg_sol_time_slab_write(fn, B, Z, S0, slab) != CG_OK,
          "TimeSlab refused on a Structured zone");
    REQUIRE(cg_get_cgio(fn, &cgio));
    REQUIRE(cg_root_id(fn, &root));
    if (cgio_get_node_id(cgio, root, "/Base/Zone/FS", &parent) ||
        cgio_create_node(cgio, parent, "InterpolationDegrees", &id) ||
        cgio_set_label(cgio, id, "IndexArray_t") ||
        cgio_set_dimensions(cgio, id, "I4", 1, &two) ||
        cgio_write_all_data(cgio, id, deg)) {
        fprintf(stderr, "inject InterpolationDegrees failed\n");
        exit(1);
    }
    REQUIRE(cg_close(fn));
    CHECK(cg_open("cpex45_struct_deg.cgns", CG_MODE_READ, &fn) == CG_OK,
          "InterpolationDegrees on a Structured zone does not reject the file");
    CHECK(cg_sol_interpolation_degree_read(fn, 1, 1, 1, &p, &q) == CG_NODE_NOT_FOUND,
          "InterpolationDegrees on a Structured zone is ignored");
    cg_close(fn);
}

/* 18. Fixes from the audit of the library against the standard. */
static void inject_distribution(int fn, const char *path, const char *value)
{
    int cgio;
    double root, parent, id;
    cgsize_t len = (cgsize_t)strlen(value);

    REQUIRE(cg_get_cgio(fn, &cgio));
    REQUIRE(cg_root_id(fn, &root));
    if (cgio_get_node_id(cgio, root, path, &parent) ||
        cgio_create_node(cgio, parent, "ControlPointDistribution", &id) ||
        cgio_set_label(cgio, id, "ControlPointDistribution_t") ||
        cgio_set_dimensions(cgio, id, "C1", 1, &len) ||
        cgio_write_all_data(cgio, id, value)) {
        fprintf(stderr, "inject distribution under %s failed\n", path);
        exit(1);
    }
}

static void test_audit_fixes(void)
{
    int fn, B, Z, Z2, F, S, si, ei, Fld, C, BC, dd, npts = 0;
    cgsize_t pr[2] = {1, 2}, pl[2] = {2, 3}, one = 1, dv[12];
    cgsize_t szs[9] = {3, 3, 3, 2, 2, 2, 0, 0, 0}, tri[3] = {1, 2, 3};
    double d12[12] = {0}, h[2] = {1.0, 2.0};
    int big[3];
    CGNS_ENUMT(ControlPointDistribution_t) dist;

    /* ---- PointRange block: field write in the session that created it, and
     * cg_sol_size after a Structured zone was read last. */
    REQUIRE(cg_open("cpex45_prange.cgns", CG_MODE_WRITE, &fn));
    write_hex_tet_zone(fn, &B, &Z, &F);
    REQUIRE(cgt_sol_lagrange_write(fn, B, F, "HexL", CGNS_ENUMV(HEXA_8), 1, 0, &si));
    REQUIRE(cgt_sol_lagrange_write(fn, B, F, "TetL", CGNS_ENUMV(TETRA_4), 1, 0, &si));
    REQUIRE(cg_sol_ptset_write(fn, B, Z, "FS", CGNS_ENUMV(InterpolationPoints),
                               CGNS_ENUMV(PointRange), 2, pr, &S));
    REQUIRE(cg_sol_interpolation_degree_write(fn, B, Z, S, 1, 0));
    CHECK(cg_field_write(fn, B, Z, S, CGNS_ENUMV(RealDouble), "Density", d12,
                         &Fld) == CG_OK,
          "field write on a PointRange block in the write session");
    REQUIRE(cg_zone_write(fn, B, "Zzz", szs, CGNS_ENUMV(Structured), &Z2));
    REQUIRE(cg_close(fn));
    CHECK(cg_open("cpex45_prange.cgns", CG_MODE_READ, &fn) == CG_OK,
          "PointRange block file opens");
    CHECK(cg_sol_size(fn, 1, 1, 1, &dd, dv) == CG_OK && dd == 1 && dv[0] == 12,
          "cg_sol_size of a PointRange block beside a Structured zone");
    cg_close(fn);

    /* ---- a modal node whose count is not representable */
    REQUIRE(cg_open("cpex45_repr.cgns", CG_MODE_WRITE, &fn));
    write_hex_tet_zone(fn, &B, &Z, &F);
    REQUIRE(cg_solution_interpolation_write(fn, B, F, "HexM", CGNS_ENUMV(HEXA_8), 2, 0,
                                            CGNS_ENUMV(ParametricMonomialsPascal), &si));
    REQUIRE(cg_close(fn));
    REQUIRE(cg_open("cpex45_repr.cgns", CG_MODE_MODIFY, &fn));
    big[0] = (int)CGNS_ENUMV(HEXA_8);
    big[1] = 1000;
    big[2] = 1000;
    set_i4(fn, "/Base/Fam/HexM", 3, big);
    REQUIRE(cg_close(fn));
    CHECK(cg_open("cpex45_repr.cgns", CG_MODE_READ, &fn) != CG_OK &&
          strstr(cg_get_error(), "not representable") != NULL,
          "modal node with an unrepresentable count rejected on open");

    /* ---- CharacteristicLength over a point set that names a boundary face;
     * InterpolationPoints on a BC_t */
    REQUIRE(cg_open("cpex45_clface.cgns", CG_MODE_WRITE, &fn));
    write_hex_tet_zone(fn, &B, &Z, &F);
    REQUIRE(cg_section_write(fn, B, Z, "Tri", CGNS_ENUMV(TRI_3), 3, 3, 0, tri, &C));
    REQUIRE(cg_solution_interpolation_write(fn, B, F, "HexC", CGNS_ENUMV(HEXA_8), 2, 0,
                                            CGNS_ENUMV(CartesianMonomialsPascal), &si));
    REQUIRE(cg_solution_interpolation_write(fn, B, F, "TetC", CGNS_ENUMV(TETRA_4), 2, 0,
                                            CGNS_ENUMV(CartesianMonomialsPascal), &si));
    REQUIRE(cg_sol_ptset_write(fn, B, Z, "FS", CGNS_ENUMV(InterpolationPoints),
                               CGNS_ENUMV(PointList), 2, pl, &S));
    REQUIRE(cg_sol_interpolation_degree_write(fn, B, Z, S, 2, 0));
    CHECK(cg_sol_characteristic_length_write(fn, B, Z, S, 1, 2, h) != CG_OK,
          "CharacteristicLength counting the boundary face refused");
    CHECK(cg_sol_characteristic_length_write(fn, B, Z, S, 1, 1, h) == CG_OK,
          "CharacteristicLength over the one cell of the point set");
    REQUIRE(cg_boco_write(fn, B, Z, "Wall", CGNS_ENUMV(BCWall),
                          CGNS_ENUMV(PointList), 1, &one, &BC));
    CHECK(cg_boco_gridlocation_write(fn, B, Z, BC,
                                     CGNS_ENUMV(InterpolationPoints)) != CG_OK,
          "InterpolationPoints refused on a BC_t");
    REQUIRE(cg_close(fn));
    CHECK(cg_open("cpex45_clface.cgns", CG_MODE_READ, &fn) == CG_OK,
          "point set naming a boundary face opens");
    cg_close(fn);

    /* ---- a distribution on a node without control points is ignored */
    REQUIRE(cg_open("cpex45_distmodal.cgns", CG_MODE_WRITE, &fn));
    write_hex_tet_zone(fn, &B, &Z, &F);
    REQUIRE(cg_solution_interpolation_write(fn, B, F, "HexM", CGNS_ENUMV(HEXA_8), 2, 0,
                                            CGNS_ENUMV(ParametricMonomialsPascal), &si));
    REQUIRE(cg_close(fn));
    REQUIRE(cg_open("cpex45_distmodal.cgns", CG_MODE_MODIFY, &fn));
    inject_distribution(fn, "/Base/Fam/HexM", "Equidistant");
    REQUIRE(cg_close(fn));
    CHECK(cg_open("cpex45_distmodal.cgns", CG_MODE_READ, &fn) == CG_OK,
          "distribution on a modal node is not grounds for rejection");
    CHECK(cg_solution_interpolation_distribution_read(fn, 1, 1, 1, &dist) ==
          CG_NODE_NOT_FOUND, "distribution on a modal node is ignored");
    cg_close(fn);

    /* ---- files for cgnscheck: a Null type, a modal node at high degree, and
     * an IsoParametric reference a family-level read cannot resolve */
    REQUIRE(cg_open("cpex45_chk_null.cgns", CG_MODE_WRITE, &fn));
    write_hex_tet_zone(fn, &B, &Z, &F);
    REQUIRE(cg_solution_interpolation_write(fn, B, F, "HexM", CGNS_ENUMV(HEXA_8), 2, 0,
                                            CGNS_ENUMV(ParametricMonomialsPascal), &si));
    REQUIRE(cg_solution_interpolation_write(fn, B, F, "HexHi", CGNS_ENUMV(HEXA_8), 1000, 2,
                                            CGNS_ENUMV(ParametricMonomialsPascal), &si));
    REQUIRE(cg_close(fn));
    REQUIRE(cg_open("cpex45_chk_null.cgns", CG_MODE_MODIFY, &fn));
    set_interp_type(fn, "/Base/Fam/HexM/InterpolationType", "Null");
    REQUIRE(cg_close(fn));

    REQUIRE(cg_open("cpex45_chk_isoamb.cgns", CG_MODE_WRITE, &fn));
    write_hex_tet_zone(fn, &B, &Z, &F);
    REQUIRE(cg_element_isoparametric_write(fn, B, F, "H8", CGNS_ENUMV(HEXA_8), &ei));
    REQUIRE(cg_element_isoparametric_write(fn, B, F, "H27", CGNS_ENUMV(HEXA_27), &ei));
    REQUIRE(cg_solution_interpolation_write(fn, B, F, "HexIso", CGNS_ENUMV(HEXA_8), 1, 0,
                                            CGNS_ENUMV(IsoParametric), &si));
    REQUIRE(cg_close(fn));
    REQUIRE(cg_open("cpex45_chk_isoamb.cgns", CG_MODE_READ, &fn));
    CHECK(cg_solution_interpolation_npoints_read(fn, 1, 1, 1, &npts) == CG_ERROR,
          "family-level IsoParametric read with two mesh nodes is ambiguous");
    cg_close(fn);
}

int main(void)
{
    if (cg_set_file_type(CG_FILE_HDF5)) { /* fall back to the default */ }
    test_variable_degree_read();
    test_monomial_coefficients_ignored();
    test_userdefined_type();
    test_isoparametric();
    test_structured_rejected();
    test_characteristic_length();
    test_representability();
    test_cellcenter_degrees();
    test_stored_highorder_tag();
    test_charlen_under_flowsolution();
    test_subreg_interpolation_points();
    test_polygonal_cells();
    test_interp_key_rejected();
    test_api_review();
    test_lagrange_spaces();
    test_iso_undefined_tag();
    test_time_slab_and_origin();
    test_audit_fixes();
    if (nfail) {
        fprintf(stderr, "%d check(s) failed\n", nfail);
        return 1;
    }
    printf("test_cpex45_review: all checks passed\n");
    return 0;
}
