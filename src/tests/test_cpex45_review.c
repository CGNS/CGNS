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
 *  5. InterpolationPoints is rejected on a Structured zone by cg_sol_write.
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
 */
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include "cgnslib.h"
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
    REQUIRE(cg_solution_interpolation_write(fn, B, F, "TetP3", CGNS_ENUMV(TETRA_4),
                                            3, 0, CGNS_ENUMV(ParametricLagrange), &si));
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

/* 5. Structured zone. */
static void test_structured_rejected(void)
{
    int fn, B, Z, S;
    cgsize_t sz[9] = {3, 3, 3, 2, 2, 2, 0, 0, 0};

    REQUIRE(cg_open("cpex45_struct.cgns", CG_MODE_WRITE, &fn));
    REQUIRE(cg_base_write(fn, "Base", 3, 3, &B));
    REQUIRE(cg_zone_write(fn, B, "Zone", sz, CGNS_ENUMV(Structured), &Z));
    CHECK(cg_sol_write(fn, B, Z, "FS", CGNS_ENUMV(InterpolationPoints), &S) != CG_OK,
          "InterpolationPoints rejected on a Structured zone");
    cg_close(fn);
}

/* 6. CharacteristicLength. */
static void test_characteristic_length(void)
{
    int fn, B, Z, F, S1, S2, si;
    double h[2] = {1.0, 2.0};

    REQUIRE(cg_open("cpex45_charlen.cgns", CG_MODE_WRITE, &fn));
    write_hex_tet_zone(fn, &B, &Z, &F);
    REQUIRE(cg_solution_interpolation_write(fn, B, F, "HexL", CGNS_ENUMV(HEXA_8), 1, 0,
                                            CGNS_ENUMV(ParametricLagrange), &si));
    REQUIRE(cg_solution_interpolation_write(fn, B, F, "TetL", CGNS_ENUMV(TETRA_4), 1, 0,
                                            CGNS_ENUMV(ParametricLagrange), &si));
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
    REQUIRE(cg_solution_interpolation_write(fn, B, F, "TetP2", CGNS_ENUMV(TETRA_4),
                                            2, 0, CGNS_ENUMV(ParametricLagrange), &si));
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
    REQUIRE(cg_solution_interpolation_write(fn, B, F, "TetP2", CGNS_ENUMV(TETRA_4),
                                            2, 0, CGNS_ENUMV(ParametricLagrange), &si));
    REQUIRE(cg_solution_interpolation_write(fn, B, F, "HexP1", CGNS_ENUMV(HEXA_8),
                                            1, 0, CGNS_ENUMV(ParametricLagrange), &si));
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
    CHECK(cg_solution_interpolation_write(fn, 1, 1, "TetP2", CGNS_ENUMV(TETRA_10), 2, 0,
                                          CGNS_ENUMV(ParametricLagrange), &si) == CG_OK &&
          si == 1, "write of the same key replaces node 1");
    CHECK(cg_nsolution_interpolation_read(fn, 1, 1, &ns) == CG_OK && ns == 2,
          "replacement does not add a node");
    REQUIRE(cg_close(fn));

    /* Two nodes that collide only after normalisation: rejected on open,
     * as the writer rejects the same key in CG_MODE_WRITE. */
    REQUIRE(cg_open("cpex45_hotag_dup.cgns", CG_MODE_WRITE, &fn));
    write_hex_tet_zone(fn, &B, &Z, &F);
    REQUIRE(cg_solution_interpolation_write(fn, B, F, "TetA", CGNS_ENUMV(TETRA_4),
                                            2, 0, CGNS_ENUMV(ParametricLagrange), &si));
    REQUIRE(cg_solution_interpolation_write(fn, B, F, "TetB", CGNS_ENUMV(TETRA_4),
                                            3, 0, CGNS_ENUMV(ParametricLagrange), &si));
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
    if (nfail) {
        fprintf(stderr, "%d check(s) failed\n", nfail);
        return 1;
    }
    printf("test_cpex45_review: all checks passed\n");
    return 0;
}
