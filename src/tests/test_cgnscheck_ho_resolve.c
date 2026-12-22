/* CPEX-0045 cgnscheck fixtures: resolving a high-order FlowSolution_t's basis.
 *
 * Writes the files the cgnscheck_ho_resolve_* CTest entries run cgnscheck on.
 * Each isolates one rule that cgnscheck must apply per covered cell type:
 *
 *   test_ho_res_bnd_cmp.cgns        TETRA_4 cells plus a TRI_3 boundary
 *                                   section, CartesianMonomialsPascal, no
 *                                   CharacteristicLength.  The boundary section
 *                                   must not stop the "CharacteristicLength is
 *                                   required" check from running.
 *   test_ho_res_hetero_missing.cgns TETRA_4 and HEXA_8 cells (plus a boundary
 *                                   section); the family resolves TETRA_4 only,
 *                                   so the HEXA_8 triplet must be named.
 *   test_ho_res_no_family.cgns      FamilyName_t names a Family_t that does
 *                                   not exist.
 *   test_ho_res_charlen_absent.cgns CharacteristicLength on a
 *                                   ParametricLagrange solution ("absent
 *                                   otherwise").
 *   test_ho_res_userdef.cgns        InterpolationType UserDefined: valid, but
 *                                   not size-checkable.
 *   test_ho_res_cmp_surface.cgns    CartesianMonomialsPascal on a base with
 *                                   CellDimension 2 < PhysicalDimension 3.  The
 *                                   writer refuses this, so the base dimensions
 *                                   are patched afterwards through cgio.
 *
 * Nothing is asserted here beyond the writes succeeding.
 */

#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include "cgnslib.h"
#include "cgns_io.h"
#include "ho_test_points.h"

static int check(int err, const char *what)
{
    if (err) {
        fprintf(stderr, "ERROR in %s: %s\n", what, cg_get_error());
        return 1;
    }
    return 0;
}

/* Unit tetrahedron and unit cube share nodes 1..4; nodes 5..12 complete a
 * hexahedron beside it.  Only the topology matters to these fixtures. */
static double cx[12] = {0,1,0,0, 2,3,3,2, 2,3,3,2};
static double cy[12] = {0,0,1,0, 0,0,1,1, 0,0,1,1};
static double cz[12] = {0,0,0,1, 0,0,0,0, 1,1,1,1};

static int write_coords(int fn, int B, int Z, int n, int pdim)
{
    int ci;
    if (check(cg_coord_write(fn, B, Z, CGNS_ENUMV(RealDouble), "CoordinateX",
              cx, &ci), "coordX")) return 1;
    if (pdim > 1 && check(cg_coord_write(fn, B, Z, CGNS_ENUMV(RealDouble),
              "CoordinateY", cy, &ci), "coordY")) return 1;
    if (pdim > 2 && check(cg_coord_write(fn, B, Z, CGNS_ENUMV(RealDouble),
              "CoordinateZ", cz, &ci), "coordZ")) return 1;
    (void)n;
    return 0;
}

static int write_field(int fn, int B, int Z, int S, cgsize_t len)
{
    double *v = (double *)calloc((size_t)len, sizeof(double));
    int fi, rc;
    if (!v) return 1;
    rc = check(cg_field_write(fn, B, Z, S, CGNS_ENUMV(RealDouble), "Density",
               v, &fi), "field");
    free(v);
    return rc;
}

/* 3-D zone: one TETRA_4 cell (element 1), optionally one HEXA_8 cell, and a
 * TRI_3 boundary face after them. */
static int write_tet_zone(const char *filename, int with_hexa,
                          const char *famname, const char *bindname,
                          CGNS_ENUMT(InterpolationType_t) it, int *pfn,
                          int *pB, int *pZ, int *pS)
{
    int fn, B, Z, S, F, si, sec;
    cgsize_t size[3] = {12, 0, 0};
    cgsize_t tet[4] = {1, 2, 3, 4};
    cgsize_t hex[8] = {5, 6, 7, 8, 9, 10, 11, 12};
    cgsize_t tri[3] = {1, 2, 3};
    cgsize_t next = 1;

    size[1] = with_hexa ? 2 : 1;
    if (check(cg_open(filename, CG_MODE_WRITE, &fn), "open W")) return 1;
    if (check(cg_base_write(fn, "Base", 3, 3, &B), "base")) return 1;
    if (check(cg_zone_write(fn, B, "Zone", size, CGNS_ENUMV(Unstructured), &Z),
              "zone")) return 1;
    if (write_coords(fn, B, Z, 12, 3)) return 1;
    if (check(cg_section_write(fn, B, Z, "Tets", CGNS_ENUMV(TETRA_4), next, next,
              0, tet, &sec), "tets")) return 1;
    next++;
    if (with_hexa) {
        if (check(cg_section_write(fn, B, Z, "Hexas", CGNS_ENUMV(HEXA_8), next,
                  next, 0, hex, &sec), "hexas")) return 1;
        next++;
    }
    if (check(cg_section_write(fn, B, Z, "Boundary", CGNS_ENUMV(TRI_3), next,
              next, 0, tri, &sec), "boundary")) return 1;

    if (check(cg_family_write(fn, B, famname, &F), "family")) return 1;
    if (check(cg_solution_interpolation_write(fn, B, F, "TetP1",
              CGNS_ENUMV(TETRA_4), 1, 0, it, &si), "solinterp")) return 1;
    if (it == CGNS_ENUMV(ParametricLagrange) &&
        check(cgt_sol_lagrange_points(fn, B, F, si, CGNS_ENUMV(TETRA_4), 1, 0, 0),
              "points")) return 1;
    if (check(cg_goto(fn, B, "Zone_t", Z, NULL), "goto zone")) return 1;
    if (check(cg_famname_write(bindname), "famname")) return 1;

    if (check(cg_sol_write(fn, B, Z, "FS", CGNS_ENUMV(InterpolationPoints), &S),
              "sol")) return 1;
    if (check(cg_sol_interpolation_degree_write(fn, B, Z, S, 1, 0), "degree"))
        return 1;
    *pfn = fn; *pB = B; *pZ = Z; *pS = S;
    return 0;
}

static int fixture_bnd_cmp(void)
{
    int fn, B, Z, S;
    if (write_tet_zone("test_ho_res_bnd_cmp.cgns", 0, "Fam", "Fam",
                       CGNS_ENUMV(CartesianMonomialsPascal), &fn, &B, &Z, &S))
        return 1;
    /* TETRA at p=1: binom(1+3,3) = 4 modal DOFs, one cell. */
    if (write_field(fn, B, Z, S, 4)) return 1;
    return check(cg_close(fn), "close");
}

static int fixture_hetero_missing(void)
{
    int fn, B, Z, S;
    if (write_tet_zone("test_ho_res_hetero_missing.cgns", 1, "Fam", "Fam",
                       CGNS_ENUMV(ParametricLagrange), &fn, &B, &Z, &S))
        return 1;
    /* No field array: the library refuses to size one without a basis for
     * every covered cell, which is the defect this file carries. */
    return check(cg_close(fn), "close");
}

static int fixture_no_family(void)
{
    int fn, B, Z, S;
    if (write_tet_zone("test_ho_res_no_family.cgns", 0, "Fam", "Missing",
                       CGNS_ENUMV(ParametricLagrange), &fn, &B, &Z, &S))
        return 1;
    return check(cg_close(fn), "close");
}

/* 2-D zone, one TRI_3 cell. */
static int write_tri_zone(const char *filename, int celldim, int physdim,
                          int ncoord, CGNS_ENUMT(InterpolationType_t) it, int *pfn,
                          int *pB, int *pZ, int *pS)
{
    int fn, B, Z, S, F, si, sec;
    cgsize_t size[3] = {3, 1, 0};
    cgsize_t tri[3] = {1, 2, 3};

    if (check(cg_open(filename, CG_MODE_WRITE, &fn), "open W")) return 1;
    if (check(cg_base_write(fn, "Base", celldim, physdim, &B), "base")) return 1;
    if (check(cg_zone_write(fn, B, "Zone", size, CGNS_ENUMV(Unstructured), &Z),
              "zone")) return 1;
    if (write_coords(fn, B, Z, 3, ncoord)) return 1;
    if (check(cg_section_write(fn, B, Z, "Tris", CGNS_ENUMV(TRI_3), 1, 1, 0,
              tri, &sec), "tris")) return 1;
    if (check(cg_family_write(fn, B, "Fam", &F), "family")) return 1;
    if (check(cg_solution_interpolation_write(fn, B, F, "TriP1",
              CGNS_ENUMV(TRI_3), 1, 0, it, &si), "solinterp")) return 1;
    if (it == CGNS_ENUMV(ParametricLagrange) &&
        check(cgt_sol_lagrange_points(fn, B, F, si, CGNS_ENUMV(TRI_3), 1, 0, 0),
              "points")) return 1;
    if (check(cg_goto(fn, B, "Zone_t", Z, NULL), "goto zone")) return 1;
    if (check(cg_famname_write("Fam"), "famname")) return 1;
    if (check(cg_sol_write(fn, B, Z, "FS", CGNS_ENUMV(InterpolationPoints), &S),
              "sol")) return 1;
    if (check(cg_sol_interpolation_degree_write(fn, B, Z, S, 1, 0), "degree"))
        return 1;
    *pfn = fn; *pB = B; *pZ = Z; *pS = S;
    return 0;
}

/* Replace the string payload of the node at path (relative to the root). */
static int patch_string(const char *filename, const char *path, const char *value)
{
    int cgio;
    double root, id;
    cgsize_t len = (cgsize_t)strlen(value);

    if (cgio_open_file(filename, CGIO_MODE_MODIFY, CGIO_FILE_NONE, &cgio) ||
        cgio_get_root_id(cgio, &root) ||
        cgio_get_node_id(cgio, root, path, &id) ||
        cgio_set_dimensions(cgio, id, "C1", 1, &len) ||
        cgio_write_all_data(cgio, id, value) ||
        cgio_close_file(cgio)) {
        char msg[CGIO_MAX_ERROR_LENGTH+1];
        cgio_error_message(msg);
        fprintf(stderr, "ERROR patching %s: %s\n", path, msg);
        return 1;
    }
    return 0;
}

static int fixture_charlen_absent(void)
{
    const char *filename = "test_ho_res_charlen_absent.cgns";
    int fn, B, Z, S;
    double h = 1.0;

    /* The writer only accepts CharacteristicLength on a Cartesian-modal
     * solution, so write one ... */
    if (write_tri_zone(filename, 2, 2, 2,
                       CGNS_ENUMV(CartesianMonomialsPascal), &fn, &B, &Z, &S))
        return 1;
    if (write_field(fn, B, Z, S, 3)) return 1;     /* binom(1+2,2) */
    if (check(cg_sol_characteristic_length_write(fn, B, Z, S, 1, 1, &h),
              "charlen")) return 1;
    if (check(cg_close(fn), "close")) return 1;

    /* ... then relabel the basis ParametricLagrange (3 points for TRI p=1,
     * so the field length stays right), give it the LagrangeControlPoints a
     * ParametricLagrange node requires, and leave the container behind. */
    if (patch_string(filename, "/Base/Fam/TriP1/InterpolationType",
                     "ParametricLagrange")) return 1;
    {
        int cgio;
        double root, parent, id;
        cgsize_t dims[2] = {2, 3};
        double pts[6] = {-1, -1, 1, -1, -1, 1};   /* (u,v) per point */
        if (cgio_open_file(filename, CGIO_MODE_MODIFY, CGIO_FILE_NONE, &cgio) ||
            cgio_get_root_id(cgio, &root) ||
            cgio_get_node_id(cgio, root, "/Base/Fam/TriP1", &parent) ||
            cgio_create_node(cgio, parent, "LagrangeControlPoints", &id) ||
            cgio_set_label(cgio, id, "DataArray_t") ||
            cgio_set_dimensions(cgio, id, "R8", 2, dims) ||
            cgio_write_all_data(cgio, id, pts) ||
            cgio_close_file(cgio)) {
            fprintf(stderr, "ERROR adding LagrangeControlPoints\n");
            return 1;
        }
    }
    return 0;
}

static int fixture_userdef(void)
{
    int fn, B, Z, S;
    if (write_tri_zone("test_ho_res_userdef.cgns", 2, 2, 2,
                       CGNS_ENUMV(InterpolationTypeUserDefined), &fn, &B, &Z, &S))
        return 1;
    /* No field array: UserDefined has no defined N_DOFs, so the library
     * cannot size one. */
    return check(cg_close(fn), "close");
}

static int fixture_cmp_surface(void)
{
    const char *filename = "test_ho_res_cmp_surface.cgns";
    int fn, B, Z, S, cgio;
    int dims[2] = {2, 3};
    double h = 1.0, root, bid;

    /* Written as a 2-D/2-D base, which the writer accepts (with a
     * CoordinateZ ready for the relabelling) ... */
    if (write_tri_zone(filename, 2, 2, 3, CGNS_ENUMV(CartesianMonomialsPascal),
                       &fn, &B, &Z, &S))
        return 1;
    if (write_field(fn, B, Z, S, 3)) return 1;     /* binom(1+2,2) */
    if (check(cg_sol_characteristic_length_write(fn, B, Z, S, 1, 1, &h),
              "charlen")) return 1;
    if (check(cg_close(fn), "close")) return 1;

    /* ... then the base is relabelled PhysicalDimension 3. */
    if (cgio_open_file(filename, CGIO_MODE_MODIFY, CGIO_FILE_NONE, &cgio) ||
        cgio_get_root_id(cgio, &root) ||
        cgio_get_node_id(cgio, root, "Base", &bid) ||
        cgio_write_all_data(cgio, bid, dims) ||
        cgio_close_file(cgio)) {
        char msg[CGIO_MAX_ERROR_LENGTH+1];
        cgio_error_message(msg);
        fprintf(stderr, "ERROR patching base dimensions: %s\n", msg);
        return 1;
    }
    return 0;
}

int main(void)
{
    int errors = 0;

    if (fixture_bnd_cmp())        { errors++; fprintf(stderr, "bnd_cmp\n"); }
    if (fixture_hetero_missing()) { errors++; fprintf(stderr, "hetero_missing\n"); }
    if (fixture_no_family())      { errors++; fprintf(stderr, "no_family\n"); }
    if (fixture_charlen_absent()) { errors++; fprintf(stderr, "charlen_absent\n"); }
    if (fixture_userdef())        { errors++; fprintf(stderr, "userdef\n"); }
    if (fixture_cmp_surface())    { errors++; fprintf(stderr, "cmp_surface\n"); }

    if (errors) {
        fprintf(stderr, "%d fixture(s) could not be written\n", errors);
        return 1;
    }
    printf("cgnscheck basis-resolution fixtures written\n");
    return 0;
}
