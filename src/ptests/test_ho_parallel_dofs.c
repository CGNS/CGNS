/*
 * test_ho_parallel_dofs.c -- parallel high-order field and CharacteristicLength
 * writes at degree > 0, with a rank that owns no elements.
 *
 * The other parallel high-order tests use degree 0, where N_DOFs = 1 and the
 * field offset of element e is e itself, so an offset computed in elements
 * rather than degrees of freedom would go unnoticed.  Here:
 *
 *   - a ParametricLagrange HEXA_8 solution at p = 2 (N_DOFs = 27, the count
 *     of its LagrangeControlPoints) is written
 *     with each rank selecting [e0*N_DOFs + 1, (e0+ne)*N_DOFs];
 *   - a CartesianMonomialsPascal solution at p = 1 carries a per-axis
 *     CharacteristicLength written with cgp_sol_characteristic_length_write_data;
 *   - rank 3 owns no elements and still makes every collective call, passing
 *     NULL to cgp_elements_write_data, cgp_field_write_data and
 *     cgp_sol_characteristic_length_write_data.
 *
 * Verification reads the whole arrays back on every rank and checks each value
 * against a pure function of its global index, so a wrong offset on any rank
 * is caught by all of them.
 */

#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include "pcgnslib.h"
#include "ho_test_points.h"
#include "mpi.h"

#define CHECK_ERROR(fn_call, msg) \
    if ((fn_call) != CG_OK) { \
        printf("[rank %d] ERROR at %s:%d - %s\n", comm_rank, __FILE__, __LINE__, msg); \
        printf("[rank %d] CGNS Error: %s\n", comm_rank, cg_get_error()); \
        cgp_error_exit(); \
    }

static int comm_size, comm_rank;

#define NRANKS          4
#define EMPTY_RANK      3      /* owns no elements */
#define ELEMS_PER_RANK  3      /* for every other rank */
#define LAG_DEGREE      2      /* HEXA_8 Lagrange p=2: 27 DOFs */
#define CART_DEGREE     1
#define NSCALE          3      /* per-axis CharacteristicLength */
#define NVERT           8

static double lag_value(cgsize_t gdof)            { return 0.5 + (double)gdof; }
static double cart_value(cgsize_t gdof)           { return -1.0 - (double)gdof; }
static double charlen_value(cgsize_t gelem, int a) { return 1.0 + gelem * 0.25 + a * 0.0625; }

/* This rank's elements, 1-based inclusive; *ne = 0 on the empty rank. */
static void owned_range(int rank, cgsize_t *e0, cgsize_t *ne)
{
    if (rank == EMPTY_RANK) { *e0 = 1; *ne = 0; return; }
    *e0 = (cgsize_t)(rank < EMPTY_RANK ? rank : rank - 1) * ELEMS_PER_RANK + 1;
    *ne = ELEMS_PER_RANK;
}

/* Write one InterpolationPoints field for elements [e0, e0+ne-1] at ndofs per
 * element.  The file selection is in degrees of freedom: element e starts at
 * (e-1)*ndofs + 1. */
static void write_field(int fn, int B, int Z, int S, const char *name,
                        cgsize_t e0, cgsize_t ne, int ndofs,
                        double (*val)(cgsize_t))
{
    int F;
    cgsize_t rmin, rmax, i;
    double *buf = NULL;

    CHECK_ERROR(cgp_field_write(fn, B, Z, S, CGNS_ENUMV(RealDouble), name, &F),
                "field create");
    if (ne > 0) {
        rmin = (e0 - 1) * ndofs + 1;
        rmax = (e0 - 1 + ne) * ndofs;
        buf = (double *)malloc((size_t)(rmax - rmin + 1) * sizeof(double));
        for (i = 0; i < rmax - rmin + 1; i++) buf[i] = val(rmin + i);
        CHECK_ERROR(cgp_field_write_data(fn, B, Z, S, F, &rmin, &rmax, buf),
                    "field data");
        free(buf);
    }
    else {
        /* Collective: the empty rank still calls, with no selection. */
        CHECK_ERROR(cgp_field_write_data(fn, B, Z, S, F, NULL, NULL, NULL),
                    "field data (empty rank)");
    }
}

static int verify_field(int fn, int B, int Z, int S, cgsize_t total,
                        double (*val)(cgsize_t), const char *what)
{
    cgsize_t one = 1, i;
    int bad = 0;
    double *buf = (double *)malloc((size_t)total * sizeof(double));

    CHECK_ERROR(cgp_field_read_data(fn, B, Z, S, 1, &one, &total, buf), what);
    for (i = 0; i < total; i++) {
        if (buf[i] != val(i + 1)) {
            if (bad < 5)
                printf("[rank %d] %s: dof %ld got %.17g expected %.17g\n",
                       comm_rank, what, (long)(i + 1), buf[i], val(i + 1));
            bad++;
        }
    }
    free(buf);
    return bad;
}

int main(int argc, char *argv[])
{
    const char *filename = "test_ho_parallel_dofs.cgns";
    int fn, B, Z, sec, ci, fam, si, Slag, Scart, i, k, a;
    int nlag = 0, ncart = 0, nscale = 0, ndim;
    int local_bad = 0, total_bad = 0;
    cgsize_t sz[3], e0, ne, total_elems, numElements = 0, dimv[3];
    cgsize_t conn[8 * ELEMS_PER_RANK];
    double coord[NVERT], h[NSCALE * ELEMS_PER_RANK], *back;
    char aname[33];
    CGNS_ENUMT(DataType_t) dt;

    if (MPI_Init(&argc, &argv) != MPI_SUCCESS) {
        printf("MPI_Init failed\n");
        return 1;
    }
    MPI_Comm_size(MPI_COMM_WORLD, &comm_size);
    MPI_Comm_rank(MPI_COMM_WORLD, &comm_rank);
    if (comm_size != NRANKS) {
        if (comm_rank == 0)
            printf("ERROR: test_ho_parallel_dofs requires exactly %d MPI processes\n",
                   NRANKS);
        MPI_Finalize();
        return 1;
    }
    CHECK_ERROR(cgp_mpi_comm(MPI_COMM_WORLD), "cgp_mpi_comm");

    total_elems = (cgsize_t)(NRANKS - 1) * ELEMS_PER_RANK;
    owned_range(comm_rank, &e0, &ne);

    /* Degrees of freedom per element, from the library's own sizing calls. */
    CHECK_ERROR(cg_solution_lagrange_interpolation_size(CGNS_ENUMV(HEXA_8),
                    LAG_DEGREE, 0, &nlag), "Lagrange size");
    CHECK_ERROR(cg_solution_monomial_size(CGNS_ENUMV(HEXA_8), CART_DEGREE, 0,
                    &ncart), "monomial size");
    if (nlag != 27 || ncart <= 1) {
        printf("[rank %d] ERROR: unexpected N_DOFs lag=%d cart=%d\n",
               comm_rank, nlag, ncart);
        cgp_error_exit();
    }

    for (i = 0; i < NVERT; i++) coord[i] = (double)i;
    for (i = 0; i < 8 * ELEMS_PER_RANK; i++) conn[i] = (cgsize_t)(i % NVERT) + 1;
    for (k = 0; k < ne; k++)
        for (a = 0; a < NSCALE; a++)
            h[NSCALE * k + a] = charlen_value(e0 + k, a);

    /* ---------------------------------------------------------------- write */
    CHECK_ERROR(cgp_open(filename, CG_MODE_WRITE, &fn), "cgp_open");
    CHECK_ERROR(cg_base_write(fn, "Base", 3, 3, &B), "base");
    sz[0] = NVERT; sz[1] = total_elems; sz[2] = 0;
    CHECK_ERROR(cg_zone_write(fn, B, "Zone", sz, CGNS_ENUMV(Unstructured), &Z), "zone");
    CHECK_ERROR(cg_coord_write(fn, B, Z, CGNS_ENUMV(RealDouble), "CoordinateX", coord, &ci), "cx");
    CHECK_ERROR(cg_coord_write(fn, B, Z, CGNS_ENUMV(RealDouble), "CoordinateY", coord, &ci), "cy");
    CHECK_ERROR(cg_coord_write(fn, B, Z, CGNS_ENUMV(RealDouble), "CoordinateZ", coord, &ci), "cz");

    CHECK_ERROR(cgp_section_write(fn, B, Z, "Hexas", CGNS_ENUMV(HEXA_8),
                                  1, total_elems, 0, &sec), "section");
    if (ne > 0) {
        CHECK_ERROR(cgp_elements_write_data(fn, B, Z, sec, e0, e0 + ne - 1, conn),
                    "connectivity");
    }
    else {
        CHECK_ERROR(cgp_elements_write_data(fn, B, Z, sec, 1, 1, NULL),
                    "connectivity (empty rank)");
    }

    CHECK_ERROR(cg_family_write(fn, B, "HOFam", &fam), "family");
    CHECK_ERROR(cg_goto(fn, B, "Zone_t", Z, NULL), "goto zone");
    CHECK_ERROR(cg_famname_write("HOFam"), "famname");
    /* With its required LagrangeControlPoints (collective, like every node
     * creation). */
    CHECK_ERROR(cgt_sol_lagrange_write(fn, B, fam, "HexLag",
                    CGNS_ENUMV(HEXA_8), LAG_DEGREE, 0, &si), "Lagrange basis");
    CHECK_ERROR(cg_solution_interpolation_write(fn, B, fam, "HexCart",
                    CGNS_ENUMV(HEXA_8), CART_DEGREE, 0,
                    CGNS_ENUMV(CartesianMonomialsPascal), &si), "Cartesian basis");

    CHECK_ERROR(cg_sol_write(fn, B, Z, "FS_Lag", CGNS_ENUMV(InterpolationPoints), &Slag),
                "Lagrange solution");
    CHECK_ERROR(cg_sol_interpolation_degree_write(fn, B, Z, Slag, LAG_DEGREE, 0),
                "Lagrange degree");
    write_field(fn, B, Z, Slag, "Density", e0, ne, nlag, lag_value);

    CHECK_ERROR(cg_sol_write(fn, B, Z, "FS_Cart", CGNS_ENUMV(InterpolationPoints), &Scart),
                "Cartesian solution");
    CHECK_ERROR(cg_sol_interpolation_degree_write(fn, B, Z, Scart, CART_DEGREE, 0),
                "Cartesian degree");
    write_field(fn, B, Z, Scart, "Density", e0, ne, ncart, cart_value);

    /* Collective create with identical arguments on every rank, then the
     * ranged writes; the empty rank passes NULL. */
    CHECK_ERROR(cg_sol_characteristic_length_create(fn, B, Z, Scart, NSCALE,
                    total_elems), "CharacteristicLength create");
    if (ne > 0) {
        CHECK_ERROR(cgp_sol_characteristic_length_write_data(fn, B, Z, Scart,
                        NSCALE, e0, e0 + ne - 1, h), "CharacteristicLength data");
    }
    else {
        CHECK_ERROR(cgp_sol_characteristic_length_write_data(fn, B, Z, Scart,
                        NSCALE, 0, 0, NULL), "CharacteristicLength data (empty rank)");
    }

    CHECK_ERROR(cgp_close(fn), "cgp_close");

    /* ----------------------------------------------------------------- read */
    CHECK_ERROR(cgp_open(filename, CG_MODE_READ, &fn), "reopen");

    /* The on-disk length is the library's N_DOFs sum, not the element count. */
    CHECK_ERROR(cg_goto(fn, B, "Zone_t", Z, "FlowSolution_t", Slag, NULL), "goto FS_Lag");
    CHECK_ERROR(cg_array_info(1, aname, &dt, &ndim, dimv), "array info");
    if (ndim != 1 || dimv[0] != total_elems * nlag) {
        printf("[rank %d] ERROR: FS_Lag length %ld, expected %ld\n", comm_rank,
               (long)dimv[0], (long)(total_elems * nlag));
        local_bad++;
    }

    local_bad += verify_field(fn, B, Z, Slag, total_elems * nlag, lag_value,
                              "FS_Lag/Density");
    local_bad += verify_field(fn, B, Z, Scart, total_elems * ncart, cart_value,
                              "FS_Cart/Density");

    back = (double *)malloc((size_t)(NSCALE * total_elems) * sizeof(double));
    CHECK_ERROR(cg_sol_characteristic_length_read(fn, B, Z, Scart, &nscale,
                    &numElements, back), "CharacteristicLength read");
    if (nscale != NSCALE || numElements != total_elems) {
        printf("[rank %d] ERROR: CharacteristicLength nscale=%d numElements=%ld\n",
               comm_rank, nscale, (long)numElements);
        local_bad++;
    }
    else {
        for (k = 0; k < total_elems; k++)
            for (a = 0; a < NSCALE; a++)
                if (back[NSCALE * k + a] != charlen_value(k + 1, a)) {
                    if (local_bad < 5)
                        printf("[rank %d] CharacteristicLength elem %d axis %d: "
                               "got %.17g expected %.17g\n", comm_rank, k + 1, a,
                               back[NSCALE * k + a], charlen_value(k + 1, a));
                    local_bad++;
                }
    }
    free(back);
    CHECK_ERROR(cgp_close(fn), "close read");

    MPI_Allreduce(&local_bad, &total_bad, 1, MPI_INT, MPI_SUM, MPI_COMM_WORLD);
    if (comm_rank == 0) {
        if (total_bad == 0)
            printf("test_ho_parallel_dofs PASSED (N_DOFs %d and %d, rank %d empty)\n",
                   nlag, ncart, EMPTY_RANK);
        else
            printf("test_ho_parallel_dofs FAILED: %d mismatch(es)\n", total_bad);
    }
    MPI_Finalize();
    return total_bad == 0 ? 0 : 1;
}
