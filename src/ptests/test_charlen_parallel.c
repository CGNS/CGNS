/*
 * test_charlen_parallel.c -- distributed write of CharacteristicLength.
 *
 * The normalisation factors of a Cartesian modal solution are per-element
 * data, of the same order as a solution field, and no rank of a partitioned
 * run holds the whole array that cg_sol_characteristic_length_write() demands.
 * cg_sol_characteristic_length_create() declares the full extent collectively;
 * cgp_sol_characteristic_length_write_data() then takes rmin/rmax over the
 * element axis so a rank writes only what it owns.
 *
 * The serial suite exercises the ranged writer from one process, which cannot
 * catch a collective-participation or global-offset error.
 *
 * Structure mirrors test_high_order_parallel.c:
 *   - node creation is collective, and every rank makes the range write;
 *   - every rank writes its own contiguous run of elements, together covering
 *     [1, N] with no gap and no overlap;
 *   - the verify phase is deliberately cross-rank -- each rank checks the slab
 *     its NEIGHBOUR wrote.  A rank re-reading its own slab would agree with
 *     itself even if write and read shared the same wrong offset, which is the
 *     error this test exists to catch.
 */

#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include "pcgnslib.h"
#include "mpi.h"

#define CHECK_ERROR(fn_call, msg) \
    if ((fn_call) != CG_OK) { \
        printf("[rank %d] ERROR at %s:%d - %s\n", comm_rank, __FILE__, __LINE__, msg); \
        printf("[rank %d] CGNS Error: %s\n", comm_rank, cg_get_error()); \
        cgp_error_exit(); \
    }

int comm_size, comm_rank;

#define ELEMS_PER_RANK 5
#define NSCALE         3      /* per-axis encoding: PhysDim factors per cell */
#define NVERT          8

/* Pure function of the GLOBAL element index and axis, so the verify phase can
 * evaluate it for a slab it did not write. */
static double charlen_value(cgsize_t gelem, int axis)
{
    return 1.0 + (double)gelem * 0.25 + (double)axis * 0.0625;
}

int main(int argc, char *argv[])
{
    int fn, B, Z, S, F, sec, ci, fam, si;
    int nscale = 0, i, k, axis;
    int local_bad = 0, total_bad = 0;
    cgsize_t sz[3], numElements = 0, total_elems;
    cgsize_t rmin, rmax, gelem;
    cgsize_t conn[8 * ELEMS_PER_RANK];
    double coord[NVERT], fld[ELEMS_PER_RANK];
    double h[NSCALE * ELEMS_PER_RANK];
    double *back = NULL;

    if (MPI_Init(&argc, &argv) != MPI_SUCCESS) {
        printf("MPI_Init failed\n");
        return 1;
    }
    MPI_Comm_size(MPI_COMM_WORLD, &comm_size);
    MPI_Comm_rank(MPI_COMM_WORLD, &comm_rank);

    if (comm_size != 4) {
        if (comm_rank == 0) {
            printf("ERROR: This test requires exactly 4 MPI processes\n");
            printf("Usage: mpiexec -n 4 ./test_charlen_parallel\n");
        }
        MPI_Finalize();
        return 1;
    }

    if (comm_rank == 0) {
        printf("\n========================================\n");
        printf("CharacteristicLength distributed write\n");
        printf("========================================\n");
        printf("Running with %d MPI processes\n", comm_size);
    }

    CHECK_ERROR(cgp_mpi_comm(MPI_COMM_WORLD), "Setting MPI communicator");

    total_elems = (cgsize_t)comm_size * ELEMS_PER_RANK;

    /* This rank's contiguous run, 1-based and inclusive. */
    rmin = (cgsize_t)comm_rank * ELEMS_PER_RANK + 1;
    rmax = rmin + ELEMS_PER_RANK - 1;

    for (i = 0; i < NVERT; i++)                coord[i] = (double)i;
    for (i = 0; i < 8 * ELEMS_PER_RANK; i++)   conn[i]  = (cgsize_t)(i % NVERT) + 1;
    for (i = 0; i < ELEMS_PER_RANK; i++)       fld[i]   = (double)(rmin + i);

    for (k = 0; k < ELEMS_PER_RANK; k++) {
        gelem = rmin + k;
        for (axis = 0; axis < NSCALE; axis++)
            h[NSCALE * k + axis] = charlen_value(gelem, axis);
    }

    /* ---------------------------------------------------------------- write */
    /* Everything that creates a node is collective with identical arguments,
     * per the CPEX-0045 parallel contract.  CartesianMonomialsPascal is what
     * makes CharacteristicLength meaningful, and it requires CellDim == PhysDim. */
    CHECK_ERROR(cgp_open("test_charlen_parallel.cgns", CG_MODE_WRITE, &fn), "cgp_open");
    CHECK_ERROR(cg_base_write(fn, "Base", 3, 3, &B), "base");

    sz[0] = NVERT; sz[1] = total_elems; sz[2] = 0;
    CHECK_ERROR(cg_zone_write(fn, B, "Zone", sz, CGNS_ENUMV(Unstructured), &Z), "zone");
    CHECK_ERROR(cg_coord_write(fn, B, Z, CGNS_ENUMV(RealDouble), "CoordinateX", coord, &ci), "cx");
    CHECK_ERROR(cg_coord_write(fn, B, Z, CGNS_ENUMV(RealDouble), "CoordinateY", coord, &ci), "cy");
    CHECK_ERROR(cg_coord_write(fn, B, Z, CGNS_ENUMV(RealDouble), "CoordinateZ", coord, &ci), "cz");

    CHECK_ERROR(cgp_section_write(fn, B, Z, "Hexas", CGNS_ENUMV(HEXA_8),
                                  1, total_elems, 0, &sec), "section");
    CHECK_ERROR(cgp_elements_write_data(fn, B, Z, sec, rmin, rmax, conn), "conn");

    CHECK_ERROR(cg_family_write(fn, B, "CartFam", &fam), "family");
    CHECK_ERROR(cg_goto(fn, B, "Zone_t", Z, NULL), "goto zone");
    CHECK_ERROR(cg_famname_write("CartFam"), "famname");
    CHECK_ERROR(cg_solution_interpolation_write(fn, B, fam, "Hex_P0",
                    CGNS_ENUMV(HEXA_8), 0, 0,
                    CGNS_ENUMV(CartesianMonomialsPascal), &si), "solution interpolation");

    CHECK_ERROR(cg_sol_write(fn, B, Z, "FS", CGNS_ENUMV(InterpolationPoints), &S), "sol");
    CHECK_ERROR(cg_sol_interpolation_degree_write(fn, B, Z, S, 0, 0), "degree");
    CHECK_ERROR(cgp_field_write(fn, B, Z, S, CGNS_ENUMV(RealDouble), "Density", &F), "field create");
    CHECK_ERROR(cgp_field_write_data(fn, B, Z, S, F, &rmin, &rmax, fld), "field data");

    /* The call under test: this rank writes only its own element range, while
     * numElements still declares the full extent so every rank agrees on the
     * array's shape. */
    if (comm_rank == 0)
        printf("Each rank writing %d of %ld elements via the ranged writer...\n",
               ELEMS_PER_RANK, (long)total_elems);

    /* Collective: every rank creates, with identical arguments, including a
     * rank that owns nothing.  This must precede any range write -- creating a
     * node is collective, so a create issued after another rank's write would
     * discard it. */
    CHECK_ERROR(cg_sol_characteristic_length_create(fn, B, Z, S, NSCALE,
                    total_elems), "characteristic length create");

    MPI_Barrier(MPI_COMM_WORLD);   /* DIAGNOSTIC: all creates before any write */

    /* Collective: each rank writes only the elements it owns, through the
     * MPI-IO path.  Here every rank owns elements, so the serial ranged writer
     * would also work; it cannot serve a rank that owns none, which is why
     * cgp_sol_characteristic_length_write_data() is the parallel call (see
     * its note, and test_ho_parallel_dofs for the empty-rank case). */
    CHECK_ERROR(cgp_sol_characteristic_length_write_data(fn, B, Z, S, NSCALE,
                    rmin, rmax, h), "characteristic length parallel write");

    /* Negative-path check: an invalid element range must be rejected, not
     * silently produce wrong data. cgp_sol_characteristic_length_write_data()
     * validates rmin/rmax before touching the collective I/O path, so every
     * rank can make this call independently and return -- unlike a
     * collective-ordering violation, it needs no cross-rank coordination and
     * so cannot deadlock the MPI-IO write below it. */
    {
        cgsize_t bad_min = rmax, bad_max = rmin;  /* swapped: rmin > rmax */
        int bad_ier = cgp_sol_characteristic_length_write_data(fn, B, Z, S,
                          NSCALE, bad_min, bad_max, h);
        if (bad_ier != CG_ERROR) {
            printf("[rank %d] ERROR: expected CG_ERROR for invalid range "
                   "[%ld,%ld], got %d\n", comm_rank, (long)bad_min,
                   (long)bad_max, bad_ier);
            local_bad++;
        }
    }

    /* ExpansionOrigin, the per-element origin of the Cartesian basis, has no
     * accessor of its own: it is declared collectively with cgp_array_write
     * in the container the create call made, then filled by each rank over
     * its own element range.  Shape [PhysDim, numElements], here NSCALE ==
     * PhysDim. */
    {
        cgsize_t odim[2], omin[2], omax[2];
        double org[NSCALE * ELEMS_PER_RANK];
        int A;

        odim[0] = NSCALE;  odim[1] = total_elems;
        omin[0] = 1;       omin[1] = rmin;
        omax[0] = NSCALE;  omax[1] = rmax;
        for (k = 0; k < NSCALE * ELEMS_PER_RANK; k++) org[k] = h[k] + 100.0;

        CHECK_ERROR(cg_goto(fn, B, "Zone_t", Z, "FlowSolution_t", S,
                            "UserDefinedData_t", 1, NULL), "goto container");
        CHECK_ERROR(cgp_array_write("ExpansionOrigin", CGNS_ENUMV(RealDouble),
                                    2, odim, &A), "ExpansionOrigin create");
        CHECK_ERROR(cgp_array_write_data(A, omin, omax, org),
                    "ExpansionOrigin parallel write");
    }

    CHECK_ERROR(cgp_close(fn), "cgp_close");

    /* ----------------------------------------------------------------- read */
    /* The reader takes the whole array; each rank then checks its NEIGHBOUR's
     * slab, so a shared wrong offset cannot pass. */
    CHECK_ERROR(cgp_open("test_charlen_parallel.cgns", CG_MODE_READ, &fn), "reopen");

    back = (double *) malloc((size_t)(NSCALE * total_elems) * sizeof(double));
    if (back == NULL) {
        printf("[rank %d] ERROR: malloc failed\n", comm_rank);
        cgp_error_exit();
    }

    CHECK_ERROR(cg_sol_characteristic_length_read(fn, B, Z, S, &nscale,
                                                  &numElements, back), "read back");

    if (nscale != NSCALE || numElements != total_elems) {
        printf("[rank %d] ERROR: got nscale=%d numElements=%ld, expected %d and %ld\n",
               comm_rank, nscale, (long)numElements, NSCALE, (long)total_elems);
        local_bad++;
    }
    else {
        int peer = (comm_rank + 1) % comm_size;
        cgsize_t pmin = (cgsize_t)peer * ELEMS_PER_RANK + 1;

        for (k = 0; k < ELEMS_PER_RANK; k++) {
            gelem = pmin + k;
            for (axis = 0; axis < NSCALE; axis++) {
                /* nscale is the fast axis, so element g starts at (g-1)*nscale */
                cgsize_t idx = (gelem - 1) * NSCALE + axis;
                double want = charlen_value(gelem, axis);
                if (back[idx] != want) {
                    if (local_bad < 10)
                        printf("[rank %d] MISMATCH peer elem %ld axis %d: "
                               "got %.17g, expected %.17g\n",
                               comm_rank, (long)gelem, axis, back[idx], want);
                    local_bad++;
                }
            }
        }
    }

    /* ExpansionOrigin: the file opened, so its shape was accepted; check the
     * neighbour's values the same way. */
    {
        int na, a, found = 0, nd;
        char name[33];
        CGNS_ENUMT(DataType_t) dt;
        cgsize_t dv[12];
        int peer = (comm_rank + 1) % comm_size;
        cgsize_t pmin = (cgsize_t)peer * ELEMS_PER_RANK + 1;

        CHECK_ERROR(cg_goto(fn, B, "Zone_t", Z, "FlowSolution_t", S,
                            "UserDefinedData_t", 1, NULL), "goto container (read)");
        CHECK_ERROR(cg_narrays(&na), "narrays");
        for (a = 1; a <= na; a++) {
            CHECK_ERROR(cg_array_info(a, name, &dt, &nd, dv), "array info");
            if (strcmp(name, "ExpansionOrigin")) continue;
            found = 1;
            if (nd != 2 || dv[0] != NSCALE || dv[1] != total_elems) {
                printf("[rank %d] ERROR: ExpansionOrigin has the wrong shape\n",
                       comm_rank);
                local_bad++;
                break;
            }
            CHECK_ERROR(cg_array_read(a, back), "ExpansionOrigin read");
            for (k = 0; k < ELEMS_PER_RANK; k++) {
                gelem = pmin + k;
                for (axis = 0; axis < NSCALE; axis++) {
                    cgsize_t idx = (gelem - 1) * NSCALE + axis;
                    if (back[idx] != charlen_value(gelem, axis) + 100.0)
                        local_bad++;
                }
            }
        }
        if (!found) {
            printf("[rank %d] ERROR: ExpansionOrigin not found\n", comm_rank);
            local_bad++;
        }
    }

    free(back);
    CHECK_ERROR(cgp_close(fn), "close read");

    MPI_Allreduce(&local_bad, &total_bad, 1, MPI_INT, MPI_SUM, MPI_COMM_WORLD);

    if (comm_rank == 0) {
        printf("\n========================================\n");
        if (total_bad == 0)
            printf("CharacteristicLength parallel test PASSED\n");
        else
            printf("FAILED: %d mismatch(es) across all ranks\n", total_bad);
        printf("========================================\n");
    }

    MPI_Finalize();
    return total_bad == 0 ? 0 : 1;
}
