/*
 * Writes the files that the cgnscheck point-set tests check (see
 * cgnscheck_ptset.cmake):
 *
 *   test_ptset_cgnscheck ascending <file> [adf|hdf5]
 *       every PointRange Begin-first
 *   test_ptset_cgnscheck reversed <file> [adf|hdf5]
 *       every PointRange End-first
 *   test_ptset_cgnscheck oldsize <file> [adf|hdf5]
 *       as reversed, with two arrays cut to the size libraries before 5.0
 *       gave such a range
 */
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include "cgnslib.h"
#include "cgns_io.h"

#ifndef CGNS_ENUMT
# define CGNS_ENUMT(e) e
# define CGNS_ENUMV(e) e
#endif

#define CHECK(call) do { if ((call) != CG_OK) { \
    fprintf(stderr, "test_ptset_cgnscheck.c:%d %s failed: %s\n", __LINE__, \
            #call, cg_get_error()); exit(1); } } while (0)

#define N 5                     /* vertices in each direction */

static void write_coordinates(int fn, int B, int Z, double z0)
{
    static const char *names[3] = {"CoordinateX", "CoordinateY", "CoordinateZ"};
    double xyz[3][N*N*N];
    int i, j, k, n = 0, C;

    for (k = 0; k < N; k++)
        for (j = 0; j < N; j++)
            for (i = 0; i < N; i++, n++) {
                xyz[0][n] = i;
                xyz[1][n] = j;
                xyz[2][n] = z0 + k;
            }
    for (n = 0; n < 3; n++)
        CHECK(cg_coord_write(fn, B, Z, CGNS_ENUMV(RealDouble), names[n],
                             xyz[n], &C));
}

/* the corners of a range, Begin-first or End-first */
static void corners(int reversed, int dim, const cgsize_t *begin,
                    const cgsize_t *end, cgsize_t *range)
{
    int n;

    for (n = 0; n < dim; n++) {
        range[n] = reversed ? end[n] : begin[n];
        range[n + dim] = reversed ? begin[n] : end[n];
    }
}

static void write_file(const char *fname, int reversed)
{
    static const cgsize_t zsize[9] = {N,N,N, N-1,N-1,N-1, 0,0,0};
    static const cgsize_t lo[3] = {1, 1, 1}, hi[3] = {N, N, 1};
    static const cgsize_t hole_lo[2][3] = {{2,2,2}, {3,3,3}};
    static const cgsize_t hole_hi[2][3] = {{2,2,3}, {4,4,4}};
    static const cgsize_t first = 3, last = 7;
    cgsize_t face[6], holes[12], particles[2], donor[3*N*N], n25 = N*N;
    double values[3*N*N], normals[3*N*N];
    int normalindex[3] = {0, 0, -1};
    int fn, B, Z, Z2, S, D, F, BC, DS, I, H, R, P, C, i, j, n = 0;

    for (i = 0; i < 3*N*N; i++) {
        values[i] = i;
        normals[i] = i % 3 == 2 ? -1.0 : 0.0;
    }
    /* the KMax face of the donor zone, point for point */
    for (j = 1; j <= N; j++)
        for (i = 1; i <= N; i++) {
            donor[n++] = i;
            donor[n++] = j;
            donor[n++] = N;
        }
    corners(reversed, 3, lo, hi, face);
    corners(0, 3, hole_lo[0], hole_hi[0], holes);
    corners(reversed, 3, hole_lo[1], hole_hi[1], holes + 6);
    corners(reversed, 1, &first, &last, particles);

    CHECK(cg_open(fname, CG_MODE_WRITE, &fn));
    CHECK(cg_base_write(fn, "Base", 3, 3, &B));
    CHECK(cg_zone_write(fn, B, "Zone", zsize, CGNS_ENUMV(Structured), &Z));
    write_coordinates(fn, B, Z, 0.0);
    CHECK(cg_zone_write(fn, B, "Zone2", zsize, CGNS_ENUMV(Structured), &Z2));
    write_coordinates(fn, B, Z2, 1.0 - N);

    CHECK(cg_sol_ptset_write(fn, B, Z, "Sol", CGNS_ENUMV(Vertex),
                             CGNS_ENUMV(PointRange), 2, face, &S));
    CHECK(cg_field_write(fn, B, Z, S, CGNS_ENUMV(RealDouble), "Pressure",
                         values, &F));
    CHECK(cg_discrete_ptset_write(fn, B, Z, "Disc", CGNS_ENUMV(Vertex),
                                  CGNS_ENUMV(PointRange), 2, face, &D));
    CHECK(cg_goto(fn, B, "Zone_t", Z, "DiscreteData_t", D, "end"));
    CHECK(cg_array_write("Pressure", CGNS_ENUMV(RealDouble), 1, &n25, values));

    CHECK(cg_boco_write(fn, B, Z, "KMin", CGNS_ENUMV(BCWall),
                        CGNS_ENUMV(PointRange), 2, face, &BC));
    CHECK(cg_boco_normal_write(fn, B, Z, BC, normalindex, 1,
                               CGNS_ENUMV(RealDouble), normals));
    CHECK(cg_dataset_write(fn, B, Z, BC, "Data", CGNS_ENUMV(BCWall), &DS));
    CHECK(cg_bcdata_write(fn, B, Z, BC, DS, CGNS_ENUMV(Dirichlet)));
    CHECK(cg_goto(fn, B, "Zone_t", Z, "ZoneBC_t", 1, "BC_t", BC,
                  "BCDataSet_t", DS, "BCData_t", CGNS_ENUMV(Dirichlet), "end"));
    CHECK(cg_array_write("Pressure", CGNS_ENUMV(RealDouble), 1, &n25, values));

    CHECK(cg_conn_write(fn, B, Z, "Interface", CGNS_ENUMV(Vertex),
                        CGNS_ENUMV(Abutting1to1), CGNS_ENUMV(PointRange), 2,
                        face, "Zone2", CGNS_ENUMV(Structured),
                        CGNS_ENUMV(PointListDonor), CGNS_ENUMV(Integer), N*N,
                        donor, &I));
    CHECK(cg_hole_write(fn, B, Z, "Holes", CGNS_ENUMV(Vertex),
                        CGNS_ENUMV(PointRange), 2, 4, holes, &H));

    CHECK(cg_subreg_ptset_write(fn, B, Z, "Region", 2, CGNS_ENUMV(Vertex),
                                CGNS_ENUMV(PointRange), 2, face, &R));
    CHECK(cg_goto(fn, B, "Zone_t", Z, "ZoneSubRegion_t", R, "end"));
    CHECK(cg_array_write("Pressure", CGNS_ENUMV(RealDouble), 1, &n25, values));
    CHECK(cg_subreg_bcname_write(fn, B, Z, "BCRegion", 2, "KMin", &R));
    CHECK(cg_goto(fn, B, "Zone_t", Z, "ZoneSubRegion_t", R, "end"));
    CHECK(cg_array_write("Pressure", CGNS_ENUMV(RealDouble), 1, &n25, values));

    CHECK(cg_particle_write(fn, B, "Particles", 10, &P));
    CHECK(cg_particle_coord_write(fn, B, P, CGNS_ENUMV(RealDouble),
                                  "CoordinateX", values, &C));
    CHECK(cg_particle_coord_write(fn, B, P, CGNS_ENUMV(RealDouble),
                                  "CoordinateY", values, &C));
    CHECK(cg_particle_coord_write(fn, B, P, CGNS_ENUMV(RealDouble),
                                  "CoordinateZ", values, &C));
    CHECK(cg_particle_sol_ptset_write(fn, B, P, "Sol", CGNS_ENUMV(PointRange),
                                      2, particles, &S));
    CHECK(cg_particle_field_write(fn, B, P, S, CGNS_ENUMV(RealDouble),
                                  "Radius", values, &F));
    CHECK(cg_close(fn));
}

/* cut an array to n values, as a library before 5.0 would have stored it */
static void resize_array(const char *fname, const char *path, cgsize_t n)
{
    static const double values[N*N] = {0};
    int cgio;
    double root, id;

    if (cgio_open_file(fname, CGIO_MODE_MODIFY, CGIO_FILE_NONE, &cgio) ||
        cgio_get_root_id(cgio, &root) ||
        cgio_get_node_id(cgio, root, path, &id) ||
        cgio_set_dimensions(cgio, id, "R8", 1, &n) ||
        cgio_write_all_data(cgio, id, values) ||
        cgio_close_file(cgio)) {
        char msg[CGIO_MAX_ERROR_LENGTH + 1];
        cgio_error_message(msg);
        fprintf(stderr, "resizing %s: %s\n", path, msg);
        exit(1);
    }
}

int main(int argc, char **argv)
{
    if (argc < 3 || argc > 4) {
        fprintf(stderr, "usage: %s ascending|reversed|oldsize <file> "
                "[adf|hdf5]\n", argv[0]);
        return 1;
    }
    if (argc == 4)
        CHECK(cg_set_file_type(0 == strcmp(argv[3], "adf") ? CG_FILE_ADF :
                                                             CG_FILE_HDF5));
    if (0 == strcmp(argv[1], "ascending"))
        write_file(argv[2], 0);
    else if (0 == strcmp(argv[1], "reversed"))
        write_file(argv[2], 1);
    else if (0 == strcmp(argv[1], "oldsize")) {
        /* (1-5+1)*(1-5+1)*1 = 9 where SIDS gives 5*5 = 25 */
        write_file(argv[2], 1);
        resize_array(argv[2], "/Base/Zone/Sol/Pressure", 9);
        resize_array(argv[2],
                     "/Base/Zone/ZoneBC/KMin/Data/DirichletData/Pressure", 9);
    }
    else {
        fprintf(stderr, "unknown file kind %s\n", argv[1]);
        return 1;
    }
    return 0;
}
