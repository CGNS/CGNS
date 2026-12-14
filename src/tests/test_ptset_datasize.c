/*
 * Point-set sizing: whatever the library lets an application write, it must
 * read back, sized as SIDS DataSize() defines it.  With a PointList or
 * PointRange present that is ListLength(), whatever the GridLocation, and a
 * PointRange's Begin and End are opposing corners in either order.
 *
 * Also checks that arrays of any other size are rejected, including the
 * size libraries before 5.0 gave a range with End before Begin, and that
 * data with no definable size is rejected.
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

static const char *fname = "test_ptset_datasize.cgns";
static char where[200];        /* current case, for failure messages */
static int nwarnings;
static char last_warning[400];

static void fail(int line, const char *what)
{
    fprintf(stderr, "test_ptset_datasize.c:%d [%s] %s failed: %s\n",
            line, where, what, cg_get_error());
    exit(1);
}

#define CHECK(call) do { if ((call) != CG_OK) fail(__LINE__, #call); } while (0)
#define EXPECT(cond) do { if (!(cond)) fail(__LINE__, #cond); } while (0)

static void expect_open_error(int mode, const char *message);

static void capture_warnings(int is_error, char *msg)
{
    if (is_error == 0) {
        nwarnings++;
        strncpy(last_warning, msg, sizeof(last_warning) - 1);
    }
}

/* ---------------------------------------------------------------------- */
/* zones */

enum { U2, U3, S3 };    /* unstructured 2-D, unstructured 3-D, structured 3-D */

/* One cell with its edges (and faces) as their own sections, so point sets
   at EdgeCenter and FaceCenter refer to real elements:
     U2: QUAD_4 cell 1, BAR_2 edges 2-5
     U3: HEXA_8 cell 1, QUAD_4 faces 2-7, BAR_2 edges 8-19
     S3: 3x3x3 vertices */
static void write_zone(int fn, int kind, int *B, int *Z)
{
    static const cgsize_t quad[4] = {1, 2, 3, 4};
    static const cgsize_t square_edges[8] = {1,2, 2,3, 3,4, 4,1};
    static const cgsize_t hexa[8] = {1, 2, 3, 4, 5, 6, 7, 8};
    static const cgsize_t hexa_faces[24] = {
        1,4,3,2, 1,2,6,5, 2,3,7,6, 3,4,8,7, 1,5,8,4, 5,6,7,8};
    static const cgsize_t hexa_edges[24] = {
        1,2, 2,3, 3,4, 4,1, 5,6, 6,7, 7,8, 8,5, 1,5, 2,6, 3,7, 4,8};
    cgsize_t size[9];
    int S;

    if (kind == U2) {
        size[0] = 4; size[1] = 1; size[2] = 0;
        CHECK(cg_base_write(fn, "Base", 2, 2, B));
        CHECK(cg_zone_write(fn, *B, "Zone", size, CGNS_ENUMV(Unstructured), Z));
        CHECK(cg_section_write(fn, *B, *Z, "Cell", CGNS_ENUMV(QUAD_4), 1, 1, 0, quad, &S));
        CHECK(cg_section_write(fn, *B, *Z, "Edges", CGNS_ENUMV(BAR_2), 2, 5, 0, square_edges, &S));
    }
    else if (kind == U3) {
        size[0] = 8; size[1] = 1; size[2] = 0;
        CHECK(cg_base_write(fn, "Base", 3, 3, B));
        CHECK(cg_zone_write(fn, *B, "Zone", size, CGNS_ENUMV(Unstructured), Z));
        CHECK(cg_section_write(fn, *B, *Z, "Cell", CGNS_ENUMV(HEXA_8), 1, 1, 0, hexa, &S));
        CHECK(cg_section_write(fn, *B, *Z, "Faces", CGNS_ENUMV(QUAD_4), 2, 7, 0, hexa_faces, &S));
        CHECK(cg_section_write(fn, *B, *Z, "Edges", CGNS_ENUMV(BAR_2), 8, 19, 0, hexa_edges, &S));
    }
    else {
        size[0] = size[1] = size[2] = 3;
        size[3] = size[4] = size[5] = 2;
        size[6] = size[7] = size[8] = 0;
        CHECK(cg_base_write(fn, "Base", 3, 3, B));
        CHECK(cg_zone_write(fn, *B, "Zone", size, CGNS_ENUMV(Structured), Z));
    }
}

/* ---------------------------------------------------------------------- */
/* point-set solutions written through every API path */

typedef struct {
    const char *name;
    int zone;
    CGNS_ENUMT(GridLocation_t) location;
    CGNS_ENUMT(PointSetType_t) type;
    cgsize_t npnts;           /* number of points in pnts */
    cgsize_t pnts[6];
    cgsize_t count;           /* SIDS ListLength() */
} ptset_case;

static const ptset_case cases[] = {
    {"U2 EdgeCenter list",       U2, CGNS_ENUMV(EdgeCenter), CGNS_ENUMV(PointList),  2, {5, 3}, 2},
    {"U2 EdgeCenter range",      U2, CGNS_ENUMV(EdgeCenter), CGNS_ENUMV(PointRange), 2, {2, 4}, 3},
    {"U2 EdgeCenter reversed",   U2, CGNS_ENUMV(EdgeCenter), CGNS_ENUMV(PointRange), 2, {4, 2}, 3},
    {"U3 EdgeCenter list",       U3, CGNS_ENUMV(EdgeCenter), CGNS_ENUMV(PointList),  2, {12, 9}, 2},
    {"U3 EdgeCenter range",      U3, CGNS_ENUMV(EdgeCenter), CGNS_ENUMV(PointRange), 2, {8, 11}, 4},
    {"U3 EdgeCenter reversed",   U3, CGNS_ENUMV(EdgeCenter), CGNS_ENUMV(PointRange), 2, {11, 8}, 4},
    {"U3 FaceCenter list",       U3, CGNS_ENUMV(FaceCenter), CGNS_ENUMV(PointList),  2, {7, 2}, 2},
    {"U3 FaceCenter range",      U3, CGNS_ENUMV(FaceCenter), CGNS_ENUMV(PointRange), 2, {2, 5}, 4},
    {"U3 FaceCenter reversed",   U3, CGNS_ENUMV(FaceCenter), CGNS_ENUMV(PointRange), 2, {5, 2}, 4},
    {"U3 Vertex reversed",       U3, CGNS_ENUMV(Vertex),     CGNS_ENUMV(PointRange), 2, {6, 3}, 4},
    {"S3 EdgeCenter list",       S3, CGNS_ENUMV(EdgeCenter), CGNS_ENUMV(PointList),  2, {1,1,1, 2,2,1}, 2},
    {"S3 EdgeCenter range",      S3, CGNS_ENUMV(EdgeCenter), CGNS_ENUMV(PointRange), 2, {1,1,1, 2,2,1}, 4},
    {"S3 FaceCenter reversed",   S3, CGNS_ENUMV(FaceCenter), CGNS_ENUMV(PointRange), 2, {2,2,1, 1,1,1}, 4},
    {"S3 Vertex reversed",       S3, CGNS_ENUMV(Vertex),     CGNS_ENUMV(PointRange), 2, {3,3,1, 1,1,1}, 9},
    {"S3 Vertex half reversed",  S3, CGNS_ENUMV(Vertex),     CGNS_ENUMV(PointRange), 2, {3,1,1, 1,3,1}, 9},
};

/* A list reads back as written.  SIDS leaves the stored order of a range's
   corners unspecified, so a range is compared by what it covers. */
static int same_points(const ptset_case *c, const cgsize_t *pnts)
{
    int dim = c->zone == S3 ? 3 : 1, n;

    if (c->type == CGNS_ENUMV(PointList))
        return !memcmp(pnts, c->pnts, (size_t)(c->npnts * dim) * sizeof(cgsize_t));
    for (n = 0; n < dim; n++) {
        cgsize_t a = c->pnts[n], b = c->pnts[n + dim];
        cgsize_t x = pnts[n], y = pnts[n + dim];
        if ((a < b ? a : b) != (x < y ? x : y) ||
            (a < b ? b : a) != (x < y ? y : x)) return 0;
    }
    return 1;
}

static void check_sol(int fn, int B, int Z, int S, const ptset_case *c,
                      const double *values)
{
    char name[33];
    CGNS_ENUMT(GridLocation_t) location;
    CGNS_ENUMT(PointSetType_t) type;
    cgsize_t npnts, size[3], one = 1, pnts[6];
    double got[9];
    int rank;

    CHECK(cg_sol_info(fn, B, Z, S, name, &location));
    EXPECT(location == c->location);
    CHECK(cg_sol_size(fn, B, Z, S, &rank, size));
    EXPECT(rank == 1 && size[0] == c->count);
    CHECK(cg_sol_ptset_info(fn, B, Z, S, &type, &npnts));
    EXPECT(type == c->type && npnts == c->npnts);
    CHECK(cg_sol_ptset_read(fn, B, Z, S, pnts));
    EXPECT(same_points(c, pnts));
    CHECK(cg_field_read(fn, B, Z, S, "Q", CGNS_ENUMV(RealDouble), &one, size, got));
    EXPECT(!memcmp(got, values, (size_t)c->count * sizeof(double)));
}

static void ptset_round_trip(const ptset_case *c)
{
    static const double values[9] = {1, 2, 3, 4, 5, 6, 7, 8, 9};
    cgsize_t count = c->count, size[3];
    CGNS_ENUMT(GridLocation_t) location;
    CGNS_ENUMT(PointSetType_t) type;
    cgsize_t npnts, pnts[6];
    double got[9];
    int fn, B, Z, S, D, G, F, rank;
    char name[33];

    CHECK(cg_open(fname, CG_MODE_WRITE, &fn));
    write_zone(fn, c->zone, &B, &Z);

    CHECK(cg_sol_ptset_write(fn, B, Z, "Sol", c->location, c->type,
                             c->npnts, c->pnts, &S));
    CHECK(cg_field_write(fn, B, Z, S, CGNS_ENUMV(RealDouble), "Q", values, &F));

    CHECK(cg_discrete_ptset_write(fn, B, Z, "Disc", c->location, c->type,
                                  c->npnts, c->pnts, &D));
    CHECK(cg_goto(fn, B, "Zone_t", Z, "DiscreteData_t", D, "end"));
    CHECK(cg_array_write("Q", CGNS_ENUMV(RealDouble), 1, &count, values));

    /* the same solution through cg_goto: location and point set added to
       an existing node */
    CHECK(cg_sol_write(fn, B, Z, "GotoSol", CGNS_ENUMV(Vertex), &G));
    CHECK(cg_goto(fn, B, "Zone_t", Z, "FlowSolution_t", G, "end"));
    if (c->location != CGNS_ENUMV(Vertex))
        CHECK(cg_gridlocation_write(c->location));
    CHECK(cg_ptset_write(c->type, c->npnts, c->pnts));
    CHECK(cg_field_write(fn, B, Z, G, CGNS_ENUMV(RealDouble), "Q", values, &F));
    CHECK(cg_close(fn));

    CHECK(cg_open(fname, CG_MODE_READ, &fn));
    check_sol(fn, B, Z, S, c, values);
    check_sol(fn, B, Z, G, c, values);

    CHECK(cg_discrete_read(fn, B, Z, D, name));
    CHECK(cg_goto(fn, B, "Zone_t", Z, "DiscreteData_t", D, "end"));
    CHECK(cg_gridlocation_read(&location));
    EXPECT(location == c->location);
    CHECK(cg_discrete_size(fn, B, Z, D, &rank, size));
    EXPECT(rank == 1 && size[0] == c->count);
    CHECK(cg_discrete_ptset_info(fn, B, Z, D, &type, &npnts));
    EXPECT(type == c->type && npnts == c->npnts);
    CHECK(cg_discrete_ptset_read(fn, B, Z, D, pnts));
    EXPECT(same_points(c, pnts));
    CHECK(cg_goto(fn, B, "Zone_t", Z, "DiscreteData_t", D, "end"));
    CHECK(cg_array_read(1, got));
    EXPECT(!memcmp(got, values, (size_t)c->count * sizeof(double)));
    CHECK(cg_close(fn));
}

/* ---------------------------------------------------------------------- */
/* other writers that size a PointRange or take a GridLocation */

static void other_writers(void)
{
    /* 5x5x5 vertices; KMin face given End-first: 5*5 points */
    static const cgsize_t zsize[9] = {5,5,5, 4,4,4, 0,0,0};
    static const cgsize_t face[6] = {5,5,1, 1,1,1};
    static const cgsize_t holes[12] = {1,1,1, 2,2,2, 4,4,4, 2,2,2};
    static const cgsize_t particles[2] = {7, 3};
    cgsize_t n25 = 25, donor[75], dims[3] = {5, 5, 3}, npnts, ndonor, nnormal;
    cgsize_t pnts[12], got_donor[75], size;
    double values[75], normals[75], got[75];
    int fn, B, Z, Z2, BC, DS, A, I, H, R, P, S, F, ndataset, nsets, dim, i;
    int bclen, gclen;
    int normalindex[3] = {0, 0, 1};
    char name[33], donorname[33];
    CGNS_ENUMT(BCType_t) bctype;
    CGNS_ENUMT(PointSetType_t) type, donortype;
    CGNS_ENUMT(DataType_t) normaltype, donordata;
    CGNS_ENUMT(GridLocation_t) location;
    CGNS_ENUMT(GridConnectivityType_t) conntype;
    CGNS_ENUMT(ZoneType_t) donorzone;
    CGNS_ENUMT(ArbitraryGridMotionType_t) motion;

    for (i = 0; i < 75; i++) {
        values[i] = i;
        normals[i] = i % 3 == 2 ? -1.0 : 0.0;
        donor[i] = 1;
    }

    snprintf(where + strlen(where), sizeof(where) - strlen(where), " other writers");
    CHECK(cg_open(fname, CG_MODE_WRITE, &fn));
    CHECK(cg_base_write(fn, "Base", 3, 3, &B));
    CHECK(cg_zone_write(fn, B, "Zone", zsize, CGNS_ENUMV(Structured), &Z));
    CHECK(cg_zone_write(fn, B, "Zone2", zsize, CGNS_ENUMV(Structured), &Z2));

    /* BC with normals, Dirichlet and Neumann data, one value per face point */
    CHECK(cg_boco_write(fn, B, Z, "KMin", CGNS_ENUMV(BCWall),
                        CGNS_ENUMV(PointRange), 2, face, &BC));
    CHECK(cg_boco_normal_write(fn, B, Z, BC, normalindex, 1,
                               CGNS_ENUMV(RealDouble), normals));
    CHECK(cg_dataset_write(fn, B, Z, BC, "Data", CGNS_ENUMV(BCWall), &DS));
    CHECK(cg_bcdata_write(fn, B, Z, BC, DS, CGNS_ENUMV(Dirichlet)));
    CHECK(cg_goto(fn, B, "Zone_t", Z, "ZoneBC_t", 1, "BC_t", BC,
                  "BCDataSet_t", DS, "BCData_t", CGNS_ENUMV(Dirichlet), "end"));
    CHECK(cg_array_write("P", CGNS_ENUMV(RealDouble), 1, &n25, values));
    CHECK(cg_bcdata_write(fn, B, Z, BC, DS, CGNS_ENUMV(Neumann)));
    CHECK(cg_goto(fn, B, "Zone_t", Z, "ZoneBC_t", 1, "BC_t", BC,
                  "BCDataSet_t", DS, "BCData_t", CGNS_ENUMV(Neumann), "end"));
    CHECK(cg_array_write("Q", CGNS_ENUMV(RealDouble), 1, &n25, values));

    /* abutting interface: the donor count must match the range */
    CHECK(cg_conn_write(fn, B, Z, "Interface", CGNS_ENUMV(Vertex),
                        CGNS_ENUMV(Abutting1to1), CGNS_ENUMV(PointRange), 2,
                        face, "Zone2", CGNS_ENUMV(Structured),
                        CGNS_ENUMV(PointListDonor), CGNS_ENUMV(Integer), 25,
                        donor, &I));
    EXPECT(cg_conn_write(fn, B, Z, "Short", CGNS_ENUMV(Vertex),
                         CGNS_ENUMV(Abutting1to1), CGNS_ENUMV(PointRange), 2,
                         face, "Zone2", CGNS_ENUMV(Structured),
                         CGNS_ENUMV(PointListDonor), CGNS_ENUMV(Integer), 9,
                         donor, &i) == CG_ERROR);

    /* overset holes with ranges of different sizes */
    CHECK(cg_hole_write(fn, B, Z, "Holes", CGNS_ENUMV(Vertex),
                        CGNS_ENUMV(PointRange), 2, 4, holes, &H));

    /* subregion on the face: one value per face point */
    CHECK(cg_subreg_ptset_write(fn, B, Z, "Region", 2, CGNS_ENUMV(Vertex),
                                CGNS_ENUMV(PointRange), 2, face, &R));
    CHECK(cg_goto(fn, B, "Zone_t", Z, "ZoneSubRegion_t", R, "end"));
    CHECK(cg_array_write("P", CGNS_ENUMV(RealDouble), 1, &n25, values));

    /* particles 3 to 7, given End-first */
    CHECK(cg_particle_write(fn, B, "Particles", 10, &P));
    CHECK(cg_particle_sol_ptset_write(fn, B, P, "Sol", CGNS_ENUMV(PointRange),
                                      2, particles, &S));
    CHECK(cg_particle_field_write(fn, B, P, S, CGNS_ENUMV(RealDouble),
                                  "Radius", values, &F));

    /* ArbitraryGridMotion at FaceCenter: accepted on write, so readable */
    CHECK(cg_arbitrary_motion_write(fn, B, Z, "Motion",
                                    CGNS_ENUMV(DeformingGrid), &A));
    CHECK(cg_goto(fn, B, "Zone_t", Z, "ArbitraryGridMotion_t", A, "end"));
    CHECK(cg_gridlocation_write(CGNS_ENUMV(FaceCenter)));
    CHECK(cg_array_write("GridVelocityX", CGNS_ENUMV(RealDouble), 3, dims, values));
    CHECK(cg_close(fn));

    CHECK(cg_open(fname, CG_MODE_READ, &fn));
    CHECK(cg_boco_info(fn, B, Z, BC, name, &bctype, &type, &npnts,
                       normalindex, &nnormal, &normaltype, &ndataset));
    EXPECT(type == CGNS_ENUMV(PointRange) && npnts == 2);
    EXPECT(nnormal == 3 * 25 && ndataset == 1);
    CHECK(cg_boco_read(fn, B, Z, BC, pnts, got));
    EXPECT(!memcmp(got, normals, 75 * sizeof(double)));
    CHECK(cg_goto(fn, B, "Zone_t", Z, "ZoneBC_t", 1, "BC_t", BC,
                  "BCDataSet_t", DS, "BCData_t", CGNS_ENUMV(Neumann), "end"));
    CHECK(cg_array_read(1, got));
    EXPECT(!memcmp(got, values, 25 * sizeof(double)));

    CHECK(cg_conn_info(fn, B, Z, I, name, &location, &conntype, &type, &npnts,
                       donorname, &donorzone, &donortype, &donordata, &ndonor));
    EXPECT(type == CGNS_ENUMV(PointRange) && npnts == 2 && ndonor == 25);
    CHECK(cg_conn_read(fn, B, Z, I, pnts, CGNS_ENUMV(Integer), got_donor));
    EXPECT(!memcmp(got_donor, donor, 75 * sizeof(cgsize_t)));

    CHECK(cg_hole_info(fn, B, Z, H, name, &location, &type, &nsets, &npnts));
    EXPECT(type == CGNS_ENUMV(PointRange) && nsets == 2 && npnts == 4);
    CHECK(cg_hole_read(fn, B, Z, H, pnts));
    EXPECT(!memcmp(pnts, holes, sizeof(holes)));

    CHECK(cg_subreg_info(fn, B, Z, R, name, &dim, &location, &type, &npnts,
                         &bclen, &gclen));
    EXPECT(type == CGNS_ENUMV(PointRange) && npnts == 2);
    CHECK(cg_goto(fn, B, "Zone_t", Z, "ZoneSubRegion_t", R, "end"));
    CHECK(cg_array_read(1, got));
    EXPECT(!memcmp(got, values, 25 * sizeof(double)));

    CHECK(cg_particle_sol_size(fn, B, P, S, &size));
    EXPECT(size == 5);
    size = 5;
    npnts = 1;
    CHECK(cg_particle_field_read(fn, B, P, S, "Radius", CGNS_ENUMV(RealDouble),
                                 &npnts, &size, got));
    EXPECT(!memcmp(got, values, 5 * sizeof(double)));

    CHECK(cg_arbitrary_motion_read(fn, B, Z, A, name, &motion));
    CHECK(cg_goto(fn, B, "Zone_t", Z, "ArbitraryGridMotion_t", A, "end"));
    CHECK(cg_gridlocation_read(&location));
    EXPECT(location == CGNS_ENUMV(FaceCenter));
    CHECK(cg_close(fn));
}

/* ---------------------------------------------------------------------- */
/* arrays that do not match their point range */

/* Rewrite a node's data in place, as another writer could have stored it */
static void rewrite_node(const char *path, const char *type, int ndims,
                         const cgsize_t *dims, const void *data)
{
    int cgio;
    double root, id;

    if (cgio_open_file(fname, CGIO_MODE_MODIFY, CGIO_FILE_NONE, &cgio) ||
        cgio_get_root_id(cgio, &root) ||
        cgio_get_node_id(cgio, root, path, &id) ||
        cgio_set_dimensions(cgio, id, type, ndims, dims) ||
        cgio_write_all_data(cgio, id, data) ||
        cgio_close_file(cgio)) {
        char msg[CGIO_MAX_ERROR_LENGTH + 1];
        cgio_error_message(msg);
        fprintf(stderr, "[%s] rewriting %s: %s\n", where, path, msg);
        exit(1);
    }
}

static void resize_array(const char *path, cgsize_t n, const double *values)
{
    rewrite_node(path, "R8", 1, &n, values);
}

/* 5x5x5 vertices, with a point-set solution (field Q), point-set discrete
   data (array D) and a BC (normals, Dirichlet data P and Neumann data N),
   all on the KMin face given End-first in I and J.  SIDS size 5*5 = 25;
   libraries before 5.0 computed (1-5+1)*(1-5+1)*1 = 9. */
static void write_face_data(void)
{
    static const cgsize_t zsize[9] = {5,5,5, 4,4,4, 0,0,0};
    static const cgsize_t face[6] = {5,5,1, 1,1,1};
    int normalindex[3] = {0, 0, 1};
    cgsize_t n25 = 25;
    double values[75];
    int fn, B, Z, S, D, F, BC, DS, i;

    for (i = 0; i < 75; i++) values[i] = i;
    CHECK(cg_open(fname, CG_MODE_WRITE, &fn));
    CHECK(cg_base_write(fn, "Base", 3, 3, &B));
    CHECK(cg_zone_write(fn, B, "Zone", zsize, CGNS_ENUMV(Structured), &Z));
    CHECK(cg_sol_ptset_write(fn, B, Z, "Sol", CGNS_ENUMV(Vertex),
                             CGNS_ENUMV(PointRange), 2, face, &S));
    CHECK(cg_field_write(fn, B, Z, S, CGNS_ENUMV(RealDouble), "Q", values, &F));
    CHECK(cg_discrete_ptset_write(fn, B, Z, "Disc", CGNS_ENUMV(Vertex),
                                  CGNS_ENUMV(PointRange), 2, face, &D));
    CHECK(cg_goto(fn, B, "Zone_t", Z, "DiscreteData_t", D, "end"));
    CHECK(cg_array_write("D", CGNS_ENUMV(RealDouble), 1, &n25, values));
    CHECK(cg_boco_write(fn, B, Z, "KMin", CGNS_ENUMV(BCWall),
                        CGNS_ENUMV(PointRange), 2, face, &BC));
    CHECK(cg_boco_normal_write(fn, B, Z, BC, normalindex, 1,
                               CGNS_ENUMV(RealDouble), values));
    CHECK(cg_dataset_write(fn, B, Z, BC, "Data", CGNS_ENUMV(BCWall), &DS));
    CHECK(cg_bcdata_write(fn, B, Z, BC, DS, CGNS_ENUMV(Dirichlet)));
    CHECK(cg_goto(fn, B, "Zone_t", Z, "ZoneBC_t", 1, "BC_t", BC,
                  "BCDataSet_t", DS, "BCData_t", CGNS_ENUMV(Dirichlet), "end"));
    CHECK(cg_array_write("P", CGNS_ENUMV(RealDouble), 1, &n25, values));
    CHECK(cg_bcdata_write(fn, B, Z, BC, DS, CGNS_ENUMV(Neumann)));
    CHECK(cg_goto(fn, B, "Zone_t", Z, "ZoneBC_t", 1, "BC_t", BC,
                  "BCDataSet_t", DS, "BCData_t", CGNS_ENUMV(Neumann), "end"));
    CHECK(cg_array_write("N", CGNS_ENUMV(RealDouble), 1, &n25, values));
    CHECK(cg_close(fn));
}

/* Every kind of array sized against a point range is rejected when it holds
   the size libraries before 5.0 gave the reversed range (9), in both read
   and modify mode, and when it holds any other wrong size (7). */
static void wrong_sizes(void)
{
    static const struct {
        const char *path, *owner, *array;
    } arrays[] = {
        {"/Base/Zone/Sol/Q",                             "Sol",  "Q"},
        {"/Base/Zone/Disc/D",                            "Disc", "D"},
        {"/Base/Zone/ZoneBC/KMin/Data/DirichletData/P",  "KMin", "P"},
        {"/Base/Zone/ZoneBC/KMin/Data/NeumannData/N",    "KMin", "N"},
    };
    static const cgsize_t sizes[2] = {9, 7};
    static const double values[75] = {0};
    char base[sizeof(where)], message[200];
    cgsize_t normal_dims[2] = {3, 0};
    size_t i, k;

    strcpy(base, where);
    for (k = 0; k < 2; k++) {
        for (i = 0; i < sizeof(arrays) / sizeof(arrays[0]); i++) {
            snprintf(where, sizeof(where), "%.100s %s at size %d", base,
                     arrays[i].path, (int)sizes[k]);
            snprintf(message, sizeof(message), "%s: array '%s' holds %d "
                     "values but its PointRange covers 25", arrays[i].owner,
                     arrays[i].array, (int)sizes[k]);
            write_face_data();
            resize_array(arrays[i].path, sizes[k], values);
            expect_open_error(CG_MODE_READ, message);
            write_face_data();
            resize_array(arrays[i].path, sizes[k], values);
            expect_open_error(CG_MODE_MODIFY, message);
        }
        snprintf(where, sizeof(where), "%.100s normals at size %d", base,
                 (int)sizes[k]);
        snprintf(message, sizeof(message), "KMin: array 'InwardNormalList' "
                 "holds %d values but its PointRange covers 25", (int)sizes[k]);
        normal_dims[1] = sizes[k];
        write_face_data();
        rewrite_node("/Base/Zone/ZoneBC/KMin/InwardNormalList", "R8", 2,
                     normal_dims, values);
        expect_open_error(CG_MODE_READ, message);
    }
}

/* a range with more points than a cgsize_t holds has no size */
static void huge_range(void)
{
    static const cgsize_t dims[2] = {3, 2};
    static const cgsize_t zsize[9] = {5,5,5, 4,4,4, 0,0,0};
    static const int range[6] = {1, 1, 1, 2147483647, 2147483647, 2147483647};
    static const cgsize_t big[6] = {1, 1, 1, CG_SIZE_MAX, CG_SIZE_MAX, 2};
    static const cgsize_t negative[6] = {-CG_SIZE_MAX, 1, 1, CG_SIZE_MAX, 1, 1};
    static const cgsize_t widest[6] = {2, 1, 1, CG_SIZE_MAX, 1, 1};
    int fn, B, Z, n, i;

    snprintf(where + strlen(where), sizeof(where) - strlen(where), " huge range");
    write_face_data();
    rewrite_node("/Base/Zone/ZoneBC/KMin/PointRange", "I4", 2, dims, range);
    expect_open_error(CG_MODE_READ, "point range size exceeds the largest cgsize_t");

    /* the writers refuse such a range and create nothing */
    CHECK(cg_open(fname, CG_MODE_WRITE, &fn));
    CHECK(cg_base_write(fn, "Base", 3, 3, &B));
    CHECK(cg_zone_write(fn, B, "Zone", zsize, CGNS_ENUMV(Structured), &Z));
    EXPECT(cg_boco_write(fn, B, Z, "BC", CGNS_ENUMV(BCWall),
                         CGNS_ENUMV(PointRange), 2, big, &i) == CG_ERROR);
    EXPECT(cg_boco_write(fn, B, Z, "BC", CGNS_ENUMV(BCWall),
                         CGNS_ENUMV(PointRange), 2, negative, &i) == CG_ERROR);
    EXPECT(cg_sol_ptset_write(fn, B, Z, "Sol", CGNS_ENUMV(Vertex),
                              CGNS_ENUMV(PointRange), 2, big, &i) == CG_ERROR);
    EXPECT(cg_discrete_ptset_write(fn, B, Z, "Disc", CGNS_ENUMV(Vertex),
                                   CGNS_ENUMV(PointRange), 2, big, &i) == CG_ERROR);
    EXPECT(cg_subreg_ptset_write(fn, B, Z, "Region", 2, CGNS_ENUMV(Vertex),
                                 CGNS_ENUMV(PointRange), 2, big, &i) == CG_ERROR);
    EXPECT(cg_hole_write(fn, B, Z, "Hole", CGNS_ENUMV(Vertex),
                         CGNS_ENUMV(PointRange), 1, 2, big, &i) == CG_ERROR);
    /* the largest range that does fit */
    CHECK(cg_boco_write(fn, B, Z, "BC", CGNS_ENUMV(BCWall),
                        CGNS_ENUMV(PointRange), 2, widest, &i));
    CHECK(cg_close(fn));

    CHECK(cg_open(fname, CG_MODE_READ, &fn));
    CHECK(cg_nbocos(fn, B, Z, &n));
    EXPECT(n == 1);
    CHECK(cg_nsols(fn, B, Z, &n));
    EXPECT(n == 0);
    CHECK(cg_ndiscrete(fn, B, Z, &n));
    EXPECT(n == 0);
    CHECK(cg_nsubregs(fn, B, Z, &n));
    EXPECT(n == 0);
    CHECK(cg_nholes(fn, B, Z, &n));
    EXPECT(n == 0);
    CHECK(cg_close(fn));
}

/* ---------------------------------------------------------------------- */
/* data with no definable size is still rejected, with a usable message */

static void expect_open_error(int mode, const char *message)
{
    int fn = -1, ier;

    nwarnings = 0;
    CHECK(cg_configure(CG_CONFIG_ERROR, (void *)capture_warnings));
    ier = cg_open(fname, mode, &fn);
    CHECK(cg_configure(CG_CONFIG_ERROR, NULL));
    if (ier == CG_OK) {
        cg_close(fn);
        fail(__LINE__, "cg_open rejecting the file");
    }
    if (strstr(cg_get_error(), message) == NULL)
        fail(__LINE__, message);
    EXPECT(nwarnings == 0);
    /* a failed cg_open must release the file: the caller has nothing to
       close, and Windows cannot remove an open file */
    if (cg_close(fn) == CG_OK)
        fail(__LINE__, "cg_open releasing the file it failed to open");
    if (remove(fname))
        fail(__LINE__, "removing the file after a failed cg_open");
}

static void rejections(void)
{
    static const cgsize_t list[2] = {9, 12};
    static const double values[3] = {1, 2, 3};
    char base[sizeof(where)];
    int fn, B, Z, S, D, F;

    strcpy(base, where);

    /* EdgeCenter without a point set: SIDS gives it no size */
    snprintf(where, sizeof(where), "%.100s no point set (FlowSolution_t)", base);
    CHECK(cg_open(fname, CG_MODE_WRITE, &fn));
    write_zone(fn, U3, &B, &Z);
    CHECK(cg_sol_write(fn, B, Z, "Sol", CGNS_ENUMV(Vertex), &S));
    CHECK(cg_goto(fn, B, "Zone_t", Z, "FlowSolution_t", S, "end"));
    CHECK(cg_gridlocation_write(CGNS_ENUMV(EdgeCenter)));
    CHECK(cg_close(fn));
    expect_open_error(CG_MODE_READ, "FlowSolution_t 'Sol': GridLocation "
                      "EdgeCenter at CellDimension 3 needs a PointList or "
                      "PointRange");

    snprintf(where, sizeof(where), "%.100s no point set (DiscreteData_t)", base);
    CHECK(cg_open(fname, CG_MODE_WRITE, &fn));
    write_zone(fn, U3, &B, &Z);
    CHECK(cg_discrete_write(fn, B, Z, "Disc", &D));
    CHECK(cg_goto(fn, B, "Zone_t", Z, "DiscreteData_t", D, "end"));
    CHECK(cg_gridlocation_write(CGNS_ENUMV(FaceCenter)));
    CHECK(cg_close(fn));
    expect_open_error(CG_MODE_READ, "DiscreteData_t 'Disc': GridLocation "
                      "FaceCenter at CellDimension 3 needs a PointList or "
                      "PointRange");

    /* a field that does not match its point set */
    snprintf(where, sizeof(where), "%.100s wrong field length", base);
    CHECK(cg_open(fname, CG_MODE_WRITE, &fn));
    write_zone(fn, U3, &B, &Z);
    CHECK(cg_sol_ptset_write(fn, B, Z, "Sol", CGNS_ENUMV(EdgeCenter),
                             CGNS_ENUMV(PointList), 2, list, &S));
    CHECK(cg_field_write(fn, B, Z, S, CGNS_ENUMV(RealDouble), "Q", values, &F));
    CHECK(cg_close(fn));
    resize_array("/Base/Zone/Sol/Q", 3, values);
    expect_open_error(CG_MODE_READ, "Sol: array 'Q' holds 3 values but its "
                      "PointList covers 2");

    /* the same location on a structured zone */
    snprintf(where, sizeof(where), "%.100s no point set (structured)", base);
    CHECK(cg_open(fname, CG_MODE_WRITE, &fn));
    write_zone(fn, S3, &B, &Z);
    CHECK(cg_sol_write(fn, B, Z, "Sol", CGNS_ENUMV(Vertex), &S));
    CHECK(cg_goto(fn, B, "Zone_t", Z, "FlowSolution_t", S, "end"));
    CHECK(cg_gridlocation_write(CGNS_ENUMV(EdgeCenter)));
    CHECK(cg_close(fn));
    expect_open_error(CG_MODE_READ, "FlowSolution_t 'Sol': GridLocation "
                      "EdgeCenter at CellDimension 3 needs a PointList or "
                      "PointRange");
}

/* ---------------------------------------------------------------------- */

static void run(int file_type, const char *backend)
{
    size_t i;

    CHECK(cg_set_file_type(file_type));
    for (i = 0; i < sizeof(cases) / sizeof(cases[0]); i++) {
        snprintf(where, sizeof(where), "%s, %s", backend, cases[i].name);
        ptset_round_trip(&cases[i]);
    }
    snprintf(where, sizeof(where), "%s,", backend);
    other_writers();
    snprintf(where, sizeof(where), "%s,", backend);
    wrong_sizes();
    snprintf(where, sizeof(where), "%s,", backend);
    huge_range();
    snprintf(where, sizeof(where), "%s,", backend);
    rejections();
}

int main(void)
{
    run(CG_FILE_ADF, "ADF");
#if CG_BUILD_HDF5
    run(CG_FILE_HDF5, "HDF5");
#endif
    remove(fname);
    puts("test_ptset_datasize: all point-set sizing checks passed");
    return 0;
}
