/*
 * Regression tests for reading malformed or hostile CGNS files.
 *
 * Each case builds a small valid file, corrupts it in a specific way,
 * and checks that the library either reads it correctly or returns an
 * error without touching memory it should not. Memory errors are only
 * reported reliably under AddressSanitizer, so CI should run this test
 * in a sanitizer build.
 *
 * To add a case: write a function with the case_fn signature, then add
 * a row to the cases[] table in main(). Pass a case's index as the only
 * argument to run just that case, since AddressSanitizer stops at the
 * first error. Build files in code rather than
 * checking in crafted binaries, so each case documents what is wrong
 * with its file and runs against every storage format that applies.
 */

#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#ifdef _WIN32
#include <io.h>
#define unlink _unlink
#else
#include <unistd.h>
#endif

#include "cgnslib.h"
#include "cgns_io.h"

#if CG_BUILD_HDF5
#include "hdf5.h"
#endif

#define ZONETYPE_PATH "/Base/Zone/ZoneType"

/* A case returns 0 on pass and 1 on fail, and prints why it failed. */
typedef int (*case_fn)(const char *fname, int file_type);

#define FAIL(...) do { \
    fprintf(stderr, "  FAILED (%s:%d): ", __FILE__, __LINE__); \
    fprintf(stderr, __VA_ARGS__); \
    fprintf(stderr, "\n"); \
    return 1; \
} while (0)

/* ---------------------------------------------------------------------
 * Helpers
 * ------------------------------------------------------------------- */

/* A file holding one base and one 3-D structured zone, with a
   PointRange boundary condition "BCRange" and a PointList boundary
   condition "BCList" of two points. */
static int write_base_file(const char *fname, int file_type)
{
    int fn, B, Z, BC;
    cgsize_t size[9] = {3, 3, 3, 2, 2, 2, 0, 0, 0};
    cgsize_t range[6] = {1, 1, 1, 1, 3, 3};
    cgsize_t list[6] = {1, 1, 1, 1, 2, 1};

    if (cg_set_file_type(file_type) ||
        cg_open(fname, CG_MODE_WRITE, &fn) ||
        cg_base_write(fn, "Base", 3, 3, &B) ||
        cg_zone_write(fn, B, "Zone", size, CGNS_ENUMV(Structured), &Z) ||
        cg_boco_write(fn, B, Z, "BCRange", CGNS_ENUMV(BCWall),
                      CGNS_ENUMV(PointRange), 2, range, &BC) ||
        cg_boco_write(fn, B, Z, "BCList", CGNS_ENUMV(BCWall),
                      CGNS_ENUMV(PointList), 2, list, &BC) ||
        cg_close(fn)) {
        fprintf(stderr, "  cannot create %s: %s\n", fname, cg_get_error());
        return 1;
    }
    return 0;
}

/* Open fname with cgio and find the node at path. */
static int open_node(const char *fname, int mode, const char *path,
                     int *cgio, double *id)
{
    double root;

    if (cgio_open_file(fname, mode, CGIO_FILE_NONE, cgio))
        return 1;
    if (cgio_get_root_id(*cgio, &root) ||
        cgio_get_node_id(*cgio, root, path, id)) {
        cgio_close_file(*cgio);
        return 1;
    }
    return 0;
}

/* Replace the node at path with ndims dimensions dims holding data,
   stored in the library's native cgsize_t type so that reads go
   straight into the caller's buffer without conversion. */
static int rewrite_int_node(const char *fname, const char *path, int ndims,
                            const cgsize_t *dims, const cgsize_t *data)
{
    int cgio, ier;
    double id;

    if (open_node(fname, CGIO_MODE_MODIFY, path, &cgio, &id))
        return 1;
    ier = cgio_set_dimensions(cgio, id, CG_SIZE_DATATYPE, ndims, dims) ||
          cgio_write_all_data(cgio, id, data);
    cgio_close_file(cgio);
    return ier;
}

/* ---------------------------------------------------------------------
 * Point set shape does not match what readers assume (GHSA-xh6q)
 * ------------------------------------------------------------------- */

/* A PointRange stored as [3,1] holds one corner, not two. cg_open
   computed the patch size by reading the second corner, past the end
   of the buffer. It must be rejected. */
static int case_range_one_corner(const char *fname, int file_type)
{
    int fn;
    cgsize_t dims[2] = {3, 1};
    cgsize_t data[3] = {1, 1, 1};

    if (write_base_file(fname, file_type)) return 1;
    if (rewrite_int_node(fname, "/Base/Zone/ZoneBC/BCRange/PointRange",
                         2, dims, data))
        FAIL("cannot rewrite PointRange");

    if (cg_open(fname, CG_MODE_READ, &fn) == CG_OK) {
        cg_close(fn);
        FAIL("cg_open accepted a PointRange with one corner");
    }
    return 0;
}

/* A PointList stored as [4,2] in a zone with index dimension 3.
   cg_boco_info reports 2 points, so an application allocates 2*3
   values; cg_boco_read must not write the node's 8 values into it. */
static int case_list_wider_than_index_dim(const char *fname, int file_type)
{
    int fn, nb, BC, normalindex[3], ndataset, ier;
    char name[33];
    cgsize_t dims[2] = {4, 2};
    cgsize_t data[8] = {1, 1, 1, 1, 2, 1, 1, 1};
    cgsize_t npnts, normallistsize;
    cgsize_t *pnts;
    CGNS_ENUMT(BCType_t) bctype;
    CGNS_ENUMT(PointSetType_t) ptset_type;
    CGNS_ENUMT(DataType_t) normaldatatype;

    if (write_base_file(fname, file_type)) return 1;
    if (rewrite_int_node(fname, "/Base/Zone/ZoneBC/BCList/PointList",
                         2, dims, data))
        FAIL("cannot rewrite PointList");

    /* rejecting the file at open is also a pass */
    if (cg_open(fname, CG_MODE_READ, &fn) != CG_OK) return 0;

    if (cg_nbocos(fn, 1, 1, &nb)) {
        cg_close(fn);
        FAIL("cg_nbocos: %s", cg_get_error());
    }
    for (BC = 1; BC <= nb; BC++) {
        if (cg_boco_info(fn, 1, 1, BC, name, &bctype, &ptset_type, &npnts,
                         normalindex, &normallistsize, &normaldatatype,
                         &ndataset)) {
            cg_close(fn);
            FAIL("cg_boco_info: %s", cg_get_error());
        }
        if (strcmp(name, "BCList") == 0) break;
    }
    /* the documented size: npnts points of IndexDimension values */
    pnts = (cgsize_t *)malloc((size_t)(npnts * 3) * sizeof(cgsize_t));
    ier = cg_boco_read(fn, 1, 1, BC, pnts, NULL);
    free(pnts);
    cg_close(fn);
    if (ier == CG_OK)
        FAIL("cg_boco_read accepted a PointList wider than the zone");
    return 0;
}

/* ---------------------------------------------------------------------
 * Node stored with a data type the reader does not allocate for
 * ------------------------------------------------------------------- */

/* The Zone_t size array stored as U4 (unsigned), a valid storage type
   that cgi_read_node_data() had no allocation case for, so the data
   was read through an unset pointer. It must be rejected. */
static int case_zone_unsupported_type(const char *fname, int file_type)
{
    int cgio, fn, ier;
    double id;
    cgsize_t dims[2] = {3, 3};
    unsigned int data[9] = {3, 3, 3, 2, 2, 2, 0, 0, 0};

    if (write_base_file(fname, file_type)) return 1;
    if (open_node(fname, CGIO_MODE_MODIFY, "/Base/Zone", &cgio, &id))
        FAIL("cannot open Zone node");
    ier = cgio_set_dimensions(cgio, id, "U4", 2, dims) ||
          cgio_write_all_data(cgio, id, data);
    cgio_close_file(cgio);
    if (ier) FAIL("cannot rewrite Zone as U4");

    if (cg_open(fname, CG_MODE_READ, &fn) == CG_OK) {
        cg_close(fn);
        FAIL("cg_open accepted a U4 Zone_t node");
    }
    return 0;
}

/* ---------------------------------------------------------------------
 * Node dimension count larger than the caller's buffer
 *
 * cgi_read_string() passed a 2-element array to cgi_read_node(), which
 * copies as many dimensions as the file declares (up to 12), so a string
 * node with 3-12 dimensions overflowed the stack.
 * ------------------------------------------------------------------- */

/* ZoneType stored as "Structured" with 12 dimensions {10,1,...,1}. That
   rank is legal, so the file must open and the zone type must be read. */
static int case_string_max_rank(const char *fname, int file_type)
{
    int cgio, fn, n;
    double id;
    cgsize_t dims[CGIO_MAX_DIMENSIONS];
    CGNS_ENUMT(ZoneType_t) type;

    if (write_base_file(fname, file_type)) return 1;

    dims[0] = 10;
    for (n = 1; n < CGIO_MAX_DIMENSIONS; n++) dims[n] = 1;
    if (open_node(fname, CGIO_MODE_MODIFY, ZONETYPE_PATH, &cgio, &id))
        FAIL("cannot open ZoneType node");
    if (cgio_set_dimensions(cgio, id, "C1", CGIO_MAX_DIMENSIONS, dims) ||
        cgio_write_all_data(cgio, id, "Structured")) {
        cgio_close_file(cgio);
        FAIL("cannot rewrite ZoneType with %d dimensions",
             CGIO_MAX_DIMENSIONS);
    }
    cgio_close_file(cgio);

    if (cg_open(fname, CG_MODE_READ, &fn) != CG_OK)
        FAIL("cg_open: %s", cg_get_error());
    if (cg_zone_type(fn, 1, 1, &type) != CG_OK ||
        type != CGNS_ENUMV(Structured)) {
        cg_close(fn);
        FAIL("zone type not read back as Structured");
    }
    cg_close(fn);
    return 0;
}

#if CG_BUILD_HDF5
/* ZoneType's dataset replaced with a 13-dimension one. HDF5 allows up
   to 32 dimensions and cgio cannot write this itself, so it is built
   with the HDF5 API. It must be rejected: ADFH copied every extent into
   a 12-element array before this was fixed. */
static int case_rank_over_max(const char *fname, int file_type)
{
    int cgio, fn, n, ndims = -1;
    double id;
    hid_t fid, sid, did;
    hsize_t h5dims[CGIO_MAX_DIMENSIONS + 1];
    /* one spare slot, so a regression also shows as a wrong return
       value and not only as stack corruption */
    cgsize_t dims[CGIO_MAX_DIMENSIONS + 1];

    if (write_base_file(fname, file_type)) return 1;

    for (n = 0; n < CGIO_MAX_DIMENSIONS + 1; n++) h5dims[n] = 1;
    if ((fid = H5Fopen(fname, H5F_ACC_RDWR, H5P_DEFAULT)) < 0)
        FAIL("H5Fopen");
    if (H5Ldelete(fid, ZONETYPE_PATH "/ data", H5P_DEFAULT) < 0) {
        H5Fclose(fid);
        FAIL("cannot delete ZoneType data");
    }
    sid = H5Screate_simple(CGIO_MAX_DIMENSIONS + 1, h5dims, NULL);
    did = H5Dcreate2(fid, ZONETYPE_PATH "/ data", H5T_NATIVE_CHAR, sid,
                     H5P_DEFAULT, H5P_DEFAULT, H5P_DEFAULT);
    H5Sclose(sid);
    if (did < 0) {
        H5Fclose(fid);
        FAIL("cannot create 13-dimension dataset");
    }
    H5Dclose(did);
    H5Fclose(fid);

    if (open_node(fname, CGIO_MODE_READ, ZONETYPE_PATH, &cgio, &id))
        FAIL("cannot open ZoneType node");
    n = cgio_get_dimensions(cgio, id, &ndims, dims);
    cgio_close_file(cgio);
    if (n == CGIO_ERR_NONE)
        FAIL("cgio_get_dimensions accepted %d dimensions", ndims);

    if (cg_open(fname, CG_MODE_READ, &fn) == CG_OK) {
        cg_close(fn);
        FAIL("cg_open accepted a 13-dimension ZoneType");
    }
    return 0;
}
#endif

/* ---------------------------------------------------------------------
 * Driver
 * ------------------------------------------------------------------- */

#define FORMAT_ADF  0x1
#define FORMAT_HDF5 0x2
#define FORMAT_ALL  (FORMAT_ADF | FORMAT_HDF5)

struct test_case {
    const char *name;
    case_fn     fn;
    int         formats;   /* which storage formats the case applies to */
};

int main(int argc, char *argv[])
{
    static const struct test_case cases[] = {
        {"string node with maximum rank",   case_string_max_rank, FORMAT_ALL},
#if CG_BUILD_HDF5
        {"node rank above maximum",         case_rank_over_max,   FORMAT_HDF5},
#endif
        {"PointRange with one corner",      case_range_one_corner, FORMAT_ALL},
        {"PointList wider than index dim",  case_list_wider_than_index_dim,
                                                                  FORMAT_ALL},
        {"Zone_t with unsupported type",    case_zone_unsupported_type,
                                                                  FORMAT_ALL},
    };
    static const struct { int flag, type; const char *name; } formats[] = {
        {FORMAT_ADF,  CG_FILE_ADF,  "adf"},
#if CG_BUILD_HDF5
        {FORMAT_HDF5, CG_FILE_HDF5, "hdf5"},
#endif
    };
    const int ncases = (int)(sizeof(cases) / sizeof(cases[0]));
    const int nformats = (int)(sizeof(formats) / sizeof(formats[0]));
    int c, f, only = -1, failures = 0;
    char fname[64];

    /* optional argument: run only the case with this index */
    if (argc > 1) only = atoi(argv[1]);

    for (c = 0; c < ncases; c++) {
        if (only >= 0 && c != only) continue;
        for (f = 0; f < nformats; f++) {
            if (!(cases[c].formats & formats[f].flag)) continue;
            snprintf(fname, sizeof(fname), "test_malformed_%d_%s.cgns",
                     c, formats[f].name);
            if (cases[c].fn(fname, formats[f].type)) {
                fprintf(stderr, "FAILED: %s [%s]\n",
                        cases[c].name, formats[f].name);
                failures++;
            }
            unlink(fname);
        }
    }

    if (failures) {
        fprintf(stderr, "%d case(s) failed\n", failures);
        return 1;
    }
    return 0;
}
