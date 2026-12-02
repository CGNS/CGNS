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
 * a row to the cases[] table in main(). Build files in code rather than
 * checking in crafted binaries, so each case documents what is wrong
 * with its file and runs against every storage format that applies.
 */

#include <stdio.h>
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

/* A file holding one base and one 3-D structured zone. */
static int write_base_file(const char *fname, int file_type)
{
    int fn, B, Z;
    cgsize_t size[9] = {3, 3, 3, 2, 2, 2, 0, 0, 0};

    if (cg_set_file_type(file_type) ||
        cg_open(fname, CG_MODE_WRITE, &fn) ||
        cg_base_write(fn, "Base", 3, 3, &B) ||
        cg_zone_write(fn, B, "Zone", size, CGNS_ENUMV(Structured), &Z) ||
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

int main(void)
{
    static const struct test_case cases[] = {
        {"string node with maximum rank",   case_string_max_rank, FORMAT_ALL},
#if CG_BUILD_HDF5
        {"node rank above maximum",         case_rank_over_max,   FORMAT_HDF5},
#endif
    };
    static const struct { int flag, type; const char *name; } formats[] = {
        {FORMAT_ADF,  CG_FILE_ADF,  "adf"},
#if CG_BUILD_HDF5
        {FORMAT_HDF5, CG_FILE_HDF5, "hdf5"},
#endif
    };
    const int ncases = (int)(sizeof(cases) / sizeof(cases[0]));
    const int nformats = (int)(sizeof(formats) / sizeof(formats[0]));
    int c, f, failures = 0;
    char fname[64];

    for (c = 0; c < ncases; c++) {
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
