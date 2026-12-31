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
 * Sizes claimed by the file that it does not hold
 *
 * cg_open allocates node data from the node's dimensions before reading
 * it. A file claiming a huge array used to make cgi_malloc call exit(1)
 * when calloc failed, ending the application. The claim must be checked
 * against what the file stores, and cg_open must return an error.
 * ------------------------------------------------------------------- */

#define DESCR_PATH "/Base/Note"

/* The base file plus a Descriptor_t, whose text cg_open reads. */
static int write_descr_file(const char *fname, int file_type)
{
    int fn;

    if (write_base_file(fname, file_type)) return 1;
    if (cg_open(fname, CG_MODE_MODIFY, &fn) ||
        cg_goto(fn, 1, "end") ||
        cg_descriptor_write("Note", "a short note") ||
        cg_close(fn)) {
        fprintf(stderr, "  cannot add descriptor: %s\n", cg_get_error());
        return 1;
    }
    return 0;
}

/* Expect cg_open to fail with an error message. */
static int expect_open_error(const char *fname, const char *what)
{
    int fn;

    if (cg_open(fname, CG_MODE_READ, &fn) == CG_OK) {
        cg_close(fn);
        fprintf(stderr, "  FAILED: cg_open accepted %s\n", what);
        return 1;
    }
    if (cg_get_error()[0] == '\0') {
        fprintf(stderr, "  FAILED: cg_open rejected %s without a message\n",
                what);
        return 1;
    }
    return 0;
}

/* The descriptor text claims 2^40 characters; the node's dimensions are
   set without writing any data. ADF only: in HDF5, setting the dimensions
   allocates the dataset's full contiguous storage, so the claim is true
   there (and would create a 1 TiB sparse file); the HDF5 counterparts
   are the unwritten-dataset and extent-overflow cases. */
static int case_descr_huge_dims(const char *fname, int file_type)
{
    int cgio, ier;
    double id;
    cgsize_t dims[1];

    if (sizeof(cgsize_t) < 8) return 0;  /* not expressible */
    dims[0] = (cgsize_t)((cglong_t)1 << 40);
    if (write_descr_file(fname, file_type)) return 1;
    if (open_node(fname, CGIO_MODE_MODIFY, DESCR_PATH, &cgio, &id))
        FAIL("cannot open descriptor node");
    ier = cgio_set_dimensions(cgio, id, "C1", 1, dims);
    cgio_close_file(cgio);
    if (ier) FAIL("cannot set descriptor dimensions");

    return expect_open_error(fname, "a descriptor of 2^40 characters");
}

/* The descriptor text claims 65 MiB, little enough to allocate, with
   only 12 characters stored. ADF only: in HDF5, setting the dimensions
   allocates the full storage, so the file genuinely holds 65 MiB. */
static int case_descr_dims_exceed_file(const char *fname, int file_type)
{
    int cgio, ier;
    double id;
    cgsize_t dims[2] = {64 * 1024 + 1, 1024};

    if (write_descr_file(fname, file_type)) return 1;
    if (open_node(fname, CGIO_MODE_MODIFY, DESCR_PATH, &cgio, &id))
        FAIL("cannot open descriptor node");
    ier = cgio_set_dimensions(cgio, id, "C1", 2, dims);
    cgio_close_file(cgio);
    if (ier) FAIL("cannot set descriptor dimensions");

    return expect_open_error(fname, "a descriptor larger than the file");
}

/* ZoneBC's parent claims 2^31-1 children. The ADF node header stores the
   child count and the size of the child table as 8 hex digits each,
   straight after the node's name and label; overwrite both. The file
   holds a handful of node headers, so the count must be rejected
   before an array of that many child IDs is allocated. */
static int case_adf_child_count(const char *fname, int file_type)
{
    char name[33 + 32], *buf, *p;
    long size;
    size_t n;
    FILE *fp;
    int found = 0;

    (void)file_type;
    if (write_base_file(fname, CG_FILE_ADF)) return 1;
    snprintf(name, sizeof(name), "%-32s%-32s", "ZoneBC", "ZoneBC_t");

    if ((fp = fopen(fname, "r+b")) == NULL) FAIL("cannot open %s", fname);
    fseek(fp, 0, SEEK_END);
    size = ftell(fp);
    buf = (char *)malloc((size_t)size);
    fseek(fp, 0, SEEK_SET);
    if (buf == NULL || fread(buf, 1, (size_t)size, fp) != (size_t)size) {
        free(buf);
        fclose(fp);
        FAIL("cannot read %s", fname);
    }
    for (p = buf; p + 4 + 64 + 16 <= buf + size; p++) {
        if (memcmp(p, "NoDe", 4) == 0 && memcmp(p + 4, name, 64) == 0) {
            n = (size_t)(p - buf) + 4 + 64;
            fseek(fp, (long)n, SEEK_SET);
            fwrite("7FFFFFFF7FFFFFFF", 1, 16, fp);
            found = 1;
            break;
        }
    }
    free(buf);
    fclose(fp);
    if (!found) FAIL("ZoneBC node header not found");

    return expect_open_error(fname, "a node claiming 2^31-1 children");
}

#if CG_BUILD_HDF5
/* Replace the descriptor's dataset with an unwritten chunked one of the
   given extent, so the file stores no data for it at all. */
static int replace_descr_dataset(const char *fname, int rank,
                                 const hsize_t *extent)
{
    hid_t fid, sid, pid, did;
    hsize_t chunk[3] = {1024, 1, 1};

    if ((fid = H5Fopen(fname, H5F_ACC_RDWR, H5P_DEFAULT)) < 0) return 1;
    if (H5Ldelete(fid, DESCR_PATH "/ data", H5P_DEFAULT) < 0) {
        H5Fclose(fid);
        return 1;
    }
    sid = H5Screate_simple(rank, extent, NULL);
    pid = H5Pcreate(H5P_DATASET_CREATE);
    H5Pset_chunk(pid, rank, chunk);
    did = H5Dcreate2(fid, DESCR_PATH "/ data", H5T_NATIVE_CHAR, sid,
                     H5P_DEFAULT, pid, H5P_DEFAULT);
    H5Pclose(pid);
    H5Sclose(sid);
    if (did < 0) {
        H5Fclose(fid);
        return 1;
    }
    H5Dclose(did);
    H5Fclose(fid);
    return 0;
}

/* A chunked dataset of 2^50 characters with no chunks written. HDF5
   would read it as fill values, so only the storage check stops it. */
static int case_hdf5_unwritten_huge(const char *fname, int file_type)
{
    hsize_t extent[1] = {(hsize_t)1 << 50};

    if (sizeof(cgsize_t) < 8) return 0;
    if (write_descr_file(fname, file_type)) return 1;
    if (replace_descr_dataset(fname, 1, extent))
        FAIL("cannot replace descriptor dataset");
    return expect_open_error(fname, "an unwritten 2^50-element dataset");
}

/* Three extents whose product overflows 64 bits. */
static int case_hdf5_extent_overflow(const char *fname, int file_type)
{
    hsize_t extent[3] = {(hsize_t)1 << 30, (hsize_t)1 << 20,
                         (hsize_t)1 << 20};

    if (write_descr_file(fname, file_type)) return 1;
    /* HDF5 may itself refuse a dataspace this large; that is a pass */
    if (replace_descr_dataset(fname, 3, extent)) return 0;
    return expect_open_error(fname, "dataset extents overflowing 64 bits");
}
#endif

/* A file cut short at several points. Each copy must either fail to
   open or open and fail (or succeed) reading coordinates, without
   touching memory it should not; sanitizer builds check the latter. */
static int case_truncated(const char *fname, int file_type)
{
    int fn, B = 1, Z = 1, C, cut, i;
    cgsize_t size[9] = {20, 20, 20, 19, 19, 19, 0, 0, 0};
    cgsize_t rmin[3] = {1, 1, 1}, rmax[3] = {20, 20, 20};
    static double xyz[20 * 20 * 20];
    static const char *cname[3] = {"CoordinateX", "CoordinateY",
                                   "CoordinateZ"};
    char *buf;
    long fsize;
    FILE *fp;

    for (i = 0; i < 20 * 20 * 20; i++) xyz[i] = (double)i;
    if (cg_set_file_type(file_type) ||
        cg_open(fname, CG_MODE_WRITE, &fn) ||
        cg_base_write(fn, "Base", 3, 3, &B) ||
        cg_zone_write(fn, B, "Zone", size, CGNS_ENUMV(Structured), &Z) ||
        cg_coord_write(fn, B, Z, CGNS_ENUMV(RealDouble), cname[0], xyz, &C) ||
        cg_coord_write(fn, B, Z, CGNS_ENUMV(RealDouble), cname[1], xyz, &C) ||
        cg_coord_write(fn, B, Z, CGNS_ENUMV(RealDouble), cname[2], xyz, &C) ||
        cg_close(fn))
        FAIL("cannot create %s: %s", fname, cg_get_error());

    if ((fp = fopen(fname, "rb")) == NULL) FAIL("cannot open %s", fname);
    fseek(fp, 0, SEEK_END);
    fsize = ftell(fp);
    buf = (char *)malloc((size_t)fsize);
    fseek(fp, 0, SEEK_SET);
    if (buf == NULL || fread(buf, 1, (size_t)fsize, fp) != (size_t)fsize) {
        free(buf);
        fclose(fp);
        FAIL("cannot read %s", fname);
    }
    fclose(fp);

    for (cut = 1; cut < 16; cut++) {
        if ((fp = fopen(fname, "wb")) == NULL) {
            free(buf);
            FAIL("cannot rewrite %s", fname);
        }
        fwrite(buf, 1, (size_t)(fsize * cut / 16), fp);
        fclose(fp);
        if (cg_open(fname, CG_MODE_READ, &fn) != CG_OK) continue;
        for (C = 0; C < 3; C++)
            (void)cg_coord_read(fn, 1, 1, cname[C], CGNS_ENUMV(RealDouble),
                                rmin, rmax, xyz);
        cg_close(fn);
    }
    free(buf);
    return 0;
}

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
        {"descriptor of 2^40 characters",   case_descr_huge_dims, FORMAT_ADF},
        {"descriptor larger than the file", case_descr_dims_exceed_file,
                                                                  FORMAT_ADF},
        {"ADF child count 2^31-1",          case_adf_child_count, FORMAT_ADF},
#if CG_BUILD_HDF5
        {"unwritten 2^50-element dataset",  case_hdf5_unwritten_huge,
                                                                  FORMAT_HDF5},
        {"extents overflowing 64 bits",     case_hdf5_extent_overflow,
                                                                  FORMAT_HDF5},
#endif
        {"truncated file",                  case_truncated,       FORMAT_ALL},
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
