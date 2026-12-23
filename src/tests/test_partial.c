#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#ifdef _WIN32
# include <io.h>
# define unlink _unlink
#else
# include <unistd.h>
#endif
#include "cgnslib.h"

#ifndef CGNS_ENUMT
# define CGNS_ENUMT(e) e
# define CGNS_ENUMV(e) e
#endif

#define NUM_SIDE 5
#define NUM_RANDOM 10

float *xcoord;
float *ycoord;
float *zcoord;
float *fbuf;

cgsize_t *elements;
cgsize_t *faces;
cgsize_t *parent;
cgsize_t *ptmp;
cgsize_t *ibuf, *pbuf;
cgsize_t *offsets;

#define NODE_INDEX(I,J,K) ((I)+NUM_SIDE*(((J)-1)+NUM_SIDE*((K)-1)))
#define CELL_INDEX(I,J,K) ((I)+(NUM_SIDE-1)*(((J)-1)+(NUM_SIDE-1)*((K)-1)))

int irandom(int imin, int imax) {
    float r = (float)rand() / (float)RAND_MAX;
    int i = imin + (int)(r * (float)(imax - imin));
    if (i < imin) return imin;
    if (i > imax) return imax;
    return i;
}

void get_parent(int rmin, int rmax, int nelems, int nfaces)
{
    int i, j, k, n, nn, np;

    np = rmax - rmin + 1;
    nn = rmin - nelems - 1;
    for (n = 0, j = 0; j < 4; j++) {
        k = j * nfaces + nn;
        for (i = 0; i < np; i++)
            ptmp[n++] = parent[k++];
    }
}

/* Append MIXED elements after the end of a section, passing connectivity
 * of an integer type other than cgsize_t, so the library must convert it. */
void test_mixed_append_conversion(void)
{
    static char *fname = "mixed_append.cgns";
    int fn, b, z, s, ft;
    cgsize_t size[3] = {8, 1, 0};
    cgsize_t conn[14] = {CGNS_ENUMV(HEXA_8), 1, 2, 3, 4, 5, 6, 7, 8,
                         CGNS_ENUMV(TETRA_4), 1, 2, 4, 5};
    cgsize_t conn_offsets[3] = {0, 9, 14};
    cgsize_t expected[24] = {CGNS_ENUMV(HEXA_8), 1, 2, 3, 4, 5, 6, 7, 8,
                             CGNS_ENUMV(TETRA_4), 1, 2, 4, 5,
                             CGNS_ENUMV(TETRA_4), 2, 3, 4, 8,
                             CGNS_ENUMV(TETRA_4), 5, 6, 7, 8};
    cgsize_t expected_offsets[5] = {0, 9, 14, 19, 24};
    cgsize_t data_size, output[24], output_offsets[5];
    CGNS_ENUMT(DataType_t) m_type;
    int i32[10], i32_offsets[3];
    long long i64[10], i64_offsets[3];
    const void *append, *append_offsets;
    int n;

    printf("checking mixed append with connectivity conversion\n");
    unlink(fname);
    for (n = 0; n < 10; n++) {
        i32[n] = (int)expected[14 + n];
        i64[n] = (long long)expected[14 + n];
    }
    for (n = 0; n < 3; n++) {
        i32_offsets[n] = (int)(expected_offsets[2 + n] - 14);
        i64_offsets[n] = (long long)(expected_offsets[2 + n] - 14);
    }
    if (sizeof(cgsize_t) == sizeof(int)) {
        m_type = CGNS_ENUMV(LongInteger);
        append = i64;
        append_offsets = i64_offsets;
    } else {
        m_type = CGNS_ENUMV(Integer);
        append = i32;
        append_offsets = i32_offsets;
    }

    if (cg_open(fname, CG_MODE_WRITE, &fn) ||
        cg_get_file_type(fn, &ft) ||
        cg_base_write(fn, "Base", 3, 3, &b) ||
        cg_zone_write(fn, b, "Zone", size, CGNS_ENUMV(Unstructured), &z) ||
        cg_poly_section_write(fn, b, z, "Mixed", CGNS_ENUMV(MIXED), 1, 2, 0,
            conn, conn_offsets, &s))
        cg_error_exit();
    if (ft == CG_FILE_ADF2) {
        /* ADF2 accepts connectivity only as cgsize_t */
        if (cg_close(fn)) cg_error_exit();
        unlink(fname);
        return;
    }
    if (cg_poly_elements_general_write(fn, b, z, s, 3, 4, m_type,
            append, append_offsets) ||
        cg_close(fn))
        cg_error_exit();

    if (cg_open(fname, CG_MODE_READ, &fn) ||
        cg_ElementDataSize(fn, b, z, s, &data_size))
        cg_error_exit();
    if (data_size != 24) {
        fprintf(stderr, "incorrect mixed connectivity size after append\n");
        exit(1);
    }
    if (cg_poly_elements_read(fn, b, z, s, output, output_offsets, NULL) ||
        cg_close(fn))
        cg_error_exit();
    if (memcmp(output, expected, sizeof(expected)) ||
        memcmp(output_offsets, expected_offsets, sizeof(expected_offsets))) {
        fprintf(stderr, "incorrect mixed connectivity after appending"
                " converted data\n");
        exit(1);
    }
    unlink(fname);
}

int mixed_offset(int num, int nelems) {
    int offset;
    int nmixed = nelems << 1;

    if (--num < nmixed) {
        int i = num >> 1;
        offset = 14 * i;
        if (num != (i << 1)) offset += 5;
    }
    else
        offset = 14 * nelems + 5 * (num - nmixed);
    return offset;
}

/* Replace a HEXA_8 with a TETRA_4 in a two-element MIXED section written
 * without spare space; the caller's offsets start at offset_base. */
static void test_mixed_shrink(cgsize_t offset_base)
{
    const char *fname = "mixed_shrink.cgns";
    int fn, b, z, s, i;
    cgsize_t size[3] = {12, 2, 0};
    cgsize_t initial[14] = {CGNS_ENUMV(HEXA_8), 1, 2, 3, 4, 5, 6, 7, 8,
                           CGNS_ENUMV(TETRA_4), 9, 10, 11, 12};
    cgsize_t initial_offsets[3] = {0, 9, 14};
    cgsize_t replacement[5] = {CGNS_ENUMV(TETRA_4), 1, 2, 4, 5};
    cgsize_t replacement_offsets[2];
    cgsize_t expected[10] = {CGNS_ENUMV(TETRA_4), 1, 2, 4, 5,
                            CGNS_ENUMV(TETRA_4), 9, 10, 11, 12};
    cgsize_t expected_offsets[3] = {0, 5, 10};
    cgsize_t data_size, full_size, tail_size, output[14], output_offsets[3];

    printf("checking mixed connectivity shrink (offsets from %ld)\n",
           (long)offset_base);
    replacement_offsets[0] = offset_base;
    replacement_offsets[1] = offset_base + 5;
    unlink(fname);
    if (cg_open(fname, CG_MODE_WRITE, &fn) ||
        cg_base_write(fn, "Base", 3, 3, &b) ||
        cg_zone_write(fn, b, "Zone", size, CGNS_ENUMV(Unstructured), &z) ||
        cg_poly_section_write(fn, b, z, "Mixed", CGNS_ENUMV(MIXED),
            1, 2, 0, initial, initial_offsets, &s) ||
        cg_close(fn))
        cg_error_exit();

    if (cg_open(fname, CG_MODE_MODIFY, &fn) ||
        cg_poly_elements_partial_write(fn, 1, 1, 1, 1, 1,
            replacement, replacement_offsets) ||
        cg_close(fn) ||
        cg_open(fname, CG_MODE_READ, &fn))
        cg_error_exit();

    if (cg_ElementDataSize(fn, 1, 1, 1, &data_size) ||
        cg_ElementPartialSize(fn, 1, 1, 1, 1, 2, &full_size) ||
        cg_ElementPartialSize(fn, 1, 1, 1, 2, 2, &tail_size))
        cg_error_exit();
    if (data_size != 10 || full_size != 10 || tail_size != 5) {
        fprintf(stderr, "incorrect mixed connectivity size after shrinking\n");
        exit(1);
    }

    /* Check full reads both before and after a partial read. */
    for (i = 0; i < 3; i++) {
        if (i == 1) {
            if (cg_poly_elements_partial_read(fn, 1, 1, 1, 1, 2,
                    output, output_offsets, NULL))
                cg_error_exit();
        } else {
            if (cg_poly_elements_read(fn, 1, 1, 1,
                    output, output_offsets, NULL))
                cg_error_exit();
        }
        if (memcmp(output, expected, sizeof(expected)) ||
            memcmp(output_offsets, expected_offsets, sizeof(expected_offsets))) {
            fprintf(stderr, "incorrect mixed connectivity or offsets after shrinking\n");
            exit(1);
        }
    }
    if (cg_close(fn))
        cg_error_exit();
    unlink(fname);
}

/* Shrink an element in a MIXED section created with spare space: the
 * reserved connectivity size must be kept. */
static void test_mixed_shrink_reserved(void)
{
    const char *fname = "mixed_shrink.cgns";
    int fn, b, z, s;
    cgsize_t size[3] = {12, 2, 0};
    cgsize_t hexa[9] = {CGNS_ENUMV(HEXA_8), 1, 2, 3, 4, 5, 6, 7, 8};
    cgsize_t hexa_offsets[2] = {0, 9};
    cgsize_t tetra[5] = {CGNS_ENUMV(TETRA_4), 1, 2, 4, 5};
    cgsize_t tetra_offsets[2] = {0, 5};
    cgsize_t expected[7] = {CGNS_ENUMV(TETRA_4), 1, 2, 4, 5,
                           CGNS_ENUMV(NODE), 0};
    cgsize_t expected_offsets[3] = {0, 5, 7};
    cgsize_t data_size, head_size, tail_size, output[18], output_offsets[3];
#if CG_SIZEOF_SIZE == 64
    CGNS_ENUMT(DataType_t) data_type = CGNS_ENUMV(LongInteger);
#else
    CGNS_ENUMT(DataType_t) data_type = CGNS_ENUMV(Integer);
#endif

    puts("checking mixed connectivity shrink with reserved space");
    unlink(fname);
    if (cg_open(fname, CG_MODE_WRITE, &fn) ||
        cg_base_write(fn, "Base", 3, 3, &b) ||
        cg_zone_write(fn, b, "Zone", size, CGNS_ENUMV(Unstructured), &z) ||
        cg_section_general_write(fn, b, z, "Mixed", CGNS_ENUMV(MIXED),
            data_type, 1, 2, 18, 0, &s) ||
        cg_section_initialize(fn, b, z, s) ||
        cg_close(fn))
        cg_error_exit();

    /* grow element 1 in place, then shrink it, each in its own session */
    if (cg_open(fname, CG_MODE_MODIFY, &fn) ||
        cg_poly_elements_partial_write(fn, 1, 1, 1, 1, 1, hexa, hexa_offsets) ||
        cg_close(fn) ||
        cg_open(fname, CG_MODE_MODIFY, &fn) ||
        cg_poly_elements_partial_write(fn, 1, 1, 1, 1, 1, tetra, tetra_offsets) ||
        cg_close(fn) ||
        cg_open(fname, CG_MODE_READ, &fn))
        cg_error_exit();

    /* a full-range size query returns the reserved size, so check the
     * used size element by element */
    if (cg_ElementDataSize(fn, 1, 1, 1, &data_size) ||
        cg_ElementPartialSize(fn, 1, 1, 1, 1, 1, &head_size) ||
        cg_ElementPartialSize(fn, 1, 1, 1, 2, 2, &tail_size))
        cg_error_exit();
    if (data_size != 18 || head_size != 5 || tail_size != 2) {
        fprintf(stderr, "reserved mixed connectivity size lost after shrinking"
                " (size %ld, elements %ld + %ld; expected 18, 5 + 2)\n",
                (long)data_size, (long)head_size, (long)tail_size);
        exit(1);
    }
    if (cg_poly_elements_partial_read(fn, 1, 1, 1, 1, 2,
            output, output_offsets, NULL))
        cg_error_exit();
    if (memcmp(output, expected, sizeof(expected)) ||
        memcmp(output_offsets, expected_offsets, sizeof(expected_offsets))) {
        fprintf(stderr, "incorrect reserved mixed connectivity after shrinking\n");
        exit(1);
    }
    if (cg_close(fn))
        cg_error_exit();
    unlink(fname);
}

/* Shrink element 2 of a three-element section written without spare space;
 * the elements before and after it must be kept. */
static void test_shrink_middle(CGNS_ENUMT(ElementType_t) type,
    const cgsize_t *initial, const cgsize_t *initial_offsets,
    const cgsize_t *expected, const cgsize_t *expected_offsets)
{
    const char *fname = "mixed_shrink.cgns";
    int fn, b, z, s;
    cgsize_t size[3] = {16, 3, 0};
    cgsize_t data_size, output[19], output_offsets[4];

    printf("checking %s shrink of a later element\n", cg_ElementTypeName(type));
    unlink(fname);
    if (cg_open(fname, CG_MODE_WRITE, &fn) ||
        cg_base_write(fn, "Base", 3, 3, &b) ||
        cg_zone_write(fn, b, "Zone", size, CGNS_ENUMV(Unstructured), &z) ||
        cg_poly_section_write(fn, b, z, "Section", type,
            1, 3, 0, initial, initial_offsets, &s) ||
        cg_close(fn))
        cg_error_exit();

    if (cg_open(fname, CG_MODE_MODIFY, &fn) ||
        cg_poly_elements_partial_write(fn, 1, 1, 1, 2, 2,
            &expected[expected_offsets[1]], &expected_offsets[1]) ||
        cg_close(fn) ||
        cg_open(fname, CG_MODE_READ, &fn) ||
        cg_ElementDataSize(fn, 1, 1, 1, &data_size))
        cg_error_exit();
    if (data_size != expected_offsets[3]) {
        fprintf(stderr, "incorrect connectivity size after shrinking element 2\n");
        exit(1);
    }
    if (cg_poly_elements_read(fn, 1, 1, 1, output, output_offsets, NULL))
        cg_error_exit();
    if (memcmp(output, expected, (size_t)data_size * sizeof(cgsize_t)) ||
        memcmp(output_offsets, expected_offsets, sizeof(output_offsets))) {
        fprintf(stderr, "incorrect connectivity or offsets after shrinking element 2\n");
        exit(1);
    }
    if (cg_close(fn))
        cg_error_exit();
    unlink(fname);
}

static void test_mixed_shrink_middle(void)
{
    cgsize_t initial[19] = {CGNS_ENUMV(TETRA_4), 1, 2, 3, 4,
                           CGNS_ENUMV(HEXA_8), 5, 6, 7, 8, 9, 10, 11, 12,
                           CGNS_ENUMV(TETRA_4), 13, 14, 15, 16};
    cgsize_t initial_offsets[4] = {0, 5, 14, 19};
    cgsize_t expected[15] = {CGNS_ENUMV(TETRA_4), 1, 2, 3, 4,
                            CGNS_ENUMV(TETRA_4), 5, 6, 8, 9,
                            CGNS_ENUMV(TETRA_4), 13, 14, 15, 16};
    cgsize_t expected_offsets[4] = {0, 5, 10, 15};

    test_shrink_middle(CGNS_ENUMV(MIXED), initial, initial_offsets,
        expected, expected_offsets);
}

static void test_ngon_shrink_middle(void)
{
    cgsize_t initial[12] = {1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12};
    cgsize_t initial_offsets[4] = {0, 4, 8, 12};
    cgsize_t expected[11] = {1, 2, 3, 4, 5, 6, 7, 9, 10, 11, 12};
    cgsize_t expected_offsets[4] = {0, 4, 7, 11};

    test_shrink_middle(CGNS_ENUMV(NGON_n), initial, initial_offsets,
        expected, expected_offsets);
}

int main (int argc, char **argv)
{
    int n, i, j, k, l, nn, nf, np;
    int nnodes, nelems, nfaces;
    int cgfile, cgbase, cgzone, cgcoord, cgsol, cgfld;
    int cgsect, cgelems, cgfaces;
    cgsize_t size[3], rmin, rmax, nr;
    cgsize_t is, ie;
    char name[33];
    CGNS_ENUMT( ElementType_t )  type;
    static char *fname = "partial.cgns";

    if (argc > 1) {
        n = 0;
        if (argv[1][n] == '-') n++;
        if (argv[1][n] == 'a' || argv[1][n] == 'A' || argv[1][n] == '1') {
            if (NULL != strchr(argv[1], '2'))
                nn = CG_FILE_ADF2;
            else
                nn = CG_FILE_ADF;
        }
        else if (argv[1][n] == 'h' || argv[1][n] == 'H' || argv[1][n] == '2') {
            nn = CG_FILE_HDF5;
        }
        else if (argv[1][n] == '3') {
            nn = CG_FILE_ADF2;
        }
        else {
            fprintf(stderr, "unknown option\n");
            exit (1);
        }
        if (cg_set_file_type(nn))
            cg_error_exit();
    }

    test_mixed_append_conversion();

    nnodes = NUM_SIDE * NUM_SIDE * NUM_SIDE;
    xcoord = (float *) malloc (4 * nnodes * sizeof(float));
    ycoord = xcoord + nnodes;
    zcoord = ycoord + nnodes;
    fbuf   = zcoord + nnodes;

    for (n = 0, k = 1; k <= NUM_SIDE; k++) {
        for (j = 1; j <= NUM_SIDE; j++) {
            for (i = 1; i <= NUM_SIDE; i++) {
                xcoord[n] = (float)i;
                ycoord[n] = (float)j;
                zcoord[n] = (float)k;
                n++;
            }
        }
    }

    nelems = (NUM_SIDE - 1) * (NUM_SIDE - 1) * (NUM_SIDE - 1);
    elements = (cgsize_t *) malloc (16 * nelems * sizeof(cgsize_t));
    ibuf = elements + 8 * nelems;

    for (n = 0, k = 1; k < NUM_SIDE; k++) {
        for (j = 1; j < NUM_SIDE; j++) {
            for (i = 1; i < NUM_SIDE; i++) {
                nn = NODE_INDEX(i, j, k);
                elements[n++] = nn;
                elements[n++] = nn + 1;
                elements[n++] = nn + 1 + NUM_SIDE;
                elements[n++] = nn + NUM_SIDE;
                nn += NUM_SIDE * NUM_SIDE;
                elements[n++] = nn;
                elements[n++] = nn + 1;
                elements[n++] = nn + 1 + NUM_SIDE;
                elements[n++] = nn + NUM_SIDE;
            }
        }
    }

    nfaces = 6 * (NUM_SIDE - 1) * (NUM_SIDE - 1);
    faces = (cgsize_t *) malloc (18 * nfaces * sizeof(cgsize_t));
    parent = faces + 4 * nfaces;
    ptmp = parent + 4 * nfaces;
    pbuf = ptmp + 4 * nfaces;

    for (n = 0; n < 4 * nfaces; n++)
        parent[n] = 0;
    np = nf = 0;
    n = 2 * nfaces;

    i = 1;
    for (k = 1; k < NUM_SIDE; k++) {
        for (j = 1; j < NUM_SIDE; j++) {
            nn = NODE_INDEX(i, j, k);
            faces[nf++]  = nn;
            faces[nf++]  = nn + NUM_SIDE * NUM_SIDE;
            faces[nf++]  = nn + NUM_SIDE * (NUM_SIDE + 1);
            faces[nf++]  = nn + NUM_SIDE;
            parent[np]   = CELL_INDEX(i, j, k);
            parent[np+n] = 5;
            np++;
        }
    }
    i = NUM_SIDE;
    for (k = 1; k < NUM_SIDE; k++) {
        for (j = 1; j < NUM_SIDE; j++) {
            nn = NODE_INDEX(i, j, k);
            faces[nf++]  = nn;
            faces[nf++]  = nn + NUM_SIDE;
            faces[nf++]  = nn + NUM_SIDE * (NUM_SIDE + 1);
            faces[nf++]  = nn + NUM_SIDE * NUM_SIDE;
            parent[np]   = CELL_INDEX(i-1, j, k);
            parent[np+n] = 3;
            np++;
        }
    }
    j = 1;
    for (k = 1; k < NUM_SIDE; k++) {
        for (i = 1; i < NUM_SIDE; i++) {
            nn = NODE_INDEX(i, j, k);
            faces[nf++]  = nn;
            faces[nf++]  = nn + 1;
            faces[nf++]  = nn + 1 + NUM_SIDE * NUM_SIDE;
            faces[nf++]  = nn + NUM_SIDE * NUM_SIDE;
            parent[np]   = CELL_INDEX(i, j, k);
            parent[np+n] = 2;
            np++;
        }
    }
    j = NUM_SIDE;
    for (k = 1; k < NUM_SIDE; k++) {
        for (i = 1; i < NUM_SIDE; i++) {
            nn = NODE_INDEX(i, j, k);
            faces[nf++]  = nn;
            faces[nf++]  = nn + NUM_SIDE * NUM_SIDE;
            faces[nf++]  = nn + 1 + NUM_SIDE * NUM_SIDE;
            faces[nf++]  = nn + 1;
            parent[np]   = CELL_INDEX(i, j-1, k);
            parent[np+n] = 4;
            np++;
        }
    }
    k = 1;
    for (j = 1; j < NUM_SIDE; j++) {
        for (i = 1; i < NUM_SIDE; i++) {
            nn = NODE_INDEX(i, j, k);
            faces[nf++]  = nn;
            faces[nf++]  = nn + NUM_SIDE;
            faces[nf++]  = nn + NUM_SIDE + 1;
            faces[nf++]  = nn + 1;
            parent[np]   = CELL_INDEX(i, j, k);
            parent[np+n] = 1;
            np++;
        }
    }
    k = NUM_SIDE;
    for (j = 1; j < NUM_SIDE; j++) {
        for (i = 1; i < NUM_SIDE; i++) {
            nn = NODE_INDEX(i, j, k);
            faces[nf++]  = nn;
            faces[nf++]  = nn + 1;
            faces[nf++]  = nn + NUM_SIDE + 1;
            faces[nf++]  = nn + NUM_SIDE;
            parent[np]   = CELL_INDEX(i, j, k-1);
            parent[np+n] = 6;
            np++;
        }
    }

    unlink (fname);
    printf ("creating CGNS file %s\n", fname);
    if (cg_open (fname, CG_MODE_WRITE, &cgfile) ||
        cg_base_write (cgfile, "Base", 3, 3, &cgbase) ||
        cg_gopath (cgfile, "/Base") ||
        cg_dataclass_write (CGNS_ENUMV(NormalizedByDimensional)))
        cg_error_exit ();

    /* create zone and sections */

    size[0] = nnodes;
    size[1] = nelems;
    size[2] = 0;

    if (cg_zone_write (cgfile, cgbase, "Zone", size,
            CGNS_ENUMV(Unstructured), &cgzone) ||
        cg_section_partial_write(cgfile, cgbase, cgzone, "Elements",
	    CGNS_ENUMV(HEXA_8), (cgsize_t)1, (cgsize_t)nelems, 0, &cgelems) ||
        cg_section_partial_write(cgfile, cgbase, cgzone, "Faces",
	    CGNS_ENUMV(QUAD_4), (cgsize_t)(nelems + 1),
	    (cgsize_t)(nelems + nfaces), 0, &cgfaces))
        cg_error_exit();

    /* write zone with partial write */

    puts("\nwriting zone with partial write");

    /* write every other coordinate plane */

    np = NUM_SIDE * NUM_SIDE;
    for (k = 0; k < NUM_SIDE; k += 2) {
        n    = k * np;
        rmin = n + 1;
        rmax = n + np;
        printf("coordinates %d -> %d\n", (int)rmin, (int)rmax);
        if (cg_coord_partial_write(cgfile, cgbase, cgzone, CGNS_ENUMV(RealSingle),
                "CoordinateX", &rmin, &rmax, &xcoord[n], &cgcoord) ||
            cg_coord_partial_write(cgfile, cgbase, cgzone, CGNS_ENUMV(RealSingle),
                "CoordinateY", &rmin, &rmax, &ycoord[n], &cgcoord) ||
            cg_coord_partial_write(cgfile, cgbase, cgzone, CGNS_ENUMV(RealSingle),
                "CoordinateZ", &rmin, &rmax, &zcoord[n], &cgcoord))
            cg_error_exit();
    }

    /* write every other cell plane */

    np = (NUM_SIDE - 1) * (NUM_SIDE - 1);
    for (k = 1; k < NUM_SIDE; k += 2) {
        nn   = (k - 1) * np;
        n    = nn << 3;
        rmin = nn + 1;
        rmax = nn + np;
        printf("elements %d -> %d\n", (int)rmin, (int)rmax);
        if (cg_elements_partial_write(cgfile, cgbase, cgzone,
                cgelems, rmin, rmax, &elements[n]))
            cg_error_exit();
    }

    /* write every other face */

    for (k = 0; k < 6; k += 2) {
        nn   = k * np;
        n    = nn << 2;
        rmin = nn + 1 + nelems;
        rmax = nn + np + nelems;
        get_parent((int)rmin, (int)rmax, nelems, nfaces);
        printf("faces %d -> %d\n", (int)rmin, (int)rmax);
        if (cg_elements_partial_write(cgfile, cgbase, cgzone,
                cgfaces, rmin, rmax, &faces[n]) ||
            cg_parent_data_partial_write(cgfile, cgbase, cgzone,
                cgfaces, rmin, rmax, ptmp))
            cg_error_exit();
    }

    /* write every other solution value */

    if (cg_sol_write(cgfile, cgbase, cgzone, "Solution", CGNS_ENUMV(Vertex), &cgsol))
        cg_error_exit();

    puts("field -> 1,3,5,7 ...");
    for (n = 0; n < nnodes; n += 2) {
        rmin = n + 1;
        rmax = n + 1;
        if (cg_field_partial_write(cgfile, cgbase, cgzone, cgsol,
	        CGNS_ENUMV(RealSingle), "Field", &rmin, &rmax, &xcoord[n], &cgfld))
            cg_error_exit();
    }

    puts ("closing and reopening in modify mode");
    cg_close (cgfile);

    if (cg_open (fname, CG_MODE_MODIFY, &cgfile))
        cg_error_exit ();

    /* fill in missing coordinate planes */

    np = NUM_SIDE * NUM_SIDE;
    for (k = 1; k < NUM_SIDE; k += 2) {
        n    = k * np;
        rmin = n + 1;
        rmax = n + np;
        printf("coordinates %d -> %d\n", (int)rmin, (int)rmax);
        if (cg_coord_partial_write(cgfile, cgbase, cgzone, CGNS_ENUMV(RealSingle),
                "CoordinateX", &rmin, &rmax, &xcoord[n], &cgcoord) ||
            cg_coord_partial_write(cgfile, cgbase, cgzone, CGNS_ENUMV(RealSingle),
                "CoordinateY", &rmin, &rmax, &ycoord[n], &cgcoord) ||
            cg_coord_partial_write(cgfile, cgbase, cgzone, CGNS_ENUMV(RealSingle),
                "CoordinateZ", &rmin, &rmax, &zcoord[n], &cgcoord))
            cg_error_exit();
    }

    /* fill in missing cell planes */

    np = (NUM_SIDE - 1) * (NUM_SIDE - 1);
    for (k = 2; k < NUM_SIDE; k += 2) {
        nn   = (k - 1) * np;
        n    = nn << 3;
        rmin = nn + 1;
        rmax = nn + np;
        printf("elements %d -> %d\n", (int)rmin, (int)rmax);
        if (cg_elements_partial_write(cgfile, cgbase, cgzone,
                cgelems, rmin, rmax, &elements[n]))
            cg_error_exit();
    }

    /* fill in missing faces */

    for (k = 1; k < 6; k += 2) {
        nn   = k * np;
        n    = nn << 2;
        rmin = nn + 1 + nelems;
        rmax = nn + np + nelems;
        get_parent((int)rmin, (int)rmax, nelems, nfaces);
        printf("faces %d -> %d\n", (int)rmin, (int)rmax);
        if (cg_elements_partial_write(cgfile, cgbase, cgzone,
                cgfaces, rmin, rmax, &faces[n]) ||
            cg_parent_data_partial_write(cgfile, cgbase, cgzone,
                cgfaces, rmin, rmax, ptmp))
            cg_error_exit();
    }

    /* fill in missing solution values */

    puts("field -> 2,4,6,8 ...");
    for (n = 1; n < nnodes; n += 2) {
        rmin = n + 1;
        rmax = n + 1;
        if (cg_field_partial_write(cgfile, cgbase, cgzone, cgsol,
		CGNS_ENUMV(RealSingle), "Field", &rmin, &rmax, &xcoord[n], &cgfld))
            cg_error_exit();
    }

#if NUM_RANDOM > 0

    /* do random insertion */

    printf("doing random modification\n");

    for (k = 0; k < NUM_RANDOM; k++) {
        rmin = irandom(1, nnodes);
        rmax = irandom(1, nnodes);
        if (rmin > rmax) {
            nr = rmin;
            rmin = rmax;
            rmax = nr;
        }
        n = (int)(rmin - 1);
        printf("coordinates %d -> %d\n", (int)rmin, (int)rmax);
        if (cg_coord_partial_write(cgfile, cgbase, cgzone, CGNS_ENUMV(RealSingle),
                "CoordinateX", &rmin, &rmax, &xcoord[n], &cgcoord) ||
            cg_coord_partial_write(cgfile, cgbase, cgzone, CGNS_ENUMV(RealSingle),
                "CoordinateY", &rmin, &rmax, &ycoord[n], &cgcoord) ||
            cg_coord_partial_write(cgfile, cgbase, cgzone, CGNS_ENUMV(RealSingle),
                "CoordinateZ", &rmin, &rmax, &zcoord[n], &cgcoord))
            cg_error_exit();
    }

    for (k = 0; k < NUM_RANDOM; k++) {
        rmin = irandom(1, nelems);
        rmax = irandom(1, nelems);
        if (rmin > rmax) {
            nr = rmin;
            rmin = rmax;
            rmax = nr;
        }
        n = (int)(rmin - 1) << 3;
        printf("elements %d -> %d\n", (int)rmin, (int)rmax);
        if (cg_elements_partial_write(cgfile, cgbase, cgzone,
                cgelems, rmin, rmax, &elements[n]))
            cg_error_exit();
    }

    for (k = 0; k < NUM_RANDOM; k++) {
        rmin = irandom(1, nfaces);
        rmax = irandom(1, nfaces);
        if (rmin > rmax) {
            nr = rmin;
            rmin = rmax;
            rmax = nr;
        }
        n = (int)(rmin - 1) << 2;
        rmin += nelems;
        rmax += nelems;
        get_parent((int)rmin, (int)rmax, nelems, nfaces);
        printf("faces %d -> %d\n", (int)rmin, (int)rmax);
        if (cg_elements_partial_write(cgfile, cgbase, cgzone,
                cgfaces, rmin, rmax, &faces[n]) ||
            cg_parent_data_partial_write(cgfile, cgbase, cgzone,
                cgfaces, rmin, rmax, ptmp))
            cg_error_exit();
    }

    for (k = 0; k < NUM_RANDOM; k++) {
        rmin = irandom(1, nnodes);
        rmax = irandom(1, nnodes);
        if (rmin > rmax) {
            nr = rmin;
            rmin = rmax;
            rmax = nr;
        }
        n = (int)rmin - 1;
        printf("field %d -> %d\n", (int)rmin, (int)rmax);
        if (cg_field_partial_write(cgfile, cgbase, cgzone, cgsol,
	        CGNS_ENUMV(RealSingle), "Field", &rmin, &rmax, &xcoord[n], &cgfld))
            cg_error_exit();
    }

#endif

    /* check the data */

    puts("checking the data");

    nn = 0;

    /* check coordinates */

    rmin = 1;
    rmax = nnodes;
    if (cg_coord_read(cgfile, cgbase, cgzone, "CoordinateX",
            CGNS_ENUMV(RealSingle), &rmin, &rmax, fbuf))
        cg_error_exit();
    for (np = 0, n = 0; n < nnodes; n++) {
        if (fbuf[n] != xcoord[n]) np++;
    }
    nn += np;
    if (np) printf("%d differences in CoordinateX\n", np);

    if (cg_coord_read(cgfile, cgbase, cgzone, "CoordinateY",
	    CGNS_ENUMV(RealSingle), &rmin, &rmax, fbuf))
        cg_error_exit();
    for (np = 0, n = 0; n < nnodes; n++) {
        if (fbuf[n] != ycoord[n]) np++;
    }
    nn += np;
    if (np) printf("%d differences in CoordinateY\n", np);

    if (cg_coord_read(cgfile, cgbase, cgzone, "CoordinateZ",
	    CGNS_ENUMV(RealSingle), &rmin, &rmax, fbuf))
        cg_error_exit();
    for (np = 0, n = 0; n < nnodes; n++) {
        if (fbuf[n] != zcoord[n]) np++;
    }
    nn += np;
    if (np) printf("%d differences in CoordinateZ\n", np);

    /* check elements */

    if (cg_section_read(cgfile, cgbase, cgzone, 1, name,
            &type, &is, &ie, &k, &n) ||
        cg_elements_read(cgfile, cgbase, cgzone, 1, ibuf, NULL))
        cg_error_exit();
    if (strcmp(name, "Elements") || type != CGNS_ENUMV(HEXA_8) || is != 1 ||
        ie != nelems || k != 0 || n != 0) {
        nn++;
        puts("differences in Elements");
    }
    for (np = 0, n = 0; n < 8*nelems; n++) {
        if (elements[n] != ibuf[n]) np++;
    }
    nn += np;
    if (np) printf("%d differences in Elements connectivity\n", np);

    /* check faces */

    if (cg_section_read(cgfile, cgbase, cgzone, 2, name,
            &type, &is, &ie, &k, &n) ||
        cg_elements_read(cgfile, cgbase, cgzone, 2, ibuf, pbuf))
        cg_error_exit();
    if (strcmp(name, "Faces") || type != CGNS_ENUMV(QUAD_4) || is != (nelems+1) ||
        ie != (nelems+nfaces) || k != 0 || n != 1) {
        nn++;
        puts("differences in Faces");
    }
    for (np = 0, n = 0; n < 4*nfaces; n++) {
        if (faces[n] != ibuf[n]) np++;
    }
    nn += np;
    if (np) printf("%d differences in Faces connectivity\n", np);

    for (np = 0, n = 0; n < 4*nfaces; n++) {
        if (parent[n] != pbuf[n]) np++;
    }
    nn += np;
    if (np) printf("%d differences in Faces parent data\n", np);

    /* check field */

    if (cg_field_read(cgfile, cgbase, cgzone, 1, "Field",
	    CGNS_ENUMV(RealSingle), &rmin, &rmax, fbuf))
        cg_error_exit();
    for (np = 0, n = 0; n < nnodes; n++) {
        if (fbuf[n] != xcoord[n]) np++;
    }
    nn += np;
    if (np) printf("%d differences in Field\n", np);

    if (nn == 0) puts("no differences");

#if NUM_RANDOM > 0

    /* do random checks */

    puts("doing random reads/checks");

    for (k = 0; k < NUM_RANDOM; k++) {
        rmin = irandom(1, nnodes);
        rmax = irandom(1, nnodes);
        if (rmin > rmax) {
            nr = rmin;
            rmin = rmax;
            rmax = nr;
        }
        printf("coordinates %d -> %d\n", (int)rmin, (int)rmax);
        n = (int)rmin - 1;
        np = 0;
        nn = (int)(rmax - rmin) + 1;
        if (cg_coord_read(cgfile, cgbase, cgzone, "CoordinateX",
	        CGNS_ENUMV(RealSingle), &rmin, &rmax, fbuf))
            cg_error_exit();
        for (i = 0; i < nn; i++) {
            if (fbuf[i] != xcoord[n+i]) np++;
        }

        if (cg_coord_read(cgfile, cgbase, cgzone, "CoordinateY",
	        CGNS_ENUMV(RealSingle), &rmin, &rmax, fbuf))
            cg_error_exit();
        for (i = 0; i < nn; i++) {
            if (fbuf[i] != ycoord[n+i]) np++;
        }

        if (cg_coord_read(cgfile, cgbase, cgzone, "CoordinateZ",
	        CGNS_ENUMV(RealSingle), &rmin, &rmax, fbuf))
            cg_error_exit();
        for (i = 0; i < nn; i++) {
            if (fbuf[i] != zcoord[n+i]) np++;
        }
        if (np) printf("%d differences in Coordinates\n", np);
    }

    for (k = 0; k < NUM_RANDOM; k++) {
        rmin = irandom(1, nelems);
        rmax = irandom(1, nelems);
        if (rmin > rmax) {
            nr = rmin;
            rmin = rmax;
            rmax = nr;
        }
        n = (int)(rmin - 1) << 3;
        nn = (int)(rmax - rmin + 1) << 3;
        printf("elements %d -> %d\n", (int)rmin, (int)rmax);
        if (cg_ElementPartialSize(cgfile, cgbase, cgzone, 1,
                rmin, rmax, &nr) ||
            cg_elements_partial_read(cgfile, cgbase, cgzone, 1,
                rmin, rmax, ibuf, NULL))
            cg_error_exit();
        if (nr != nn) puts("difference in element data size");
        for (np = 0, i = 0; i < nn; i++) {
            if (ibuf[i] != elements[n+i]) np++;
        }
        if (np) printf("%d differences in element connectivity\n", np);
    }

    for (k = 0; k < NUM_RANDOM; k++) {
        rmin = irandom(1, nfaces);
        rmax = irandom(1, nfaces);
        if (rmin > rmax) {
            nr = rmin;
            rmin = rmax;
            rmax = nr;
        }
        n = (int)(rmin - 1) << 2;
        nn = (int)(rmax - rmin + 1) << 2;
        rmin += nelems;
        rmax += nelems;
        get_parent((int)rmin, (int)rmax, nelems, nfaces);
        printf("faces %d -> %d\n", (int)rmin, (int)rmax);
        if (cg_ElementPartialSize(cgfile, cgbase, cgzone, 2,
                rmin, rmax, &nr) ||
            cg_elements_partial_read(cgfile, cgbase, cgzone, 2,
                rmin, rmax, ibuf, pbuf))
            cg_error_exit();
        if (nr != nn) puts("difference in face data size");
        for (np = 0, i = 0; i < nn; i++) {
            if (ibuf[i] != faces[n+i]) np++;
        }
        if (np) printf("%d differences in face connectivity\n", np);
        for (np = 0, i = 0; i < nn; i++) {
            if (pbuf[i] != ptmp[i]) np++;
        }
        if (np) printf("%d differences in face parent data\n", np);
    }

    for (k = 0; k < NUM_RANDOM; k++) {
        rmin = irandom(1, nnodes);
        rmax = irandom(1, nnodes);
        if (rmin > rmax) {
            nr = rmin;
            rmin = rmax;
            rmax = nr;
        }
        n = (int)rmin - 1;
        nn = (int)(rmax - rmin) + 1;
        printf("field %d -> %d\n", (int)rmin, (int)rmax);
        if (cg_field_read(cgfile, cgbase, cgzone, 1, "Field",
	        CGNS_ENUMV(RealSingle), &rmin, &rmax, fbuf))
            cg_error_exit();
        for (np = 0, i = 0; i < nn; i++) {
            if (fbuf[i] != xcoord[n+i]) np++;
        }
        if (np) printf("%d differences in field data\n", np);
    }

#endif
    free (xcoord);

    puts("deleting Elements and Faces and creating Mixed");

    /* delete sections and create as mixed */

    if (cg_goto(cgfile, cgbase, "Zone_t", 1, NULL) ||
        cg_delete_node("Elements") || cg_delete_node("Faces"))
        cg_error_exit();

    if (cg_section_partial_write(cgfile, cgbase, cgzone, "Mixed",
	    CGNS_ENUMV(MIXED), (cgsize_t)1, (cgsize_t)(nelems + nfaces),
	    0, &cgsect))
        cg_error_exit();

    /* create mixed element connectivity */

    nn = (nelems << 3) + nelems + (nfaces << 2) + nfaces;
    ptmp = (cgsize_t *) malloc (2 * nn * sizeof(cgsize_t));

    offsets = (cgsize_t *) malloc ((nelems+nfaces+1)* sizeof(cgsize_t));
    offsets[0] = 0;

    i = j = n = l = 0;
    for (nf = 0; nf < nelems; nf++) {
        ptmp[n++] = CGNS_ENUMV(QUAD_4);
        for (k = 0; k < 4; k++)
            ptmp[n++] = faces[j++];
        offsets[l+1] = offsets[l] + 5;
        l++;
        ptmp[n++] = CGNS_ENUMV(HEXA_8);
        for (k = 0; k < 8; k++)
            ptmp[n++] = elements[i++];
        offsets[l+1] = offsets[l] + 9;
        l++;
    }
    while (nf++ < nfaces) {
        ptmp[n++] = CGNS_ENUMV(QUAD_4);
        for (k = 0; k < 4; k++)
            ptmp[n++] = faces[j++];
        offsets[l+1] = offsets[l] + 5;
        l++;
    }

    free (elements);
    elements = ptmp;
    ibuf = elements + nn;

    /* create parent data */

    np = nelems + nfaces;
    nn = np << 2;
    ptmp = (cgsize_t *) malloc (3 * nn * sizeof(cgsize_t));

    for (n = 0; n < nfaces; n++)
        parent[n] <<= 1;

    for (n = 0; n < nn; n++)
        ptmp[n] = 0;
    for (n = 0, j = 0; j < 4; j++) {
        k = j * np;
        for (i = 0; i < nelems; i++) {
            ptmp[k] = parent[n++];
            k += 2;
        }
        while (i++ < nfaces)
            ptmp[k++] = parent[n++];
    }

    free(faces);
    parent = ptmp;
    ptmp = parent + nn;
    pbuf = ptmp + nn;

    rmin = 2 * nelems + 1;
    rmax = np;
    n = mixed_offset((int)rmin, nelems);
    get_parent((int)rmin, (int)rmax, 0, np);

    printf("mixed %d -> %d\n", (int)rmin, (int)rmax);
    if (cg_poly_elements_partial_write(cgfile, cgbase, cgzone,
            cgsect, rmin, rmax, &elements[n], &offsets[rmin-1]) ||
        cg_parent_data_partial_write(cgfile, cgbase, cgzone,
            cgsect, rmin, rmax, ptmp))
        cg_error_exit();

    printf("mixed %d -> %d (2 at a time)\n", 1, nelems << 1);
    for (i = 0; i < nelems; i++) {
        rmin = (i << 1) + 1;
        rmax = rmin + 1;
        n = mixed_offset((int)rmin, nelems);
        get_parent((int)rmin, (int)rmax, 0, np);
        if (cg_poly_elements_partial_write(cgfile, cgbase, cgzone,
                cgsect, rmin, rmax, &elements[n], &offsets[rmin-1]) ||
            cg_parent_data_partial_write(cgfile, cgbase, cgzone,
                cgsect, rmin, rmax, ptmp))
            cg_error_exit();
    }

#if NUM_RANDOM > 0

    /* do random writes */

    puts("doing random writes");

    for (k = 0; k < NUM_RANDOM; k++) {
        rmin = irandom(1, np);
        rmax = irandom(1, np);
        if (rmin > rmax) {
            nr = rmin;
            rmin = rmax;
            rmax = nr;
        }
        n = mixed_offset((int)rmin, nelems);
        get_parent((int)rmin, (int)rmax, 0, np);
        printf("mixed %d -> %d\n", (int)rmin, (int)rmax);
        if (cg_poly_elements_partial_write(cgfile, cgbase, cgzone,
                cgsect, rmin, rmax, &elements[n], &offsets[rmin-1]) ||
            cg_parent_data_partial_write(cgfile, cgbase, cgzone,
                cgsect, rmin, rmax, ptmp))
            cg_error_exit();
    }

#endif

    puts("checking the data");

    if (cg_section_read(cgfile, cgbase, cgzone, cgsect, name,
            &type, &is, &ie, &k, &n) ||
        cg_poly_elements_read(cgfile, cgbase, cgzone, cgsect, ibuf, offsets, pbuf))
        cg_error_exit();
    if (strcmp(name, "Mixed") || type != CGNS_ENUMV(MIXED) || is != 1 ||
        ie != np || k != 0 || n != 1) {
        puts("differences in Mixed");
    }
    nn = mixed_offset(np, nelems);
    for (i = 0, n = 0; n < nn; n++) {
        if (elements[n] != ibuf[n]) i++;
    }
    if (i) printf("%d differences in Mixed connectivity\n", i);

    nn = (nelems + nfaces) << 2;
    for (i = 0, n = 0; n < nn; n++) {
        if (parent[n] != pbuf[n]) i++;
    }
    if (i) printf("%d differences in Mixed parent data\n", i);

#if NUM_RANDOM > 0

    /* do random checks */

    puts("doing random reads/checks");

    for (k = 0; k < NUM_RANDOM; k++) {
        rmin = irandom(1, np);
        rmax = irandom(1, np);
        if (rmin > rmax) {
            nr = rmin;
            rmin = rmax;
            rmax = nr;
        }
        n = mixed_offset((int)rmin, nelems);
        nn = mixed_offset((int)(rmax + 1), nelems) - n;
        get_parent((int)rmin, (int)rmax, 0, np);
        printf("mixed %d -> %d\n", (int)rmin, (int)rmax);
        if (cg_ElementPartialSize(cgfile, cgbase, cgzone, cgsect,
                rmin, rmax, &nr) ||
            cg_poly_elements_partial_read(cgfile, cgbase, cgzone, cgsect,
                rmin, rmax, ibuf, offsets, pbuf))
            cg_error_exit();
        if (nr != nn) puts("difference in mixed data size");
        for (nf = 0, i = 0; i < nn; i++) {
            if (ibuf[i] != elements[n+i]) nf++;
        }
        if (nf) printf("%d differences in mixed connectivity\n", nf);
        nn = (int)(rmax - rmin + 1) << 2;
        for (nf = 0, i = 0; i < nn; i++) {
            if (pbuf[i] != ptmp[i]) nf++;
        }
        if (nf) printf("%d differences in mixed parent data\n", nf);
    }

#endif

    puts ("closing file");
    cg_close (cgfile);
    free (elements);
    free (offsets);
    free (parent);

    test_mixed_shrink(0);
    test_mixed_shrink(100);
    test_mixed_shrink_reserved();
    test_mixed_shrink_middle();
    test_ngon_shrink_middle();

    return 0;
}

