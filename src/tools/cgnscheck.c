/*
 * cgnscheck.c - check CGNS file
 */

#include <stdio.h>
#include <string.h>
#include <stdarg.h>
#include <stdlib.h>
#include <ctype.h>
#include <math.h>
#ifdef _WIN32
# include <io.h>
# define access _access
# define unlink _unlink
#else
# include <unistd.h>
#endif
#include "getargs.h"
#include "hash.h"
#include "cgnslib.h"
#include "cgns_header.h"
#include "cgnames.h"
#include "cgns_io.h"

#if !defined(CGNS_VERSION) || CGNS_VERSION < 3100
# error You need at least CGNS Version 3.1
#endif

#define USE_MID_NODES

/* Tolerance for validating parametric coordinates against the standard reference
 * element (corners at ±1 or 0/1 depending on element type). All checks in
 * check_element_nodes_ordering() and compareValuesFloat() use this value. */
#define CG_HO_PARAM_COORD_TOL 1.e-06

#if CG_SIZEOF_SIZE == 32
#define CG_ABS abs
#else
#define CG_ABS llabs
#endif

static int FileVersion;
static int LibraryVersion = CGNS_VERSION;

static int verbose = 0;
static int nwarn = 0, nerr = 0, totwarn = 0;
static int dowarn = 3, doerr = 1;
/* Strict CPEX-0045 validation: promotes soft-checks to hard errors.
 * Enabled with -s on the command line. */
static int strict_cpex45 = 0;
static int cgnsfn, cgnsbase, cgnszone, cgnsparticle;

static int CellDim, PhyDim;
static int BaseClass;
static int *pBaseUnits, BaseUnits[9];

static int BaseIter;
static int NumSteps;

typedef struct {
    float x, y, z;
} VERTEX;

typedef struct {
    cgsize_t e1, e2;
    int f1, f2;
    int nnodes;
    cgsize_t *nodes;
} FACE;

typedef struct {
    char name[33];
    CGNS_ENUMT(ElementType_t) type;
    cgsize_t is, ie;
    int ib;
    cgsize_t nv, ns, ne, nn;
    cgsize_t *elements;
    cgsize_t datasize;   /* number of entries allocated at *elements, from
                          * cg_ElementDataSize(); used to bounds-check a
                          * file-supplied ElementStartOffset before it is
                          * used to index *elements (see ho_section_size). */
    cgsize_t *offsets;
    cgsize_t *parent;
    int rind[2];
    int invalid;
} ELEMSET;

typedef struct {
    char name[33];
    CGNS_ENUMT(ZoneType_t) type;
    int idim;
    cgsize_t dims[3][3];
    cgsize_t nnodes;
    cgsize_t maxnode;
    int dataclass;
    int *punits, units[9];
    int nsets;
    cgsize_t nv, ns, ne, nn;
    ELEMSET *sets;
    HASH *faces;
    cgsize_t nextnodes;
    cgsize_t *extnodes;
} ZONE;

static int MaxZones = 0;
static int NumZones = 0;
static ZONE *Zones;

typedef char CGNSNAME[33];

static int MaxFamily = 0;
static int NumFamily = 0;
static CGNSNAME *Family;

static int MaxFlowSolution = 0;
static int NumFlowSolution = 0;
static CGNSNAME *FlowSolution;

static int MaxGridCoordinate = 0;
static int NumGridCoordinate = 0;
static CGNSNAME *GridCoordinate;

static int MaxArbitraryGrid = 0;
static int NumArbitraryGrid = 0;
static CGNSNAME *ArbitraryGrid;

static int MaxRigidGrid = 0;
static int NumRigidGrid = 0;
static CGNSNAME *RigidGrid;

static int MaxZoneConn = 0;
static int NumZoneConn = 0;
static CGNSNAME *ZoneConn;

static int MaxZoneSubReg = 0;
static int NumZoneSubReg = 0;
static CGNSNAME *ZoneSubReg;

typedef struct {
    char name[33];
    cgsize_t nparticles;
    int dataclass;
    int *punits, units[9];
} PARTICLE_ZONE;

static int MaxParticleZone = 0;
static int NumParticleZone = 0;
static PARTICLE_ZONE *ParticleZone;

static int MaxParticleSolution = 0;
static int NumParticleSolution = 0;
static CGNSNAME *ParticleSolution;

static int MaxParticleCoordinate = 0;
static int NumParticleCoordinate = 0;
static CGNSNAME *ParticleCoordinate;

/* command line options */

static char options[] = "vVuUw:es";

static char *usgmsg[] = {
    "usage  : cgnscheck [options] CGNSfile [CGNSoutfile]",
    "options:",
    "   -v        : verbose output",
    "   -V        : more verbose - print descriptors",
    "   -u        : update CGNS file to CGNS Library Version and check",
    "   -U        : update CGNS file to CGNS Library Version only",
    "   -w<level> : warning level output (0 to 3)",
    "   -e        : don't print error",
    "   -s        : strict CPEX-0045 high-order validation",
    "",
    "exit status: 0 if the file passed (warnings allowed), 1 if errors were",
    "             found or the file could not be read",
    NULL
};

/*----------------------------------------------------------------------*/

static void warning (int level, char *format, ...)
{
    va_list arg;
    if (level <= dowarn) {
        va_start (arg, format);
        printf ("WARNING:");
        vprintf (format, arg);
        va_end(arg);
        putchar ('\n');
        /* Stdout is fully buffered once redirected (as ctest does), so a
         * process that hangs after this point would otherwise leave no trace
         * in the captured log.  Flushing here makes every diagnostic visible
         * up to wherever execution actually stops. */
        fflush (stdout);
        nwarn++;
    }
    totwarn++;
}

static void error (char *format, ...)
{
    va_list arg;
    if (doerr) {
        va_start (arg, format);
        printf ("ERROR:");
        vprintf (format, arg);
        va_end(arg);
        putchar ('\n');
        fflush (stdout);   /* see warning() above */
    }
    nerr++;
}

static void error_exit(char *func)
{
    printf("CGNSlib ERROR:");
    if (func != NULL && *func)
        printf("%s:", func);
    printf("%s\n", cg_get_error());
    exit(1);
}

static void fatal_error (char *format, ...)
{
    va_list arg;

    fflush(stdout);
    va_start (arg, format);
    fprintf (stderr, "INTERNAL ERROR:");
    vfprintf (stderr, format, arg);
    va_end(arg);
    exit(1);
}

/*----------------------------------------------------------------------*/

static void create_names (int cnt, int *maxcnt, CGNSNAME **namelist)
{
    CGNSNAME *names = *namelist;

    if (cnt > *maxcnt) {
        if (*maxcnt)
            names = (CGNSNAME *) realloc (names, cnt * sizeof(CGNSNAME));
        else
            names = (CGNSNAME *) malloc (cnt * sizeof(CGNSNAME));
        if (names == NULL)
            fatal_error ("malloc failed for cgns name list\n");
        *maxcnt = cnt;
        *namelist = names;
    }
}

/*=======================================================================*/

#define MAX_GOTO_DEPTH CG_MAX_GOTO_DEPTH

static char goLabel[MAX_GOTO_DEPTH][33];
static int goIndex[MAX_GOTO_DEPTH];
static int goDepth = 0;

/*-----------------------------------------------------------------------*/

static void goto_node ()
{
    int n, ier;
    char *labels[MAX_GOTO_DEPTH];

    for (n = 0; n < goDepth; n++)
        labels[n] = goLabel[n];
    ier = cg_golist (cgnsfn, cgnsbase, goDepth, labels, goIndex);
    if (ier) error_exit ("cg_golist");
}

/*-----------------------------------------------------------------------*/

static void go_absolute (char *dsname, ...)
{
    int num;
    char *name = dsname;
    va_list arg;

    va_start (arg, dsname);
    goDepth = 0;
    while (name != NULL) {
        num = va_arg (arg, int);
        if (goDepth == MAX_GOTO_DEPTH)
            fatal_error("maximum depth of goto exceeded\n");
        strncpy (goLabel[goDepth], name, 32);
        goLabel[goDepth][32] = 0;
        goIndex[goDepth] = num;
        goDepth++;
        name = va_arg (arg, char *);
    }
    va_end (arg);
    goto_node();
}

/*-----------------------------------------------------------------------*/

static void go_relative (char *dsname, ...)
{
    int num;
    char *name = dsname;
    va_list arg;

    va_start (arg, dsname);
    while (name != NULL) {
        num = va_arg (arg, int);
        if (num < 1) break;
        if (0 == strcmp (name, "..")) {
            goDepth -= num;
            if (goDepth < 0) goDepth = 0;
        }
        else if (strcmp (name, ".")) {
            if (goDepth == MAX_GOTO_DEPTH)
                fatal_error("maximum depth of goto exceeded\n");
            strncpy (goLabel[goDepth], name, 32);
            goLabel[goDepth][32] = 0;
            goIndex[goDepth++] = num;
        }
        name = va_arg (arg, char *);
    }
    va_end (arg);
    goto_node();
}

/*=======================================================================*/

static int check_node (char *label)
{
    int nchild;
    double pid, *ids;

    if (cgi_posit_id (&pid)) return CG_ERROR;
    if (cgi_get_nodes (pid, label, &nchild, &ids)) return CG_ERROR;
    if (nchild) {
        cg_free (ids);
        return CG_OK;
    }
    return CG_NODE_NOT_FOUND;
}

/*-----------------------------------------------------------------------*/

static int read_gridlocation (CGNS_ENUMT(GridLocation_t) *location)
{
    int ierr = check_node ("GridLocation_t");
    if (ierr == CG_OK)
        return cg_gridlocation_read (location);
    *location = CGNS_ENUMV(Vertex);
    return ierr;
}

/*-----------------------------------------------------------------------*/

static int read_ordinal (int *ordinal)
{
    int ierr = check_node ("Ordinal_t");
    if (ierr == CG_OK)
        return cg_ordinal_read (ordinal);
    return ierr;
}

/*-----------------------------------------------------------------------*/

static int read_rind (int *rind)
{
    int ierr = check_node ("Rind_t");
    if (ierr == CG_OK)
        return cg_rind_read (rind);
    return ierr;
}

/*-----------------------------------------------------------------------*/

static int check_interpolants (void)
{
    int n, na, ndim;
    cgsize_t dims[12];
    CGNS_ENUMT(DataType_t) dtype;
    char name[33];

    if (cg_narrays (&na)) error_exit ("cg_narrays");
    for (n = 1; n <= na; n++) {
        if (cg_array_info (n, name, &dtype, &ndim, dims))
            error_exit ("cg_array_info");
        if (0 == strcmp (name, "InterpolantsDonor")) return 1;
    }
    return 0;
}

/*=======================================================================*/

static char *temporary_file (char *basename)
{
    char *p, *temp;
    int n;

    if (basename == NULL || !*basename)
        basename = "cgnstmpfile";
    n = (int)strlen (basename);
    temp = (char *) malloc (n + 10);
    if (temp == NULL)
        fatal_error("malloc failed for temp filename\n");
    sprintf (temp, "%s.tmp", basename);
    p = temp + strlen(temp);
    for (n = 0; n < 1000; n++) {
        sprintf (p, "%3.3d~", n);
        if (access (temp, 0)) return temp;
    }
    fatal_error("failed to create temporary filename\n");
    return NULL;
}

/*-----------------------------------------------------------------------*/

static void copy_file (char *oldfile, char *newfile)
{
    int c;
    FILE *oldfp, *newfp;

    if (NULL == (oldfp = fopen (oldfile, "rb")))
        fatal_error("error opening input file for reading\n");
    if (NULL == (newfp = fopen (newfile, "w+b"))) {
        fclose (oldfp);
        fatal_error("error opening output file for writing\n");
    }
    while (EOF != (c = getc (oldfp)))
        putc (c, newfp);
    fclose (oldfp);
    fclose (newfp);
}

/*-----------------------------------------------------------------------*/

static char *update_version (char *cgnsfile, char *outfile)
{
    char *tempfile;
    float file_version;

    if (verbose) {
        puts ("checking file version");
        fflush (stdout);
    }
    if (cg_open (cgnsfile, CG_MODE_READ, &cgnsfn) ||
        cg_version (cgnsfn, &file_version) ||
        cg_close (cgnsfn))
        cg_error_exit ();
    if (LibraryVersion <= (int)(file_version * 1000.0 + 0.5)) {
        puts ("file version is current");
        return cgnsfile;
    }
    if (verbose) {
        printf ("creating a working copy of %s\n", cgnsfile);
        fflush (stdout);
    }
    tempfile = temporary_file (cgnsfile);
    copy_file (cgnsfile, tempfile);
    if (verbose) {
        printf ("updating version number for %s\n", tempfile);
        fflush (stdout);
    }
    if (cg_open (tempfile, CG_MODE_MODIFY, &cgnsfn) || cg_close (cgnsfn)) {
        unlink (tempfile);
        cg_error_exit ();
    }
    if (NULL == outfile || !*outfile) outfile = cgnsfile;
    if (verbose) {
        printf ("renaming %s -> %s\n", tempfile, outfile);
        fflush (stdout);
    }
    unlink (outfile);
    if (rename (tempfile, outfile))
        fatal_error("rename %s -> %s failed\n", tempfile, outfile);
    free (tempfile);
    return outfile;
}

/*===================================================================*/

static int sort_nodes (const void *nodes1, const void *nodes2)
{
    cgsize_t n1 = *((cgsize_t *)nodes1);
    cgsize_t n2 = *((cgsize_t *)nodes2);
    if (n1 == n2) return 0;
    return (n1 > n2 ? 1 : -1);
}

/*-------------------------------------------------------------------*/

static int compare_faces (void *v1, void *v2)
{
    int i;
    FACE *f1 = (FACE *)v1;
    FACE *f2 = (FACE *)v2;

    if (f1->nnodes != f2->nnodes)
        return (f1->nnodes - f2->nnodes);
    for (i = 0; i < f1->nnodes; i++) {
        if (f1->nodes[i] != f2->nodes[i])
            return (int)(f1->nodes[i] - f2->nodes[i]);
    }
    return (0);
}

/*-------------------------------------------------------------------*/

static size_t hash_face (void *v)
{
    FACE *f = (FACE *)v;
    int n;
    size_t hash = 0;

    for (n = 0; n < f->nnodes; n++)
        hash += (size_t)f->nodes[n];
    return (hash);
}

/*-----------------------------------------------------------------------*/

static cgsize_t find_extnode (ZONE *z, cgsize_t node)
{
    cgsize_t lo = 0, hi = z->nextnodes - 1, mid;

    if (node == z->extnodes[lo]) return node;
    if (node == z->extnodes[hi]) return node;
    while (lo <= hi) {
        mid = (lo + hi) >> 1;
        if (node == z->extnodes[mid]) return node;
        if (node < z->extnodes[mid])
            hi = mid - 1;
        else
            lo = mid + 1;
    }

    return 0;
}

/*-----------------------------------------------------------------------*/

static size_t get_maxnode (void *vface, void *vmaxnode)
{
    FACE *face = (FACE *)vface;

    if (face->e2 == 0) {
        int n;
        cgsize_t *maxnode = (cgsize_t *)vmaxnode;
        for (n = 0; n < face->nnodes; n++) {
            if (*maxnode < face->nodes[n]) *maxnode = face->nodes[n];
        }
    }
    return 0;
}

/*-----------------------------------------------------------------------*/

static size_t get_extnodes (void *vface, void *vnodes)
{
    FACE *face = (FACE *)vface;

    if (face->e2 == 0) {
        int n;
        cgsize_t *nodes = (cgsize_t *)vnodes;
        for (n = 0; n < face->nnodes; n++)
            nodes[face->nodes[n]-1] = 1;
    }
    return 0;
}

/*-------------------------------------------------------------------*/

static int element_dimension (CGNS_ENUMT(ElementType_t) elemtype)
{
    switch (elemtype) {
        case CGNS_ENUMV(NODE):
            return 0;
        case CGNS_ENUMV(BAR_2):
        case CGNS_ENUMV(BAR_3):
        case CGNS_ENUMV(BAR_4):
        case CGNS_ENUMV(BAR_5):
            return 1;
        case CGNS_ENUMV(TRI_3):
        case CGNS_ENUMV(TRI_6):
        case CGNS_ENUMV(TRI_9):
        case CGNS_ENUMV(TRI_12):
        case CGNS_ENUMV(TRI_15):
        case CGNS_ENUMV(TRI_10):
        case CGNS_ENUMV(QUAD_4):
        case CGNS_ENUMV(QUAD_8):
        case CGNS_ENUMV(QUAD_9):
        case CGNS_ENUMV(QUAD_12):
        case CGNS_ENUMV(QUAD_16):
        case CGNS_ENUMV(QUAD_P4_16):
        case CGNS_ENUMV(QUAD_25):
        case CGNS_ENUMV(NGON_n):
            return 2;
        case CGNS_ENUMV(TETRA_4):
        case CGNS_ENUMV(TETRA_10):
        case CGNS_ENUMV(TETRA_16):
        case CGNS_ENUMV(TETRA_20):
        case CGNS_ENUMV(TETRA_22):
        case CGNS_ENUMV(TETRA_34):
        case CGNS_ENUMV(TETRA_35):
        case CGNS_ENUMV(PYRA_5):
        case CGNS_ENUMV(PYRA_13):
        case CGNS_ENUMV(PYRA_14):
        case CGNS_ENUMV(PYRA_21):
        case CGNS_ENUMV(PYRA_29):
        case CGNS_ENUMV(PYRA_30):
        case CGNS_ENUMV(PYRA_P4_29):
        case CGNS_ENUMV(PYRA_50):
        case CGNS_ENUMV(PYRA_55):
        case CGNS_ENUMV(PENTA_6):
        case CGNS_ENUMV(PENTA_15):
        case CGNS_ENUMV(PENTA_18):
        case CGNS_ENUMV(PENTA_24):
        case CGNS_ENUMV(PENTA_38):
        case CGNS_ENUMV(PENTA_40):
        case CGNS_ENUMV(PENTA_33):
        case CGNS_ENUMV(PENTA_66):
        case CGNS_ENUMV(PENTA_75):
        case CGNS_ENUMV(HEXA_8):
        case CGNS_ENUMV(HEXA_20):
        case CGNS_ENUMV(HEXA_27):
        case CGNS_ENUMV(HEXA_32):
        case CGNS_ENUMV(HEXA_56):
        case CGNS_ENUMV(HEXA_64):
        case CGNS_ENUMV(HEXA_44):
        case CGNS_ENUMV(HEXA_98):
        case CGNS_ENUMV(HEXA_125):
        case CGNS_ENUMV(NFACE_n):
            return 3;
        default:
            break;
    }
    return -1;
}

/*-----------------------------------------------------------------------*/

static int valid_face (ZONE *z, cgsize_t elem)
{
    int ns;
    int nn;
    cgsize_t n, ne, *pe, *po;
    CGNS_ENUMT(ElementType_t) type;

    for (ns = 0; ns < z->nsets; ns++) {
        if (z->sets[ns].invalid || z->sets[ns].ns == 0) continue;
        if (elem >= z->sets[ns].is && elem <= z->sets[ns].ie) {
            type = z->sets[ns].type;
            pe = z->sets[ns].elements;
            po = z->sets[ns].offsets;
            ne = elem - z->sets[ns].is;
            if (type == CGNS_ENUMV(NGON_n)) {
                nn = (int)(po[ne+1] - po[ne]);
                return (nn < 3 ? 0 : 1);
            }
            if (type == CGNS_ENUMV(MIXED)) {
                for (n = 0; n < ne; n++) {
                    type = (CGNS_ENUMT(ElementType_t))*pe++;
                    if (FileVersion < 3200 &&
                        type >= CGNS_ENUMV(NGON_n)) {
                        nn = (int)(type - CGNS_ENUMV(NGON_n));
                    }
                    else {
                        if (cg_npe (type, &nn) || nn <= 0) return 0;
                    }
                    pe += nn;
                }
                type = (CGNS_ENUMT(ElementType_t))*pe;
                if (FileVersion < 3200 && type >= CGNS_ENUMV(NGON_n))
                    return type < CGNS_ENUMV(NGON_n)+3 ? 0 : 1;
            }
            if (type >= CGNS_ENUMV(TRI_3) &&
                type <= CGNS_ENUMV(QUAD_9)) return 1;
            if (type >= CGNS_ENUMV(TRI_9) &&
                type <= CGNS_ENUMV(QUAD_16)) return 1;
            if (type >= CGNS_ENUMV(TRI_12) &&
                type <= CGNS_ENUMV(QUAD_25)) return 1;
            return 0;
        }
    }
    return 0;
}

/*-----------------------------------------------------------------------*/

static cgsize_t *find_element (ZONE *z, cgsize_t elem, int *dim, int *nnodes)
{
    int ns;
    int nn=0;
    cgsize_t ne, *nodes, *offsets;
    CGNS_ENUMT(ElementType_t) type;
    for (ns = 0; ns < z->nsets; ns++) {
        if (z->sets[ns].invalid) continue;
        if (elem >= z->sets[ns].is && elem <= z->sets[ns].ie) {
            ne = elem - z->sets[ns].is;
            nodes = z->sets[ns].elements;
            offsets = z->sets[ns].offsets;
            type = z->sets[ns].type;
            if (type == CGNS_ENUMV(NGON_n)) {
                *nnodes = (int)(offsets[ne+1] - offsets[ne]);
                nodes += (offsets[ne] - offsets[0]);
                *dim = 2;
                return nodes;
            }
            if (type == CGNS_ENUMV(NFACE_n)) {
                *nnodes = (int)(offsets[ne+1] - offsets[ne]);
                nodes += (offsets[ne] - offsets[0]);
                *dim = 3;
                return nodes;
            }
            if (type == CGNS_ENUMV(MIXED)) {
                type = (CGNS_ENUMT(ElementType_t))*nodes++;
                if (FileVersion < 3200 &&
                   type >= CGNS_ENUMV(NGON_n)) {
                   nn = (int)(type - CGNS_ENUMV(NGON_n));
                }
                else {
                    if (cg_npe (type, &nn) || nn <= 0)
                    return NULL;
                }
                while (ne-- > 0) {
                    nodes += nn;
                    type = (CGNS_ENUMT(ElementType_t))*nodes++;
                    if (FileVersion < 3200 &&
                        type >= CGNS_ENUMV(NGON_n)) {
                        nn = (int)(type - CGNS_ENUMV(NGON_n));
                    }
                    else {
                        if (cg_npe (type, &nn) || nn <= 0)
                            return NULL;
                    }
                }
            }
            else {
                cg_npe (type, &nn);
                if (nn <= 0) return NULL;
                nodes += (nn * ne);
            }
            switch (type) {
                case CGNS_ENUMV(NODE):
                    *dim = 0;
                    break;
                case CGNS_ENUMV(BAR_2):
                case CGNS_ENUMV(BAR_3):
                case CGNS_ENUMV(BAR_4):
                case CGNS_ENUMV(BAR_5):
                    *dim = 1;
                    break;
                case CGNS_ENUMV(TRI_3):
                case CGNS_ENUMV(TRI_6):
                case CGNS_ENUMV(TRI_9):
                case CGNS_ENUMV(TRI_10):
                case CGNS_ENUMV(TRI_12):
                case CGNS_ENUMV(TRI_15):
                case CGNS_ENUMV(QUAD_4):
                case CGNS_ENUMV(QUAD_8):
                case CGNS_ENUMV(QUAD_9):
                case CGNS_ENUMV(QUAD_12):
                case CGNS_ENUMV(QUAD_16):
                case CGNS_ENUMV(QUAD_P4_16):
                case CGNS_ENUMV(QUAD_25):
                    *dim = 2;
                    break;
                case CGNS_ENUMV(TETRA_35):
                    nn--;
                    *dim = 3;
                    break;
                case CGNS_ENUMV(PYRA_30):
                    nn--;
                    *dim = 3;
                    break;
                case CGNS_ENUMV(PYRA_55):
                    nn -=5;
                    *dim = 3;
                    break;
                case CGNS_ENUMV(PENTA_40):
                    nn -= 2;
                    *dim = 3;
                    break;
                case CGNS_ENUMV(PENTA_75):
                    nn -= 9;
                    *dim = 3;
                    break;
                case CGNS_ENUMV(HEXA_64):
                    nn -= 8;
                    *dim = 3;
                    break;
                case CGNS_ENUMV(HEXA_125):
                    nn -= 27;
                    *dim = 3;
                    break;
               default:
                    *dim = 3;
                    break;
            }
#ifndef USE_MID_NODES
            switch (type) {
                case CGNS_ENUMV(TRI_10):
                case CGNS_ENUMV(QUAD_9):
                case CGNS_ENUMV(PYRA_14):
                    nn--;
                    break;
                case CGNS_ENUMV(TRI_15):
                case CGNS_ENUMV(PENTA_18):
                    nn -= 3;
                    break;
                case CGNS_ENUMV(QUAD_16):
                case CGNS_ENUMV(TETRA_20):
                    nn -= 4;
                    break;
                case CGNS_ENUMV(HEXA_27):
                    nn -= 6;
                    break;
                case CGNS_ENUMV(PYRA_29):
                case CGNS_ENUMV(PYRA_30):
                    nn -= 8;
                    break;
                case CGNS_ENUMV(QUAD_25):
                    nn -= 9;
                    break;
                case CGNS_ENUMV(TETRA_34):
                case CGNS_ENUMV(TETRA_35):
                     nn -= 12;
                     break;
                case CGNS_ENUMV(PENTA_38):
                case CGNS_ENUMV(PENTA_40):
                    nn -= 14;
                    break;
                case CGNS_ENUMV(PYRA_50):
                case CGNS_ENUMV(PYRA_55):
                    nn -= 21;
                    break;
                case CGNS_ENUMV(HEXA_56):
                case CGNS_ENUMV(HEXA_64):
                    nn -= 24;
                    break;
                case CGNS_ENUMV(PENTA_66):
                case CGNS_ENUMV(PENTA_75):
                    nn -= 33;
                    break;
                case CGNS_ENUMV(HEXA_98):
                case CGNS_ENUMV(HEXA_125):
                    nn -= 54;
                    break;
            }
#endif
            *nnodes = nn;
            return nodes;
        }
    }
    return NULL;
}

/*-----------------------------------------------------------------------*/

static FACE *new_face (int nnodes, cgsize_t *nodes)
{
    FACE *f = (FACE *) malloc (sizeof(FACE) + nnodes * sizeof(cgsize_t));
    if (f == NULL)
        fatal_error("malloc failed for a new face\n");
    f->e1 = f->e2 = 0;
    f->f1 = f->f2 = 0;
    f->nnodes = nnodes;
    f->nodes = (cgsize_t *)(f + 1);
    if (nodes != NULL) {
        int n;
        for (n = 0; n < nnodes; n++)
            f->nodes[n] = nodes[n];
        qsort (f->nodes, f->nnodes, sizeof(cgsize_t), sort_nodes);
    }
    return f;
}

/*-------------------------------------------------------------------*/

static int compareValuesFloat(float val1, float val2) {

  int ret = 1;
  if (fabs((double)val1 - (double)val2) > CG_HO_PARAM_COORD_TOL) {
    ret = 0;
  }
  return ret;
}

/*-------------------------------------------------------------------*/

static int tetra_4[4][4] = {
    {3, 0, 2, 1},
    {3, 0, 1, 3},
    {3, 1, 2, 3},
    {3, 2, 0, 3}
};
static int tetra_10[4][7] = {
    {6, 0, 6, 2, 5, 1, 4},
    {6, 0, 4, 1, 8, 3, 7},
    {6, 1, 5, 2, 9, 3, 8},
    {6, 2, 6, 0, 7, 3, 9}
};
static int tetra_16[4][10] = {
    {9, 0, 9, 8, 2, 7, 6, 1, 5, 4},
    {9, 0, 4, 5, 1, 12, 13, 3, 11, 10},
    {9, 1, 6, 7, 2, 14, 15, 3, 13, 12},
    {9, 2, 8, 9, 0, 10, 11, 3, 15, 14}
};
static int tetra_20[4][11] = {
    {10, 0, 9, 8, 2, 7, 6, 1, 5, 4, 16},
    {10, 0, 4, 5, 1, 12, 13, 3, 11, 10, 17},
    {10, 1, 6, 7, 2, 14, 15, 3, 13, 12, 18},
    {10, 2, 8, 9, 0, 10, 11, 3, 15, 14, 19}
};
static int tetra_22[4][13] = {
    {12, 0, 12, 11, 10, 2, 9, 8, 7, 1, 6, 5, 4},
    {12, 0, 4, 5, 6, 1, 16, 17, 18, 3, 15, 14, 13},
    {12, 1, 7, 8, 9, 2, 19, 20, 21, 3, 18, 17, 16},
    {12, 2, 10, 11, 12, 0, 13, 14, 15, 3, 21, 20, 19}
};
static int tetra_34[4][16] = {
    {15, 0, 12, 11, 10, 2, 9, 8, 7, 1, 6, 5, 4, 22, 24, 23},
    {15, 0, 4, 5, 6, 1, 16, 17, 18, 3, 15, 14, 13, 25, 26, 27},
    {15, 1, 7, 8, 9, 2, 19, 20, 21, 3, 18, 17, 16, 28, 29, 30},
    {15, 2, 10, 11, 12, 0, 13, 14, 15, 3, 21, 20, 19, 31, 32, 33}
};
static int pyra_5[5][5] = {
    {4, 0, 3, 2, 1},
    {3, 0, 1, 4, 0},
    {3, 1, 2, 4, 0},
    {3, 2, 3, 4, 0},
    {3, 3, 0, 4, 0}
};
static int pyra_13[5][9] = {
    {8, 0, 8, 3, 7, 2, 6, 1, 5},
    {6, 0, 5, 1, 10, 4, 9, 0, 0},
    {6, 1, 6, 2, 11, 4, 10, 0, 0},
    {6, 2, 7, 3, 12, 4, 11, 0, 0},
    {6, 3, 8, 0, 9, 4, 12, 0, 0}
};
static int pyra_14[5][10] = {
    {9, 0, 8, 3, 7, 2, 6, 1, 5, 13},
    {6, 0, 5, 1, 10, 4, 9, 0, 0, 0},
    {6, 1, 6, 2, 11, 4, 10, 0, 0, 0},
    {6, 2, 7, 3, 12, 4, 11, 0, 0, 0},
    {6, 3, 8, 0, 9, 4, 12, 0, 0, 0}
};
static int pyra_21[5][13] = {
    {12, 0, 12, 11, 3, 10, 9, 2, 8, 7, 1, 6, 5},
    {9, 0, 5, 6, 1, 15, 16, 4, 14, 13, 0, 0, 0},
    {9, 1, 7, 8, 2, 17, 18, 4, 16, 15, 0, 0, 0},
    {9, 2, 9, 10, 3, 19, 20, 4, 18, 17, 0, 0, 0},
    {9, 3, 11, 12, 0, 13, 14, 4, 20, 19, 0, 0, 0}
};
static int pyra_29[5][17] = {
    {16, 0, 12, 11, 3, 10, 9, 2, 8, 7, 1, 6, 5, 21, 24, 23, 22},
    {10, 0, 5, 6, 1, 15, 16, 4, 14, 13, 25, 0, 0, 0, 0, 0, 0},
    {10, 1, 7, 8, 2, 17, 18, 4, 16, 15, 26, 0, 0, 0, 0, 0, 0},
    {10, 2, 9, 10, 3, 19, 20, 4, 18, 17, 27, 0, 0, 0, 0, 0, 0},
    {10, 3, 11, 12, 0, 13, 14, 4, 20, 19, 28, 0, 0, 0, 0, 0, 0}
};
static int pyra_p4_29[5][17] = {
    {16, 0, 16, 15, 14, 3, 13, 12, 11, 2, 10, 9, 8, 1, 7, 6, 5},
    {12, 0, 5, 6, 7, 1, 20, 21, 22, 4, 19, 18, 17, 0, 0, 0, 0},
    {12, 1, 8, 9, 10, 2, 23, 24, 25, 4, 22, 21, 20, 0, 0, 0, 0},
    {12, 2, 11, 12, 13, 3, 26, 27, 28, 4, 25, 24, 23, 0, 0, 0, 0},
    {12, 3, 14, 15, 16, 0, 17, 18, 19, 4, 28, 27, 26, 0, 0, 0, 0}
};
static int pyra_50[5][26] = {
    {25, 0, 16, 15, 14, 3, 13, 12, 11, 2, 10, 9, 8, 1, 7, 6, 5, 29, 36, 35, 34, 33, 32, 31, 30, 37},
    {15, 0, 5, 6, 7, 1, 20, 21, 22, 4, 19, 18, 17, 38, 39, 40, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0},
    {15, 1, 8, 9, 10, 2, 23, 24, 25, 4, 22, 21, 20, 41, 42, 43, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0},
    {15, 2, 11, 12, 13, 3, 26, 27, 28, 4, 25, 24, 23, 44, 45, 46, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0},
    {15, 3, 14, 15, 16, 0, 17, 18, 19, 4, 28, 27, 26, 47, 48, 49, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0}
};
static int penta_6[5][5] = {
    {4, 0, 1, 4, 3},
    {4, 1, 2, 5, 4},
    {4, 2, 0, 3, 5},
    {3, 0, 2, 1, 0},
    {3, 3, 4, 5, 0},
};
static int penta_15[5][9] = {
    {8, 0, 6, 1, 10, 4, 12, 3, 9},
    {8, 1, 7, 2, 11, 5, 13, 4, 10},
    {8, 2, 8, 0, 9, 3, 14, 5, 11},
    {6, 0, 8, 2, 7, 1, 6, 0, 0},
    {6, 3, 12, 4, 13, 5, 14, 0, 0},
};
static int penta_18[5][10] = {
    {9, 0, 6, 1, 10, 4, 12, 3, 9, 15},
    {9, 1, 7, 2, 11, 5, 13, 4, 10, 16},
    {9, 2, 8, 0, 9, 3, 14, 5, 11, 17},
    {6, 0, 8, 2, 7, 1, 6, 0, 0, 0},
    {6, 3, 12, 4, 13, 5, 14, 0, 0, 0},
};
static int penta_24[5][13] = {
    {12, 0, 6, 7, 1, 14, 15, 4, 19, 18, 3, 13, 12},
    {12, 1, 8, 9, 2, 16, 17, 5, 21, 20, 4, 15, 14},
    {12, 2, 10, 11, 0, 12, 13, 3, 23, 22, 5, 17, 16},
    {9, 0, 11, 10, 2, 9, 8, 1, 7, 6, 0, 0, 0},
    {9, 3, 18, 19, 4, 20, 21, 5, 22, 23, 0, 0, 0}
};
static int penta_38[5][17] = {
    {16, 0, 6, 7, 1, 14, 15, 4, 19, 18, 3, 13, 12, 25, 26, 27, 28},
    {16, 1, 8, 9, 2, 16, 17, 5, 21, 20, 4, 15, 14, 29, 30, 31, 32},
    {16, 2, 10, 11, 0, 12, 13, 3, 23, 22, 5, 17, 16, 33, 34, 35, 36},
    {10, 0, 11, 10, 2, 9, 8, 1, 7, 6, 24, 0, 0, 0, 0, 0, 0},
    {10, 3, 18, 19, 4, 20, 21, 5, 22, 23, 37, 0, 0, 0, 0, 0, 0}
};
static int penta_33[5][17] = {
    {16, 0, 6, 7, 8, 1, 18, 19, 20, 4, 26, 25, 24, 3, 17, 16, 15},
    {16, 1, 9, 10, 11, 2, 21, 22, 23, 5, 29, 28, 27, 4, 20, 19, 18},
    {16, 2, 12, 13, 14, 0, 15, 16, 17, 3, 32, 31, 30, 5, 23, 22, 21},
    {12, 0, 14, 13, 12, 2, 11, 10, 9, 1, 8, 7, 6, 0, 0, 0, 0},
    {12, 3, 24, 25, 26, 4, 27, 28, 29, 5, 30, 31, 32, 0, 0, 0, 0}
};
static int penta_66[5][26] = {
    {25, 0, 6, 7, 8, 1, 18, 19, 20, 4, 26, 25, 24, 3, 17, 16, 15, 36, 37, 38, 39, 40, 41, 42, 43, 44},
    {25, 1, 9, 10, 11, 2, 21, 22, 23, 5, 29, 28, 27, 4, 20, 19, 18, 45, 46, 47, 48, 49, 50, 51, 52, 53},
    {25, 2, 12, 13, 14, 0, 15, 16, 17, 3, 32, 31, 30, 5, 23, 22, 21, 54, 55, 56, 57, 58, 59, 60, 61, 62},
    {15, 0, 14, 13, 12, 2, 11, 10, 9, 1, 8, 7, 6, 33, 35, 34, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0},
    {15, 3, 24, 25, 26, 4, 27, 28, 29, 5, 30, 31, 32, 63, 64, 65, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0}
};
static int hexa_8[6][5] = {
    {4, 0, 3, 2, 1},
    {4, 0, 1, 5, 4},
    {4, 1, 2, 6, 5},
    {4, 2, 3, 7, 6},
    {4, 0, 4, 7, 3},
    {4, 4, 5, 6, 7}
};
static int hexa_20[6][9] = {
    {8, 0, 11, 3, 10, 2, 9, 1, 8},
    {8, 0, 8, 1, 13, 5, 16, 4, 12},
    {8, 1, 9, 2, 14, 6, 17, 5, 13},
    {8, 2, 10, 3, 15, 7, 18, 6, 14},
    {8, 0, 12, 4, 19, 7, 15, 3, 11},
    {8, 4, 16, 5, 17, 6, 18, 7, 19}
};
static int hexa_27[6][10] = {
    {9, 0, 11, 3, 10, 2, 9, 1, 8, 20},
    {9, 0, 8, 1, 13, 5, 16, 4, 12, 21},
    {9, 1, 9, 2, 14, 6, 17, 5, 13, 22},
    {9, 2, 10, 3, 15, 7, 18, 6, 14, 23},
    {9, 0, 12, 4, 19, 7, 15, 3, 11, 24},
    {9, 4, 16, 5, 17, 6, 18, 7, 19, 25}
};
static int hexa_32[6][13] = {
    {12, 0, 15, 14, 3, 13, 12, 2, 11, 10, 1, 9, 8},
    {12, 0, 8, 9, 1, 18, 19, 5, 25, 24, 4, 17, 16},
    {12, 1, 10, 11, 2, 20, 21, 6, 27, 26, 5, 19, 18},
    {12, 2, 12, 13, 3, 22, 23, 7, 29, 28, 6, 21, 20},
    {12, 0, 16, 17, 4, 31, 30, 7, 23, 22, 3, 14, 15},
    {12, 4, 24, 25, 5, 26, 27, 6, 28, 29, 7, 30, 31}
};
static int hexa_56[6][17] = {
    {16, 0, 15, 14, 3, 13, 12, 2, 11, 10, 1, 9, 8, 32, 35, 34, 33},
    {16, 0, 8, 9, 1, 18, 19, 5, 25, 24, 4, 17, 16, 36, 37, 38, 39},
    {16, 1, 10, 11, 2, 20, 21, 6, 27, 26, 5, 19, 18, 40, 41, 42, 43},
    {16, 2, 12, 13, 3, 22, 23, 7, 29, 28, 6, 21, 20, 44, 45, 46, 47},
    {16, 0, 16, 17, 4, 31, 30, 7, 23, 22, 3, 14, 15, 48, 49, 50, 51},
    {16, 4, 24, 25, 5, 26, 27, 6, 28, 29, 7, 30, 31, 52, 53, 54, 55}
};
static int hexa_44[6][17] = {
    {16, 0, 19, 18, 17, 3, 16, 15, 14, 2, 13, 12, 11, 1, 10, 9, 8},
    {16, 0, 8, 9, 10, 1, 23, 24, 25, 5, 34, 33, 32, 4, 22, 21, 20},
    {16, 1, 11, 12, 13, 2, 26, 27, 28, 6, 37, 36, 35, 5, 25, 24, 23},
    {16, 2, 14, 15, 16, 3, 29, 30, 31, 7, 40, 39, 38, 6, 28, 27, 26},
    {16, 0, 20, 21, 22, 4, 43, 42, 41, 7, 31, 30, 29, 3, 17, 18, 19},
    {16, 4, 32, 33, 34, 5, 35, 36, 37, 6, 38, 39, 40, 7, 41, 42, 43}
};
static int hexa_98[6][26] = {
    {25, 0, 19, 18, 17, 3, 16, 15, 14, 2, 13, 12, 11, 1, 10, 9, 8, 44, 51, 50, 49, 48, 47, 46, 45, 52},
    {25, 0, 8, 9, 10, 1, 23, 24, 25, 5, 34, 33, 32, 4, 22, 21, 20, 53, 54, 55, 56, 57, 58, 59, 60, 61},
    {25, 1, 11, 12, 13, 2, 26, 27, 28, 6, 37, 36, 35, 5, 25, 24, 23, 62, 63, 64, 65, 66, 67, 68, 69, 70},
    {25, 2, 14, 15, 16, 3, 29, 30, 31, 7, 40, 39, 38, 6, 28, 27, 26, 71, 72, 73, 74, 75, 76, 77, 78, 79},
    {25, 0, 20, 21, 22, 4, 43, 42, 41, 7, 31, 30, 29, 3, 17, 18, 19, 82, 83, 84, 85, 86, 87, 80, 81, 88},
    {25, 4, 32, 33, 34, 5, 35, 36, 37, 6, 38, 39, 40, 7, 41, 42, 43, 89, 90, 91, 92, 93, 94, 95, 96, 97}
};

static FACE *element_face (ZONE *z, int fnum, CGNS_ENUMT(ElementType_t) type,
    cgsize_t *nodes)
{
    int n;
    int *nodemap;
    FACE *face;

    if (type == CGNS_ENUMV(NFACE_n)) {
        int dim;
        cgsize_t *facenodes = find_element (z, CG_ABS(nodes[fnum]), &dim, &n);
        if (facenodes == NULL || dim != 2)
            fatal_error("find_element returned invalid face\n");
        return new_face (n, facenodes);
    }
    switch (type) {
        case CGNS_ENUMV(TETRA_4):
            nodemap = tetra_4[fnum];
            break;
        case CGNS_ENUMV(TETRA_10):
            nodemap = tetra_10[fnum];
            break;
        case CGNS_ENUMV(TETRA_20):
#ifdef USE_MID_NODES
            nodemap = tetra_20[fnum];
            break;
#endif
        case CGNS_ENUMV(TETRA_16):
            nodemap = tetra_16[fnum];
            break;
        case CGNS_ENUMV(TETRA_34):
        case CGNS_ENUMV(TETRA_35):
#ifdef USE_MID_NODES
            nodemap = tetra_34[fnum];
            break;
#endif
        case CGNS_ENUMV(TETRA_22):
            nodemap = tetra_22[fnum];
            break;
        case CGNS_ENUMV(PYRA_5):
            nodemap = pyra_5[fnum];
            break;
        case CGNS_ENUMV(PYRA_14):
#ifdef USE_MID_NODES
            nodemap = pyra_14[fnum];
            break;
#endif
        case CGNS_ENUMV(PYRA_13):
            nodemap = pyra_13[fnum];
            break;
        case CGNS_ENUMV(PYRA_29):
        case CGNS_ENUMV(PYRA_30):
#ifdef USE_MID_NODES
            nodemap = pyra_29[fnum];
            break;
#endif
        case CGNS_ENUMV(PYRA_21):
            nodemap = pyra_21[fnum];
            break;
        case CGNS_ENUMV(PYRA_50):
        case CGNS_ENUMV(PYRA_55):
#ifdef USE_MID_NODES
            nodemap = pyra_50[fnum];
            break;
#endif
        case CGNS_ENUMV(PYRA_P4_29):
            nodemap = pyra_p4_29[fnum];
            break;
        case CGNS_ENUMV(PENTA_6):
            nodemap = penta_6[fnum];
            break;
        case CGNS_ENUMV(PENTA_18):
#ifdef USE_MID_NODES
            nodemap = penta_18[fnum];
            break;
#endif
        case CGNS_ENUMV(PENTA_15):
            nodemap = penta_15[fnum];
            break;
        case CGNS_ENUMV(PENTA_38):
        case CGNS_ENUMV(PENTA_40):
#ifdef USE_MID_NODES
            nodemap = penta_38[fnum];
            break;
#endif
        case CGNS_ENUMV(PENTA_24):
            nodemap = penta_24[fnum];
            break;
        case CGNS_ENUMV(PENTA_66):
        case CGNS_ENUMV(PENTA_75):
#ifdef USE_MID_NODES
            nodemap = penta_66[fnum];
            break;
#endif
        case CGNS_ENUMV(PENTA_33):
            nodemap = penta_33[fnum];
            break;
        case CGNS_ENUMV(HEXA_8):
            nodemap = hexa_8[fnum];
            break;
        case CGNS_ENUMV(HEXA_27):
#ifdef USE_MID_NODES
            nodemap = hexa_27[fnum];
            break;
#endif
        case CGNS_ENUMV(HEXA_20):
            nodemap = hexa_20[fnum];
            break;
        case CGNS_ENUMV(HEXA_56):
        case CGNS_ENUMV(HEXA_64):
#ifdef USE_MID_NODES
            nodemap = hexa_56[fnum];
            break;
#endif
        case CGNS_ENUMV(HEXA_32):
            nodemap = hexa_32[fnum];
            break;
        case CGNS_ENUMV(HEXA_98):
        case CGNS_ENUMV(HEXA_125):
#ifdef USE_MID_NODES
            nodemap = hexa_98[fnum];
            break;
#endif
        case CGNS_ENUMV(HEXA_44):
            nodemap = hexa_44[fnum];
            break;
        default:
            fatal_error("invalid element type in element_face\n");
    }
    face = new_face (*nodemap++, NULL);
    for (n = 0; n < face->nnodes; n++)
        face->nodes[n] = nodes[nodemap[n]];
    qsort (face->nodes, face->nnodes, sizeof(cgsize_t), sort_nodes);
    return face;
}

/*-----------------------------------------------------------------------*/

static int compare_elemsets (const void *e1, const void *e2)
{
    cgsize_t s1 = ((ELEMSET *)e1)->is;
    cgsize_t s2 = ((ELEMSET *)e2)->is;
    if (s1 == s2) return 0;
    return (s1 > s2 ? 1 : -1);
}

/*-----------------------------------------------------------------------*/

/* FINISH - allow for CellDim = 2. May also want to read and save
   coordinates to check connectivities */

static void read_zone (int nz)
{
    char name[33];
    int i, j, n;
    cgsize_t size[9];
    int ns, nsets, hasparent;
    cgsize_t ne, *pe, *po;
    cgsize_t se, nelem, k;
    int nf, ip, ierr;
    int nn;
    cgsize_t *nodes, maxnode;
    CGNS_ENUMT(ElementType_t) type;
    ELEMSET *es;
    CGNS_ENUMT(ZoneType_t) zonetype;
    ZONE *z = &Zones[nz++];
    FACE *face, *pf;

    if (cg_zone_read (cgnsfn, cgnsbase, nz, name, size))
        error_exit("cg_zone_read");
    if (cg_zone_type (cgnsfn, cgnsbase, nz, &zonetype))
        error_exit("cg_zone_type");

    printf ("reading zone \"%s\"\n", name);
    fflush (stdout);

    strcpy (z->name, name);
    z->type = zonetype;
    z->idim = 0;
    z->nnodes = 0;
    z->nsets = 0;
    z->nextnodes = 0;
    z->nv = z->ns = z->ne = z->nn = 0;
    z->faces = NULL;

    for (j = 0; j < 3; j++)
        for (i = 0; i < 3; i++)
            z->dims[j][i] = 0;

    if (zonetype == CGNS_ENUMV(Structured)) {
        z->idim = CellDim;
        for (n = 0, j = 0; j < 3; j++) {
            for (i = 0; i < CellDim; i++) {
                z->dims[j][i] = size[n++];
            }
        }
    }
    else if (zonetype == CGNS_ENUMV(Unstructured)) {
        z->idim = 1;
        for (n = 0; n < 3; n++)
            z->dims[n][0] = size[n];
    }
    else {
        return;
    }

    for (z->nnodes = 1, n = 0; n < z->idim; n++)
        z->nnodes *= z->dims[0][n];
    z->maxnode = z->nnodes;

    /* read element sets */

    if (cg_nsections (cgnsfn, cgnsbase, nz, &nsets))
        error_exit ("cg_nsections");
    if (z->type == CGNS_ENUMV(Structured)) {
        if (nsets)
            warning (1, "element sets are not used with Structured grid");
        return;
    }
    if (!nsets) {
        if (size[1]) error ("no element sets found");
        return;
    }
    z->nsets = nsets;
    z->sets = (ELEMSET *) malloc (nsets * sizeof(ELEMSET));
    if (NULL == z->sets)
        fatal_error("malloc failed for element sets\n");

    /* read element sets */

    for (es = z->sets, ns = 1; ns <= nsets; ns++, es++) {
        es->invalid = 0;
        /* z->sets comes from malloc, so these start as garbage.  Clear them
         * before the se == 0 continue below: a section with an empty
         * connectivity skips the allocations, and consumers that only test
         * these for NULL would otherwise follow an uninitialized pointer. */
        es->elements = NULL;
        es->parent = NULL;
        es->offsets = NULL;
        es->datasize = 0;
        if (cg_section_read (cgnsfn, cgnsbase, nz, ns, es->name,
                &es->type, &es->is, &es->ie, &es->ib, &hasparent))
            error_exit("cg_section_read");
        printf ("  reading element set \"%s\"\n", es->name);
        fflush (stdout);
        nelem = es->ie - es->is + 1;
        if (cg_ElementDataSize (cgnsfn, cgnsbase, nz, ns, &se))
            error_exit ("cg_ElementDataSize");
        if (se == 0) continue;
        es->datasize = se;
        es->elements = (cgsize_t *) malloc (((size_t)se) * sizeof(cgsize_t));
        if (NULL == es->elements)
            fatal_error("malloc failed for elements\n");
        if (hasparent) {
            es->parent = (cgsize_t *) malloc (((size_t)(4 * nelem)) * sizeof(cgsize_t));
            if (NULL == es->parent)
                fatal_error("malloc failed for elemset parent data\n");
        }
        if (es->type == CGNS_ENUMV(MIXED) ||
            es->type == CGNS_ENUMV(NFACE_n) ||
            es->type == CGNS_ENUMV(NGON_n)) {
            es->offsets = (cgsize_t *) malloc (((size_t)(nelem+1)) * sizeof(cgsize_t));
            if (NULL == es->offsets)
                fatal_error("malloc failed for offsets\n");
            if (cg_poly_elements_read (cgnsfn, cgnsbase, nz, ns, es->elements, es->offsets,
                    es->parent)) error_exit ("cg_poly_elements_read");
        }
        else {
            if (cg_elements_read (cgnsfn, cgnsbase, nz, ns, es->elements,
                    es->parent)) error_exit ("cg_elements_read");
        }

        go_absolute ("Zone_t", nz, "Elements_t", ns, NULL);
        ierr = read_rind (es->rind);
        if (ierr) {
            if (ierr != CG_NODE_NOT_FOUND) error_exit("cg_rind_read");
            es->rind[0] = es->rind[1] = 0;
        }
        else {
            if (FileVersion < 2400)
                error ("rind not valid for elements");
        }

        es->nv = es->ns = es->ne = es->nn = 0;
        if (es->type < CGNS_ENUMV(NODE) ||
            es->type >= NofValidElementTypes) {
            es->invalid = -1;
            continue;
        }
        if (es->type == CGNS_ENUMV(MIXED)) {
            ip = ierr = 0;
            for (pe = es->elements, ne = 0; ne < nelem; ne++) {
                type = (CGNS_ENUMT(ElementType_t))*pe++;
                if (FileVersion < 3200 &&
                    type >= CGNS_ENUMV(NGON_n)) {
                    ip++;
                    nn = (int)(type - CGNS_ENUMV(NGON_n));
                    if (nn < 3) {
                        ierr++;
                    }
                    else {
                        (es->ns)++;
                        if (ne >= es->rind[0] && ne < nelem - es->rind[1])
                            (z->ns)++;
                    }
                    pe += nn;
                    continue;
                }
                if (cg_npe (type, &nn) || nn <= 0) {
                    if (type == CGNS_ENUMV(MIXED) ||
                        type == CGNS_ENUMV(NGON_n) ||
                        type == CGNS_ENUMV(NFACE_n))
                        es->invalid = -2;
                    else
                        es->invalid = -3;
                    break;
                }
                switch (element_dimension(type)) {
                    case 0:
                        (es->nn)++;
                        if (ne >= es->rind[0] && ne < nelem - es->rind[1])
                            (z->nn)++;
                        break;
                    case 1:
                        (es->ne)++;
                        if (ne >= es->rind[0] && ne < nelem - es->rind[1])
                            (z->ne)++;
                        break;
                    case 2:
                        (es->ns)++;
                        if (ne >= es->rind[0] && ne < nelem - es->rind[1])
                            (z->ns)++;
                        break;
                    case 3:
                        (es->nv)++;
                        if (ne >= es->rind[0] && ne < nelem - es->rind[1])
                            (z->nv)++;
                        break;
                }
                pe += nn;
            }
            if (ierr)
                warning (2, "%d NGON_n elements with < 3 nodes in MIXED", ierr);
            if (ip &&  FileVersion >= 3000)
                warning (1, "NGON_n in MIXED deprecated - use NGON_n element set");
        }
        else {
            switch (element_dimension(es->type)) {
                case 0:
                    es->nn = nelem;
                    z->nn += (nelem - es->rind[0] - es->rind[1]);
                    break;
                case 1:
                    es->ne = nelem;
                    z->ne += (nelem - es->rind[0] - es->rind[1]);
                    break;
                case 2:
                    es->ns = nelem;
                    z->ns += (nelem - es->rind[0] - es->rind[1]);
                    break;
                case 3:
                    es->nv = nelem;
                    z->nv += (nelem - es->rind[0] - es->rind[1]);
                    break;
                default:
                    es->invalid = -1;
                    continue;
            }
        }
    }

    /* sort element sets by element range */

    if (nsets > 1)
        qsort (z->sets, nsets, sizeof(ELEMSET), compare_elemsets);

    if (!z->nv) return;

    /* check element indices for volume face hash table */

    ierr = 0;
    for (es = z->sets, ns = 0; ns < nsets; ns++, es++) {
        if (es->invalid || es->nv == 0) continue;
        nelem = es->ie - es->is + 1 - es->rind[1];
        pe = es->elements;
        po = es->offsets;
        if (es->type == CGNS_ENUMV(MIXED)) {
            for (ne = 0; ne < nelem; ne++) {
                type = (int)*pe++;
                if (FileVersion < 3200 && type >= CGNS_ENUMV(NGON_n))
                    nn = (int)(type - CGNS_ENUMV(NGON_n));
                else
                    cg_npe (type, &nn);
                if (nn <= 0) {
                    es->invalid = -3;
                    break;
                }
                if (ne >= es->rind[0]) {
                    for (i = 0; i < nn; i++) {
                        if (pe[i] < 1 || pe[i] > z->nnodes) {
                            ierr++;
                            (es->invalid)++;
                        }
                    }
                }
                pe += nn;
            }
        }
        else if (es->type == CGNS_ENUMV(NGON_n)) {
            for (ne = 0; ne < nelem; ne++) {
                nn = (int)(po[ne+1]-po[ne]);
                if (ne >= es->rind[0]) {
                    for (i = 0; i < nn; i++) {
                        if (pe[i] < 1 || pe[i] > z->maxnode) {
                            ierr++;
                            (es->invalid)++;
                        }
                    }
                }
                pe += nn;
            }
        }
        else if (es->type == CGNS_ENUMV(NFACE_n)) {
            for (ne = 0; ne < nelem; ne++) {
                nn = (int)(po[ne+1]-po[ne]);
                if (ne >= es->rind[0]) {
                    for (i = 0; i < nn; i++) {
                        if (!valid_face (z, CG_ABS(pe[i]))) {
                            ierr++;
                            (es->invalid)++;
                        }
                    }
                }
                pe += nn;
            }
            /* Find if duplicate indices with same sign are present */
            cgsize_t idx_max, idx_min;
            cgsize_t arr_size;
            unsigned char BTMSK_NONE  = 0;
            unsigned char BTMSK_OWNER = 0x1;
            unsigned char BTMSK_NEIGH = 0x1 << 1;
            unsigned char BTMSK_REF_ERR = 0x1 << 2;
            unsigned char * face_tags = NULL;

            idx_min = z->maxnode;
            idx_max = 0;
            pe = es->elements;
            for (nn = 0; nn < po[nelem]; nn++) {
                cgsize_t tmp = pe[nn] > 0 ? pe[nn] : -pe[nn];
                if (tmp > idx_max) idx_max = tmp;
                if (tmp < idx_min) idx_min = tmp;
            }
            arr_size = idx_max - idx_min + 1;
            face_tags = (unsigned char *) malloc(((size_t)arr_size) *sizeof(unsigned char));
            if (face_tags == NULL) {
                fatal_error("malloc failed for face tags\n");
	    }
            for (nn=0; nn < arr_size; nn++) {
                face_tags[nn] &= BTMSK_NONE;
            }
            for (nn=0; nn < po[nelem]; nn++) {
                size_t face_id;
                if (pe[nn] > 0) {
                    face_id = (pe[nn] - idx_min) % arr_size; // compute a hash
                    if (face_tags[face_id] & BTMSK_OWNER) {
                        face_tags[face_id] |= BTMSK_REF_ERR;
                        error("  duplicate positive faces indices detected in NFace_n Elements connectivity\n");
                    }
                    else {
                        face_tags[face_id] |= BTMSK_OWNER;
                    }
                }
                else {
                    face_id = (-pe[nn] - idx_min) % arr_size; // compute a hash
                    if (face_tags[face_id] & BTMSK_NEIGH) {
                        face_tags[face_id] |= BTMSK_REF_ERR;
                        error("  duplicate negative faces indices detected in NFace_n Elements connectivity\n");
                    }
                    else{
                        face_tags[face_id] |= BTMSK_NEIGH;
                    }
                }
                if (face_tags[face_id]  & BTMSK_REF_ERR) {
                    ierr++;
                    break;
                }
            }
            free(face_tags);
        }
        else {
            if (cg_npe (es->type, &nn) || nn <= 0) {
                es->invalid = -3;
                continue;
            }
            if (es->rind[0] > 0) {
                nelem -= es->rind[0];
                pe += (nn * es->rind[0]);
            }
            for (k = 0; k < nn*nelem; k++) {
                if (pe[k] < 1 || pe[k] > z->nnodes) {
                    ierr++;
                    (es->invalid)++;
                }
            }
        }
    }

    /* build face hash table from volume elements */

    if (ierr) {
        printf("  skipping volume face checking since there were %d errors\n",
            ierr);
        return;
    }
    puts ("  building volume faces hash table...");
    fflush (stdout);
    z->faces = HashCreate ((size_t)(z->nv >> 2) + 1, compare_faces, hash_face);
    if (z->faces == NULL)
        fatal_error("malloc failed for face hash table\n");

    ierr = 0;
    for (es = z->sets, ns = 0; ns < nsets; ns++, es++) {
        if (es->invalid || es->nv == 0)
            continue;
        nelem = es->ie - es->is + 1 - es->rind[1];
        type = es->type;
        pe = es->elements;
        po = es->offsets;
        cg_npe (es->type, &nn);

        for (ne = 0; ne < nelem; ne++) {
            if (es->type == CGNS_ENUMV(MIXED)) {
                type = (int)*pe++;
                if (FileVersion < 3200 && type >= CGNS_ENUMV(NGON_n))
                    nn = (int)(type - CGNS_ENUMV(NGON_n));
                else
                    cg_npe (type, &nn);
            }
            switch (type) {
                case CGNS_ENUMV(TETRA_4):
                case CGNS_ENUMV(TETRA_10):
                case CGNS_ENUMV(TETRA_16):
                case CGNS_ENUMV(TETRA_20):
                case CGNS_ENUMV(TETRA_22):
                case CGNS_ENUMV(TETRA_34):
                case CGNS_ENUMV(TETRA_35):
                    nf = 4;
                    break;
                case CGNS_ENUMV(PYRA_5):
                case CGNS_ENUMV(PYRA_13):
                case CGNS_ENUMV(PYRA_14):
                case CGNS_ENUMV(PYRA_21):
                case CGNS_ENUMV(PYRA_29):
                case CGNS_ENUMV(PYRA_30):
                case CGNS_ENUMV(PYRA_P4_29):
                case CGNS_ENUMV(PYRA_50):
                case CGNS_ENUMV(PYRA_55):
                case CGNS_ENUMV(PENTA_6):
                case CGNS_ENUMV(PENTA_15):
                case CGNS_ENUMV(PENTA_18):
                case CGNS_ENUMV(PENTA_24):
                case CGNS_ENUMV(PENTA_38):
                case CGNS_ENUMV(PENTA_40):
                case CGNS_ENUMV(PENTA_33):
                case CGNS_ENUMV(PENTA_66):
                case CGNS_ENUMV(PENTA_75):
                    nf = 5;
                    break;
                case CGNS_ENUMV(HEXA_8):
                case CGNS_ENUMV(HEXA_20):
                case CGNS_ENUMV(HEXA_27):
                case CGNS_ENUMV(HEXA_32):
                case CGNS_ENUMV(HEXA_56):
                case CGNS_ENUMV(HEXA_64):
                case CGNS_ENUMV(HEXA_44):
                case CGNS_ENUMV(HEXA_98):
                case CGNS_ENUMV(HEXA_125):
                    nf = 6;
                    break;
                case CGNS_ENUMV(NFACE_n):
                    nf = (int)(po[ne+1]-po[ne]);
                    nn = nf;
                    break;
                default:
                    nf = 0;
                    break;
            }
            if (nf > 0 && ne >= es->rind[0]) {
                for (j = 0; j < nf; j++) {
                    face = element_face (z, j, type, pe);
                    pf = (FACE *) HashFind (z->faces, face);
                    if (pf == NULL) {
                        face->e1 = es->is + ne;
                        face->f1 = j + 1;
                        (void) HashAdd (z->faces, face);
                        /* the hash owns it now; freed by HashDestroy */
                    }
                    else {
                        /* Already hashed from the neighbouring element, so this
                         * copy is redundant and nothing takes ownership of it --
                         * free it here.  Omitting this leaks one FACE for every
                         * face shared between two elements, i.e. very nearly
                         * every interior face in the mesh.  The two other
                         * HashFind sites on z->faces already free their probe. */
                        if (pf->e2) {
                            ierr++;
                        }
                        else {
                            pf->e2 = es->is + ne;
                            pf->f2 = j + 1;
                        }
                        free (face);
                    }
                }
            }
            pe += nn;
        }
    }

    if (ierr)
        warning (1, "%d faces are shared by more than 2 volumes", ierr);

    /* get the list of exterior nodes */

    puts ("  finding exterior nodes...");
    fflush (stdout);
    maxnode = 0;
    HashList (z->faces, get_maxnode, &maxnode);
    nodes = (cgsize_t *) calloc ((size_t)maxnode, sizeof(cgsize_t));
    if (nodes == NULL)
        fatal_error("malloc failed for zone nodes\n");
    HashList (z->faces, get_extnodes, nodes);
    for (ne = 0, k = 0; k < maxnode; k++) {
        if (nodes[k]) ne++;
    }
    z->nextnodes = ne;
    z->extnodes = (cgsize_t *) malloc (((size_t)ne) * sizeof(cgsize_t));
    if (z->extnodes == NULL)
        fatal_error("malloc failed for zone exterior nodes\n");
    for (ne = 0, k = 0; k < maxnode; k++) {
        if (nodes[k]) z->extnodes[ne++] = k + 1;
    }
    free (nodes);
}

/*=======================================================================*/

static cgsize_t get_data_size (ZONE *z, CGNS_ENUMT(GridLocation_t) location,
    int *rind)
{
    int n, i;
    cgsize_t datasize = 1;

    if (location == CGNS_ENUMV(Vertex)) {
        for (n = 0, i = 0; i < z->idim; i++) {
            datasize *= (z->dims[0][i] + rind[n] + rind[n+1]);
            n += 2;
        }
        return datasize;
    }

    if (location == CGNS_ENUMV(CellCenter)) {
        for (n = 0, i = 0; i < z->idim; i++) {
            datasize *= (z->dims[1][i] + rind[n] + rind[n+1]);
            n += 2;
        }
        return datasize;
    }

    if (z->type == CGNS_ENUMV(Unstructured)) {
        error ("grid location %s not valid for unstructured zone",
            cg_GridLocationName (location));
        return 0;
    }

    if (location == CGNS_ENUMV(FaceCenter)) {
        if (z->idim > 2) {
            error ("location is FaceCenter but index dimension > 2");
            return 0;
        }
        for (n = 0, i = 0; i < z->idim; i++) {
            datasize *= (z->dims[1][i] + rind[n] + rind[n+1]);
            n += 2;
        }
        return datasize;
    }

    if (location == CGNS_ENUMV(EdgeCenter)) {
        if (z->idim > 1) {
            error ("location is EdgeCenter but index dimension > 1");
            return 0;
        }
        datasize = z->dims[1][0] + rind[0] + rind[1];
        return datasize;
    }

    if (location == CGNS_ENUMV(IFaceCenter)) {
        for (n = 0, i = 0; i < z->idim; i++) {
            if (i == 0)
                datasize *= (z->dims[0][i] + rind[n] + rind[n+1]);
            else
                datasize *= (z->dims[1][i] + rind[n] + rind[n+1]);
            n += 2;
        }
        return datasize;
    }

    if (location == CGNS_ENUMV(JFaceCenter)) {
        if (z->idim < 2) {
            error ("location is JFaceCenter but index dimension < 2");
            return 0;
        }
        for (n = 0, i = 0; i < z->idim; i++) {
            if (i == 1)
                datasize *= (z->dims[0][i] + rind[n] + rind[n+1]);
            else
                datasize *= (z->dims[1][i] + rind[n] + rind[n+1]);
            n += 2;
        }
        return datasize;
    }

    if (location == CGNS_ENUMV(KFaceCenter)) {
        if (z->idim < 3) {
            error ("location is KFaceCenter but index dimension < 3");
            return 0;
        }
        for (n = 0, i = 0; i < z->idim; i++) {
            if (i == 2)
                datasize *= (z->dims[0][i] + rind[n] + rind[n+1]);
            else
                datasize *= (z->dims[1][i] + rind[n] + rind[n+1]);
            n += 2;
        }
        return datasize;
    }

    error ("grid location %s is invalid", cg_GridLocationName(location));
    return 0;
}

/*=======================================================================*/

/*=======================================================================*/
/* CPEX-0045: compare the stored control points against the named
 * ControlPointDistribution.
 *
 * The standard requires this comparison whenever both are present, reported as
 * an error under -s and a warning otherwise, and requires it to be
 * PERMUTATION-INVARIANT: the on-disk traversal order of LagrangeControlPoints is
 * a writer convention and need not coincide with any generation order, so the
 * two point sets are matched as sets by nearest-neighbour bijection rather than
 * index by index.  An index-by-index comparison would falsely flag a correctly
 * distributed but differently ordered file.
 *
 * Only families this code can generate reliably are compared; anything else is
 * reported as unchecked rather than guessed at, since a false mismatch on a
 * conformant file is worse than no check.  At low degree several named families
 * coincide exactly (GaussLobattoLegendre and Equidistant are both {-1,0,1} at
 * p=2), so the check is inherently non-discriminating there.  That is a property
 * of the mathematics, not a defect.
 */

#define HO_DIST_TOL 1.0e-8

/* M_PI is not standard C, and MSVC omits it from <math.h> unless
 * _USE_MATH_DEFINES is defined before the include -- fragile to header
 * ordering, so the value is defined locally instead. */
#define HO_PI 3.14159265358979323846

/* Largest degree for which node sets are generated.  Well above any practical
 * interpolation degree; beyond it the comparison reports "not performed", which
 * is the conformant outcome.  Also bounds the 1D work arrays: CG_MAX_ORDER
 * (1000) is unrelated and would put 8 KB on the stack and let the guard admit
 * degrees the rest of the code cannot handle. */
#define HO_GEN_MAXP 32

/* The comparison tolerance CPEX-0045 fixes for matching a stored point set
 * against a named family.  One tolerance suffices because the standard also
 * tabulates the WarpAndBlend blending parameter, so each family and degree
 * denotes exactly one point set. */

/* Legendre polynomial P_n and its derivative at x, by the standard recurrence */
static void ho_legendre (int nn, double x, double *p, double *dp)
{
    double p0 = 1.0, p1 = x, pk = x;
    int k;
    if (nn == 0) { *p = 1.0; *dp = 0.0; return; }
    for (k = 2; k <= nn; k++) {
        pk = ((2.0*k - 1.0)*x*p1 - (k - 1.0)*p0) / (double)k;
        p0 = p1; p1 = pk;
    }
    *p  = pk;
    /* (1-x^2) P_n' = n (P_{n-1} - x P_n) */
    if (fabs(1.0 - x*x) < 1.0e-14) *dp = 0.0;
    else *dp = nn * (p0 - x*pk) / (1.0 - x*x);
}

/* Roots of P_m, by Newton from Chebyshev starting guesses.  Returns 0 on success. */
static int ho_legendre_roots (int m, double *r)
{
    int i, it;
    if (m < 1) return -1;
    for (i = 0; i < m; i++) {
        double x = -cos(HO_PI * (2.0*i + 1.0) / (2.0*m));   /* Chebyshev guess */
        for (it = 0; it < 100; it++) {
            double pp, dpp, dx;
            ho_legendre (m, x, &pp, &dpp);
            if (fabs(dpp) < 1.0e-300) break;
            dx = -pp/dpp;
            x += dx;
            if (fabs(dx) < 1.0e-15) break;
        }
        r[i] = x;
    }
    return 0;
}

/* p+1 one-dimensional nodes of the named family on [-1,1].
 * Returns 0 on success, -1 when the family cannot be generated here. */
static int ho_gen_1d (CGNS_ENUMT(ControlPointDistribution_t) dist,
                      int p, double *u)
{
    int i;

    if (p < 0) return -1;
    if (p == 0) { u[0] = 0.0; return 0; }   /* single node: the element centre */

    switch (dist) {
    case CGNS_ENUMV(Equidistant):
        for (i = 0; i <= p; i++) u[i] = -1.0 + 2.0*i/(double)p;
        return 0;

    case CGNS_ENUMV(GaussLobattoLegendre):
        /* roots of (1-u^2) P'_p(u): the two endpoints plus the p-1 interior
         * extrema of P_p */
        u[0] = -1.0; u[p] = 1.0;
        if (p >= 2) {
            /* P'_p has the same roots as the Gauss-Jacobi(1,1) nodes; find them
             * by Newton on P'_p using P''_p from the Legendre ODE */
            for (i = 1; i <= p-1; i++) {
                int it;
                double x = -cos(HO_PI * i / (double)p);   /* Chebyshev guess */
                for (it = 0; it < 100; it++) {
                    double pp, dpp, ddpp, dx;
                    ho_legendre (p, x, &pp, &dpp);
                    /* Legendre ODE: (1-x^2)P'' - 2xP' + p(p+1)P = 0 */
                    ddpp = (2.0*x*dpp - p*(p+1.0)*pp) / (1.0 - x*x);
                    if (fabs(ddpp) < 1.0e-300) break;
                    dx = -dpp/ddpp;
                    x += dx;
                    if (fabs(dx) < 1.0e-15) break;
                }
                u[i] = x;
            }
        }
        return 0;

    case CGNS_ENUMV(GaussLegendre):
        /* p+1 interior nodes, i.e. the roots of P_{p+1} -- p+1 nodes are needed
         * for a degree-p basis, and only that count is unisolvent. */
        return ho_legendre_roots (p+1, u);

    default:
        return -1;      /* WarpAndBlend, Null, UserDefined: not generated here */
    }
}

/* ---- Warburton Warp&Blend nodes on the simplex -------------------------
 *
 * Warburton, "An explicit construction of interpolation nodes on the simplex",
 * J. Engrg. Math. 56(3):247-262, 2006 -- the construction CPEX-0045 cites for
 * the WarpAndBlend distribution.  Equidistant barycentric nodes on the
 * equilateral triangle are displaced towards the one-dimensional GLL
 * distribution along each edge, the displacement blended so that it vanishes at
 * the opposite vertex, then mapped to the bi-unit reference triangle.
 *
 * The triangle (ho_wb_tri) and the tetrahedron (ho_wb_tet, which warps over
 * the four faces) are both generated, each with the blending parameter alpha
 * that CPEX-0045 v4 tabulates for degrees 1..15.  Beyond the table the
 * comparison is reported as not performed rather than attempted.
 */

#define HO_WB_MAXP 15   /* the tabulated alpha range; the warp factor needs a
                           dense solve of size (p+1) */


/* Legendre P_0..P_p at x */
static void ho_legendre_all (int p, double x, double *pv)
{
    int k;
    pv[0] = 1.0;
    if (p >= 1) pv[1] = x;
    for (k = 2; k <= p; k++)
        pv[k] = ((2.0*k - 1.0)*x*pv[k-1] - (k - 1.0)*pv[k-2]) / (double)k;
}

/* Solve A x = b in place, Gaussian elimination with partial pivoting.
 * A is row-major n x n, n <= HO_WB_MAXP+1.  Returns 0 on success. */
static int ho_solve (int n, double *A, double *b)
{
    int i, j, k;
    for (k = 0; k < n; k++) {
        int piv = k;
        double amax = fabs(A[k*n+k]);
        for (i = k+1; i < n; i++)
            if (fabs(A[i*n+k]) > amax) { amax = fabs(A[i*n+k]); piv = i; }
        if (amax < 1.0e-14) return -1;
        if (piv != k) {
            for (j = 0; j < n; j++)
                { double t = A[k*n+j]; A[k*n+j] = A[piv*n+j]; A[piv*n+j] = t; }
            { double t = b[k]; b[k] = b[piv]; b[piv] = t; }
        }
        for (i = k+1; i < n; i++) {
            double f = A[i*n+k] / A[k*n+k];
            if (f == 0.0) continue;
            for (j = k; j < n; j++) A[i*n+j] -= f*A[k*n+j];
            b[i] -= f*b[k];
        }
    }
    for (i = n-1; i >= 0; i--) {
        double sum = b[i];
        for (j = i+1; j < n; j++) sum -= A[i*n+j]*b[j];
        b[i] = sum / A[i*n+i];
    }
    return 0;
}

/* Warburton's 1D warp factor: the GLL-minus-equidistant displacement,
 * interpolated at the points rout through the equidistant Lagrange basis. */
static int ho_warpfactor (int p, const double *rout, int nr, double *warp)
{
    double gll[HO_WB_MAXP+1], req[HO_WB_MAXP+1], diff[HO_WB_MAXP+1];
    double Veq[(HO_WB_MAXP+1)*(HO_WB_MAXP+1)];
    double A[(HO_WB_MAXP+1)*(HO_WB_MAXP+1)], rhs[HO_WB_MAXP+1];
    int n1 = p + 1, i, j, k;

    if (p < 1 || p > HO_WB_MAXP) return -1;
    if (ho_gen_1d (CGNS_ENUMV(GaussLobattoLegendre), p, gll)) return -1;
    for (i = 0; i < n1; i++) req[i] = -1.0 + 2.0*i/(double)p;
    for (i = 0; i < n1; i++) diff[i] = gll[i] - req[i];

    /* Veq[i][j] = P_j(req_i) */
    for (i = 0; i < n1; i++) {
        double pv[HO_WB_MAXP+1];
        ho_legendre_all (p, req[i], pv);
        for (j = 0; j < n1; j++) Veq[i*n1+j] = pv[j];
    }

    for (k = 0; k < nr; k++) {
        double pv[HO_WB_MAXP+1], sf;
        int zerof;
        /* solve Veq^T l = P(rout_k), then warp = l . diff */
        ho_legendre_all (p, rout[k], pv);
        for (i = 0; i < n1; i++) {
            for (j = 0; j < n1; j++) A[i*n1+j] = Veq[j*n1+i];   /* transpose */
            rhs[i] = pv[i];
        }
        if (ho_solve (n1, A, rhs)) return -1;
        warp[k] = 0.0;
        for (i = 0; i < n1; i++) warp[k] += rhs[i]*diff[i];

        /* remove the endpoint singularity; the warp vanishes at |r| >= 1 */
        zerof = (fabs(rout[k]) < 1.0 - 1.0e-10) ? 1 : 0;
        if (!zerof) { warp[k] = 0.0; continue; }
        sf = 1.0 - rout[k]*rout[k];
        warp[k] /= sf;
    }
    return 0;
}

/* Warp&Blend nodes on the bi-unit triangle {r,s >= -1, r+s <= 0}.
 * Writes (p+1)(p+2)/2 points.  Returns 0 on success. */
static int ho_wb_tri (int p, double *r, double *sarr)
{
    /* Warburton's optimised blend parameter, indexed by degree */
    static const double alpopt[] = {
        0.0000, 0.0000, 0.0000, 1.4152, 0.1001, 0.2751, 0.9800, 1.0999,
        1.2832, 1.3648, 1.4773, 1.4959, 1.5743, 1.5770, 1.6223, 1.6258 };
    double *L1, *L2, *L3, *w1, *w2, *w3, *t1, *t2, *t3;
    double alpha;
    int np = (p+1)*(p+2)/2, i, m, n, sk;

    if (p < 1 || p > HO_WB_MAXP) return -1;
    /* p is bounded by HO_WB_MAXP above, and the table covers 1..15, so the
     * lookup is always in range -- no fallback branch is reachable. */
    alpha = alpopt[p];

    L1 = (double*) malloc ((size_t)np * 9 * sizeof(double));
    if (!L1) return -1;
    L2 = L1 + np;   L3 = L1 + 2*np;
    w1 = L1 + 3*np; w2 = L1 + 4*np; w3 = L1 + 5*np;
    t1 = L1 + 6*np; t2 = L1 + 7*np; t3 = L1 + 8*np;

    /* equidistant barycentric coordinates */
    sk = 0;
    for (n = 0; n <= p; n++)
        for (m = 0; m <= p - n; m++) {
            L1[sk] = n/(double)p;
            L3[sk] = m/(double)p;
            L2[sk] = 1.0 - L1[sk] - L3[sk];
            sk++;
        }

    /* blend arguments per edge */
    for (i = 0; i < np; i++) {
        t1[i] = L3[i] - L2[i];
        t2[i] = L1[i] - L3[i];
        t3[i] = L2[i] - L1[i];
    }
    if (ho_warpfactor (p, t1, np, w1) ||
        ho_warpfactor (p, t2, np, w2) ||
        ho_warpfactor (p, t3, np, w3)) { free(L1); return -1; }

    for (i = 0; i < np; i++) {
        double b1 = 4.0*L2[i]*L3[i], b2 = 4.0*L1[i]*L3[i], b3 = 4.0*L1[i]*L2[i];
        double a1 = alpha*L1[i], a2 = alpha*L2[i], a3 = alpha*L3[i];
        double W1 = b1*w1[i]*(1.0 + a1*a1);
        double W2 = b2*w2[i]*(1.0 + a2*a2);
        double W3 = b3*w3[i]*(1.0 + a3*a3);
        /* equilateral coordinates, then the three edge deformations */
        double x = -L2[i] + L3[i];
        double y = (-L2[i] - L3[i] + 2.0*L1[i]) / sqrt(3.0);
        double b1c = cos(2.0*HO_PI/3.0), b1s = sin(2.0*HO_PI/3.0);
        double b2c = cos(4.0*HO_PI/3.0), b2s = sin(4.0*HO_PI/3.0);
        double l1, l2, l3;
        x += W1 + b1c*W2 + b2c*W3;
        y += 0.0 + b1s*W2 + b2s*W3;
        /* equilateral -> bi-unit reference triangle */
        l1 = (sqrt(3.0)*y + 1.0)/3.0;
        l2 = (-3.0*x - sqrt(3.0)*y + 2.0)/6.0;
        l3 = ( 3.0*x - sqrt(3.0)*y + 2.0)/6.0;
        r[i]    = -l2 + l3 - l1;
        sarr[i] = -l2 - l3 + l1;
    }
    free (L1);
    return 0;
}

/* Warburton's 1D edge warp in product form (evalwarp), used by the tetrahedral
 * construction.  Equivalent in intent to ho_warpfactor above but written as a
 * direct Lagrange product, which is how the 3D code path expresses it. */
static int ho_evalwarp (int p, const double *xnodes, const double *xout,
                        int nr, double *warp)
{
    double xeq[HO_WB_MAXP+1];
    int i, j, k;

    if (p < 1 || p > HO_WB_MAXP) return -1;
    for (i = 1; i <= p+1; i++) xeq[i-1] = -1.0 + 2.0*(p+1-i)/(double)p;

    for (k = 0; k < nr; k++) warp[k] = 0.0;
    for (i = 1; i <= p+1; i++) {
        for (k = 0; k < nr; k++) {
            double d = xnodes[i-1] - xeq[i-1];
            for (j = 2; j <= p; j++)
                if (i != j) d *= (xout[k] - xeq[j-1])/(xeq[i-1] - xeq[j-1]);
            if (i != 1)   d = -d/(xeq[i-1] - xeq[0]);
            if (i != p+1) d =  d/(xeq[i-1] - xeq[p]);
            warp[k] += d;
        }
    }
    return 0;
}

/* In-face shift of the 3D construction (evalshift) */
static int ho_evalshift (int p, double alpha, const double *L1,
                         const double *L2, const double *L3, int n,
                         double *dx, double *dy)
{
    double *gx, *w1, *w2, *w3, *tmp;
    int i, rc = -1;

    /* gx is sized for HO_WB_MAXP+1 entries below, but the fill loop just
     * after ho_gen_1d() writes gx[0..p] -- an unbounded p overflows it.  Not
     * currently reachable: the one caller (ho_wb_tet) already checks
     * p > HO_WB_MAXP before calling in. Kept as its four structurally
     * identical siblings (ho_gen_1d, ho_wb_tri, and the other two guarded at
     * their own entry) all defend themselves the same way; this one should
     * too rather than depend on staying the exception. */
    if (p < 1 || p > HO_WB_MAXP) return -1;

    gx = (double*) malloc ((size_t)(HO_WB_MAXP+1 + 4*n) * sizeof(double));
    if (!gx) return -1;
    w1 = gx + HO_WB_MAXP+1; w2 = w1 + n; w3 = w2 + n; tmp = w3 + n;

    if (ho_gen_1d (CGNS_ENUMV(GaussLobattoLegendre), p, gx)) goto done;
    for (i = 0; i <= p; i++) gx[i] = -gx[i];      /* gaussX = -JacobiGL */

    for (i = 0; i < n; i++) tmp[i] = L3[i] - L2[i];
    if (ho_evalwarp (p, gx, tmp, n, w1)) goto done;
    for (i = 0; i < n; i++) tmp[i] = L1[i] - L3[i];
    if (ho_evalwarp (p, gx, tmp, n, w2)) goto done;
    for (i = 0; i < n; i++) tmp[i] = L2[i] - L1[i];
    if (ho_evalwarp (p, gx, tmp, n, w3)) goto done;

    for (i = 0; i < n; i++) {
        double a1 = alpha*L1[i], a2 = alpha*L2[i], a3 = alpha*L3[i];
        double W1 = (L2[i]*L3[i]) * 4.0*w1[i] * (1.0 + a1*a1);
        double W2 = (L1[i]*L3[i]) * 4.0*w2[i] * (1.0 + a2*a2);
        double W3 = (L1[i]*L2[i]) * 4.0*w3[i] * (1.0 + a3*a3);
        dx[i] = W1 + cos(2.0*HO_PI/3.0)*W2 + cos(4.0*HO_PI/3.0)*W3;
        dy[i] =      sin(2.0*HO_PI/3.0)*W2 + sin(4.0*HO_PI/3.0)*W3;
    }
    rc = 0;
done:
    free (gx);
    return rc;
}

/* Warp&Blend nodes on the bi-unit tetrahedron {r,s,t >= -1, r+s+t <= -1}.
 * Writes (p+1)(p+2)(p+3)/6 points.  Returns 0 on success. */
static int ho_wb_tet (int p, double *r, double *sarr, double *tarr)
{
    static const double alpopt3[] = {
        0.0000, 0.0000, 0.0000, 0.0000, 0.1002, 1.1332, 1.5608, 1.3413,
        1.2577, 1.1603, 1.10153, 0.6080, 0.4523, 0.8856, 0.8717, 0.9655 };
    const double s3 = 1.7320508075688772, s6 = 2.4494897427831781;
    double v[4][3], tg1[4][3], tg2[4][3];
    double *L[4], *xyz, *sh, *w1, *w2, *buf;
    double alpha, A[9], rhs[3];
    int np = (p+1)*(p+2)*(p+3)/6;
    int i, k, face, a, b, c, sk, rc = -1;
    const double tol = 1.0e-10;

    if (p < 1 || p > HO_WB_MAXP) return -1;
    /* bounded by HO_WB_MAXP above; see ho_wb_tri */
    alpha = alpopt3[p];

    buf = (double*) malloc ((size_t)np * 12 * sizeof(double));
    if (!buf) return -1;
    for (i = 0; i < 4; i++) L[i] = buf + i*np;
    xyz = buf + 4*np;                  /* np x 3 */
    sh  = buf + 7*np;                  /* np x 3 */
    w1  = buf + 10*np; w2 = buf + 11*np;

    /* equilateral tetrahedron vertices */
    v[0][0] = -1.0; v[0][1] = -1.0/s3; v[0][2] = -1.0/s6;
    v[1][0] =  1.0; v[1][1] = -1.0/s3; v[1][2] = -1.0/s6;
    v[2][0] =  0.0; v[2][1] =  2.0/s3; v[2][2] = -1.0/s6;
    v[3][0] =  0.0; v[3][1] =  0.0;    v[3][2] =  3.0/s6;

    /* orthogonal face tangents */
    for (k = 0; k < 3; k++) {
        tg1[0][k] = v[1][k]-v[0][k];  tg1[1][k] = v[1][k]-v[0][k];
        tg1[2][k] = v[2][k]-v[1][k];  tg1[3][k] = v[2][k]-v[0][k];
        tg2[0][k] = v[2][k]-0.5*(v[0][k]+v[1][k]);
        tg2[1][k] = v[3][k]-0.5*(v[0][k]+v[1][k]);
        tg2[2][k] = v[3][k]-0.5*(v[1][k]+v[2][k]);
        tg2[3][k] = v[3][k]-0.5*(v[0][k]+v[2][k]);
    }
    for (i = 0; i < 4; i++) {
        double n1 = 0.0, n2 = 0.0;
        for (k = 0; k < 3; k++) { n1 += tg1[i][k]*tg1[i][k]; n2 += tg2[i][k]*tg2[i][k]; }
        n1 = sqrt(n1); n2 = sqrt(n2);
        for (k = 0; k < 3; k++) { tg1[i][k] /= n1; tg2[i][k] /= n2; }
    }

    /* equidistant barycentric coordinates from the reference-tet lattice */
    sk = 0;
    for (c = 0; c <= p; c++)
        for (b = 0; b <= p - c; b++)
            for (a = 0; a <= p - b - c; a++) {
                double rr = -1.0 + 2.0*a/(double)p;
                double ss = -1.0 + 2.0*b/(double)p;
                double tt = -1.0 + 2.0*c/(double)p;
                L[0][sk] = (1.0+tt)/2.0;
                L[1][sk] = (1.0+ss)/2.0;
                L[2][sk] = -(1.0+rr+ss+tt)/2.0;
                L[3][sk] = (1.0+rr)/2.0;
                sk++;
            }

    for (i = 0; i < np; i++) {
        for (k = 0; k < 3; k++) {
            xyz[i*3+k] = L[2][i]*v[0][k] + L[3][i]*v[1][k]
                       + L[1][i]*v[2][k] + L[0][i]*v[3][k];
            sh[i*3+k] = 0.0;
        }
    }

    for (face = 0; face < 4; face++) {
        double *La, *Lb, *Lc, *Ld;
        switch (face) {
        case 0: La=L[0]; Lb=L[1]; Lc=L[2]; Ld=L[3]; break;
        case 1: La=L[1]; Lb=L[0]; Lc=L[2]; Ld=L[3]; break;
        case 2: La=L[2]; Lb=L[0]; Lc=L[3]; Ld=L[1]; break;
        default:La=L[3]; Lb=L[0]; Lc=L[2]; Ld=L[1]; break;
        }
        if (ho_evalshift (p, alpha, Lb, Lc, Ld, np, w1, w2)) goto done;
        for (i = 0; i < np; i++) {
            double blend = Lb[i]*Lc[i]*Ld[i];
            double denom = (Lb[i]+0.5*La[i])*(Lc[i]+0.5*La[i])*(Ld[i]+0.5*La[i]);
            int onface;
            if (denom > tol)
                blend = (1.0 + (alpha*La[i])*(alpha*La[i]))*blend/denom;
            for (k = 0; k < 3; k++)
                sh[i*3+k] += blend*w1[i]*tg1[face][k] + blend*w2[i]*tg2[face][k];
            /* on this face, replace rather than accumulate */
            onface = (La[i] < tol) &&
                     (((Lb[i] > tol) + (Lc[i] > tol) + (Ld[i] > tol)) < 3);
            if (onface)
                for (k = 0; k < 3; k++)
                    sh[i*3+k] = w1[i]*tg1[face][k] + w2[i]*tg2[face][k];
        }
    }

    /* equilateral tet -> bi-unit reference tet: solve A [r s t]^T = xyz - o */
    for (k = 0; k < 3; k++) {
        A[k*3+0] = 0.5*(v[1][k]-v[0][k]);
        A[k*3+1] = 0.5*(v[2][k]-v[0][k]);
        A[k*3+2] = 0.5*(v[3][k]-v[0][k]);
    }
    for (i = 0; i < np; i++) {
        double M[9];
        for (k = 0; k < 9; k++) M[k] = A[k];
        for (k = 0; k < 3; k++)
            rhs[k] = xyz[i*3+k] + sh[i*3+k]
                   - 0.5*(v[1][k]+v[2][k]+v[3][k]-v[0][k]);
        if (ho_solve (3, M, rhs)) goto done;
        r[i] = rhs[0]; sarr[i] = rhs[1]; tarr[i] = rhs[2];
    }
    rc = 0;
done:
    free (buf);
    return rc;
}

/* Generate the full lattice for a basic element type.  Returns the point count,
 * or -1 when the combination cannot be generated.  The caller frees the three
 * coordinate arrays returned through gu, gv and gw. */
static int ho_gen_lattice (CGNS_ENUMT(ElementType_t) btype,
                           CGNS_ENUMT(ControlPointDistribution_t) dist,
                           int p, double **gu, double **gv, double **gw, int *dim)
{
    double u1[HO_GEN_MAXP+1];
    int i, j, k, np = 0, n1 = p + 1;

    *gu = *gv = *gw = NULL;
    if (p < 0 || p > HO_GEN_MAXP) return -1;

    /* Tensor-product families: the 1D rule is applied independently per
     * parametric direction. */
    if (btype == CGNS_ENUMV(BAR_2) || btype == CGNS_ENUMV(QUAD_4) ||
        btype == CGNS_ENUMV(HEXA_8)) {
        if (ho_gen_1d (dist, p, u1)) return -1;
        *dim = (btype == CGNS_ENUMV(BAR_2)) ? 1 :
               (btype == CGNS_ENUMV(QUAD_4)) ? 2 : 3;
        np = 1;
        for (i = 0; i < *dim; i++) np *= n1;
        *gu = (double*) malloc ((size_t)np * sizeof(double));
        *gv = (double*) malloc ((size_t)np * sizeof(double));
        *gw = (double*) malloc ((size_t)np * sizeof(double));
        if (!*gu || !*gv || !*gw) { free(*gu); free(*gv); free(*gw); return -1; }
        np = 0;
        if (*dim == 1) {
            for (i = 0; i < n1; i++) { (*gu)[np]=u1[i]; (*gv)[np]=0; (*gw)[np]=0; np++; }
        } else if (*dim == 2) {
            for (j = 0; j < n1; j++) for (i = 0; i < n1; i++)
                { (*gu)[np]=u1[i]; (*gv)[np]=u1[j]; (*gw)[np]=0; np++; }
        } else {
            for (k = 0; k < n1; k++) for (j = 0; j < n1; j++) for (i = 0; i < n1; i++)
                { (*gu)[np]=u1[i]; (*gv)[np]=u1[j]; (*gw)[np]=u1[k]; np++; }
        }
        return np;
    }

    /* Triangle with WarpAndBlend: the Warburton construction above. */
    if (btype == CGNS_ENUMV(TRI_3) && dist == CGNS_ENUMV(WarpAndBlend)) {
        *dim = 2;
        np = (p+1)*(p+2)/2;
        *gu = (double*) malloc ((size_t)np * sizeof(double));
        *gv = (double*) malloc ((size_t)np * sizeof(double));
        *gw = (double*) calloc ((size_t)np, sizeof(double));
        if (!*gu || !*gv || !*gw) { free(*gu); free(*gv); free(*gw); return -1; }
        if (ho_wb_tri (p, *gu, *gv)) {
            free(*gu); free(*gv); free(*gw);
            *gu = *gv = *gw = NULL;
            return -1;
        }
        return np;
    }

    /* Tetrahedron with WarpAndBlend */
    if (btype == CGNS_ENUMV(TETRA_4) && dist == CGNS_ENUMV(WarpAndBlend)) {
        *dim = 3;
        np = (p+1)*(p+2)*(p+3)/6;
        *gu = (double*) malloc ((size_t)np * sizeof(double));
        *gv = (double*) malloc ((size_t)np * sizeof(double));
        *gw = (double*) malloc ((size_t)np * sizeof(double));
        if (!*gu || !*gv || !*gw) { free(*gu); free(*gv); free(*gw); return -1; }
        if (ho_wb_tet (p, *gu, *gv, *gw)) {
            free(*gu); free(*gv); free(*gw);
            *gu = *gv = *gw = NULL;
            return -1;
        }
        return np;
    }

    /* Other simplex cases: only the equidistant barycentric lattice is
     * generated.  The Fekete distributions are not, so those are reported
     * unchecked rather than compared against the wrong set. */
    if (dist != CGNS_ENUMV(Equidistant)) return -1;

    if (btype == CGNS_ENUMV(TRI_3)) {
        *dim = 2;
        np = (p+1)*(p+2)/2;
        *gu = (double*) malloc ((size_t)np * sizeof(double));
        *gv = (double*) malloc ((size_t)np * sizeof(double));
        *gw = (double*) malloc ((size_t)np * sizeof(double));
        if (!*gu || !*gv || !*gw) { free(*gu); free(*gv); free(*gw); return -1; }
        np = 0;
        for (j = 0; j <= p; j++) for (i = 0; i <= p - j; i++) {
            (*gu)[np] = -1.0 + 2.0*i/(double)p;
            (*gv)[np] = -1.0 + 2.0*j/(double)p;
            (*gw)[np] = 0.0;
            np++;
        }
        return np;
    }
    if (btype == CGNS_ENUMV(TETRA_4)) {
        *dim = 3;
        np = (p+1)*(p+2)*(p+3)/6;
        *gu = (double*) malloc ((size_t)np * sizeof(double));
        *gv = (double*) malloc ((size_t)np * sizeof(double));
        *gw = (double*) malloc ((size_t)np * sizeof(double));
        if (!*gu || !*gv || !*gw) { free(*gu); free(*gv); free(*gw); return -1; }
        np = 0;
        for (k = 0; k <= p; k++) for (j = 0; j <= p - k; j++)
            for (i = 0; i <= p - j - k; i++) {
                (*gu)[np] = -1.0 + 2.0*i/(double)p;
                (*gv)[np] = -1.0 + 2.0*j/(double)p;
                (*gw)[np] = -1.0 + 2.0*k/(double)p;
                np++;
            }
        return np;
    }
    return -1;      /* PENTA, PYRA: layout is the writer's responsibility */
}

/* Nearest-neighbour bijection between two point sets.  Returns 0 when every
 * generated point matches a distinct stored point within tol. */
static int ho_points_match (const double *su, const double *sv, const double *sw,
                            const double *gu, const double *gv, const double *gw,
                            int np, int dim, double tol)
{
    char *used = (char*) calloc ((size_t)np, 1);
    int i, j, ok = 0;

    if (!used) return -1;
    for (i = 0; i < np; i++) {
        int best = -1;
        double bestd = 0.0;
        for (j = 0; j < np; j++) {
            double d, du, dv, dw;
            if (used[j]) continue;
            du = gu[i] - su[j];
            dv = (dim > 1) ? gv[i] - sv[j] : 0.0;
            dw = (dim > 2) ? gw[i] - sw[j] : 0.0;
            d = du*du + dv*dv + dw*dw;
            if (best < 0 || d < bestd) { best = j; bestd = d; }
        }
        /* Negated <= rather than >, so a NaN distance counts as a mismatch.
         * NaN can come straight from the file's own coordinates, and "NaN > tol"
         * is false -- which would report unusable data as a match. */
        if (best < 0 || !(sqrt(bestd) <= tol)) { ok = -1; break; }
        used[best] = 1;
    }
    free (used);
    return ok;
}

/* Run the comparison and report.  Silent when it agrees. */
static void ho_check_distribution (const char *what, const char *nodename,
                                   CGNS_ENUMT(ElementType_t) etype,
                                   CGNS_ENUMT(ControlPointDistribution_t) dist,
                                   int p, int npt,
                                   const double *pu, const double *pv, const double *pw)
{
    CGNS_ENUMT(ElementType_t) btype;
    double *gu, *gv, *gw;
    int np, dim = 0;

    if (cg_element_basic_element_type (etype, &btype) != CG_OK) return;

    /* Degree 0 has a single control point, and a single point is unisolvent for
     * P0 wherever it sits, so no position can be called wrong and there is
     * nothing to compare.  Skipping is not merely defensive: comparing here
     * would flag a conformant file, and on the simplex lattices the degree-0
     * spacing (2*i/p) is 0/0, whose NaN silently satisfies the tolerance test
     * and made the check accept arbitrary coordinates. */
    if (p == 0) {
        if (verbose)
            printf ("      degree 0: single control point, unisolvent for P0 at "
                    "any position -- nothing to compare\n");
        return;
    }

    np = ho_gen_lattice (btype, dist, p, &gu, &gv, &gw, &dim);
    if (np < 0) {
        /* Report the comparison as NOT PERFORMED, never as a mismatch: this
         * implementation not generating a family says nothing about the file,
         * and the coordinates are authoritative regardless. */
        warning (3, "%s \"%s\": comparison against %s not performed -- this build "
                    "does not generate that family for %s. The stored coordinates "
                    "are authoritative and remain valid.",
                 what, nodename, cg_ControlPointDistributionName(dist),
                 cg_ElementTypeName(btype));
        return;
    }
    if (npt < np) {
        /* An incomplete (serendipity) set: cg_open has already checked that
         * its count is an admitted space.  The generated family is the
         * complete lattice, so comparing the two would report a false
         * mismatch; the comparison is not performed. */
        warning (3, "%s \"%s\": %d control points form an incomplete space at "
                    "degree %d; comparison against %s (complete lattice, %d nodes) "
                    "not performed.", what, nodename, npt, p,
                 cg_ControlPointDistributionName(dist), np);
        free(gu); free(gv); free(gw);
        return;
    }
    if (np != npt) {
        /* A count that differs from the named family's is the same
         * name-versus-coordinates disagreement as a position mismatch, so it
         * takes the same severity: an error under -s, a warning otherwise. */
        if (strict_cpex45)
            error("%s \"%s\": %s at degree %d has %d nodes but %d control points "
                  "are stored. Correct or remove the name; do not alter the "
                  "coordinates.", what, nodename,
                  cg_ControlPointDistributionName(dist), p, np, npt);
        else
            warning(1, "%s \"%s\": %s at degree %d has %d nodes but %d control "
                       "points are stored. The coordinates are authoritative; the "
                       "name should be corrected or removed.", what, nodename,
                    cg_ControlPointDistributionName(dist), p, np, npt);
        free(gu); free(gv); free(gw);
        return;
    }

    if (ho_points_match (pu, pv, pw, gu, gv, gw, np, dim, HO_DIST_TOL)) {
        /* The coordinates are authoritative and the name is advisory, so a
         * mismatch is not grounds for rejecting the file: it is an error only
         * under -s, and the remedy is to correct or drop the name, never to
         * alter the coordinates. */
        if (strict_cpex45)
            error("%s \"%s\": the stored control points do not match the named "
                  "distribution %s at degree %d (compared as sets, tolerance %g). "
                  "Correct or remove the name; do not alter the coordinates.",
                  what, nodename,
                  cg_ControlPointDistributionName(dist), p, HO_DIST_TOL);
        else
            warning (1, "%s \"%s\": the stored control points do not match the named "
                        "distribution %s at degree %d. The coordinates are "
                        "authoritative; the name should be corrected or removed.",
                     what, nodename,
                     cg_ControlPointDistributionName(dist), p);
    }
    else if (verbose) {
        printf ("      control points match %s at degree %d\n",
                cg_ControlPointDistributionName(dist), p);
    }
    free(gu); free(gv); free(gw);
}

/*=======================================================================*/

/* Family index (1-based) named by the current zone's FamilyName_t, or 0.
 * Restores the goto position to the zone before returning. */
static int ho_zone_family (void)
{
    char famname[CG_MAX_NAME_LENGTH+1];
    int m;

    go_absolute ("Zone_t", cgnszone, NULL);
    if (cg_famname_read (famname) != CG_OK) return 0;

    for (m = 0; m < NumFamily; m++) {
        if (0 == strcmp (famname, Family[m])) return m + 1;
    }
    return 0;
}

/* Per-element degree-of-freedom count, per CPEX-0045 (cited without a
 * section number -- see the note at cgnslib.h's solution-interpolation
 * lookup comment on why a v3-draft section number is not repeated here).
 *
 * N_DOFs(e) is defined by the SolutionInterpolation_t matching element e, so it
 * depends on the declared interpolation type -- the Lagrange nodal count and
 * the modal Pascal count differ (a QUAD at degree 2 has 9 nodal but only 6
 * modal DOFs).  Returns 0 on success and -1 when the basis cannot be resolved,
 * in which case the caller must skip the size check rather than assume one.
 *
 * Leaves the goto position undefined; callers re-establish it. */
static int ho_ndofs (int fnum, CGNS_ENUMT(ElementType_t) el_type,
                     int spatialDegree, int temporalDegree, cgsize_t *ndofs)
{
    int sn, npe;
    int sz;
    CGNS_ENUMT(InterpolationType_t) it;

    *ndofs = 0;
    if (fnum <= 0) return -1;

    if (cg_solution_interpolation_find (cgnsfn, cgnsbase, fnum, el_type,
                                        spatialDegree, temporalDegree,
                                        &sn, &it) != CG_OK)
        return -1;

    if (it == CGNS_ENUMV(ParametricMonomialsPascal) ||
        it == CGNS_ENUMV(CartesianMonomialsPascal)) {
        if (cg_solution_monomial_size (el_type, spatialDegree, temporalDegree,
                                       &sz) != CG_OK) return -1;
        *ndofs = sz;
        return 0;
    }

    if (it == CGNS_ENUMV(ParametricLagrange)) {
        /* The stored NumberOfPoints is authoritative: it is what the file
         * records, and it differs from the complete-space cardinality for the
         * serendipity spaces the standard tabulates (an edge-serendipity QUAD
         * at p=2 stores 4p=8 points, not (p+1)^2=9).  Fall back to the
         * complete space only if the array cannot be read. */
        char aname[33];
        int nd, na;
        cgsize_t dv[3];
        CGNS_ENUMT(DataType_t) dt;

        if (cg_goto (cgnsfn, cgnsbase, "Family_t", fnum,
                     "SolutionInterpolation_t", sn, NULL) == CG_OK &&
            cg_narrays (&na) == CG_OK && na >= 1 &&
            cg_array_info (1, aname, &dt, &nd, dv) == CG_OK &&
            0 == strcmp (aname, "LagrangeControlPoints") && nd == 2) {
            *ndofs = dv[1];
            return 0;
        }
        if (cg_solution_lagrange_interpolation_size (el_type, spatialDegree,
                                                     temporalDegree, &sz) != CG_OK)
            return -1;
        *ndofs = sz;
        return 0;
    }

    /* IsoParametric: the solution reuses the mesh basis. The mesh's own
     * ElementInterpolation_t may carry an explicit LagrangeControlPoints
     * array for an incomplete/serendipity control-point set, whose stored
     * point count -- not the complete-space cg_npe() count -- is the basis
     * actually resolved, exactly as the library's cgi_ho_ndofs() resolves
     * it (cgns_internals.c). Fall back to cg_npe() only when no such
     * node/array is found. */
    if (it == CGNS_ENUMV(IsoParametric)) {
        int ne, n2;
        cgsize_t mesh_npe = 0;

        if (fnum > 0 && cg_nelement_interpolation_read(cgnsfn, cgnsbase,
                fnum, &ne) == CG_OK) {
            for (n2 = 1; n2 <= ne; n2++) {
                char ename[33];
                CGNS_ENUMT(ElementType_t) eet;
                char aname[33];
                int nd, na;
                cgsize_t dv[3];
                CGNS_ENUMT(DataType_t) dt;

                if (cg_element_interpolation_read(cgnsfn, cgnsbase, fnum, n2,
                        ename, &eet) != CG_OK || eet != el_type)
                    continue;

                if (cg_goto(cgnsfn, cgnsbase, "Family_t", fnum,
                            "ElementInterpolation_t", n2, NULL) == CG_OK &&
                    cg_narrays(&na) == CG_OK && na >= 1 &&
                    cg_array_info(1, aname, &dt, &nd, dv) == CG_OK &&
                    0 == strcmp(aname, "LagrangeControlPoints") && nd == 2) {
                    mesh_npe = dv[1];
                }
                break;
            }
        }

        if (mesh_npe > 0) {
            npe = (int)mesh_npe;
        }
        else if (cg_npe (el_type, &npe) != CG_OK) return -1;

        *ndofs = (cgsize_t)npe * (temporalDegree + 1);
        return 0;
    }

    return -1;
}

/* Memoized wrapper around ho_ndofs().  A MIXED section's connectivity is
 * walked element by element, and ho_ndofs() resolves a SolutionInterpolation_t
 * by cg_goto()/cg_narrays()/cg_array_info() every time it is called -- on a
 * multi-million element mesh that turns cgnscheck into a multi-million-lookup
 * HDF5 traversal even though the answer depends only on the element type for
 * a given (base, family, spatialDegree, temporalDegree).  Cache on that key,
 * indexed by the bounded ElementType_t enum. */
static int ho_ndofs_cached (int fnum, CGNS_ENUMT(ElementType_t) el_type,
                            int spatialDegree, int temporalDegree,
                            cgsize_t *ndofs)
{
    static int cache_fnum = -1, cache_base = -1, cache_os = -1, cache_ot = -1;
    static cgsize_t cache_ndofs[NofValidElementTypes];
    static signed char cache_state[NofValidElementTypes]; /* 0=unknown, 1=ok, -1=error */

    if (el_type < 0 || el_type >= NofValidElementTypes) return -1;

    if (fnum != cache_fnum || cgnsbase != cache_base ||
        spatialDegree != cache_os || temporalDegree != cache_ot) {
        memset (cache_state, 0, sizeof(cache_state));
        cache_fnum = fnum;
        cache_base = cgnsbase;
        cache_os = spatialDegree;
        cache_ot = temporalDegree;
    }

    if (cache_state[el_type] == 0) {
        cgsize_t v = 0;
        cache_state[el_type] =
            ho_ndofs (fnum, el_type, spatialDegree, temporalDegree, &v) ? -1 : 1;
        cache_ndofs[el_type] = v;
    }

    if (cache_state[el_type] < 0) return -1;
    *ndofs = cache_ndofs[el_type];
    return 0;
}

/* Accumulate DOFs for the elements of one section that fall in [rmin,rmax].
 * Handles MIXED by walking the connectivity element by element. */
static int ho_section_size (ELEMSET *set, int fnum, int spatialDegree,
                            int temporalDegree, cgsize_t rmin, cgsize_t rmax,
                            cgsize_t *datasize)
{
    cgsize_t ndofs, e;
    int edim, cdim;

    if (rmin > rmax) return 0;

    if (set->type == CGNS_ENUMV(MIXED)) {
        /* Per-element types come from the connectivity stream */
        if (set->elements == NULL || set->offsets == NULL) return -1;
        for (e = rmin; e <= rmax; e++) {
            cgsize_t off = set->offsets[e - set->is];
            CGNS_ENUMT(ElementType_t) et;
            int eldim;
            /* ElementStartOffset comes straight from the file: bounds-check
             * it before using it to index *elements.  A corrupt or
             * hand-edited offset here would otherwise be an out-of-bounds
             * read, and the type it names determines everything downstream. */
            if (off < 0 || off >= set->datasize) {
                error ("element set \"%s\": ElementStartOffset[%" PRIdCGSIZE
                       "] = %" PRIdCGSIZE " is outside the connectivity "
                       "array (size %" PRIdCGSIZE ")",
                       set->name, e - set->is, off, set->datasize);
                return -1;
            }
            et = (CGNS_ENUMT(ElementType_t))set->elements[off];
            if (et < CGNS_ENUMV(NODE) || et >= NofValidElementTypes) {
                error ("element set \"%s\": element %" PRIdCGSIZE
                       " has invalid element type %d", set->name, e, (int)et);
                return -1;
            }
            /* A boundary face inside a MIXED section is not part of the
             * location domain, so it carries no DOFs -- the same per-element
             * test the non-MIXED branch below applies per section. */
            if (cg_element_dimension (et, &eldim) == CG_OK && eldim < CellDim)
                continue;
            if (ho_ndofs_cached (fnum, et, spatialDegree, temporalDegree, &ndofs)) return -1;
            *datasize += ndofs;
        }
        return 0;
    }

    /* A FlowSolution_t covers the zone's cells; boundary/edge sections are not
     * part of the location domain and contribute nothing. */
    cdim = CellDim;
    if (cg_element_dimension (set->type, &edim) == CG_OK && edim < cdim) return 0;

    if (ho_ndofs (fnum, set->type, spatialDegree, temporalDegree, &ndofs)) return -1;
    *datasize += (rmax - rmin + 1) * ndofs;
    return 0;
}

/* Number of cells in a zone: elements whose dimension equals CellDim.  This is
 * the element set a high-order FlowSolution_t covers, so it is what both the
 * field arrays and CharacteristicLength are sized against.  Returns -1 if a
 * MIXED section cannot be walked. */
static cgsize_t ho_zone_ncells (ZONE *z)
{
    int i, eldim;
    cgsize_t ncells = 0, e;

    for (i = 0; i < z->nsets; i++) {
        ELEMSET *set = &z->sets[i];

        if (set->type != CGNS_ENUMV(MIXED)) {
            if (cg_element_dimension (set->type, &eldim) == CG_OK &&
                eldim < CellDim) continue;
            ncells += set->ie - set->is + 1;
            continue;
        }

        if (set->elements == NULL || set->offsets == NULL) return -1;
        for (e = set->is; e <= set->ie; e++) {
            cgsize_t off = set->offsets[e - set->is];
            CGNS_ENUMT(ElementType_t) et;

            if (off < 0 || off >= set->datasize) return -1;
            et = (CGNS_ENUMT(ElementType_t))set->elements[off];
            if (et < CGNS_ENUMV(NODE) || et >= NofValidElementTypes) return -1;
            if (cg_element_dimension (et, &eldim) == CG_OK && eldim >= CellDim)
                ncells++;
        }
    }
    return ncells;
}

static cgsize_t get_ho_data_size (ZONE *z, int fnum, int spatialDegree, int temporalDegree)
{
    int i;
    cgsize_t datasize = 0;

    for (i = 0 ; i < z->nsets ; i++)
    {
      ELEMSET *set = &z->sets[i];

      if (ho_section_size (set, fnum, spatialDegree, temporalDegree,
                           set->is, set->ie, &datasize)) return -1;
    }

    return datasize;
}

/*=======================================================================*/

static cgsize_t get_ho_data_size_range (ZONE *z, int fnum, int spatialDegree, int temporalDegree,
                                        cgsize_t *range)
{
    int i;
    cgsize_t rmin, rmax;
    cgsize_t datasize = 0;

    for (i = 0 ; i < z->nsets ; i++)
    {
      ELEMSET *set = &z->sets[i];

      // Get element count bellonging to this element section range
      rmin = MAX(set->is,range[0]);
      rmax = MIN(set->ie,range[1]);

      if (ho_section_size (set, fnum, spatialDegree, temporalDegree,
                           rmin, rmax, &datasize)) return -1;
    }

    return datasize;
}

/*=======================================================================*/

static cgsize_t get_ho_data_size_list (ZONE *z, int fnum, int spatialDegree, int temporalDegree,
                                        cgsize_t *list, cgsize_t npts)
{
    cgsize_t p;
    int i;
    cgsize_t datasize = 0;
    short done;

    // Loop over Points
    for (p = 0 ; p < npts ; p++)
    {
      cgsize_t id = list[p];
      done = 0;

      for (i = 0 ; i < z->nsets ; i++)
      {
        ELEMSET *set = &z->sets[i];

        if (id > set->ie || id < set->is ) continue;

        done = 1;

        if (ho_section_size (set, fnum, spatialDegree, temporalDegree,
                             id, id, &datasize)) return -1;
        break;
      }

      if (done == 0) {
        error("Element %"PRIdCGSIZE" from ptset PointList not found in Elements_t",id);
        return -1;
      }
    }

    return datasize;
}

/*=======================================================================*/

/* ---- Basis resolution for a high-order FlowSolution_t ------------------
 *
 * CPEX-0045 v4 requires a SolutionInterpolation_t in the zone's family for
 * every (basic element type, SpatialDegree, TemporalDegree) triplet arising
 * among the cells a block covers.  The cells are the elements whose dimension
 * equals CellDimension -- boundary-face sections, and boundary faces inside a
 * MIXED section, are not part of the location domain -- and the lookup is made
 * per cell type, so a zone with several cell types is checked too. */

/* The incomplete element tags for which CPEX-0045 defines no interpolation
 * space (an IsoParametric basis does not resolve for them). */
static int ho_incomplete_undefined (CGNS_ENUMT(ElementType_t) et)
{
    switch (et) {
    case CGNS_ENUMV(TRI_9):    case CGNS_ENUMV(TRI_12):
    case CGNS_ENUMV(TETRA_16): case CGNS_ENUMV(TETRA_22): case CGNS_ENUMV(TETRA_34):
    case CGNS_ENUMV(PENTA_24): case CGNS_ENUMV(PENTA_33): case CGNS_ENUMV(PENTA_38):
    case CGNS_ENUMV(PENTA_66):
    case CGNS_ENUMV(PYRA_21):  case CGNS_ENUMV(PYRA_29):  case CGNS_ENUMV(PYRA_P4_29):
    case CGNS_ENUMV(PYRA_50):
        return 1;
    default:
        return 0;
    }
}

#define HO_RES_OK         0
#define HO_RES_NOCELLS    1   /* the block covers no cells: nothing to resolve */
#define HO_RES_NOBINDING  2   /* the zone has no FamilyName_t */
#define HO_RES_NOFAMILY   3   /* the named Family_t does not exist */
#define HO_RES_NONODES    4   /* the family carries no SolutionInterpolation_t */
#define HO_RES_NOTRIPLET  5   /* some cell type has no matching triplet */

typedef struct {
    int cause;
    char famname[CG_MAX_NAME_LENGTH+1];
    char present[NofValidElementTypes];   /* cell types the block covers */
    char missing[NofValidElementTypes];   /* of those, the unresolved ones */
    char isoundef[NofValidElementTypes];  /* of those, IsoParametric on a tag
                                             with no defined space */
    int any_cmp;        /* some cell type resolves to CartesianMonomialsPascal */
    int any_userdef;    /* some cell type resolves to UserDefined */
} HO_BASIS;

static void ho_mark_type (CGNS_ENUMT(ElementType_t) et, char *present)
{
    int eldim;
    if (et < CGNS_ENUMV(NODE) || et >= NofValidElementTypes) return;
    if (cg_element_dimension (et, &eldim) == CG_OK && eldim < CellDim) return;
    present[et] = 1;
}

/* Mark the cell types of the elements of one section within [rmin,rmax].
 * Malformed MIXED data is skipped here; the sizing walk reports it. */
static void ho_mark_section (ELEMSET *set, cgsize_t rmin, cgsize_t rmax,
                             char *present)
{
    cgsize_t e;

    if (rmin > rmax) return;
    if (set->type != CGNS_ENUMV(MIXED)) {
        ho_mark_type (set->type, present);
        return;
    }
    if (set->elements == NULL || set->offsets == NULL) return;
    for (e = rmin; e <= rmax; e++) {
        cgsize_t off = set->offsets[e - set->is];
        if (off < 0 || off >= set->datasize) return;
        ho_mark_type ((CGNS_ENUMT(ElementType_t))set->elements[off], present);
    }
}

/* Mark the cell types covered by a block: the whole zone, a PointRange, or a
 * PointList (ptset is NULL for a whole-zone block).  A PointList entry that
 * names no element is reported here, whether or not the basis resolves;
 * returns the number of such entries. */
static int ho_block_types (ZONE *z, CGNS_ENUMT(PointSetType_t) ptype,
                           const cgsize_t *ptset, cgsize_t npts,
                           const cgsize_t *range, char *present)
{
    cgsize_t p, first = 0;
    int i, nbad = 0;

    for (i = 0; i < z->nsets; i++) {
        ELEMSET *set = &z->sets[i];
        if (ptset == NULL)
            ho_mark_section (set, set->is, set->ie, present);
        else if (ptype == CGNS_ENUMV(PointRange))
            ho_mark_section (set, MAX(set->is, range[0]),
                             MIN(set->ie, range[1]), present);
    }
    if (ptset == NULL || ptype != CGNS_ENUMV(PointList)) return 0;
    for (p = 0; p < npts; p++) {
        for (i = 0; i < z->nsets; i++) {
            ELEMSET *set = &z->sets[i];
            if (ptset[p] >= set->is && ptset[p] <= set->ie) {
                ho_mark_section (set, ptset[p], ptset[p], present);
                break;
            }
        }
        if (i == z->nsets && nbad++ == 0) first = ptset[p];
    }
    if (nbad == 1)
        error("Element %"PRIdCGSIZE" from ptset PointList not found in "
              "Elements_t", first);
    else if (nbad > 1)
        error("Element %"PRIdCGSIZE" from ptset PointList not found in "
              "Elements_t (%d entries in all name no element)", first, nbad);
    return nbad;
}

/* Resolve the basis of every cell type in b->present.  Moves the goto
 * position; the caller re-establishes it. */
static void ho_resolve_basis (int os, int ot, HO_BASIS *b)
{
    int fnum = 0, m, nsi = 0, et, ntypes = 0, nmissing = 0;

    go_absolute ("Zone_t", cgnszone, NULL);
    if (cg_famname_read (b->famname) != CG_OK) {
        b->cause = HO_RES_NOBINDING;
        return;
    }
    for (m = 0; m < NumFamily; m++) {
        if (0 == strcmp (b->famname, Family[m])) { fnum = m + 1; break; }
    }
    if (fnum == 0) { b->cause = HO_RES_NOFAMILY; return; }

    for (et = 0; et < NofValidElementTypes; et++)
        if (b->present[et]) ntypes++;
    if (ntypes == 0) { b->cause = HO_RES_NOCELLS; return; }

    if (cg_nsolution_interpolation_read (cgnsfn, cgnsbase, fnum, &nsi) != CG_OK ||
        nsi == 0) {
        b->cause = HO_RES_NONODES;
        return;
    }

    for (et = 0; et < NofValidElementTypes; et++) {
        int sn;
        CGNS_ENUMT(InterpolationType_t) it;
        if (!b->present[et]) continue;
        /* The exact tag, which cg_solution_interpolation_find() falls back to
         * the basic type from, exactly as ho_ndofs() resolves it. */
        if (cg_solution_interpolation_find (cgnsfn, cgnsbase, fnum,
                (CGNS_ENUMT(ElementType_t))et, os, ot, &sn, &it) != CG_OK) {
            b->missing[et] = 1;
            nmissing++;
            continue;
        }
        /* IsoParametric takes the element's own tag as the basis, and the
         * incomplete tags with no defined space provide none. */
        if (it == CGNS_ENUMV(IsoParametric) &&
            ho_incomplete_undefined ((CGNS_ENUMT(ElementType_t))et)) {
            b->missing[et] = 1;
            b->isoundef[et] = 1;
            nmissing++;
            continue;
        }
        if (it == CGNS_ENUMV(CartesianMonomialsPascal)) b->any_cmp = 1;
        if (it == CGNS_ENUMV(InterpolationTypeUserDefined)) b->any_userdef = 1;
    }
    b->cause = nmissing ? HO_RES_NOTRIPLET : HO_RES_OK;
}

/* Report an unresolvable basis, naming which cause applies.  A reader must
 * not reject such a file -- the extents are on disk -- but the file is
 * non-conformant, so it is an error under -s and a warning otherwise.  Either
 * way field-length validation is disabled; no default count is assumed. */
static void ho_report_basis (const HO_BASIS *b, int os, int ot)
{
    int et;

    switch (b->cause) {
    case HO_RES_NOBINDING:
        if (strict_cpex45)
            error("CPEX-0045: the zone has no FamilyName_t, so no "
                  "SolutionInterpolation_t can be resolved for "
                  "(spatialDegree=%d, temporalDegree=%d); field-length "
                  "validation is disabled.", os, ot);
        else
            warning(1, "CPEX-0045: the zone has no FamilyName_t, so no "
                       "SolutionInterpolation_t can be resolved for "
                       "(spatialDegree=%d, temporalDegree=%d); field-length "
                       "validation is disabled.", os, ot);
        break;
    case HO_RES_NOFAMILY:
        if (strict_cpex45)
            error("CPEX-0045: the zone's FamilyName_t names \"%s\", but no such "
                  "Family_t exists in this base, so no SolutionInterpolation_t "
                  "can be resolved; field-length validation is disabled.",
                  b->famname);
        else
            warning(1, "CPEX-0045: the zone's FamilyName_t names \"%s\", but no "
                       "such Family_t exists in this base, so no "
                       "SolutionInterpolation_t can be resolved; field-length "
                       "validation is disabled.", b->famname);
        break;
    case HO_RES_NONODES:
        if (strict_cpex45)
            error("CPEX-0045: the zone's Family_t \"%s\" carries no "
                  "SolutionInterpolation_t nodes, so the basis of this "
                  "high-order solution cannot be resolved; field-length "
                  "validation is disabled.", b->famname);
        else
            warning(1, "CPEX-0045: the zone's Family_t \"%s\" carries no "
                       "SolutionInterpolation_t nodes, so the basis of this "
                       "high-order solution cannot be resolved; field-length "
                       "validation is disabled.", b->famname);
        break;
    case HO_RES_NOTRIPLET: {
        char done[NofValidElementTypes];
        memset (done, 0, sizeof(done));
        for (et = 0; et < NofValidElementTypes; et++) {
            CGNS_ENUMT(ElementType_t) basic;
            if (!b->missing[et]) continue;
            if (b->isoundef[et]) {
                if (strict_cpex45)
                    error("the IsoParametric SolutionInterpolation_t at "
                          "(spatialDegree=%d, temporalDegree=%d) does not resolve "
                          "for %s elements, an incomplete tag with no defined "
                          "interpolation space; field-length validation is "
                          "disabled.", os, ot,
                          cg_ElementTypeName((CGNS_ENUMT(ElementType_t))et));
                else
                    warning(1, "the IsoParametric SolutionInterpolation_t at "
                               "(spatialDegree=%d, temporalDegree=%d) does not "
                               "resolve for %s elements (no defined interpolation "
                               "space); field-length validation is disabled.",
                            os, ot, cg_ElementTypeName((CGNS_ENUMT(ElementType_t))et));
                continue;
            }
            if (cg_element_basic_element_type ((CGNS_ENUMT(ElementType_t))et,
                                               &basic) != CG_OK ||
                basic < 0 || basic >= NofValidElementTypes)
                basic = (CGNS_ENUMT(ElementType_t))et;
            /* one report per triplet, however many exact tags share it */
            if (done[basic]) continue;
            done[basic] = 1;
            if (strict_cpex45)
                error("no SolutionInterpolation_t block exists in the zone's "
                      "Family_t \"%s\" with (basic_element_type=%s, "
                      "spatialDegree=%d, temporalDegree=%d); the field data has "
                      "no basis to size or position its degrees of freedom, and "
                      "field-length validation is disabled.", b->famname,
                      cg_ElementTypeName(basic), os, ot);
            else
                warning(1, "no SolutionInterpolation_t block found in the zone's "
                           "Family_t \"%s\" matching (basic_element_type=%s, "
                           "spatialDegree=%d, temporalDegree=%d); field-length "
                           "validation is disabled.", b->famname,
                        cg_ElementTypeName(basic), os, ot);
        }
        break;
    }
    default:
        break;
    }
}

/*=======================================================================*/

static int read_dataclass (void)
{
    int ierr;
    CGNS_ENUMT(DataClass_t) dataclass;

    ierr = cg_dataclass_read (&dataclass);
    if (ierr) {
        if (ierr != CG_NODE_NOT_FOUND) error_exit("cg_dataclass_read");
        return -1;
    }
    return (int)dataclass;
}

/*-----------------------------------------------------------------------*/

static int *read_units (int units[9])
{
    int n, ierr;
    CGNS_ENUMT(MassUnits_t) mass;
    CGNS_ENUMT(LengthUnits_t) length;
    CGNS_ENUMT(TimeUnits_t) time;
    CGNS_ENUMT(TemperatureUnits_t) temp;
    CGNS_ENUMT(AngleUnits_t) angle;
    CGNS_ENUMT(ElectricCurrentUnits_t) current;
    CGNS_ENUMT(SubstanceAmountUnits_t) amount;
    CGNS_ENUMT(LuminousIntensityUnits_t) intensity;

    for (n = 0; n < 9; n++)
        units[n] = 0;
    ierr = cg_unitsfull_read (&mass, &length, &time, &temp, &angle,
                              &current, &amount, &intensity);
    if (ierr) {
        if (ierr != CG_NODE_NOT_FOUND) error_exit("cg_unitsfull_read");
        return NULL;
    }
    cg_nunits (&n);
    units[0] = mass;
    units[1] = length;
    units[2] = time;
    units[3] = temp;
    units[4] = angle;
    units[5] = current;
    units[6] = amount;
    units[7] = intensity;
    units[8] = n;
    return units;
}

/*-----------------------------------------------------------------------*/

static int read_exponents (float exps[9])
{
    int n, ierr;
    CGNS_ENUMT(DataType_t) type;

    for (n = 0; n < 9; n++)
        exps[n] = 0;
    ierr = cg_exponents_info (&type);
    if (ierr) {
        if (ierr != CG_NODE_NOT_FOUND) error_exit("cg_exponents_info");
        return 0;
    }
    if (type == CGNS_ENUMV(RealSingle))
        ierr = cg_expfull_read (exps);
    else if (type == CGNS_ENUMV(RealDouble)) {
        double data[8];
        ierr = cg_expfull_read (data);
        if (ierr == CG_OK) {
            for (n = 0; n < 8; n++)
                exps[n] = (float)data[n];
        }
    }
    else {
        error("invalid data type for exponents");
        return 0;
    }
    if (ierr) {
        if (ierr != CG_NODE_NOT_FOUND)
            error_exit("cg_expfull_read");
        return 0;
    }
    cg_nexponents (&n);
    exps[8] = (float)n;
    return 1;
}

/*-----------------------------------------------------------------------*/

static void print_indent (int indent)
{
    while (indent-- > 0) putchar (' ');
}

/*-----------------------------------------------------------------------*/

static void print_dataclass (int dataclass, int indent)
{
    print_indent (indent);
    printf ("Data Class=");
    if (dataclass < 0)
        puts ("<not specified>");
    else
        puts (cg_DataClassName(dataclass));
}

/*-----------------------------------------------------------------------*/

static void print_units (int *units, int indent)
{
    print_indent (indent);
    printf ("Units=[%s,%s,%s,%s,%s",
        cg_MassUnitsName(units[0]),
        cg_LengthUnitsName(units[1]),
        cg_TimeUnitsName(units[2]),
        cg_TemperatureUnitsName(units[3]),
        cg_AngleUnitsName(units[4]));
    if (units[8] > 5)
        printf (",%s,%s,%s",
            cg_ElectricCurrentUnitsName(units[5]),
            cg_SubstanceAmountUnitsName(units[6]),
            cg_LuminousIntensityUnitsName(units[7]));
    puts ("]");
}

/*-----------------------------------------------------------------------*/

static void print_exponents (float *exps, int indent)
{
    print_indent (indent);
    printf ("Exponents=[%g,%g,%g,%g,%g", exps[0], exps[1],
        exps[2], exps[3], exps[4]);
    if (exps[8] > 5.0)
        printf (",%g,%g,%g", exps[5], exps[6], exps[7]);
    puts ("]");
}

/*=======================================================================*/

static void check_quantity (int dnum, char *name,
    int parclass, int *parunits, int isref, int indent)
{
    int n, ne, dclass, *punits, hasexps, units[9];
    float defexps[8], exps[9];

    go_relative ("DataArray_t", dnum, NULL);
    dclass = read_dataclass ();
    punits = read_units (units);
    hasexps = read_exponents (exps);
    go_relative ("..", 1, NULL);

    if (verbose) {
        if (dclass >= 0) print_dataclass (dclass, indent);
        if (punits != NULL) print_units (punits, indent);
        if (hasexps) print_exponents (exps, indent);
    }
    if (dclass < 0) dclass = parclass;

    if (cg_get_identifier (name, &ne, defexps)) {
        if (isref > 0)
            warning (3, "not a CGNS data-name identifier");
        if (dclass < 0)
            warning (3, "dataclass is not given");
        else if ((CGNS_ENUMT(DataClass_t))dclass == CGNS_ENUMV(Dimensional)) {
            if (punits == NULL && parunits == NULL)
                warning (2, "units not given");
            if (!hasexps)
                warning (2, "exponents not given");
        }
        else {
            if (punits != NULL || hasexps)
                warning (2, "dataclass is %s, but units and/or exponents"
                    " are given", cg_DataClassName(dclass));
        }
        return;
    }

    if (isref < 0) return;

    if (dclass < 0)
        warning (2, "dataclass not given");
    else if ((CGNS_ENUMT(DataClass_t))dclass == CGNS_ENUMV(Dimensional) ||
             (CGNS_ENUMT(DataClass_t))dclass == CGNS_ENUMV(NormalizedByDimensional) ||
             (CGNS_ENUMT(DataClass_t))dclass == CGNS_ENUMV(NormalizedByUnknownDimensional)) {
        if (!ne)
            warning (2, "dataclass does not match CGNS specification");
        if ((CGNS_ENUMT(DataClass_t))dclass == CGNS_ENUMV(Dimensional) &&
            punits == NULL && parunits == NULL)
            warning (2, "units not given for dimensional quantity");
        if (ne > 0) {
            if (hasexps) {
                for (n = 0; n < ne; n++) {
                    if (exps[n] != defexps[n]) break;
                }
                if (n < ne)
                    warning (2, "exponents do not match CGNS specification");
            }
            else
                warning (3, "exponents not given");
        }
    }
    else if ((CGNS_ENUMT(DataClass_t))dclass == CGNS_ENUMV(NondimensionalParameter) ||
             (CGNS_ENUMT(DataClass_t))dclass == CGNS_ENUMV(DimensionlessConstant)) {
        if (ne)
            warning (2, "dataclass does not match CGNS specification");
        if (punits != NULL)
            warning (2, "units given for nondimensional quantity");
        if (hasexps)
            warning (2, "exponents given for nondimensional quantity");
    }
    else
        error ("invalid dataclass");
}

/*-----------------------------------------------------------------------*/

static void check_arrays (int parclass, int *parunits, int isref,
    cgsize_t length, int indent)
{
    int n, narrays, na, ndim;
    cgsize_t size, dims[12];
    int dataclass, *punits, units[9];
    CGNS_ENUMT(DataType_t) datatype;
    char name[33];

    dataclass = read_dataclass ();
    punits = read_units (units);
    if (verbose) {
        if (dataclass >= 0) print_dataclass (dataclass, indent);
        if (punits) print_units (punits, indent);
    }
    if (dataclass < 0) dataclass = parclass;
    if (!punits) punits = parunits;

    if (cg_narrays (&narrays)) error_exit ("cg_narrays");

    for (na = 1; na <= narrays; na++) {
        if (cg_array_info (na, name, &datatype, &ndim, dims))
            error_exit ("cg_array_info");
        print_indent (indent);
        printf ("checking quantity \"%s\"\n", name);
        fflush (stdout);
        for (size = 1, n = 0; n < ndim; n++)
            size *= dims[n];
        if (ndim < 1 || size < 1)
            error ("invalid dimensions");
        if (length < 0 && size != 1 && size != -length)
            error ("array size not 1 or %" PRIdCGSIZE, -length);
        if (length > 0 && size != length)
            error ("array size not %" PRIdCGSIZE, length);
        check_quantity (na, name, dataclass, punits, isref, indent+2);
    }
}

/*-----------------------------------------------------------------------*/

static void check_user_data (int parclass, int *parunits, int indent)
{
    int n, nd, nu, nuser, na, ndim;
    cgsize_t dims[12];
    int dataclass, *punits, units[9];
    char name[33], *desc;
    CGNS_ENUMT(DataType_t) datatype;
    CGNS_ENUMT(GridLocation_t) location;
    CGNS_ENUMT(PointSetType_t) ptype;
    int hasf, haso, hasl, hasp, ordinal;
    cgsize_t npnts;

    if (cg_nuser_data (&nuser)) error_exit ("cg_nuser_data");
    if (nuser <= 0) return;

    for (nu = 1; nu <= nuser; nu++) {
        if (cg_user_data_read (nu, name)) error_exit("cg_user_data_read");
        print_indent (indent);
        printf ("checking user data \"%s\"\n", name);
        fflush (stdout);
        go_relative ("UserDefinedData_t", nu, NULL);
        hasf = cg_famname_read (name);
        if (hasf && hasf != CG_NODE_NOT_FOUND)
            error_exit("cg_famname_read");
        haso = read_ordinal (&ordinal);
        if (haso && haso != CG_NODE_NOT_FOUND)
            error_exit("cg_ordinal_read");
        hasl = read_gridlocation (&location);
        if (hasl && hasl != CG_NODE_NOT_FOUND)
            error_exit("cg_gridlocation_read");
        /* ptset is only allowed below a zone */
        if (cgnszone == 0)
            hasp = CG_NODE_NOT_FOUND;
        else {
            hasp = cg_ptset_info (&ptype, &npnts);
            if (hasp && hasp != CG_NODE_NOT_FOUND)
                error_exit("cg_ptset_info");
        }
        if (verbose) {
            if (hasf == CG_OK) {
                print_indent (indent+2);
                printf ("Family Name=\"%s\"\n", name);
            }
            if (haso == CG_OK) {
                print_indent (indent+2);
                printf ("Ordinal=%d\n", ordinal);
            }
            if (hasl == CG_OK) {
                print_indent (indent+2);
                printf ("Grid Location=%s\n", cg_GridLocationName(location));
            }
            if (hasp == CG_OK) {
                print_indent (indent+2);
                printf ("Point Set Type=%s\n", cg_PointSetTypeName(ptype));
                print_indent (indent+2);
                printf ("Number Points=%" PRIdCGSIZE "\n", npnts);
            }
        }
        if (hasf == CG_OK) {
            for (n = 0; n < NumFamily; n++) {
                if (0 == strcmp (name, Family[n])) break;
            }
            if (n == NumFamily)
                warning (2, "family name \"%s\" not found", name);
        }
        if (verbose > 1) {
            if (cg_ndescriptors (&nd)) error_exit ("cg_ndescriptors");
            for (n = 1; n <= nd; n++) {
                if (cg_descriptor_read (n, name, &desc))
                    error_exit("cg_descriptor_read");
                if (desc != NULL) {
                    print_indent (indent + 2);
                    printf ("Descriptor %s:\n%s\n", name, desc);
                    cg_free (desc);
                }
            }
        }

        dataclass = read_dataclass ();
        punits = read_units (units);
        if (verbose) {
            if (dataclass >= 0) print_dataclass (dataclass, indent + 2);
            if (punits) print_units (punits, indent + 2);
        }
        if (dataclass < 0) dataclass = parclass;
        if (!punits) punits = parunits;

        if (cg_narrays (&na)) error_exit ("cg_narrays");
        for (n = 1; n <= na; n++) {
            if (cg_array_info (n, name, &datatype, &ndim, dims))
                error_exit ("cg_array_info");
            print_indent (indent + 2);
            printf ("checking quantity \"%s\"\n", name);
            fflush (stdout);
            check_quantity (n, name, dataclass, punits, 0, indent+4);
        }

        check_user_data (dataclass, punits, indent + 2);
        go_relative ("..", 1, NULL);
    }
}

/*-----------------------------------------------------------------------*/

static void check_integral (int parclass, int *parunits, int indent)
{
    char *desc, name[33];
    int n, ni, nint, na, nd, ndim;
    cgsize_t dims[12];
    int dataclass, *punits, units[9];
    CGNS_ENUMT(DataType_t) datatype;

    if (cg_nintegrals (&nint)) error_exit ("cg_nintegrals");
    if (nint <= 0) return;
    print_indent (indent);
    puts ("checking integral data");
    fflush (stdout);

    for (ni = 1; ni <= nint; ni++) {
        if (cg_integral_read (ni, name)) error_exit("cg_integral_read");
        go_relative ("IntegralData_t", ni, NULL);
        if (verbose) {
            print_indent (indent + 2);
            printf ("integral data \"%s\"\n", name);
            if (verbose > 1) {
                if (cg_ndescriptors (&nd)) error_exit ("cg_ndescriptors");
                for (n = 1; n <= nd; n++) {
                    if (cg_descriptor_read (n, name, &desc))
                        error_exit("cg_descriptor_read");
                    if (desc != NULL) {
                        print_indent (indent + 4);
                        printf ("Descriptor %s:\n%s\n", name, desc);
                        cg_free (desc);
                    }
                }
            }
        }

        dataclass = read_dataclass ();
        punits = read_units (units);
        if (verbose) {
            if (dataclass >= 0) print_dataclass (dataclass, indent + 4);
            if (punits) print_units (punits, indent + 4);
        }
        if (dataclass < 0) dataclass = parclass;
        if (!punits) punits = parunits;

        if (cg_narrays (&na)) error_exit ("cg_narrays");
        for (n = 1; n <= na; n++) {
            if (cg_array_info (n, name, &datatype, &ndim, dims))
                error_exit ("cg_array_info");
            print_indent (indent + 4);
            printf ("checking quantity \"%s\"\n", name);
            fflush (stdout);
            if (ndim != 1 || dims[0] != 1)
                error ("dimension is not 1");
            check_quantity (n, name, dataclass, punits, 0, indent+6);
        }

        check_user_data (dataclass, punits, indent + 4);
        go_relative ("..", 1, NULL);
    }
}

/*-----------------------------------------------------------------------*/

static void check_rotating (float *point, float *vector,
    int parclass, int *parunits, int indent)
{
    char *desc, name[33];
    int n, na, nd, ndim;
    cgsize_t dims[12];
    int dataclass, *punits, units[9];
    CGNS_ENUMT(DataType_t) datatype;

    go_relative ("RotatingCoordinates_t", 1, NULL);

    if (verbose) {
        print_indent (indent);
        printf ("Center=[%g", point[0]);
        for (nd = 1; nd < PhyDim; nd++)
            printf (",%g", point[nd]);
        puts ("]");
        print_indent (indent);
        printf ("Rate Vector=[%g", vector[0]);
        for (nd = 1; nd < PhyDim; nd++)
            printf (",%g", vector[nd]);
        puts ("]");
    }

    if (verbose > 1) {
        if (cg_ndescriptors (&nd)) error_exit("cg_ndescriptors");
        for (n = 1; n <= nd; n++) {
            if (cg_descriptor_read (n, name, &desc))
                error_exit("cg_descriptor_read");
            if (desc != NULL) {
                print_indent (indent);
                printf ("Descriptor %s:\n%s\n", name, desc);
                cg_free (desc);
            }
        }
    }

    dataclass = read_dataclass ();
    punits = read_units (units);
    if (verbose) {
        if (dataclass >= 0) print_dataclass (dataclass, indent);
        if (punits) print_units (punits, indent);
    }
    if (dataclass < 0) dataclass = parclass;
    if (!punits) punits = parunits;

    if (cg_narrays (&na)) error_exit("cg_narrays");
    for (n = 1; n <= na; n++) {
        if (cg_array_info (n, name, &datatype, &ndim, dims))
            error_exit("cg_array_info");
        print_indent (indent);
        printf ("checking rotating data \"%s\"\n", name);
        fflush (stdout);
        if (strcmp (name, "RotationCenter") &&
            strcmp (name, "RotationRateVector"))
            warning (1, "not valid as child of RotatingCoordinates");
        else
            check_quantity (n, name, dataclass, punits, 1, indent + 4);
    }

    check_user_data (dataclass, punits, indent + 2);

    go_relative ("..", 1, NULL);
}

/*-----------------------------------------------------------------------*/

static void check_convergence (int niter, char *NormDefs,
    int parclass, int *parunits, int indent)
{
    char name[33];
    int n, na, ndim;
    cgsize_t dims[12];
    int dataclass, *punits, units[9];
    CGNS_ENUMT(DataType_t) datatype;

    if (verbose) {
        print_indent (indent);
        printf ("Number Iterations=%d\n", niter);
        if (NormDefs != NULL) {
            print_indent (indent);
            printf ("Norm Definitions=%s\n", NormDefs);
        }
    }
    if (niter < 1)
        warning (2, "number of iterations is not > 0");

    if (verbose > 1) {
        int nd;
        char *desc;
        if (cg_ndescriptors (&nd)) error_exit("cg_ndescriptors");
        for (n = 1; n <= nd; n++) {
            if (cg_descriptor_read (n, name, &desc))
                error_exit("cg_descriptor_read");
            if (desc != NULL && strcmp (name, "NormDefinitions")) {
                print_indent (indent);
                printf ("Descriptor %s:\n%s\n", name, desc);
            }
            if (desc != NULL) cg_free (desc);
        }
    }

    dataclass = read_dataclass ();
    punits = read_units (units);
    if (verbose) {
        if (dataclass >= 0) print_dataclass (dataclass, indent);
        if (punits) print_units (punits, indent);
    }
    if (dataclass < 0) dataclass = parclass;
    if (!punits) punits = parunits;

    if (cg_narrays (&na)) error_exit("cg_narrays");
    for (n = 1; n <= na; n++) {
        if (cg_array_info (n, name, &datatype, &ndim, dims))
            error_exit("cg_array_info");
        print_indent (indent);
        printf ("checking convergence data \"%s\"\n", name);
        fflush (stdout);
        if (ndim != 1 || dims[0] != niter)
            error ("length of array is not the number of iterations");
        if (0 == strncmp (name, "RSD", 3) ||
            0 == strncmp (name, "CHG", 3))
            check_quantity (n, NULL, dataclass, punits, -1, indent + 2);
        else
            check_quantity (n, name, dataclass, punits, 1, indent + 2);
    }

    check_user_data (dataclass, punits, indent);
}

/*-----------------------------------------------------------------------*/

static void check_equation_set (int *flags, int parclass, int *parunits,
    int indent)
{
    char *desc, name[33];
    int n, nd, dataclass, ierr, *punits, units[9], ndiff, diff[6];
    CGNS_ENUMT(GoverningEquationsType_t) governing;
    CGNS_ENUMT(ModelType_t) model;
    int thermrelax, chemkin;
    int emelec, emmagn, emcond;

    ierr = cg_equationset_chemistry_read (&thermrelax, &chemkin);
    if (ierr) {
        if (ierr != CG_NODE_NOT_FOUND)
            error_exit("cg_equationset_chemistry_read");
        thermrelax = chemkin = 0;
    }
    ierr = cg_equationset_elecmagn_read (&emelec, &emmagn, &emcond);
    if (ierr) {
        if (ierr != CG_NODE_NOT_FOUND)
            error_exit("cg_equationset_elecmagn_read");
        emelec = emmagn = emcond = 0;
    }

    go_relative ("FlowEquationSet_t", 1, NULL);

    if (verbose > 1) {
        if (cg_ndescriptors (&nd)) error_exit("cg_ndescriptors");
        for (n = 1; n <= nd; n++) {
            if (cg_descriptor_read (n, name, &desc))
                error_exit("cg_descriptor_read");
            if (desc != NULL) {
                print_indent (indent);
                printf ("Descriptor %s:\n%s\n", name, desc);
                cg_free (desc);
            }
        }
    }

    if (LibraryVersion < 2000) {
        dataclass = -1;
        punits = NULL;
    }
    else {
        dataclass = read_dataclass ();
        punits = read_units (units);
    }
    if (verbose) {
        if (dataclass >= 0) print_dataclass (dataclass, indent);
        if (punits) print_units (punits, indent);
        print_indent (indent);
        printf ("Equation Dimension=%d\n", flags[0]);
    }
    if (dataclass < 0) dataclass = parclass;
    if (!punits) punits = parunits;
    ndiff = (CellDim * (CellDim + 1)) / 2;

    if (flags[0] < 1)
        error ("equation dimension < 1");

    /* governing equations */

    if (flags[1]) {
        if (cg_governing_read (&governing))
            error_exit("cg_governing_read");
        go_relative ("GoverningEquations_t", 1, NULL);
        print_indent (indent);
        printf ("Governing Equation=%s\n",
            cg_GoverningEquationsTypeName(governing));
        if (LibraryVersion < 2200 && goDepth == 2) {
            warning (3, "can't get Diffusion Model for FlowEquations"
                " under CGNSBase_t\n        due to a bug in the CGNS"
                " library for versions prior to 2.2");
        }
        else {
            ierr = cg_diffusion_read (diff);
            if (ierr && ierr != CG_NODE_NOT_FOUND)
                error_exit("cg_diffusion_read");
            if (ierr == CG_OK) {
                if (verbose) {
                    print_indent (indent + 2);
                    printf ("Diffusion Model=[%d", diff[0]);
                    for (n = 1; n < ndiff; n++)
                        printf (",%d", diff[n]);
                    puts ("]");
                }
                for (n = 0; n < ndiff; n++) {
                    if (diff[n] < 0 || diff[n] > 1) break;
                }
                if (n < ndiff)
                    warning (1, "diffusion model terms not 0 or 1");
            }
        }
        check_user_data (dataclass, punits, indent + 2);
        go_relative ("..", 1, NULL);
    }

    /* gas model */

    if (flags[2]) {
        if (cg_model_read ("GasModel_t", &model))
            error_exit("cg_model_read");
        print_indent (indent);
        printf ("Gas Model=%s\n", cg_ModelTypeName(model));
        go_relative ("GasModel_t", 1, NULL);
        check_arrays (dataclass, punits, 1, 0, indent + 2);
        check_user_data (dataclass, punits, indent + 2);
        go_relative ("..", 1, NULL);
    }

    /* viscosity model */

    if (flags[3]) {
        if (cg_model_read ("ViscosityModel_t", &model))
            error_exit("cg_model_read");
        print_indent (indent);
        printf ("Viscosity Model=%s\n", cg_ModelTypeName(model));
        go_relative ("ViscosityModel_t", 1, NULL);
        check_arrays (dataclass, punits, 1, 0, indent + 2);
        check_user_data (dataclass, punits, indent + 2);
        go_relative ("..", 1, NULL);
    }

    /* thermal conductivity model */

    if (flags[4]) {
        if (cg_model_read ("ThermalConductivityModel_t", &model))
            error_exit("cg_model_read");
        print_indent (indent);
        printf ("Thermal Conductivity Model=%s\n",
            cg_ModelTypeName(model));
        go_relative ("ThermalConductivityModel_t", 1, NULL);
        check_arrays (dataclass, punits, 1, 0, indent + 2);
        check_user_data (dataclass, punits, indent + 2);
        go_relative ("..", 1, NULL);
    }

    /* turbulence closure model */

    if (flags[5]) {
        if (cg_model_read ("TurbulenceClosure_t", &model))
            error_exit("cg_model_read");
        print_indent (indent);
        printf ("Turbulence Closure=%s\n", cg_ModelTypeName(model));
        go_relative ("TurbulenceClosure_t", 1, NULL);
        check_arrays (dataclass, punits, 1, 0, indent + 2);
        check_user_data (dataclass, punits, indent + 2);
        go_relative ("..", 1, NULL);
    }

    /* turbulence model */

    if (flags[6]) {
        if (cg_model_read ("TurbulenceModel_t", &model))
            error_exit("cg_model_read");
        go_relative ("TurbulenceModel_t", 1, NULL);
        print_indent (indent);
        printf ("Turbulence Model=%s\n", cg_ModelTypeName(model));
        if (LibraryVersion < 2200 && goDepth == 2) {
            warning (3, "can't get Turbulent Diffusion Model for FlowEquations"
                " under CGNSBase_t\n        due to a bug in the CGNS library"
                " for versions prior to 2.2");
        }
        else {
            ierr = cg_diffusion_read (diff);
            if (ierr && ierr != CG_NODE_NOT_FOUND)
                error_exit("cg_diffusion_read");
            if (ierr == CG_OK) {
                if (verbose) {
                    print_indent (indent + 2);
                    printf ("Turbulent Diffusion Model=[%d", diff[0]);
                    for (n = 1; n < ndiff; n++)
                        printf (",%d", diff[n]);
                    puts ("]");
                }
                for (n = 0; n < ndiff; n++) {
                    if (diff[n] < 0 || diff[n] > 1) break;
                }
                if (n < ndiff)
                    warning (1, "turbulent diffusion model terms not 0 or 1");
            }
        }
        check_arrays (dataclass, punits, 1, 0, indent + 2);
        check_user_data (dataclass, punits, indent + 2);
        go_relative ("..", 1, NULL);
    }

    /* thermal relaxation model */

    if (thermrelax) {
        if (cg_model_read ("ThermalRelaxationModel_t", &model))
            error_exit ("cg_model_read");
        print_indent (indent);
        printf ("Thermal Relaxation Model=%s\n", cg_ModelTypeName(model));
        go_relative ("ThermalRelaxationModel_t", 1, NULL);
        check_arrays (dataclass, punits, 1, 0, indent + 2);
        check_user_data (dataclass, punits, indent + 2);
        go_relative ("..", 1, NULL);
    }

    /* chemical kinetics model */


    if (chemkin) {
        if (cg_model_read ("ChemicalKineticsModel_t", &model))
            error_exit ("cg_model_read");
        print_indent (indent);
        printf ("Chemical Kinetics Model=%s\n", cg_ModelTypeName(model));
        go_relative ("ChemicalKineticsModel_t", 1, NULL);
        check_arrays (dataclass, punits, 1, 0, indent + 2);
        check_user_data (dataclass, punits, indent + 2);
        go_relative ("..", 1, NULL);
    }

    /* EM electric field model */

    if (emelec) {
        if (cg_model_read ("EMElectricFieldModel_t", &model))
            error_exit ("cg_model_read");
        print_indent (indent);
        printf ("EM Electric Field Model=%s\n", cg_ModelTypeName(model));
        go_relative ("EMElectricFieldModel_t", 1, NULL);
        check_arrays (dataclass, punits, 1, 0, indent + 2);
        check_user_data (dataclass, punits, indent + 2);
        go_relative ("..", 1, NULL);
    }

    /* EM magnetic field model */

    if (emmagn) {
        if (cg_model_read ("EMMagneticFieldModel_t", &model))
            error_exit ("cg_model_read");
        print_indent (indent);
        printf ("EM Magnetic Field Model=%s\n", cg_ModelTypeName(model));
        go_relative ("EMMagneticFieldModel_t", 1, NULL);
        check_arrays (dataclass, punits, 1, 0, indent + 2);
        check_user_data (dataclass, punits, indent + 2);
        go_relative ("..", 1, NULL);
    }

    /* EM electric field model */

    if (emcond) {
        if (cg_model_read ("EMConductivityModel_t", &model))
            error_exit ("cg_model_read");
        print_indent (indent);
        printf ("EM Conductivity Model=%s\n", cg_ModelTypeName(model));
        go_relative ("EMConductivityModel_t", 1, NULL);
        check_arrays (dataclass, punits, 1, 0, indent + 2);
        check_user_data (dataclass, punits, indent + 2);
        go_relative ("..", 1, NULL);
    }

    go_relative ("..", 1, NULL);
}

/*-----------------------------------------------------------------------*/

static void check_coordinates (int ng)
{
    char name[33];
    int ierr, n, rind[6];
    /* dimensions was a bare cgsize_t (not an array) even though
     * cg_array_info() writes one value per dimension of rank -- rank==1 for
     * every coordinate array on an Unstructured zone (the only kind any
     * cgnscheck CTest fixture exercised), which happened to fit, but
     * rank==z->idim (up to 3) on a Structured zone overflows it by up to two
     * cgsize_t's on the stack. Sized to CGIO_MAX_DIMENSIONS, not just 3:
     * rank here is whatever a node declares on disk, and this function's job
     * includes validating files that were not written by this library, so a
     * hostile file can claim any rank up to the format's own limit. */
    cgsize_t np, dimensions[CGIO_MAX_DIMENSIONS], rmin[3], rmax[3];
    int nc, ncoords, mask, rank, coordset[4];
    int *punits, units[9], dataclass;
    float *coord, cmin, cmax;
    CGNS_ENUMT(DataType_t) datatype;
    ZONE *z = &Zones[cgnszone-1];

    if (cg_grid_read (cgnsfn, cgnsbase, cgnszone, ng, name))
        error_exit("cg_grid_read");
    strcpy (GridCoordinate[ng-1], name);
    printf ("  checking coordinates \"%s\"\n", name);
    fflush (stdout);

    go_absolute ("Zone_t", cgnszone, "GridCoordinates_t", ng, NULL);

    if (verbose > 1) {
        int nd;
        char *desc;
        if (cg_ndescriptors (&nd)) error_exit("cg_ndescriptors");
        for (n = 1; n <= nd; n++) {
            if (cg_descriptor_read (n, name, &desc))
                error_exit("cg_descriptor_read");
            if (desc != NULL) {
                printf ("    Descriptor %s:\n%s\n", name, desc);
                cg_free (desc);
            }
        }
    }

    dataclass = read_dataclass ();
    punits = read_units (units);
    if (verbose) {
        if (dataclass >= 0) print_dataclass (dataclass, 4);
        if (punits) print_units (punits, 4);
    }
    if (dataclass < 0) dataclass = z->dataclass;
    if (!punits) punits = z->punits;

    ierr = read_rind (rind);
    if (ierr) {
        if (ierr != CG_NODE_NOT_FOUND) error_exit("cg_rind_read");
        for (n = 0; n < 6; n++)
            rind[n] = 0;
    }
    else {
        if (verbose) {
            printf ("    Rind=[%d", rind[0]);
            for (n = 1; n < 2 * z->idim; n++)
                printf (",%d", rind[n]);
            puts ("]");
        }
        if (z->type == CGNS_ENUMV(Unstructured) && FileVersion < 2400)
            error ("rind not valid for unstructured zones");
    }

    for (n = 0, np = 1; n < z->idim; n++) {
        rmin[n] = 1;
        rmax[n] = z->dims[0][n] + rind[2*n] + rind[2*n+1];
        np *= rmax[n];
    }
    if (NULL == (coord = (float *) malloc (((size_t)np) * sizeof(float))))
        fatal_error("malloc failed for %" PRIdCGSIZE " coordinate values\n", np);
    if (z->maxnode < np) z->maxnode = np;

    go_absolute ("Zone_t", cgnszone, "GridCoordinates_t", ng, NULL);

    if (cg_narrays (&ncoords))
        error_exit("cg_narrays");
    if (ncoords < PhyDim)
        error ("number coordinates < physical dimensions");
    for (n = 0; n < 4; n++)
        coordset[n] = 0;

    for (nc = 1; nc <= ncoords; nc++) {
        if (cg_array_info (nc, name, &datatype, &rank, dimensions))
            error_exit("cg_array_info");
        if (cg_array_read_as (nc, CGNS_ENUMV(RealSingle), coord))
            error_exit("cg_array_read");
        printf ("    checking coordinate \"%s\"\n", name);
        fflush (stdout);
        cmin = cmax = coord[0];
        for (n = 1; n < np; n++) {
            if (cmin > coord[n]) cmin = coord[n];
            if (cmax < coord[n]) cmax = coord[n];
        }
        if (verbose)
            printf("      Coordinate Range=%g -> %g (%g)\n",
                cmin, cmax, cmax-cmin);
        if (cmin == cmax)
            warning(1, "coordinate range is 0");
        if (0 == strcmp (name, "CoordinateX"))
            coordset[0] |= 1;
        else if (0 == strcmp (name, "CoordinateY"))
            coordset[0] |= 2;
        else if (0 == strcmp (name, "CoordinateZ")) {
            coordset[0] |= 4;
            coordset[1] |= 4;
        }
        else if (0 == strcmp (name, "CoordinateR"))
            coordset[1] |= 1;
        else if (0 == strcmp (name, "CoordinateTheta")) {
            coordset[1] |= 2;
            coordset[2] |= 2;
        }
        else if (0 == strcmp (name, "CoordinatePhi"))
            coordset[2] |= 4;
        else if (0 == strcmp (name, "CoordinateXi"))
            coordset[3] |= 1;
        else if (0 == strcmp (name, "CoordinateEta"))
            coordset[3] |= 2;
        else if (0 == strcmp (name, "CoordinateZeta"))
            coordset[3] |= 4;
        check_quantity (nc, name, dataclass, punits, 1, 6);
    }
    free (coord);

    for (mask = 0, n = 0; n < PhyDim; n++)
        mask |= (1 << n);
    for (n = 0; n < 4; n++) {
        if ((coordset[n] & mask) == mask) break;
    }
    if (n == 4)
        error ("a complete coordinate system was not found");
}

/*-----------------------------------------------------------------------*/

static void check_elements (void)
{
    int ns, dim;
    int nn;
    int nf, np, nint, next;
    cgsize_t is, ne, nelem, *pe, *po;
    ELEMSET *es;
    CGNS_ENUMT(ElementType_t) type;
    FACE *face, *pf;
    ZONE *z = &Zones[cgnszone-1];

    puts ("  checking elements");
    if (verbose) {
        printf ("    Number Element Sets=%d\n", z->nsets);
        printf ("    [0D,1D,2D,3D] Elements=[%" PRIdCGSIZE ",%" PRIdCGSIZE ",%" PRIdCGSIZE ",%" PRIdCGSIZE "]\n",
            z->nn, z->ne, z->ns, z->nv);
        if (z->faces)
            printf ("    Number Volume Faces=%" PRIdCGSIZE "\n", (cgsize_t)HashSize(z->faces));
    }
    fflush (stdout);

    nelem = CellDim == 2 ? z->ns : z->nv;
    if (nelem < z->dims[1][0])
        error ("number %dD elements < specified in zone dimensions", CellDim);
    if (nelem > z->dims[1][0])
        warning (1, "number %dD elements > specified in zone dimensions",
            CellDim);
    if (CellDim == 3 && z->nv == 0)
        error ("no 3D elements exist and CellDim is 3");
    if (CellDim == 2) {
        if (z->nv)
            error ("3D elements exist and CellDim is 2");
        if (z->ns == 0)
            error ("no 2D elements exist and CellDim is 2");
    }

    is = z->sets->is;
    if (is != 1)
        warning (1, "element numbering does not start at 1");

    /* check element sets */

    for (es = z->sets, ns = 0; ns < z->nsets; ns++, es++) {
        printf ("  checking element set \"%s\"\n", es->name);
        if (verbose) {
            printf ("    Element Set Type=%s\n",
                cg_ElementTypeName(es->type));
            printf ("    Element Range=[%" PRIdCGSIZE ",%" PRIdCGSIZE "]\n", es->is, es->ie);
            if (es->rind[0] || es->rind[1])
                printf ("    Rind Elements=[%d,%d]\n",
                    es->rind[0], es->rind[1]);
            printf ("    [0D,1D,2D,3D] Elements=[%" PRIdCGSIZE ",%" PRIdCGSIZE ",%" PRIdCGSIZE ",%" PRIdCGSIZE "]\n",
                es->nn, es->ne, es->ns, es->nv);
        }
        if (ns && z->sets[ns].is != is)
            warning (1, "element numbers are not consecutative with \"%s\"",
                z->sets[ns-1].name);
        is = z->sets[ns].ie + 1;
        for (nn = 0; nn < z->nsets; nn++) {
            if (nn != ns) {
                if ((z->sets[nn].is >= z->sets[ns].is &&
                     z->sets[nn].is <= z->sets[ns].ie) ||
                    (z->sets[nn].ie >= z->sets[ns].is &&
                     z->sets[nn].ie <= z->sets[ns].ie))
                    error ("element numbers overlap those for \"%s\"",
                        z->sets[nn].name);
            }
        }

        if (es->invalid < 0) {
            if (es->invalid == -1)
                printf ("INTERNAL:can't handle %s element set\n",
                    cg_ElementTypeName(es->type));
            else if (es->invalid == -2)
                error ("MIXED,NGON_n or NFACE_n elements not allowed in a MIXED element set");
            else if (es->invalid == -3)
                printf("INTERNAL: error with element size in MIXED\n");
            else
                printf("INTERNAL: error processing element set\n");
            continue;
        }
        if (es->invalid > 0) {
            if (es->type == CGNS_ENUMV(NFACE_n)) {
                error ("%d polyhedra faces are not valid face elements",
                    es->invalid);
                continue;
            }
            error ("%d element nodes are out of range", es->invalid);
            continue;
        }
        if (z->faces == NULL || es->ns == 0 || es->invalid)
            continue;

        nelem = es->ie - es->is + 1 - es->rind[1];
        type = es->type;
        pe = es->elements;
        po = es->offsets;
        nf = np = nint = next = 0;
        dim = element_dimension(es->type);
        for (ne = 0; ne < nelem; ne++) {
            if (es->type == CGNS_ENUMV(MIXED)) {
                type = (CGNS_ENUMT(ElementType_t))*pe++;
                if (FileVersion < 3200 && type >= CGNS_ENUMV(NGON_n)) {
                    nn = (int)(type - CGNS_ENUMV(NGON_n));
                    type = CGNS_ENUMV(NGON_n);
                }
                else {
                    cg_npe (type, &nn);
                }
                dim = element_dimension(type);
            }
            else if (es->type == CGNS_ENUMV(NGON_n)) {
                nn = (int)(po[ne+1]-po[ne]);
            }
            else {
                cg_npe (type, &nn);
            }
            if (ne >= es->rind[0] && nn >= 3 && dim == 2) {
#ifndef USE_MID_NODES
                if (type == CGNS_ENUMV(TRI_10))
                    face = new_face (9, pe);
                else if (type == CGNS_ENUMV(QUAD_9))
                    face = new_face (8, pe);
                else if (type == CGNS_ENUMV(QUAD_16))
                    face = new_face (12, pe);
                else if (type == CGNS_ENUMV(QUAD_25))
                    face = new_face (16, pe);
                else
#endif
                face = new_face (nn, pe);
                pf = (FACE *) HashFind (z->faces, face);
                free (face);
                if (pf == NULL)
                    nf++;
                else {
                    if (pf->e2)
                        nint++;
                    else
                        next++;
                    if (es->parent) {
                        if (es->parent[ne] == pf->e1) {
                            if (pf->f1 != es->parent[ne + 2*nelem] ||
                                pf->e2 != es->parent[ne + nelem] ||
                                pf->f2 != es->parent[ne + 3*nelem]) np++;
                        }
                        else if (es->parent[ne] == pf->e2) {
                            if (pf->f2 != es->parent[ne + 2*nelem] ||
                                pf->e1 != es->parent[ne + nelem] ||
                                pf->f1 != es->parent[ne + 3*nelem]) np++;
                        }
                        else
                            np++;
                    }
                }
            }
            pe += nn;
        }

        if (verbose)
            printf ("    [internal,external] Faces=[%d,%d]\n", nint, next);
        if (nf)
            warning (1, "%d faces are not faces of the volume elements", nf);
        if (np)
            error ("%d faces have invalid parent data", np);
        if (es->parent) {
            free (es->parent);
            es->parent = NULL;
        }
    }
}

/*-----------------------------------------------------------------------*/

static void check_struct_interface (ZONE *z, CGNS_ENUMT(PointSetType_t) ptype,
    CGNS_ENUMT(GridLocation_t) location, cgsize_t npts, cgsize_t *pts, int bndry)
{
    int id, n1, n2, n3, nerr1, nerr2;
    cgsize_t n, np;

    nerr1 = nerr2 = 0;

    /* vertices */

    if (ptype == CGNS_ENUMV(PointList)) {
        for (n = 0, np = 0; np < npts; np++) {
            n1 = n2 = 0;
            for (id = 0; id < z->idim; id++) {
                if (pts[n] < 1 || pts[n] > z->dims[0][id])
                    n1++;
                else if (pts[n] == 1 || pts[n] == z->dims[0][id])
                    n2++;
                n++;
            }
            if (n1) nerr1++;
            if (!n2 && bndry) nerr2++;
        }
    }

    /* boundary faces */

    else if (bndry) {
        for (n = 0, np = 0; np < npts; np++) {
            n1 = n2 = n3 = 0;
            for (id = 0; id < z->idim; id++) {
                if (pts[n] < 1 || pts[n] > z->dims[0][id])
                    n1++;
                else if (pts[n] == 1)
                    n2++;
                else if (pts[n] == z->dims[0][id])
                    n3++;
                n++;
            }
            if (n1 || n3 > 1) nerr1++;
            if (!n2 && !n3) nerr2++;
        }
    }

    /* cells */

    else if (location == CGNS_ENUMV(CellCenter)) {
        for (n = 0, np = 0; np < npts; np++) {
            n1 = 0;
            for (id = 0; id < z->idim; id++) {
                if (pts[n] < 1 || pts[n] >= z->dims[0][id])
                    n1++;
                n++;
            }
            if (n1) nerr1++;
        }
    }

    /* edges */

    else if (location == CGNS_ENUMV(EdgeCenter)) {
        warning(1, "don't know how to handle EdgeCenter location");
        return;
    }

    /* faces */

    else {
        cgsize_t ndim[3];
        for (id = 0; id < z->idim; id++)
            ndim[id] = z->dims[0][id] - 1;
        if (location == CGNS_ENUMV(IFaceCenter))
            ndim[0] = z->dims[0][0];
        else if (location == CGNS_ENUMV(JFaceCenter))
            ndim[1] = z->dims[0][1];
        else if (location == CGNS_ENUMV(KFaceCenter))
            ndim[2] = z->dims[0][2];

        for (n = 0, np = 0; np < npts; np++) {
            n1 = 0;
            for (id = 0; id < z->idim; id++) {
                if (pts[n] < 1 || pts[n] > ndim[id])
                    n1++;
                n++;
            }
            if (n1) nerr1++;
        }
    }

    if (nerr1)
        error ("%d elements are out of range", nerr1);
    if (nerr2)
        warning (2, "%d elements are not boundary elements", nerr2);
}

/*-----------------------------------------------------------------------*/

static void check_unstruct_interface (ZONE *z, CGNS_ENUMT(PointSetType_t) ptype,
    cgsize_t npts, cgsize_t *pts, int bndry)
{
    int dim, nn, id, nerr1, nerr2, nerr3;
    cgsize_t n, *nodes;
    FACE *face, *pf;

    nerr1 = nerr2 = nerr3 = 0;

    /* vertices */

    if (ptype == CGNS_ENUMV(PointList)) {
        for (n = 0; n < npts; n++) {
            if (pts[n] < 1 || pts[n] > z->nnodes) nerr1++;
        }
        if (nerr1)
            error ("%d node numbers are out of range", nerr1);
        if (z->nextnodes && bndry) {
            for (n = 0; n < npts; n++) {
                if (!find_extnode (z, pts[n])) nerr2++;
            }
            if (nerr2)
                warning (2, "%d nodes are not boundary nodes", nerr2);
        }
        return;
    }

    /* elements */

    dim = bndry ? CellDim - 1 : CellDim;

    for (n = 0; n < npts; n++) {
        nodes = find_element (z, pts[n], &id, &nn);
        if (nodes == NULL)
            nerr1++;
        else {
            if (id != dim) nerr2++;
            if (z->faces != NULL && id == 2 && nn > 2) {
                face = new_face (nn, nodes);
                pf = (FACE *) HashFind (z->faces, face);
                if (pf == NULL || pf->e2) nerr3++;
                free (face);
            }
        }
    }
    if (nerr1)
        error ("%d element numbers are out of range", nerr1);
    if (nerr2)
        warning (1, "%d elements have invalid dimension", nerr2);
    if (nerr3 && bndry)
        warning (2, "%d elements are not boundary elements", nerr3);
}

/*-----------------------------------------------------------------------*/

static cgsize_t check_interface (ZONE *z, CGNS_ENUMT(PointSetType_t) ptype,
    CGNS_ENUMT(GridLocation_t) location, cgsize_t npts, cgsize_t *pts, int bndry)
{
    cgsize_t np, *p;

    if (ptype == CGNS_ENUMV(PointListDonor)) ptype = CGNS_ENUMV(PointList);
    if (ptype == CGNS_ENUMV(CellListDonor)) ptype = CGNS_ENUMV(ElementList);
    if (ptype != CGNS_ENUMV(PointRange)   && ptype != CGNS_ENUMV(PointList) &&
        ptype != CGNS_ENUMV(ElementRange) && ptype != CGNS_ENUMV(ElementList)) {
        error ("invalid point type");
        return 0;
    }
    if (location < CGNS_ENUMV(Vertex) || (int)location >= NofValidGridLocation) {
        error ("invalid grid location");
        return 0;
    }
    if (z->idim < 1 || z->idim > 3) {
        warning (1, "can't evaluate since zone \"%s\" in invalid", z->name);
        return 0;
    }

    if (ptype == CGNS_ENUMV(PointRange) && location != CGNS_ENUMV(Vertex))
        ptype = CGNS_ENUMV(ElementRange);
    if (ptype == CGNS_ENUMV(PointList)  && location != CGNS_ENUMV(Vertex))
        ptype = CGNS_ENUMV(ElementList);

    if (ptype == CGNS_ENUMV(PointRange) || ptype == CGNS_ENUMV(ElementRange)) {
        int n;
        cgsize_t i, j, k;
        cgsize_t pmin[3], pmax[3];
        for (np = 1, n = 0; n < z->idim; n++) {
            if (pts[n] < pts[n+z->idim]) {
                pmin[n] = pts[n];
                pmax[n] = pts[n+z->idim];
            }
            else {
                pmin[n] = pts[n+z->idim];
                pmax[n] = pts[n];
            }
            np *= (pmax[n] - pmin[n] + 1);
        }
        p = (cgsize_t *) malloc (((size_t)(np * z->idim)) * sizeof(cgsize_t));
        if (p == NULL)
            fatal_error("malloc failed for point/element list\n");
        n = 0;
        if (z->idim == 1) {
            for (i = pmin[0]; i <= pmax[0]; i++)
                p[n++] = i;
        }
        else if (z->idim == 2) {
            for (i = pmin[0]; i <= pmax[0]; i++) {
                for (j = pmin[1]; j <= pmax[1]; j++) {
                    p[n++] = i;
                    p[n++] = j;
                }
            }
        }
        else {
            for (i = pmin[0]; i <= pmax[0]; i++) {
                for (j = pmin[1]; j <= pmax[1]; j++) {
                    for (k = pmin[2]; k <= pmax[2]; k++) {
                        p[n++] = i;
                        p[n++] = j;
                        p[n++] = k;
                    }
                }
            }
        }
        if (ptype == CGNS_ENUMV(PointRange))
            ptype = CGNS_ENUMV(PointList);
        else
            ptype = CGNS_ENUMV(ElementList);
    }
    else {
        np = npts;
        p = pts;
    }

    if (z->type == CGNS_ENUMV(Structured))
        check_struct_interface (z, ptype, location, np, p, bndry);
    else
        check_unstruct_interface (z, ptype, np, p, bndry);

    if (p != pts) free (p);
    return np;
}

/*-----------------------------------------------------------------------*/

static CGNS_ENUMT(GridLocation_t) check_location (ZONE *z, int is_boco,
    CGNS_ENUMT(PointSetType_t) ptype, CGNS_ENUMT(GridLocation_t) location)
{
    switch (location) {
        case CGNS_ENUMV(Vertex):
            break;
        case CGNS_ENUMV(EdgeCenter):
            if (CellDim == 1) {
                if (FileVersion >= 3140) {
                    warning (1, "use CellCenter for CellDim=1"
                                " instead of EdgeCenter");
                }
                return CGNS_ENUMV(CellCenter);
            }
            return location;
        case CGNS_ENUMV(FaceCenter):
            if (z->type == CGNS_ENUMV(Structured)) {
                warning (2, "use [IJK]FaceCenter with Structured grids");
                return location;
            }
            if (CellDim == 2) {
                if (FileVersion >= 3140) {
                    warning (1, "use CellCenter for CellDim=2"
                                " instead of FaceCenter");
                }
                return CGNS_ENUMV(CellCenter);
            }
            return location;
        case CGNS_ENUMV(IFaceCenter):
            if (z->type != CGNS_ENUMV(Structured)) {
                error ("IFaceCenter only valid for Structured grids");
                return CGNS_ENUMV(FaceCenter);
            }
            break;
        case CGNS_ENUMV(JFaceCenter):
            if (z->type != CGNS_ENUMV(Structured) || z->idim < 2) {
                error ("JFaceCenter only valid for Structured grids"
                    " with CellDim > 1");
                return CGNS_ENUMV(FaceCenter);
            }
            break;
        case CGNS_ENUMV(KFaceCenter):
            if (z->type != CGNS_ENUMV(Structured) || z->idim < 3) {
                error ("KFaceCenter only valid for Structured grids"
                    " with CellDim > 2");
                return CGNS_ENUMV(FaceCenter);
            }
            break;
        case CGNS_ENUMV(CellCenter):
            if (is_boco && z->type == CGNS_ENUMV(Structured) &&
                FileVersion >= 2300) {
                warning (2, "use [IJK]FaceCenter location rather"
                    " than CellCenter");
            }
            break;
        case CGNS_ENUMV(InterpolationPoints):
            if (z->type != CGNS_ENUMV(Unstructured)) {
                error ("InterpolationPoints location is compatible only with Unstructured grids");
            }
            /* CPEX-0045 scopes the location to FlowSolution_t.  A BC_t or
             * BCDataSet_t is not sized by the location domain the way a
             * FlowSolution_t is, so the field-length rule has nothing to attach
             * to there. */
            if (is_boco)
                error ("CPEX-0045: GridLocation=InterpolationPoints is valid only "
                       "on FlowSolution_t nodes");
            return location;
        default:
            error ("invalid grid location");
            break;
    }
    if (ptype == CGNS_ENUMV(ElementRange) ||
        ptype == CGNS_ENUMV(ElementList)) {
        return (CellDim == 1 ? CGNS_ENUMV(Vertex) :
               (CellDim == 2 ? CGNS_ENUMV(EdgeCenter) :
                               CGNS_ENUMV(FaceCenter)));
    }
    return location;
}

/*-----------------------------------------------------------------------*/

static void check_BCdata (CGNS_ENUMT(BCType_t) bctype, int dirichlet, int neumann,
    cgsize_t size, int parclass, int *parunits, int indent)
{
    char name[33], *desc;
    int ierr, n, nd;
    int *punits, units[9], dataclass;
    CGNS_ENUMT(GridLocation_t) location;
    CGNS_ENUMT(PointSetType_t) ptype;
    int hasl, hasp;
    cgsize_t npnts;

    hasl = read_gridlocation (&location);
    if (hasl && hasl != CG_NODE_NOT_FOUND)
        error_exit("cg_gridlocation_read");
    /* ptset only valid below a zone */
    if (cgnszone == 0)
        hasp = CG_NODE_NOT_FOUND;
    else {
        hasp = cg_ptset_info (&ptype, &npnts);
        if (hasp && hasp != CG_NODE_NOT_FOUND)
            error_exit("cg_ptset_info");
        if (hasp == CG_OK && hasl != CG_OK) {
            location = CGNS_ENUMV(Vertex);
            hasl = CG_OK;
        }
    }

    if (verbose) {
        print_indent (indent);
        printf ("BC Type=%s\n", cg_BCTypeName(bctype));
        print_indent (indent);
        printf ("Dirichlet Data=%s\n", dirichlet ? "yes" : "no");
        print_indent (indent);
        printf ("Neumann Data=%s\n", neumann ? "yes" : "no");
        if (hasl == CG_OK) {
            print_indent (indent);
            printf ("Grid Location=%s\n", cg_GridLocationName(location));
        }
        if (hasp == CG_OK) {
            print_indent (indent);
            printf ("Point Set Type=%s\n", cg_PointSetTypeName(ptype));
            print_indent (indent);
            printf ("Number Points=%" PRIdCGSIZE "\n", npnts);
        }
        if (verbose > 1) {
            if (cg_ndescriptors (&nd)) error_exit("cg_ndescriptors");
            for (n = 1; n <= nd; n++) {
                if (cg_descriptor_read (n, name, &desc))
                    error_exit("cg_descriptor_read");
                if (desc != NULL) {
                    print_indent (indent);
                    printf ("Descriptor %s:\n%s\n", name, desc);
                    cg_free (desc);
                }
            }
        }
    }

    dataclass = read_dataclass ();
    punits = read_units (units);
    if (verbose) {
        if (dataclass >= 0) print_dataclass (dataclass, indent);
        if (punits) print_units (punits, indent);
    }
    if (dataclass < 0) dataclass = parclass;
    if (punits == NULL) punits = parunits;

    ierr = cg_state_read (&desc);
    if (ierr && ierr != CG_NODE_NOT_FOUND) error_exit("cg_state_read");
    if (ierr == CG_OK) {
        print_indent (indent);
        puts ("checking reference state");
        if (desc != NULL) {
            if (verbose > 1) {
                print_indent (indent+2);
                printf ("Descriptor:%s\n", desc);
            }
            cg_free (desc);
        }
        fflush (stdout);
        go_relative ("ReferenceState_t", 1, NULL);
        check_arrays (dataclass, punits, 1, 0, indent+2);
        go_relative ("..", 1, NULL);
    }

    check_user_data (dataclass, punits, indent);

    if (hasp == CG_OK) {
        cgsize_t *pts;
        ZONE *z = &Zones[cgnszone-1];

        print_indent (indent);
        puts ("checking BCDataSet interface");
        fflush (stdout);
        location = check_location (z, 1, ptype, location);
        if (npnts < 1) {
            error ("number of points for Point Set less than 1");
            size = 0;
        }
        else if (npnts != 2 &&
                 (ptype == CGNS_ENUMV(PointRange) ||
                  ptype == CGNS_ENUMV(ElementRange))) {
            error ("number of points not 2 for Point/Element Range");
            size = 0;
        }
        else {
            pts = (cgsize_t *) malloc (((size_t)(z->idim * npnts)) * sizeof(cgsize_t));
            if (NULL == pts)
                fatal_error("malloc failed for BCDataSet points\n");
            if (cg_ptset_read (pts)) error_exit("cg_ptset_read");
            if (ptype == CGNS_ENUMV(PointRange) ||
                ptype == CGNS_ENUMV(ElementRange)) {
                for (n = 0; n < z->idim; n++) {
                    if (pts[n] > pts[n+z->idim]) {
                        warning (1, "start value > end value for range");
                        break;
                    }
                }
            }
            size = check_interface (z, ptype, location, npnts, pts,
                location != CGNS_ENUMV(CellCenter));
            free (pts);
        }
    }
    else {
        if (hasl == CG_OK)
            warning (1, "grid location should be used only with point set");
    }

    if (size) size = -size;  /* allow array size of 1 */

    if (dirichlet) {
        print_indent (indent);
        puts ("checking Dirichlet data");
        go_relative ("BCData_t", CGNS_ENUMV(Dirichlet), NULL);
        check_arrays (dataclass, punits, 0, size, indent+2);
        go_relative ("..", 1, NULL);
    }

    if (neumann) {
        print_indent (indent);
        puts ("checking Neumann data");
        go_relative ("BCData_t", CGNS_ENUMV(Neumann), NULL);
        check_arrays (dataclass, punits, 0, size, indent+2);
        go_relative ("..", 1, NULL);
    }
}

/*-----------------------------------------------------------------------*/

static void check_BCdataset (int nb, int nd, cgsize_t size,
    int parclass, int *parunits)
{
    char name[33];
    int dirichlet, neumann;
    CGNS_ENUMT(BCType_t) bctype;

    if (cg_dataset_read (cgnsfn, cgnsbase, cgnszone, nb, nd,
        name, &bctype, &dirichlet, &neumann))
        error_exit("cg_dataset_read");
    printf ("    checking BC data set \"%s\"\n", name);
    fflush (stdout);
    go_absolute ("Zone_t", cgnszone, "ZoneBC_t", 1, "BC_t", nb,
        "BCDataSet_t", nd, NULL);
    check_BCdata (bctype, dirichlet, neumann, size, parclass, parunits, 6);
}

/*-----------------------------------------------------------------------*/

static void check_BC (int nb, int parclass, int *parunits)
{
    char name[33], *desc;
    int n, nd, ierr, ndataset, hasl;
    cgsize_t npts, *pts, nrmlflag;
    int nrmlindex[3];
    int *punits, units[9], dataclass;
    void *nrmllist;
    CGNS_ENUMT(BCType_t) bctype;
    CGNS_ENUMT(PointSetType_t) ptype;
    CGNS_ENUMT(DataType_t) datatype;
    CGNS_ENUMT(GridLocation_t) location;
    CGNS_ENUMT(WallFunctionType_t) wtype;
    CGNS_ENUMT(AreaType_t) atype;
    float area;
    ZONE *z = &Zones[cgnszone-1];

    if (cg_boco_info (cgnsfn, cgnsbase, cgnszone, nb, name, &bctype,
            &ptype, &npts, nrmlindex, &nrmlflag, &datatype, &ndataset))
        error_exit("cg_boco_info");
    printf ("  checking BC \"%s\"\n", name);
    if (verbose) {
        printf ("    BC Type=%s\n", cg_BCTypeName(bctype));
        printf ("    Point Set Type=%s\n", cg_PointSetTypeName(ptype));
        printf ("    Number Points=%" PRIdCGSIZE "\n", npts);
    }
    fflush (stdout);

    go_absolute ("Zone_t", cgnszone, "ZoneBC_t", 1, "BC_t", nb, NULL);

    if ((FileVersion >= 1270 && FileVersion <= 2200) || FileVersion >= 3100) {
        if (ptype != CGNS_ENUMV(PointRange) && ptype != CGNS_ENUMV(PointList)) {
            error ("point set type not PointRange or PointList");
            return;
        }
    }
    else {
        if (ptype != CGNS_ENUMV(PointRange)   && ptype != CGNS_ENUMV(PointList) &&
            ptype != CGNS_ENUMV(ElementRange) && ptype != CGNS_ENUMV(ElementList)) {
            error ("point set type not PointRange, PointList, ElementRange"
                " or ElementList");
            return;
        }
    }

    hasl = read_gridlocation (&location);
    if (hasl && hasl != CG_NODE_NOT_FOUND)
        error_exit("cg_gridlocation_read");
    if (verbose && hasl == CG_OK)
        printf ("    Grid Location=%s\n", cg_GridLocationName(location));
    location = check_location (z, 1, ptype, location);

    if (npts < 1) {
        error ("number of points is less than 1");
        return;
    }
    if ((FileVersion >= 1270 && FileVersion <= 2200) || FileVersion >= 3100) {
        if (ptype == CGNS_ENUMV(PointRange) && npts != 2) {
            error ("number of points is not 2 for PointRange");
            return;
        }
    }
    else {
        if ((ptype == CGNS_ENUMV(PointRange) ||
             ptype == CGNS_ENUMV(ElementRange)) && npts != 2) {
            error ("number of points is not 2 for PointRange/ElementRange");
            return;
        }
    }
    if (z->idim == 0) return;

    ierr = check_node ("\"int[IndexDimension]\"");

    if (verbose) {
        if (ierr == CG_OK) {
            printf ("    Normal Index=[%d", nrmlindex[0]);
            for (n = 1; n < z->idim; n++)
                printf (",%d", nrmlindex[n]);
            puts ("]");
        }
        if (nrmlflag) {
            puts ("    Normals Defined=yes");
            printf ("    Number Normals=%" PRIdCGSIZE "\n", (cgsize_t)(nrmlflag / PhyDim));
        }
        else
            puts ("    Normals Defined=no");
    }
    fflush (stdout);

    if (ierr == CG_OK && z->type != CGNS_ENUMV(Structured))
        error ("normal index is only valid for Structured grids");
    if (nrmlflag) {
        if (datatype != CGNS_ENUMV(RealSingle) &&
            datatype != CGNS_ENUMV(RealDouble)) {
            error ("normal data type is not RealSingle or RealDouble");
            if (LibraryVersion < 2200) return;
        }
    }

    pts = (cgsize_t *) malloc (((size_t)(z->idim * npts)) * sizeof(cgsize_t));
    if (NULL == pts)
        fatal_error("malloc failed for BC points\n");
    nrmllist = NULL;
    if (nrmlflag && LibraryVersion < 2200) {
        n = (datatype == CGNS_ENUMV(RealSingle) ? sizeof(float) : sizeof(double));
        nrmllist = (void *) malloc ((size_t)(nrmlflag * n));
        if (nrmllist == NULL)
            fatal_error("malloc failed for BC normals\n");
    }
    if (cg_boco_read (cgnsfn, cgnsbase, cgnszone, nb, pts, nrmllist))
        error_exit("cg_boco_read");
    if (nrmllist) free (nrmllist);

    if (verbose && (ptype == CGNS_ENUMV(PointRange) ||
                    ptype == CGNS_ENUMV(ElementRange))) {
        printf ("    Range=[%" PRIdCGSIZE ":%" PRIdCGSIZE, pts[0], pts[z->idim]);
        for (n = 1; n < z->idim; n++)
            printf (",%" PRIdCGSIZE ":%" PRIdCGSIZE, pts[n], pts[n+z->idim]);
        puts ("]");
    }

    ierr = cg_famname_read (name);
    if (ierr && ierr != CG_NODE_NOT_FOUND) error_exit("cg_famname_read");
    if (ierr == CG_NODE_NOT_FOUND) {
      if (bctype == CGNS_ENUMV(FamilySpecified))
            warning (1,
                "BC Type is FamilySpecified but no family name is given");
    }
    else {
        if (bctype != CGNS_ENUMV(FamilySpecified)) {
            warning(2, "BC Type is not FamilySpecified but a family name is defined.\n");
        }
        if (verbose) printf ("    Family=\"%s\"\n", name);
        for (n = 0; n < NumFamily; n++) {
            if (0 == strcmp (name, Family[n])) break;
        }
        if (n == NumFamily &&
            (FileVersion >= 1200 || strcmp(name, "ORPHAN")))
            warning (bctype == CGNS_ENUMV(FamilySpecified) ? 1 : 2,
                "family name \"%s\" not found", name);
    }

    ierr = read_ordinal (&n);
    if (ierr && ierr != CG_NODE_NOT_FOUND) error_exit("cg_ordinal_read");
    if (ierr == CG_OK && verbose)
        printf ("    Ordinal=%d\n", n);

    if (verbose > 1) {
        if (cg_ndescriptors (&nd)) error_exit("cg_ndescriptors");
        for (n = 1; n <= nd; n++) {
            if (cg_descriptor_read (n, name, &desc))
                error_exit("cg_descriptor_read");
            if (desc != NULL) {
                printf ("    Descriptor %s:\n%s\n", name, desc);
                cg_free (desc);
            }
        }
    }

    dataclass = read_dataclass ();
    punits = read_units (units);
    if (verbose) {
        if (dataclass >= 0) print_dataclass (dataclass, 4);
        if (punits) print_units (punits, 4);
    }
    if (dataclass < 0) dataclass = parclass;
    if (punits == NULL) punits = parunits;

    ierr = cg_state_read (&desc);
    if (ierr && ierr != CG_NODE_NOT_FOUND) error_exit("cg_state_read");
    if (ierr == CG_OK) {
        puts ("    checking reference state");
        if (desc != NULL) {
            if (verbose > 1)
                printf ("      Descriptor:%s\n", desc);
            cg_free (desc);
        }
        fflush (stdout);
        go_relative ("ReferenceState_t", 1, NULL);
        check_arrays (dataclass, punits, 1, 0, 6);
        go_relative ("..", 1, NULL);
    }

    check_user_data (dataclass, punits, 4);

    puts ("    checking BC interface");
    fflush (stdout);
    if (ptype == CGNS_ENUMV(PointRange) || ptype == CGNS_ENUMV(ElementRange)) {
        for (n = 0; n < z->idim; n++) {
            if (pts[n] > pts[n+z->idim]) {
                warning (1, "start value > end value for range");
                break;
            }
        }
    }
    npts = check_interface (z, ptype, location, npts, pts,
        location != CGNS_ENUMV(CellCenter));
    free (pts);

    /* BCDataSet */

    for (nd = 1; nd <= ndataset; nd++)
        check_BCdataset (nb, nd, npts, dataclass, punits);

    /* BCProperty */

    if (check_node ("BCProperty_t") == CG_OK) {
        puts ("    checking BC property");
        fflush (stdout);
        go_absolute ("Zone_t", cgnszone, "ZoneBC_t", 1, "BC_t", nb,
            "BCProperty_t", 1, NULL);
        if (verbose > 1) {
            if (cg_ndescriptors (&nd)) error_exit("cg_ndescriptors");
            for (n = 1; n <= nd; n++) {
                if (cg_descriptor_read (n, name, &desc))
                    error_exit("cg_descriptor_read");
                if (desc != NULL) {
                    printf ("      Descriptor %s:\n%s\n", name, desc);
                    cg_free (desc);
                }
            }
        }
        check_user_data (dataclass, punits, 6);

        ierr = cg_bc_wallfunction_read (cgnsfn, cgnsbase, cgnszone, nb,
            &wtype);
        if (ierr && ierr != CG_NODE_NOT_FOUND)
            error_exit("cg_bc_wallfunction_read");
        if (ierr == CG_OK) {
            puts ("      checking Wall Function property");
            go_relative ("WallFunction_t", 1, NULL);
            if (verbose) {
                printf ("        Wall Function Type=%s\n",
                    cg_WallFunctionTypeName (wtype));
                if (verbose > 1) {
                    if (cg_ndescriptors (&nd))
                        error_exit("cg_ndescriptors");
                    for (n = 1; n <= nd; n++) {
                        if (cg_descriptor_read (n, name, &desc))
                            error_exit("cg_descriptor_read");
                        if (desc != NULL) {
                            printf ("        Descriptor %s:\n%s\n", name, desc);
                            cg_free (desc);
                        }
                    }
                }
            }
            check_user_data (dataclass, punits, 8);
            go_relative ("..", 1, NULL);
        }

        ierr = cg_bc_area_read (cgnsfn, cgnsbase, cgnszone, nb,
            &atype, &area, name);
        if (ierr && ierr != CG_NODE_NOT_FOUND)
            error_exit("cg_bc_area_read");
        if (ierr == CG_OK) {
            puts ("      checking Area property");
            go_relative ("Area_t", 1, NULL);
            if (verbose) {
                printf ("        Area Type=%s\n", cg_AreaTypeName (atype));
                printf ("        Area=%g\n", area);
                printf ("        Region=\"%s\"\n", name);
                if (verbose > 1) {
                    if (cg_ndescriptors (&nd)) error_exit("cg_ndescriptors");
                    for (n = 1; n <= nd; n++) {
                        if (cg_descriptor_read (n, name, &desc))
                            error_exit("cg_descriptor_read");
                        if (desc != NULL) {
                            printf ("        Descriptor %s:\n%s\n", name, desc);
                            cg_free (desc);
                        }
                    }
                }
            }
            check_quantity (1, "SurfaceArea", dataclass, punits, 1, 8);
            check_user_data (dataclass, punits, 8);
            go_relative ("..", 1, NULL);
        }
    }
}

/*-----------------------------------------------------------------------*/

static void check_zoneBC (void)
{
    char name[33], *desc;
    int n, nb, ierr;
    int *punits, units[9], dataclass;
    ZONE *z = &Zones[cgnszone-1];

    if (cg_nbocos (cgnsfn, cgnsbase, cgnszone, &nb))
        error_exit("cg_nbocos");
    if (nb < 1) {
        if (z->ns > 0 && CellDim == 3) {
          warning(2, "Surface elements exists in the 3D zone but no ZoneBC_t is declared. If the surface elements are meant to define boundaries ZoneBC_t is required.");
        }
        return;
    }
    puts ("  checking boundary conditions");
    fflush (stdout);
    go_absolute ("Zone_t", cgnszone, "ZoneBC_t", 1, NULL);

    if (verbose > 1) {
        int nd;
        if (cg_ndescriptors (&nd)) error_exit("cg_ndescriptors");
        for (n = 1; n <= nd; n++) {
            if (cg_descriptor_read (n, name, &desc))
                error_exit("cg_descriptor_read");
            if (desc != NULL) {
                printf ("    Descriptor %s:\n%s\n", name, desc);
                cg_free (desc);
            }
        }
    }

    dataclass = read_dataclass ();
    punits = read_units (units);
    if (verbose) {
        if (dataclass >= 0) print_dataclass (dataclass, 4);
        if (punits) print_units (punits, 4);
    }
    if (dataclass < 0) dataclass = Zones[cgnszone-1].dataclass;
    if (punits == NULL) punits = Zones[cgnszone-1].punits;

    ierr = cg_state_read (&desc);
    if (ierr && ierr != CG_NODE_NOT_FOUND) error_exit("cg_state_read");
    if (ierr == CG_OK) {
        puts ("    checking reference state");
        if (desc != NULL) {
            if (verbose > 1)
                printf ("      Descriptor:%s\n", desc);
            cg_free (desc);
        }
        fflush (stdout);
        go_relative ("ReferenceState_t", 1, NULL);
        check_arrays (dataclass, punits, 1, 0, 6);
    }

    check_user_data (dataclass, punits, 4);

    for (n = 1; n <= nb; n++)
        check_BC (n, dataclass, punits);
}

/*-----------------------------------------------------------------------*/

static void check_1to1 (int nzc, int nc)
{
    char name[33], *desc;
    char_66 dname;
    int ierr, n, nd, trans[3];
    cgsize_t range[6], drange[6];
    ZONE *z = &Zones[cgnszone-1], *dz;
    int ndim;
    cgsize_t dims[12];
    float center[3], angle[3], translate[3];
    CGNS_ENUMT(AverageInterfaceType_t) average;
    CGNS_ENUMT(DataType_t) datatype;

    if (cg_1to1_read (cgnsfn, cgnsbase, cgnszone, nc, name,
        dname, range, drange, trans)) error_exit("cg_1to1_read");
    printf ("  checking 1to1 connectivity \"%s\"\n", name);
    if (verbose) {
        printf ("    Range=[%" PRIdCGSIZE ":%" PRIdCGSIZE, range[0], range[z->idim]);
        for (n = 1; n < z->idim; n++)
            printf (",%" PRIdCGSIZE ":%" PRIdCGSIZE, range[n], range[n+z->idim]);
        puts ("]");
    }

    for (n = 0; n < z->idim; n++) {
        if (range[n] > range[n+z->idim]) {
            warning (1, "start value > end value for range");
            break;
        }
    }
    puts ("    checking 1to1 interface");
    fflush (stdout);
    check_interface (z, CGNS_ENUMV(PointRange), CGNS_ENUMV(Vertex), 2, range, 1);

    for (dz = NULL, n = 0; n < NumZones; n++) {
        if (0 == strcmp (dname, Zones[n].name)) {
            dz = &Zones[n];
            break;
        }
    }
    if (verbose)
        printf ("    Donor Name=%s\n", dname);
    if (dz == NULL) {
        error ("donor zone \"%s\" not found", dname);
        if (verbose)
            puts ("    Donor Range=<can't evaluate>");
    }
    else {
        if (verbose) {
            printf ("    Donor Range=[%" PRIdCGSIZE ":%" PRIdCGSIZE, drange[0], drange[dz->idim]);
            for (n = 1; n < dz->idim; n++)
                printf (",%" PRIdCGSIZE ":%" PRIdCGSIZE, drange[n], drange[n+dz->idim]);
            puts ("]");
        }
        puts ("    checking donor interface");
        fflush (stdout);
        check_interface (dz, CGNS_ENUMV(PointRange), CGNS_ENUMV(Vertex), 2, drange, 1);
    }

    if (verbose) {
        printf ("    Transform=[%d", trans[0]);
        for (n = 1; n < z->idim; n++)
            printf (",%d", trans[n]);
        puts ("]");
    }

    if (dz != NULL) {
        int id;
        cgsize_t dp, np = 1, dnp = 1;
        for (n = 0; n < z->idim; n++) {
            dp = range[n+z->idim] - range[n];
            if (dp < 0) dp = -dp;
            np *= (dp + 1);
        }
        for (n = 0; n < dz->idim; n++) {
            dp = drange[n+dz->idim] - drange[n];
            if (dp < 0) dp = -dp;
            dnp *= (dp + 1);
        }
        if (np != dnp)
            error ("number of points is not the same as for the donor zone");
        for (n = 0; n < z->idim; n++) {
            np = range[n+z->idim] - range[n];
            id = abs (trans[n]);
            if ((id == 0 && np) || id > dz->idim)
                dnp = np + 1;
            else {
                id--;
                dnp = drange[id+dz->idim] - drange[id];
                if (trans[n] < 0) dnp = -dnp;
            }
            if (np != dnp) {
                error ("transform specification is invalid");
                break;
            }
        }
    }

    go_absolute ("Zone_t", cgnszone, "ZoneGridConnectivity_t", nzc,
        "GridConnectivity1to1_t", nc, NULL);

    if (verbose > 1) {
        if (cg_ndescriptors (&nd)) error_exit("cg_ndescriptors");
        for (n = 1; n <= nd; n++) {
            if (cg_descriptor_read (n, name, &desc))
                error_exit("cg_descriptor_read");
            if (desc != NULL) {
                printf ("    Descriptor %s:\n%s\n", name, desc);
                cg_free (desc);
            }
        }
    }

    ierr = read_ordinal (&n);
    if (ierr && ierr != CG_NODE_NOT_FOUND) error_exit("cg_ordinal_read");
    if (ierr == CG_OK && verbose)
        printf ("    Ordinal=%d\n", n);

    check_user_data (z->dataclass, z->punits, 4);

    if (check_node ("GridConnectivityProperty_t")) return;
    puts ("    checking grid connectivity property");
    fflush (stdout);
    go_relative ("GridConnectivityProperty_t", 1, NULL);
    if (verbose > 1) {
        if (cg_ndescriptors (&nd)) error_exit("cg_ndescriptors");
        for (n = 1; n <= nd; n++) {
            if (cg_descriptor_read (n, name, &desc))
                error_exit("cg_descriptor_read");
            if (desc != NULL) {
                printf ("      Descriptor %s:\n%s\n", name, desc);
                cg_free (desc);
            }
        }
    }
    check_user_data (z->dataclass, z->punits, 6);

    ierr = cg_1to1_periodic_read (cgnsfn, cgnsbase, cgnszone, nc,
        center, angle, translate);
    if (ierr && ierr != CG_NODE_NOT_FOUND)
        error_exit("cg_1to1_periodic_read");
    if (ierr == CG_OK) {
        int *punits, units[9], dataclass;

        puts ("      checking periodic property");
        go_relative ("Periodic_t", 1, NULL);
        if (verbose) {
            printf ("        Center=[%g", center[0]);
            for (n = 1; n < PhyDim; n++)
                printf (",%g", center[n]);
            printf ("]\n        Angle=[%g", angle[0]);
            for (n = 1; n < PhyDim; n++)
                printf (",%g", angle[n]);
            printf ("]\n        Translation=[%g", translate[0]);
            for (n = 1; n < PhyDim; n++)
                printf (",%g", translate[n]);
            puts ("]");
            if (verbose > 1) {
                if (cg_ndescriptors (&nd)) error_exit("cg_ndescriptors");
                for (n = 1; n <= nd; n++) {
                    if (cg_descriptor_read (n, name, &desc))
                        error_exit("cg_descriptor_read");
                    if (desc != NULL) {
                        printf ("        Descriptor %s:\n%s\n", name, desc);
                        cg_free (desc);
                    }
                }
            }
        }

        dataclass = read_dataclass ();
        punits = read_units (units);
        if (verbose) {
            if (dataclass >= 0) print_dataclass (dataclass, 8);
            if (punits) print_units (punits, 8);
        }
        if (dataclass < 0) dataclass = z->dataclass;
        if (punits == NULL) punits = z->punits;

        if (cg_narrays (&nd)) error_exit("cg_narrays");
        for (n = 1; n <= nd; n++) {
            if (cg_array_info (n, name, &datatype, &ndim, dims))
                error_exit("cg_array_info");
            printf ("        checking periodic data %s\n", name);
            check_quantity (n, name, dataclass, punits, 1, 8);
        }
        go_relative ("..", 1, NULL);
    }

    ierr = cg_1to1_average_read (cgnsfn, cgnsbase, cgnszone, nc, &average);
    if (ierr && ierr != CG_NODE_NOT_FOUND)
        error_exit("cg_1to1_average_read");
    if (ierr == CG_OK) {
        puts ("      checking average interface property");
        fflush (stdout);
        go_relative ("AverageInterface_t", 1, NULL);
        if (verbose) {
            printf ("        Interface Type=%s\n",
                cg_AverageInterfaceTypeName (average));
            if (verbose > 1) {
                if (cg_ndescriptors (&nd)) error_exit("cg_ndescriptors");
                for (n = 1; n <= nd; n++) {
                    if (cg_descriptor_read (n, name, &desc))
                        error_exit("cg_descriptor_read");
                    if (desc != NULL) {
                        printf ("        Descriptor %s:\n%s\n", name, desc);
                        cg_free (desc);
                    }
                }
            }
        }
        check_user_data (z->dataclass, z->punits, 8);
    }
}

/*-----------------------------------------------------------------------*/

static void check_conn (int nzc, int nc)
{
    char name[33], *desc;
    char_66 dname;
    int ierr, n, nd, ndim;
    cgsize_t npts, dnpts, dims[12];
    int interp;
    cgsize_t *pts, *dpts;
    CGNS_ENUMT(GridLocation_t) location;
    CGNS_ENUMT(GridConnectivityType_t) ctype;
    CGNS_ENUMT(PointSetType_t) ptype, dptype;
    CGNS_ENUMT(ZoneType_t) dztype;
    CGNS_ENUMT(DataType_t) datatype;
    float center[3], angle[3], trans[3];
    CGNS_ENUMT(AverageInterfaceType_t) average;
    ZONE *z = &Zones[cgnszone-1], *dz;
    CGNS_ENUMT(DataType_t) ddatatype;

    if (cg_conn_info (cgnsfn, cgnsbase, cgnszone, nc, name,
            &location, &ctype, &ptype, &npts, dname, &dztype,
            &dptype, &ddatatype, &dnpts)) error_exit("cg_conn_info");
    printf ("  checking connectivity \"%s\"\n", name);
    if (verbose) {
        printf ("    Connectivity Type=%s\n",
            cg_GridConnectivityTypeName(ctype));
        printf ("    Grid Location=%s\n",
            cg_GridLocationName(location));
        printf ("    Point Set Type=%s\n",
            cg_PointSetTypeName(ptype));
        printf ("    Number Points=%" PRIdCGSIZE "\n", npts);
        printf ("    Donor Zone=\"%s\"\n", dname);
        printf ("    Donor Zone Type=%s\n", cg_ZoneTypeName(dztype));
        printf ("    Donor Point Set Type=%s\n",
            cg_PointSetTypeName(dptype));
        printf ("    Donor Number Points=%" PRIdCGSIZE "\n", dnpts);
    }
    fflush (stdout);

    go_absolute ("Zone_t", cgnszone, "ZoneGridConnectivity_t", nzc,
        "GridConnectivity_t", nc, NULL);
    interp = check_interpolants ();

    ierr = 0;
    if (ctype == CGNS_ENUMV(Overset)) {
      if (location != CGNS_ENUMV(Vertex) && location != CGNS_ENUMV(CellCenter))
            warning (1, "grid location should be Vertex or CellCenter");
    }
    else if (ctype == CGNS_ENUMV(Abutting) || ctype == CGNS_ENUMV(Abutting1to1)) {
        if (FileVersion < 2200) {
          if (location != CGNS_ENUMV(Vertex) && location != CGNS_ENUMV(CellCenter))
                warning (1,
                    "grid location should be Vertex or CellCenter");
        }
        else if (FileVersion >= 2300) {
            switch (location) {
                case CGNS_ENUMV(Vertex):
                    break;
                case CGNS_ENUMV(FaceCenter):
                    if (z->type == CGNS_ENUMV(Structured))
                        warning (2,
                            "use [IJK]FaceCenter with Structured grids");
                    break;
                case CGNS_ENUMV(IFaceCenter):
                    if (z->type != CGNS_ENUMV(Structured))
                        error ("IFaceCenter only valid for Structured grids");
                    break;
                case CGNS_ENUMV(JFaceCenter):
                    if (z->type != CGNS_ENUMV(Structured) || z->idim < 2)
                        error ("JFaceCenter only valid for Structured grids"
                            " with CellDim > 1");
                    break;
                case CGNS_ENUMV(KFaceCenter):
                    if (z->type != CGNS_ENUMV(Structured) || z->idim < 3)
                        error ("KFaceCenter only valid for Structured grids"
                            " with CellDim > 2");
                    break;
                case CGNS_ENUMV(CellCenter):
                    if (z->type == CGNS_ENUMV(Structured))
                        warning (2, "use [IJK]FaceCenter location rather"
                            " than CellCenter");
                    else
                        warning (2, "use FaceCenter location rather than"
                            " CellCenter");
                    break;
                default:
                    error ("grid location not Vertex,CellCenter,FaceCenter"
                        " or [IJK]FaceCenter");
            }
        }
        else {
            if (location != CGNS_ENUMV(Vertex) && location != CGNS_ENUMV(CellCenter) &&
                location != CGNS_ENUMV(FaceCenter))
                warning (1, "grid location should be Vertex, FaceCenter"
                    " or CellCenter");
        }
    }
    else {
        error ("connectivity type not Overset,Abutting or Abutting1to1");
        ierr++;
    }
    if (location < CGNS_ENUMV(Vertex) || location >= CGNS_ENUMV(EdgeCenter)) ierr++;

    if (ptype == CGNS_ENUMV(PointRange)) {
        if (npts != 2) {
            error ("number of points is not 2 for PointRange");
            ierr++;
        }
    }
    else if (ptype == CGNS_ENUMV(PointList)) {
        if (npts < 1) {
            error ("number of points is less than 1");
            ierr++;
        }
    }
    else {
        error ("point set type is not PointList or PointRange");
        ierr++;
    }
    /* Do not try checking when donor is in a remote base */
    if (strchr(dname, '/') != NULL)
        return;
    for (dz = NULL, n = 0; n < NumZones; n++) {
        if (0 == strcmp (dname, Zones[n].name)) {
            dz = &Zones[n];
            break;
        }
    }
    if (dz == NULL) {
        error ("donor zone \"%s\" not found", dname);
        ierr++;
    }
    else {
        if (dztype != dz->type) {
            error ("returned donor zone type does not match actual zone type");
            ierr++;
        }
    }

    if (dptype == CGNS_ENUMV(PointListDonor)) {
        if (ctype != CGNS_ENUMV(Abutting1to1) && FileVersion >= 2000)
            warning (1, "PointListDonor should only be used for Abutting1to1");
        if (interp)
            warning (1, "InterpolantsDonor given for PointListDonor");
    }
    else if (dptype == CGNS_ENUMV(CellListDonor)) {
        if (interp) {
            if (LibraryVersion < 2000)
                warning (1,
                    "InterpolantsDonor given but they are not readable\n"
                    "        due to a bug in the CGNS library prior to 2.0");
        }
        else
            warning (1, "InterpolantsDonor not given for CellListDonor");
    }
    else {
        error ("donor point set type is not PointListDonor or CellListDonor");
        ierr++;
    }

    if (dnpts < 1) {
        error ("donor number of points is less than 1");
        ierr++;
    }
    if (ierr) npts = 0;

    if (verbose > 1) {
        if (cg_ndescriptors (&nd)) error_exit("cg_ndescriptors");
        for (n = 1; n <= nd; n++) {
            if (cg_descriptor_read (n, name, &desc))
                error_exit("cg_descriptor_read");
            if (desc != NULL) {
                printf ("    Descriptor %s:\n%s\n", name, desc);
                cg_free (desc);
            }
        }
    }

    ierr = read_ordinal (&n);
    if (ierr && ierr != CG_NODE_NOT_FOUND) error_exit("cg_ordinal_read");
    if (ierr == CG_OK && verbose)
        printf ("    Ordinal=%d\n", n);

    check_user_data (z->dataclass, z->punits, 4);

    if (npts && dnpts) {
        pts = (cgsize_t *) malloc (((size_t)(npts * z->idim)) * sizeof(cgsize_t));
        if (LibraryVersion < 2200) {
            /* a bug in version prior to 2.2 causes the base cell dimension */
            /* to be used here, instead of the donor zone index dimension */
            dpts = (cgsize_t *) malloc (((size_t)(dnpts * CellDim)) * sizeof(cgsize_t));
        }
        else
            dpts = (cgsize_t *) malloc (((size_t)(dnpts * dz->idim)) * sizeof(cgsize_t));
        if (NULL == pts || NULL == dpts)
            fatal_error("malloc failed for connectivity points\n");
        if (cg_conn_read (cgnsfn, cgnsbase, cgnszone, nc, pts,
                CGNS_ENUMV(Integer), dpts)) error_exit("cg_conn_read");

        puts ("    checking connectivity interface");
        fflush (stdout);
        check_interface (z, ptype, location, npts, pts, ctype != CGNS_ENUMV(Overset));
        free (pts);

        puts ("    checking donor zone interface");
        fflush (stdout);
        check_interface (dz, dptype, location, dnpts, dpts, ctype != CGNS_ENUMV(Overset));
        free (dpts);
    }

    if (check_node ("GridConnectivityProperty_t")) return;
    puts ("    checking grid connectivity property");
    fflush (stdout);
    go_relative ("GridConnectivityProperty_t", 1, NULL);
    if (verbose > 1) {
        if (cg_ndescriptors (&nd)) error_exit("cg_ndescriptors");
        for (n = 1; n <= nd; n++) {
            if (cg_descriptor_read (n, name, &desc))
                error_exit("cg_descriptor_read");
            if (desc != NULL) {
                printf ("      Descriptor %s:\n%s\n", name, desc);
                cg_free (desc);
            }
        }
    }
    check_user_data (z->dataclass, z->punits, 6);

    ierr = cg_conn_periodic_read (cgnsfn, cgnsbase, cgnszone, nc,
        center, angle, trans);
    if (ierr && ierr != CG_NODE_NOT_FOUND)
        error_exit("cg_conn_periodic_read");
    if (ierr == CG_OK) {
        int *punits, units[9], dataclass;

        puts ("      checking periodic property");
        go_relative ("Periodic_t", 1, NULL);
        if (verbose) {
            printf ("        Center=[%g", center[0]);
            for (n = 1; n < PhyDim; n++)
                printf (",%g", center[n]);
            printf ("]\n        Angle=[%g", angle[0]);
            for (n = 1; n < PhyDim; n++)
                printf (",%g", angle[n]);
            printf ("]\n        Translation=[%g", trans[0]);
            for (n = 1; n < PhyDim; n++)
                printf (",%g", trans[n]);
            puts ("]");
            if (verbose > 1) {
                if (cg_ndescriptors (&nd)) error_exit("cg_ndescriptors");
                for (n = 1; n <= nd; n++) {
                    if (cg_descriptor_read (n, name, &desc))
                        error_exit("cg_descriptor_read");
                    if (desc != NULL) {
                        printf ("        Descriptor %s:\n%s\n", name, desc);
                        cg_free (desc);
                    }
                }
            }
        }

        dataclass = read_dataclass ();
        punits = read_units (units);
        if (verbose) {
            if (dataclass >= 0) print_dataclass (dataclass, 8);
            if (punits) print_units (punits, 8);
        }
        if (dataclass < 0) dataclass = z->dataclass;
        if (punits == NULL) punits = z->punits;

        if (cg_narrays (&nd)) error_exit("cg_narrays");
        for (n = 1; n <= nd; n++) {
            if (cg_array_info (n, name, &datatype, &ndim, dims))
                error_exit("cg_array_info");
            printf ("        checking periodic data %s\n", name);
            check_quantity (n, name, dataclass, punits, 1, 8);
        }
        go_relative ("..", 1, NULL);
    }

    ierr = cg_conn_average_read (cgnsfn, cgnsbase, cgnszone, nc, &average);
    if (ierr && ierr != CG_NODE_NOT_FOUND)
        error_exit("cg_conn_average_read");
    if (ierr == CG_OK) {
        puts ("      checking average interface property");
        fflush (stdout);
        go_relative ("AverageInterface_t", 1, NULL);
        if (verbose) {
            printf ("        Interface Type=%s\n",
                cg_AverageInterfaceTypeName (average));
            if (verbose > 1) {
                if (cg_ndescriptors (&nd)) error_exit("cg_ndescriptors");
                for (n = 1; n <= nd; n++) {
                    if (cg_descriptor_read (n, name, &desc))
                        error_exit("cg_descriptor_read");
                    if (desc != NULL) {
                        printf ("        Descriptor %s:\n%s\n", name, desc);
                        cg_free (desc);
                    }
                }
            }
        }
        check_user_data (z->dataclass, z->punits, 8);
    }
}

/*-----------------------------------------------------------------------*/

static void check_hole (int nzc, int nh)
{
    char name[33];
    int ierr, n, nptsets;
    cgsize_t np, npts;
    CGNS_ENUMT(GridLocation_t) location;
    CGNS_ENUMT(PointSetType_t) ptype;
    ZONE *z = &Zones[cgnszone-1];

    if (cg_hole_info (cgnsfn, cgnsbase, cgnszone, nh, name,
        &location, &ptype, &nptsets, &npts)) error_exit("cg_hole_info");
    printf ("  checking overset hole \"%s\"\n", name);
    if (verbose) {
        printf ("    Grid Location=%s\n",
            cg_GridLocationName(location));
        printf ("    Point Set Type=%s\n",
            cg_PointSetTypeName(ptype));
        printf ("    Number Point Sets=%d\n", nptsets);
    }
    fflush (stdout);

    ierr = 0;
    np = 0;
    if (location != CGNS_ENUMV(Vertex) && location != CGNS_ENUMV(CellCenter)) {
        error ("location not Vertex or CellCenter");
        ierr++;
    }
    if (ptype == CGNS_ENUMV(PointRange)) {
        if (nptsets < 1)
            error ("nptsets must be greater then 0 for PointRange");
        if (npts != 2 * nptsets)
            error ("npts not equal to 2 * nptsets for PointRange");
        np = 2 * nptsets;
    }
    else if (ptype == CGNS_ENUMV(PointList)) {
        if (nptsets != 1)
            error ("nptsets must be 1 for PointList");
        if (npts < 1)
            error ("npts is less than 1 for PointList");
        nptsets = 1;
        np = npts;
    }
    else {
        error ("point set type not PointList or PointRange");
        ierr++;
    }

    if (!ierr && np > 0) {
        cgsize_t *pnts = (cgsize_t *) malloc (((size_t)(np * z->idim)) * sizeof(cgsize_t));
        if (pnts == NULL)
            fatal_error("malloc failed for hole data\n");
        if (cg_hole_read (cgnsfn, cgnsbase, cgnszone, nh, pnts))
            error_exit("cg_hole_read");
        if (ptype == CGNS_ENUMV(PointRange)) npts = 2;
        for (np = 0, n = 1; n <= nptsets; n++) {
            printf ("    checking point set %d interface\n", n);
            fflush (stdout);
            check_interface (z, ptype, location, npts, &pnts[np], CellDim);
            np += npts * z->idim;
        }
        free (pnts);
    }

    go_absolute ("Zone_t", cgnszone, "ZoneGridConnectivity_t", nzc,
        "OversetHoles_t", nh, NULL);

    if (verbose > 1) {
        int nd;
        char *desc;
        if (cg_ndescriptors (&nd)) error_exit("cg_ndescriptors");
        for (n = 1; n <= nd; n++) {
            if (cg_descriptor_read (n, name, &desc))
                error_exit("cg_descriptor_read");
            if (desc != NULL) {
                printf ("    Descriptor %s:\n%s\n", name, desc);
                cg_free (desc);
            }
        }
    }

    check_user_data (z->dataclass, z->punits, 4);
}

/*-----------------------------------------------------------------------*/

static void check_connectivity (int nzc)
{
    int ierr, n, nc;
    char zcname[33];

    if (cg_zconn_set(cgnsfn, cgnsbase, cgnszone, nzc))
        error_exit("cg_zconn_set");
    if (cg_zconn_read(cgnsfn, cgnsbase, cgnszone, nzc, zcname))
        error_exit("cg_zconn_set");
    strcpy (ZoneConn[nzc-1], zcname);
    printf ("  checking zone grid connectivity \"%s\"\n", zcname);
    fflush (stdout);

    ierr = cg_goto (cgnsfn, cgnsbase, "Zone_t", cgnszone,
        "ZoneGridConnectivity_t", nzc, "end");
    if (ierr) {
        if (ierr != CG_NODE_NOT_FOUND) error_exit("cg_goto");
        return;
    }
    go_absolute ("Zone_t", cgnszone, "ZoneGridConnectivity_t", nzc, NULL);

    if (verbose > 1) {
        int nd;
        char name[33], *desc;
        if (cg_ndescriptors (&nd)) error_exit("cg_ndescriptors");
        for (n = 1; n <= nd; n++) {
            if (cg_descriptor_read (n, name, &desc))
                error_exit("cg_descriptor_read");
            if (desc != NULL) {
                printf ("    Descriptor %s:\n%s\n", name, desc);
                cg_free (desc);
            }
        }
    }

    check_user_data (Zones[cgnszone-1].dataclass, Zones[cgnszone-1].punits, 4);

    if (cg_n1to1 (cgnsfn, cgnsbase, cgnszone, &nc)) error_exit("cg_n1to1");
    for (n = 1; n <= nc; n++)
         check_1to1 (nzc, n);

    if (cg_nconns (cgnsfn, cgnsbase, cgnszone, &nc)) error_exit("cg_nconns");
    for (n = 1; n <= nc; n++)
        check_conn (nzc, n);

    if (cg_nholes (cgnsfn, cgnsbase, cgnszone, &nc)) error_exit("cg_nholes");
    for (n = 1; n <= nc; n++)
        check_hole (nzc, n);
}

/*-----------------------------------------------------------------------*/

static void check_arbitrary_motion (int na)
{
    char name[33];
    int ierr, n, nd, id, rind[6];
    int ndim;
    cgsize_t datasize, size, dims[12];
    int *punits, units[9], dataclass;
    CGNS_ENUMT(DataType_t) datatype;
    CGNS_ENUMT(ArbitraryGridMotionType_t) type;
    CGNS_ENUMT(GridLocation_t) location;
    ZONE *z = &Zones[cgnszone-1];

    if (cg_arbitrary_motion_read (cgnsfn, cgnsbase, cgnszone,
            na, name, &type)) error_exit("cg_arbitrary_motion_read");
    strcpy (ArbitraryGrid[na-1], name);
    printf ("  checking arbitrary motion \"%s\"\n", name);
    if (verbose)
        printf ("    Arbitrary Motion Type=%s\n",
            cg_ArbitraryGridMotionTypeName (type));
    fflush (stdout);

    go_absolute ("Zone_t", cgnszone, "ArbitraryGridMotion_t", na, NULL);

    /* grid location */

    ierr = read_gridlocation (&location);
    if (ierr) {
        if (ierr != CG_NODE_NOT_FOUND) error_exit("cg_gridlocation_read");
        location = CGNS_ENUMV(Vertex);
    }
    else {
        if (verbose)
            printf ("    Grid Location=%s\n", cg_GridLocationName(location));
    }

    /* rind */

    ierr = read_rind (rind);
    if (ierr) {
        if (ierr != CG_NODE_NOT_FOUND) error_exit("cg_rind_read");
        for (n = 0; n < 6; n++)
            rind[n] = 0;
    }
    else {
        if (verbose) {
            printf ("    Rind=[%d", rind[0]);
            for (n = 1; n < 2 * z->idim; n++)
                printf (",%d", rind[n]);
            puts ("]");
        }
        if (z->type == CGNS_ENUMV(Unstructured) && FileVersion < 2400)
            error ("rind not valid for unstructured zones");
    }

    /* descriptors */

    if (verbose > 1) {
        char *desc;
        if (cg_ndescriptors (&nd)) error_exit("cg_ndescriptors");
        for (n = 1; n <= nd; n++) {
            if (cg_descriptor_read (n, name, &desc))
                error_exit("cg_descriptor_read");
            if (desc != NULL) {
                printf ("    Descriptor %s:\n%s\n", name, desc);
                cg_free (desc);
            }
        }
    }

    /* dataclass and dimensional units */

    dataclass = read_dataclass ();
    punits = read_units (units);
    if (verbose) {
        if (dataclass >= 0) print_dataclass (dataclass, 4);
        if (punits) print_units (punits, 4);
    }
    if (dataclass < 0) dataclass = z->dataclass;
    if (punits == NULL) punits = z->punits;

    /* get grid data */

    /* get solution data size */
    if (location == CGNS_ENUMV(InterpolationPoints))
    {
      /* InterpolationPoints is not valid for ArbitraryGridMotion_t per CGNS SIDS.
       * Interpolation orders are defined only for FlowSolution_t nodes. */
      error("GridLocation=InterpolationPoints is not valid for ArbitraryGridMotion_t. "
            "Interpolation points can only be used with FlowSolution_t nodes.");
      datasize = 0;
    }
    else
      datasize = get_data_size (z, location, rind);

    if (cg_narrays (&nd)) error_exit("cg_narrays");
    if (nd == 0 && type != CGNS_ENUMV(DeformingGrid))
        warning (1, "grid velocity data is missing");

    for (n = 1; n <= nd; n++) {
        if (cg_array_info (n, name, &datatype, &ndim, dims))
            error_exit("cg_array_info");
        printf ("    checking grid velocity \"%s\"\n", name);
        fflush (stdout);
        for (size = 1, id = 0; id < ndim; id++)
            size *= dims[id];
        if (ndim != z->idim || size < 1 ||
            (datasize && size != datasize))
            error ("bad dimension values");
        check_quantity (n, name, dataclass, punits, 1, 6);
    }

    check_user_data (dataclass, punits, 4);
}

/*-----------------------------------------------------------------------*/

static void check_rigid_motion (int nr)
{
    char name[33];
    int n, nd, i, ndim;
    cgsize_t size, dims[12];
    int dataclass, *punits, units[9];
    CGNS_ENUMT(RigidGridMotionType_t) type;
    CGNS_ENUMT(DataType_t) datatype;
    ZONE *z = &Zones[cgnszone-1];

    if (cg_rigid_motion_read (cgnsfn, cgnsbase, cgnszone,
            nr, name, &type)) error_exit("cg_rigid_motion_read");
    strcpy (RigidGrid[nr-1], name);
    printf ("  checking rigid motion \"%s\"\n", name);
    if (verbose)
        printf ("    Rigid Motion Type=%s\n",
            cg_RigidGridMotionTypeName (type));
    fflush (stdout);

    go_absolute ("Zone_t", cgnszone, "RigidGridMotion_t", nr, NULL);

    /* descriptors */

    if (verbose > 1) {
        char *desc;
        if (cg_ndescriptors (&nd)) error_exit("cg_ndescriptors");
        for (n = 1; n <= nd; n++) {
            if (cg_descriptor_read (n, name, &desc))
                error_exit("cg_descriptor_read");
            if (desc != NULL) {
                printf ("    Descriptor %s:\n%s\n", name, desc);
                cg_free (desc);
            }
        }
    }

    /* dataclass and dimensional units */

    dataclass = read_dataclass ();
    punits = read_units (units);
    if (verbose) {
        if (dataclass >= 0) print_dataclass (dataclass, 4);
        if (punits) print_units (punits, 4);
    }
    if (dataclass < 0) dataclass = z->dataclass;
    if (punits == NULL) punits = z->punits;

    if (cg_narrays (&nd)) error_exit("cg_narrays");
    for (n = 1; n <= nd; n++) {
        if (cg_array_info (n, name, &datatype, &ndim, dims))
            error_exit("cg_array_info");
        printf ("    checking rigid grid data \"%s\"\n", name);
        fflush (stdout);
        if (0 == strcmp (name, "OriginLocation")) {
            if (ndim != 2 || dims[0] != PhyDim || dims[1] != 2)
                error ("bad dimension values");
            check_quantity (n, name, dataclass, punits, 1, 6);
        }
        else if (0 == strcmp (name, "RigidRotationAngle") ||
                 0 == strcmp (name, "RigidRotationRate") ||
                 0 == strcmp (name, "RigidVelocity")) {
            if (ndim != 1 || dims[0] != PhyDim)
                error ("invalid dimension");
            check_quantity (n, name, dataclass, punits, 1, 6);
        }
        else {
            for (size = 1, i = 0; i < ndim; i++)
                size *= dims[i];
            if (ndim < 1 || size < 1)
                error ("bad dimension values");
            check_quantity (n, name, dataclass, punits, -1, 6);
        }
    }

    check_user_data (dataclass, punits, 2);
}

/*-----------------------------------------------------------------------*/

static void check_discrete (int ndis)
{
    char name[33];
    int n, nd, id, ierr, rind[6];
    int ndim;
    cgsize_t datasize, size, dims[12];
    int *punits, units[9], dataclass;
    CGNS_ENUMT(DataType_t) datatype;
    CGNS_ENUMT(GridLocation_t) location;
    ZONE *z = &Zones[cgnszone-1];

    if (cg_discrete_read (cgnsfn, cgnsbase, cgnszone, ndis, name))
        error_exit("cg_discrete_read");
    printf ("  checking discrete data \"%s\"\n", name);
    fflush (stdout);

    go_absolute ("Zone_t", cgnszone, "DiscreteData_t", ndis, NULL);

    /* grid location */

    ierr = read_gridlocation (&location);
    if (ierr) {
        if (ierr != CG_NODE_NOT_FOUND) error_exit("cg_gridlocation_read");
        location = CGNS_ENUMV(Vertex);
    }
    else {
        if (verbose)
            printf ("    Grid Location=%s\n", cg_GridLocationName(location));
    }

    /* rind */

    ierr = read_rind (rind);
    if (ierr) {
        if (ierr != CG_NODE_NOT_FOUND) error_exit("cg_rind_read");
        for (n = 0; n < 6; n++)
            rind[n] = 0;
    }
    else {
        if (verbose) {
            printf ("    Rind=[%d", rind[0]);
            for (n = 1; n < 2 * z->idim; n++)
                printf (",%d", rind[n]);
            puts ("]");
        }
        if (z->type == CGNS_ENUMV(Unstructured) && FileVersion < 2400)
            error ("rind not valid for unstructured zones");
    }

    /* descriptors */

    if (verbose > 1) {
        char *desc;
        if (cg_ndescriptors (&nd)) error_exit("cg_ndescriptors");
        for (n = 1; n <= nd; n++) {
            if (cg_descriptor_read (n, name, &desc))
                error_exit("cg_descriptor_read");
            if (desc != NULL) {
                printf ("    Descriptor %s:\n%s\n", name, desc);
                cg_free (desc);
            }
        }
    }

    /* dataclass and dimensional units */

    dataclass = read_dataclass ();
    punits = read_units (units);
    if (verbose) {
        if (dataclass >= 0) print_dataclass (dataclass, 4);
        if (punits) print_units (punits, 4);
    }
    if (dataclass < 0) dataclass = z->dataclass;
    if (punits == NULL) punits = z->punits;

    /* get discrete data */
/* get solution data size */
    if (location == CGNS_ENUMV(InterpolationPoints))
    {
      /* InterpolationPoints is not valid for DiscreteData_t per CGNS SIDS.
       * Interpolation orders are defined only for FlowSolution_t nodes. */
      error("GridLocation=InterpolationPoints is not valid for DiscreteData_t. "
            "Interpolation points can only be used with FlowSolution_t nodes.");
      datasize = 0;
    }
    else
      datasize = get_data_size (z, location, rind);

    if (cg_narrays (&nd)) error_exit("cg_narrays");
    if (nd == 0)
        warning (2, "no discrete data arrays defined");

    for (n = 1; n <= nd; n++) {
        if (cg_array_info (n, name, &datatype, &ndim, dims))
            error_exit("cg_array_info");
        printf ("    checking discrete data array \"%s\"\n", name);
        fflush (stdout);
        for (size = 1, id = 0; id < ndim; id++)
            size *= dims[id];
        if (ndim != z->idim || size < 1 ||
            (datasize && size != datasize))
            error ("bad dimension values");
        check_quantity (n, name, dataclass, punits, -1, 6);
    }

    check_user_data (dataclass, punits, 4);
}

/*-----------------------------------------------------------------------*/

/* CPEX-0045 TimeSlab: mandatory when TemporalDegree > 0 and absent otherwise;
 * every step that names the solution in FlowSolutionPointers must have its
 * TimeValues entry inside the slab.  Leaves the cg_goto position changed. */
static void check_time_slab (int ns, int ot)
{
    double slab[2], *times = NULL;
    char solname[33], name[33], buff[33], *desc = NULL, *p;
    CGNS_ENUMT(GridLocation_t) loc;
    CGNS_ENUMT(DataType_t) datatype;
    cgsize_t dims[12];
    int ierr, n, na, ndim, step, nsteps = 0;

    ierr = cg_sol_time_slab_read (cgnsfn, cgnsbase, cgnszone, ns, slab);
    if (ierr == CG_ERROR) {
        error ("TimeSlab could not be read: %s", cg_get_error());
        return;
    }
    if (ierr == CG_NODE_NOT_FOUND) {
        if (ot > 0) {
            if (strict_cpex45)
                error ("InterpolationMetadata/TimeSlab is mandatory when "
                       "TemporalDegree > 0 (here %d), but is absent from this "
                       "FlowSolution_t.", ot);
            else
                warning (1, "InterpolationMetadata/TimeSlab is required when "
                         "TemporalDegree > 0 (here %d), but is absent from "
                         "this FlowSolution_t.", ot);
        }
        return;
    }
    printf ("    TimeSlab present: [%g, %g]\n", slab[0], slab[1]);
    if (ot <= 0) {
        if (strict_cpex45)
            error ("InterpolationMetadata/TimeSlab is present, but "
                   "TemporalDegree is 0; it must be absent.");
        else
            warning (1, "InterpolationMetadata/TimeSlab is present, but "
                     "TemporalDegree is 0; it must be absent.");
        return;
    }

    if (BaseIter != CG_OK || NumSteps < 1) return;
    if (cg_sol_info (cgnsfn, cgnsbase, cgnszone, ns, solname, &loc)) return;
    if (cg_ziter_read (cgnsfn, cgnsbase, cgnszone, name)) return;

    if (cg_goto (cgnsfn, cgnsbase, "Zone_t", cgnszone,
                 "ZoneIterativeData_t", 1, "end") || cg_narrays (&na)) return;
    for (n = 1; n <= na; n++) {
        if (cg_array_info (n, name, &datatype, &ndim, dims)) return;
        if (strcmp (name, "FlowSolutionPointers")) continue;
        if (datatype != CGNS_ENUMV(Character) || ndim != 2 || dims[0] != 32 ||
            dims[1] < 1) return;    /* reported by check_zone_iter */
        nsteps = (int)dims[1];
        desc = (char *) malloc (32 * (size_t)nsteps);
        if (desc == NULL) fatal_error("malloc failed for FlowSolutionPointers\n");
        if (cg_array_read (n, desc)) { free (desc); return; }
        break;
    }
    if (desc == NULL) return;

    if (cg_goto (cgnsfn, cgnsbase, "BaseIterativeData_t", 1, "end") == CG_OK &&
        cg_narrays (&na) == CG_OK) {
        for (n = 1; n <= na; n++) {
            if (cg_array_info (n, name, &datatype, &ndim, dims)) break;
            if (strcmp (name, "TimeValues")) continue;
            if (ndim != 1 || dims[0] < 1) break;
            if (dims[0] < nsteps) nsteps = (int)dims[0];
            times = (double *) malloc ((size_t)dims[0] * sizeof(double));
            if (times == NULL) fatal_error("malloc failed for TimeValues\n");
            if (cg_array_read_as (n, CGNS_ENUMV(RealDouble), times)) {
                free (times);
                times = NULL;
            }
            break;
        }
    }
    if (times != NULL) {
        for (step = 0; step < nsteps; step++) {
            strncpy (buff, &desc[step<<5], 32);
            buff[32] = 0;
            p = buff + strlen(buff);
            while (--p >= buff && isspace(*p))
                ;
            *++p = 0;
            if (strcmp (buff, solname)) continue;
            if (times[step] < slab[0] || times[step] > slab[1]) {
                if (strict_cpex45)
                    error ("step %d names this FlowSolution_t, but its "
                           "TimeValues entry %g lies outside TimeSlab "
                           "[%g, %g].", step+1, times[step], slab[0], slab[1]);
                else
                    warning (1, "step %d names this FlowSolution_t, but its "
                             "TimeValues entry %g lies outside TimeSlab "
                             "[%g, %g].", step+1, times[step], slab[0], slab[1]);
            }
        }
        free (times);
    }
    free (desc);
}

static void check_solution (int ns)
{
    char name[33];
    int n, nf, narr, id, ierr, rind[6];
    int ndim;
    int os = 0, ot = 0;
    int has_interp_order;
    int hofam;
    int ho_len_check = 1;
    HO_BASIS hb;
    cgsize_t datasize, size, dims[12];
    int *punits, units[9], dataclass;
    CGNS_ENUMT(DataType_t) datatype;
    CGNS_ENUMT(GridLocation_t) location;
    ZONE *z = &Zones[cgnszone-1];
    /* Point Set */
    cgsize_t npts;
    int has_ptset;
    CGNS_ENUMT(PointSetType_t) ptsettype;
    cgsize_t *ptsetlist = NULL;
    /* PointRange bounds, kept after ptsetlist is released so the
     * CharacteristicLength element count can still be checked. */
    cgsize_t cl_range[2] = {0, 0};

    if (cg_sol_info (cgnsfn, cgnsbase, cgnszone, ns, name, &location))
        error_exit("cg_sol_info");
    strcpy (FlowSolution[ns-1], name);
    printf ("  checking solution \"%s\"\n", name);
    if (verbose)
        printf ("    Grid Location=%s\n", cg_GridLocationName (location));
    fflush (stdout);

#if 0
    if (location != CGNS_ENUMV(Vertex) && location != CGNS_ENUMV(CellCenter)) {
        if (z->type == CGNS_ENUMV(Unstructured))
            error ("grid location nust be Vertex or CellCenter for"
                " unstructured zones");
        else if (location != CGNS_ENUMV(IFaceCenter) &&
                 location != CGNS_ENUMV(JFaceCenter) &&
                 location != CGNS_ENUMV(KFaceCenter))
            error ("grid location not Vertex,CellCenter or [IJK]FaceCenter");
    }
#else
    location = check_location (z, 0, CGNS_ENUMV(PointSetTypeNull), location);
#endif

    go_absolute ("Zone_t", cgnszone, "FlowSolution_t", ns, NULL);

    /* rind */

    ierr = read_rind (rind);
    if (ierr) {
        if (ierr != CG_NODE_NOT_FOUND) error_exit("cg_rind_read");
        for (n = 0; n < 6; n++)
            rind[n] = 0;
    }
    else {
        if (verbose) {
            printf ("    Rind=[%d", rind[0]);
            for (n = 1; n < 2 * z->idim; n++)
                printf (",%d", rind[n]);
            puts ("]");
        }
        if (z->type == CGNS_ENUMV(Unstructured) && FileVersion < 2400)
            error ("rind not valid for unstructured zones");

        /* CPEX-0045: Rind_t has no meaning under GridLocation =
         * InterpolationPoints.  Rind planes are an index-space concept, whereas
         * a high-order field array is a flat degree-of-freedom list of length
         * sum_e N_DOFs(e) -- there is no plane to add or remove.  A conforming
         * writer must not emit one.  Reported rather than treated as fatal: the
         * node carries no field data itself, so a reader can ignore it and still
         * recover every solution array correctly. */
        if (location == CGNS_ENUMV(InterpolationPoints))
            error ("CPEX-0045: Rind_t has no meaning with GridLocation = "
                   "InterpolationPoints and must not be written; the field "
                   "array is a flat degree-of-freedom list, not an index space.");
    }

    /* descriptors */

    if (verbose > 1) {
        char *desc;
        int nd;
        if (cg_ndescriptors (&nd)) error_exit("cg_ndescriptors");
        for (n = 1; n <= nd; n++) {
            if (cg_descriptor_read (n, name, &desc))
                error_exit("cg_descriptor_read");
            if (desc != NULL) {
                printf ("    Descriptor %s:\n%s\n", name, desc);
                cg_free (desc);
            }
        }
    }

    /* dataclass and dimensional units */

    dataclass = read_dataclass ();
    punits = read_units (units);
    if (verbose) {
        if (dataclass >= 0) print_dataclass (dataclass, 4);
        if (punits) print_units (punits, 4);
    }
    if (dataclass < 0) dataclass = z->dataclass;
    if (punits == NULL) punits = z->punits;
    
    
    /* Interpolation Degree */
    ierr = cg_sol_interpolation_degree_read(cgnsfn, cgnsbase, cgnszone, ns, &os, &ot);
    if (ierr == CG_ERROR)
    {
        error_exit("cg_sol_interpolation_degree_read");
    }
    has_interp_order = (ierr == CG_OK);
    if (ierr == CG_OK)
    {
        printf ("    checking solution Interpolation Degree\n");

        /* CPEX-0045: high-order FlowSolution_t nodes use
         * GridLocation = InterpolationPoints (both uniform and variable order).
         * CellCenter is accepted for backward compatibility with earlier drafts;
         * strict CPEX-0045 mode flags it as non-conformant. (Cited without a
         * section number: the v3-draft section this was written against is
         * not guaranteed to match the merged spec's numbering -- see the note
         * at cgnslib.h's solution-interpolation lookup comment.)
         */
        if (location != CGNS_ENUMV(InterpolationPoints) &&
            location != CGNS_ENUMV(CellCenter))
        {
            error("Solution Interpolation Degree requires GridLocation = InterpolationPoints "
                  "(CPEX-0045).");
        }
        else if (location == CGNS_ENUMV(CellCenter) && strict_cpex45)
        {
            error("CPEX-0045: GridLocation = CellCenter with InterpolationDegrees "
                  "is non-conformant; use InterpolationPoints. (Accepted for back-compat in "
                  "non-strict mode.)");
        }

        printf ("        Spatial  Degree : %d\n",os);
        printf ("        Temporal Degree : %d\n",ot);

        /* Validation: degree values, in two independent tiers.
         *
         * Tier 1 -- representability, always an error.  Defense in depth: with
         * the current library this branch is unreachable, because os/ot arrive
         * from cg_sol_interpolation_degree_read(), and cg_open() already
         * rejected any InterpolationDegrees outside [0, CG_MAX_ORDER] in
         * cgi_read_sol() -- verified empirically, cg_open() fails first with a
         * specific diagnostic naming the degree and the range, so no diagnostic
         * quality is lost by never reaching here.  Kept because cgnscheck is a
         * validator that may be linked against a library whose bound differs
         * from the one that wrote the file, and because an unrepresentable
         * degree is a hard defect rather than a stylistic preference, so if it
         * ever does become observable it must be an error in normal mode too,
         * not just under -s.
         *
         * Tier 2 -- plausibility, always a warning.  Degrees beyond [0,100]
         * spatial / [0,10] temporal are legal, readable, and conformant, but
         * far outside engineering practice, so they are worth surfacing.
         * Strict mode deliberately does not escalate these to errors: the file
         * is valid, and a conformance checker must not fail a valid file.
         *
         * Degree 0 is valid in both tiers: it denotes one spatial degree of
         * freedom per element, i.e. a solution constant over the element.  That
         * is v2's "standard interpolation (constant per element)" and the
         * natural representation of a finite-volume cell average -- the single
         * constant monomial for a modal basis, or one control point whose nodal
         * function is identically one for a Lagrange basis.  It must not be
         * rejected, in strict mode or otherwise. */
        if (os < 0 || os > CG_MAX_ORDER)
            error("Spatial degree %d is outside the representable range [0, %d]",
                  os, CG_MAX_ORDER);
        else if (os > 100)
            warning(2, "Spatial degree %d is outside typical range [0-100]", os);

        if (ot < 0 || ot > CG_MAX_ORDER)
            error("Temporal degree %d is outside the representable range [0, %d]",
                  ot, CG_MAX_ORDER);
        else if (ot > 10)
            warning(2, "Temporal degree %d is outside typical range [0-10]", ot);
    }

    /* InterpolationDegrees has cardinality 0:1, and CPEX-0045 states that when
     * the child is absent the FlowSolution_t "is treated as a standard
     * (non-high-order) solution".  Nothing in the validation requirements makes
     * its absence grounds for rejection, so this is a warning: erroring here
     * would reject a structurally legal file. */
    if (location == CGNS_ENUMV(InterpolationPoints) && ierr == CG_NODE_NOT_FOUND)
    {
        warning(2, "GridLocation=InterpolationPoints without an InterpolationDegrees "
                   "child: the solution is treated as standard (non-high-order), "
                   "which is probably not what was intended.");
    }

    /* CPEX 0045 Consistency Check: CellCenter with InterpolationDegrees requires
     * PointSet -- deferred to when the PointSet is read below, to avoid reading
     * it twice. */

    /* PointSet if exists.  cg_sol_ptset_info() reports absence as
     * PointSetTypeNull with a CG_OK return; it never returns CG_NODE_NOT_FOUND,
     * so that is not the test for "no point set". */
    ierr = cg_sol_ptset_info(cgnsfn, cgnsbase, cgnszone,ns,&ptsettype,&npts);
    has_ptset = (ierr == CG_OK && ptsettype != CGNS_ENUMV(PointSetTypeNull) &&
                 npts > 0);
    if (has_ptset) {
      /* cg_sol_ptset_read() returns npts * IndexDimension values, not npts:
       * a structured zone stores one index per dimension for every point.
       * Sizing this buffer as npts overruns it on any zone with idim > 1. */
      ptsetlist = (cgsize_t *)malloc( (size_t)(npts * z->idim) * sizeof(cgsize_t));
      if (!ptsetlist) {
          error("memory allocation failed for %s ptsetlist of size %"PRIdCGSIZE,
                cg_PointSetTypeName(ptsettype), npts);
          return;
      }
      if (cg_sol_ptset_read(cgnsfn, cgnsbase, cgnszone, ns, ptsetlist)) {
          free(ptsetlist);
          error("cg_sol_ptset_read failed for solution \"%s\"", name);
          return;
      }
      if (ptsettype == CGNS_ENUMV(PointRange)) {
          /* Defense in depth, not the primary defense: tracing whether this
           * was load-bearing found that a CellCenter (not InterpolationPoints)
           * solution with an InterpolationDegrees child bypasses the
           * library's own cgi_ptset_range() npts-shape check entirely (it
           * runs only under location==InterpolationPoints), and that a
           * PointRange with npts=1 built that way drove a confirmed
           * AddressSanitizer-caught heap-buffer-overflow -- but the overflow
           * was in cgi_read_ptset() itself (cgns_internals.c), the *generic*
           * point-set reader every range-type ptset in the format shares,
           * not anything specific to this function.  That is now fixed at
           * the root, so cg_open() rejects a malformed PointRange before
           * cgnscheck ever runs, making this guard unreachable via that
           * path.  Kept anyway: it is a cheap, correct check of an
           * invariant the code immediately below assumes (ptsetlist[z->idim]
           * requires npts>=2), and a future consumer of solution ptsets
           * that reached this point some other way would still need it. */
          if (npts != 2) {
              free(ptsetlist);
              error("PointRange for solution \"%s\" has %"PRIdCGSIZE" points, expected 2",
                    name, npts);
              return;
          }
          /* [idim,2]: the two bounds are idim apart, so the upper bound is at
           * [z->idim], which is [1] on the unstructured zones the high-order
           * paths below run on. */
          cl_range[0] = ptsetlist[0];
          cl_range[1] = ptsetlist[z->idim];
      }
    }

    /* CPEX 0045 Validation: CellCenter with InterpolationDegrees MUST have PointSet */
    if (location == CGNS_ENUMV(CellCenter) && has_interp_order)
    {
        int has_order;
        int temp_os, temp_ot;
        int ierr_order = cg_sol_interpolation_degree_read(cgnsfn, cgnsbase, cgnszone, ns, &temp_os, &temp_ot);
        has_order = (ierr_order == CG_OK);

        if (has_order && !has_ptset)
        {
            /* Cited without a section number: the draft section this was written
             * against is not guaranteed to match the merged spec's numbering. */
            error("CPEX-0045: Variable degree solutions (GridLocation=CellCenter "
                  "with SpatialDegree=%d or TemporalDegree=%d) require PointRange or "
                  "PointList to specify which elements use this degree.",
                  temp_os, temp_ot);
        }
        else if (has_order)
        {
            printf ("    Variable degree solution (p-adaptation):\n");
            printf ("        PointSet Type: %s\n", cg_PointSetTypeName(ptsettype));
            printf ("        Point Count  : %ld\n", (long)npts);
        }
    }

    /* Resolve the zone's Family_t: the high-order field length is defined by
     * the SolutionInterpolation_t it carries.  ho_zone_family() moves the goto
     * position, so re-establish it afterwards. */
    hofam = ho_zone_family ();
    go_absolute ("Zone_t", cgnszone, "FlowSolution_t", ns, NULL);

    /* Resolve a SolutionInterpolation_t for every cell type the block covers
     * (CPEX-0045 v4: one per (basic type, p, q) triplet).  When any cannot be
     * resolved, the cause is reported and field-length validation is disabled
     * rather than a default count assumed.  A UserDefined basis resolves, but
     * the standard gives it no N_DOFs, so its lengths cannot be checked
     * either. */
    memset (&hb, 0, sizeof(hb));
    if (has_interp_order) {
        /* An out-of-range PointList entry is reported once, here; the block's
         * length is then undefined, so it is not compared either. */
        if (ho_block_types (z, ptsettype, has_ptset ? ptsetlist : NULL, npts,
                            cl_range, hb.present))
            ho_len_check = 0;
        ho_resolve_basis (os, ot, &hb);
        go_absolute ("Zone_t", cgnszone, "FlowSolution_t", ns, NULL);
        ho_report_basis (&hb, os, ot);
        if (hb.cause != HO_RES_OK && hb.cause != HO_RES_NOCELLS)
            ho_len_check = 0;
        else if (hb.any_userdef) {
            warning(2, "solution \"%s\": a covered element type resolves to a "
                       "UserDefined InterpolationType, whose degree-of-freedom "
                       "count CPEX-0045 does not define; field-length validation "
                       "was not performed.", FlowSolution[ns-1]);
            ho_len_check = 0;
        }
    }

    /* get solution data size */
    if (!ho_len_check)
      datasize = 0;     /* 0 disables the field-length comparison below */
    else if (location == CGNS_ENUMV(InterpolationPoints) ||
        (location == CGNS_ENUMV(CellCenter) && has_interp_order))
    {
      /* CellCenter+InterpolationDegrees is the legacy back-compat path;
       * size it like InterpolationPoints so cgnscheck does not flag a
       * spurious size mismatch on the field arrays. */
      if ( ptsetlist != NULL && ptsettype == CGNS_ENUMV(PointRange) )
        datasize = get_ho_data_size_range(z,hofam,os,ot,cl_range);
      else if ( ptsetlist != NULL && ptsettype == CGNS_ENUMV(PointList) )
        datasize = get_ho_data_size_list(z,hofam,os,ot,ptsetlist,npts);
      else
        datasize = get_ho_data_size(z,hofam,os,ot);
      /* The size helpers walk into Family_t/SolutionInterpolation_t to read the
       * stored DOF count, so the goto position must be re-established before
       * the field arrays of this FlowSolution_t are enumerated below. */
      go_absolute ("Zone_t", cgnszone, "FlowSolution_t", ns, NULL);
      if (datasize < 0) {
        free(ptsetlist);
        error("could not compute high-order data size for solution \"%s\"", name);
        return;
      }
    }
    else
      datasize = get_data_size (z, location, rind);

    free(ptsetlist);
    
    /* read solution data as arrays to get size */

    if (cg_nfields (cgnsfn, cgnsbase, cgnszone, ns, &nf))
        error_exit("cg_nfields");
    if (nf == 0)
        warning (2, "no solution data arrays defined");

    if (cg_narrays (&narr))
        error_exit("cg_narrays");
    for (n = 1; n <= narr; n++) {
        if (cg_array_info (n, name, &datatype, &ndim, dims))
            error_exit("cg_array_info");
        /* CPEX-0045 v4: interpolation metadata belongs in the
         * InterpolationMetadata container, not among the solution fields.
         * A CharacteristicLength here is the superseded v3 layout, which
         * puts a non-conforming array in the field list.  Scoped, as in the
         * library, to a solution carrying InterpolationDegrees: on any other
         * FlowSolution_t it is an ordinary user field.  cg_open() already
         * rejects the high-order case, so this is reached only when the
         * library's check is bypassed. */
        if (has_interp_order && strcmp (name, "CharacteristicLength") == 0) {
            error("CharacteristicLength must be a child of the "
                  "InterpolationMetadata UserDefinedData_t node, not of "
                  "FlowSolution_t (CPEX-0045 v4 sec:cartesian-modal). This "
                  "is the superseded v3 layout.");
            continue;
        }
        printf ("    checking solution field \"%s\"\n", name);
        fflush (stdout);
        for (size = 1, id = 0; id < ndim; id++)
            size *= dims[id];
        if (ndim != z->idim || size < 1 ||
            (datasize && size != datasize))
            error ("bad dimension values. required %"PRIdCGSIZE", %"PRIdCGSIZE" given",datasize,size);
        check_quantity (n, name, dataclass, punits, 1, 6);
    }

    /* CPEX-0045 v4 §3.3.1: CharacteristicLength shape check.
     * If a "CharacteristicLength" DataArray_t is present in the
     * InterpolationMetadata container, it must be R8, rank 1 or 2, and cover
     * the number of elements in the block. We also cross-check against the
     * zone's Family_t SolutionInterpolation_t entries: if the matching
     * entry (found via cg_solution_interpolation_find, which implements the
     * bidirectional-with-fallback lookup of §sec:solution-interpolation) has
     * InterpolationType = CartesianMonomialsPascal, CharacteristicLength is
     * mandatory, and it must be absent otherwise.  The lookup is made per
     * covered cell type (hb, resolved above), so zones with boundary
     * sections, MIXED sections or several cell types are checked as well. */
    {
        cgsize_t cl_len = 0;
        int cl_nscale = 0;
        int cl_ierr = cg_sol_characteristic_length_read(cgnsfn, cgnsbase,
                                                        cgnszone, ns,
                                                        &cl_nscale, &cl_len,
                                                        NULL);
        if (cl_ierr == CG_OK) {
            printf ("    CharacteristicLength present: %s, length=%ld\n",
                    cl_nscale == 1 ? "isotropic" : "per-axis", (long)cl_len);
            /* Rank-2 (per-axis) must carry exactly PhysDim factors per
             * element; rank-1 is the isotropic encoding. */
            if (cl_nscale != 1 && cl_nscale != PhyDim) {
                error("CharacteristicLength has %d scale factors per element; "
                      "expected 1 (isotropic) or %d (per-axis, PhysDim).",
                      cl_nscale, PhyDim);
            }
            /* If the block has an explicit point set, length must match
             * the number of elements listed; otherwise it must match the
             * total cell count of the zone. */
            cgsize_t expected = 0;
            if (npts > 0 && ptsettype == CGNS_ENUMV(PointRange)) {
                /* A PointRange lists two bounds; the element count is the
                 * closed interval between them.  cl_range was captured before
                 * the point-set list was released. */
                expected = (cl_range[1] >= cl_range[0])
                         ? cl_range[1] - cl_range[0] + 1 : 0;
            } else if (npts > 0 && ptsettype == CGNS_ENUMV(PointList)) {
                expected = npts;
            } else {
                /* Whole-zone block: the zone's cells.  Boundary sections, and
                 * boundary faces inside a MIXED section, are not part of the
                 * location domain and are not counted. */
                cgsize_t n = ho_zone_ncells (z);
                expected = (n < 0) ? 0 : n;
            }
            /* All factors must be strictly positive.  This needs the values,
             * so the shape-only query above is repeated with a buffer -- a
             * validator that never looks at the data cannot enforce the rule. */
            if (cl_len > 0 && cl_nscale > 0) {
                cgsize_t ntot = cl_len * (cgsize_t)cl_nscale;
                double *cl_vals = (double *) malloc ((size_t)ntot * sizeof(double));
                if (cl_vals == NULL) {
                    warning (1, "could not allocate %ld doubles to check "
                                "CharacteristicLength positivity", (long)ntot);
                } else if (cg_sol_characteristic_length_read (cgnsfn, cgnsbase,
                               cgnszone, ns, &cl_nscale, &cl_len,
                               cl_vals) != CG_OK) {
                    error("CharacteristicLength could not be read: %s", cg_get_error());
                    free (cl_vals);
                    cl_vals = NULL;
                } else {
                    cgsize_t k;
                    for (k = 0; k < ntot; k++) {
                        /* !(x > 0) also catches NaN */
                        if (!(cl_vals[k] > 0.0)) {
                            error("CharacteristicLength factor %ld is %g; all factors "
                                  "must be strictly positive.", (long)k, cl_vals[k]);
                            break;
                        }
                    }
                    free (cl_vals);
                }
            }
            if (expected > 0 && cl_len != expected) {
                error("CharacteristicLength covers %ld elements, which does not "
                      "match the number of elements covered by this "
                      "FlowSolution_t (%ld).",
                      (long)cl_len, (long)expected);
            }
        } else if (cl_ierr != CG_NODE_NOT_FOUND) {
            error("CharacteristicLength validation failed: %s",
                  cg_get_error());
        }

        /* Required when a covered element's SolutionInterpolation_t is
         * CartesianMonomialsPascal, and absent otherwise.  Evaluated only when
         * every covered cell type resolved; an unresolved basis was already
         * reported, with its cause, above. */
        if (has_interp_order && hb.cause == HO_RES_OK) {
            if (hb.any_cmp && cl_ierr == CG_NODE_NOT_FOUND) {
                if (strict_cpex45)
                    error("CPEX-0045 v4 sec:cartesian-modal: the "
                          "InterpolationMetadata/CharacteristicLength node "
                          "is mandatory when the associated SolutionInterpolation_t "
                          "uses CartesianMonomialsPascal, but is absent from this "
                          "FlowSolution_t.");
                else
                    warning(2, "InterpolationMetadata/CharacteristicLength is "
                               "normally required for CartesianMonomialsPascal "
                               "interpolation but is absent from this "
                               "FlowSolution_t.");
            }
            else if (!hb.any_cmp && cl_ierr == CG_OK) {
                if (strict_cpex45)
                    error("CPEX-0045 v4: InterpolationMetadata/CharacteristicLength "
                          "is present, but no element this FlowSolution_t covers "
                          "uses CartesianMonomialsPascal; the array must be "
                          "absent otherwise.");
                else
                    warning(1, "InterpolationMetadata/CharacteristicLength is "
                               "present, but no element this FlowSolution_t covers "
                               "uses CartesianMonomialsPascal; CPEX-0045 v4 "
                               "requires it to be absent otherwise.");
            }
        }
        else if (!has_interp_order && cl_ierr == CG_OK) {
            /* Not a high-order solution at all: there is no
             * SolutionInterpolation_t, so certainly no Cartesian one. */
            if (strict_cpex45)
                error("CPEX-0045 v4: InterpolationMetadata/CharacteristicLength "
                      "is present on a FlowSolution_t with no InterpolationDegrees; "
                      "it belongs only to a CartesianMonomialsPascal solution.");
            else
                warning(1, "InterpolationMetadata/CharacteristicLength is present "
                           "on a FlowSolution_t with no InterpolationDegrees; it "
                           "belongs only to a CartesianMonomialsPascal solution.");
        }
    }

    if (has_interp_order) {
        check_time_slab (ns, ot);
        go_absolute ("Zone_t", cgnszone, "FlowSolution_t", ns, NULL);
    }

    /* user data */

    check_user_data (dataclass, punits, 4);

}

/*-----------------------------------------------------------------------*/

static cgsize_t subreg_size(int dim, int isBC, char *subname)
{
    char name[33], *p;
    char_66 dname;
    int n, nbc, ni, nc, nzc, nn, ns, nsets, trans[3];
    cgsize_t npnts, dnpnts, nsize, range[6], drange[6];
    CGNS_ENUMT(BCType_t) bctype;
    CGNS_ENUMT(PointSetType_t) ptype, dptype;
    CGNS_ENUMT(DataType_t) dtype;
    CGNS_ENUMT(GridLocation_t) location;
    CGNS_ENUMT(GridConnectivityType_t) gctype;
    CGNS_ENUMT(ZoneType_t) dztype;

    if (isBC) {
        if (cg_nbocos(cgnsfn, cgnsbase, cgnszone, &nbc))
            error_exit("cg_nbocos");
        for (n = 1; n <= nbc; n++) {
            if (cg_boco_info(cgnsfn, cgnsbase, cgnszone, n, name,
                &bctype, &ptype, &npnts, trans, &nsize, &dtype, &nc))
                error_exit("cg_boco_info");
            if (0 == strcmp(name, subname)) {
                if (ptype == CGNS_ENUMV(PointRange) && npnts == 2) {
                    if (cg_boco_read(cgnsfn, cgnsbase, cgnszone,
                            n, range, NULL))
                        error_exit("cg_boco_read");
                    npnts = 1;
                    for (ni = 0; ni < dim; ni++)
                        npnts *= (range[ni+dim] - range[ni] + 1);
                }
                else if (ptype != CGNS_ENUMV(PointList)) {
                    error("BC for subregion not PointList/Range");
                    return 0;
                }
                if (npnts == 0) warning(1, "subregion size is 0");
                return npnts;
            }
        }
        error("BCRegionName not found");
        return 0;
    }

    /* check for ZoneConnectivity */

    if (cg_nzconns(cgnsfn, cgnsbase, cgnszone, &nzc))
        error_exit("cg_nzconns");
    if (nzc < 1) {
        error("GridConnectivetyRegionName not found");
        return 0;
    }

    if ((p = strchr(subname, '/')) == NULL) {
        p = subname;
        nzc = 1;
    }
    else {
        *p = 0;
        for (n = 1; n <= nzc; n++) {
            if (cg_zconn_read(cgnsfn, cgnsbase, cgnszone, n, name))
                error_exit("cg_zconn_read");
            if (0 == strcmp(subname, name)) break;
        }
        if (n > nzc) {
            error("ZoneConnectivity not found");
            return 0;
        }
        nzc = n;
        *p++ = '/';
    }

    if (cg_zconn_set(cgnsfn, cgnsbase, cgnszone, nzc))
        error_exit("cg_zconn_set");

    /* check 1to1 connections */

    if (cg_n1to1(cgnsfn, cgnsbase, cgnszone, &nc))
        error_exit("cg_n1to1");
    for (n = 1; n <= nc; n++) {
        if (cg_1to1_read(cgnsfn, cgnsbase, cgnszone, n, name,
                dname, range, drange, trans))
            error_exit("cg_1to1_read");
        if (0 == strcmp(p, name)) {
            npnts = 1;
            for (ni = 0; ni < dim; ni++)
                npnts *= (range[ni+dim] - range[ni] + 1);
            return npnts;
        }
    }

    /* check general connections */

    if (cg_nconns(cgnsfn, cgnsbase, cgnszone, &nc))
        error_exit("cg_nconns");
    for (n = 1; n <= nc; n++) {
        if (cg_conn_info(cgnsfn, cgnsbase, cgnszone, n, name,
                &location, &gctype, &ptype, &npnts, dname,
                &dztype, &dptype, &dtype, &dnpnts))
            error_exit("cg_conn_info");
        if (0 == strcmp(p, name)) {
            if (ptype == CGNS_ENUMV(PointRange) && npnts == 2) {
                if (cg_conn_read_short(cgnsfn, cgnsbase, cgnszone, n, range))
                    error_exit("cg_conn_read_short");
                npnts = 1;
                for (ni = 0; ni < dim; ni++)
                    npnts *= (range[ni+dim] - range[ni] + 1);
            }
            else if (ptype != CGNS_ENUMV(PointList)) {
                error("connection for subregion not PointList/Range");
                return 0;
            }
            if (npnts == 0) warning(1, "subregion size is 0");
            return npnts;
        }
    }

    /* check holes */

    if (cg_nholes(cgnsfn, cgnsbase, cgnszone, &nc))
        error_exit("cg_nholes");
    for (n = 1; n <= nc; n++) {
        if (cg_hole_info(cgnsfn, cgnsbase, cgnszone, n, name,
                &location, &ptype, &nsets, &npnts))
            error_exit("cg_hole_info");
        if (0 == strcmp(p, name)) {
            if (ptype == CGNS_ENUMV(PointRange) && npnts == 2) {
                cgsize_t *pnts;
                pnts = (cgsize_t *)malloc(2 * (cgsize_t)nsets * (cgsize_t)dim * sizeof(cgsize_t));
                if (pnts == NULL)
                    fatal_error("subreg_size:malloc failed for hole data\n");
                if (cg_hole_read(cgnsfn, cgnsbase, cgnszone, n, pnts))
                    error_exit("cg_hole_read");
                npnts = 1;
                nn = 0;
                for (ns = 0; ns < nsets; ns++) {
                    for (ni = 0; ni < dim; ni++) {
                        npnts *= (range[nn+dim] - range[nn] + 1);
                        nn++;
                    }
                    nn += dim;
                }
                free(pnts);
            }
            else if (ptype != CGNS_ENUMV(PointList)) {
                error("hole for subregion not PointList/Range");
                return 0;
            }
            if (npnts == 0) warning(1, "subregion size is 0");
            return npnts;
        }
    }

    error("GridConnectivetyRegionName not found");
    return 0;
}

/*-----------------------------------------------------------------------*/

static void check_subreg (int ns)
{
    char name[33], *sname;
    int dimension, bclen, gclen, ierr;
    int n, nd, rind[6];
    int *punits, units[9], dataclass;
    CGNS_ENUMT(GridLocation_t) location;
    CGNS_ENUMT(PointSetType_t) ptype;
    cgsize_t npnts, datasize;
    ZONE *z = &Zones[cgnszone-1];

    if (cg_subreg_info (cgnsfn, cgnsbase, cgnszone, ns, name,
        &dimension, &location, &ptype, &npnts, &bclen, &gclen))
        error_exit("cg_subreg_info");
    strcpy (ZoneSubReg[ns-1], name);
    printf ("  checking subregion \"%s\"\n", name);

    if (verbose)
        printf ("    Dimension=%d\n", dimension);
    if (dimension < 1 || dimension > CellDim)
        error("subregion dimension invalid");

    if (verbose)
        printf ("    Grid Location=%s\n", cg_GridLocationName(location));
    if (dimension == 1) {
        if (CellDim == 1) {
            if (location != CGNS_ENUMV(Vertex) &&
                location != CGNS_ENUMV(CellCenter))
                error ("grid location nust be Vertex or CellCenter");
        }
        else {
            if (location != CGNS_ENUMV(Vertex) &&
                location != CGNS_ENUMV(EdgeCenter))
                error ("grid location nust be Vertex or EdgeCenter");
        }
    }
    else if (dimension == 2) {
        if (CellDim == 2) {
            if (location != CGNS_ENUMV(Vertex) &&
                location != CGNS_ENUMV(EdgeCenter) &&
                location != CGNS_ENUMV(CellCenter))
                error ("grid location nust be Vertex, EdgeCenter or CellCenter");
        }
        else {
            if (location != CGNS_ENUMV(Vertex) &&
                location != CGNS_ENUMV(EdgeCenter) &&
                location != CGNS_ENUMV(CellCenter) &&
                location != CGNS_ENUMV(FaceCenter) &&
                location != CGNS_ENUMV(IFaceCenter) &&
                location != CGNS_ENUMV(JFaceCenter) &&
                location != CGNS_ENUMV(KFaceCenter))
                error ("grid location nust be Vertex, EdgeCenter, CellCenter"
                       " or [IJK]FaceCenter");
        }
    }

    datasize = 0;
    if (ptype == CGNS_ENUMV(PointSetTypeNull)) {
        if (bclen) {
            if (gclen)
                error ("both BCRegionName and GridConnectivityName specified");
            else {
                sname = (char *)malloc(bclen + 1);
                if (sname == NULL)
                    fatal_error("malloc failed for BCRegionName\n");
                if (cg_subreg_bcname_read(cgnsfn, cgnsbase, cgnszone, ns, sname))
                    error_exit("cg_subreg_bcname_read");
                if (verbose)
                    printf ("    BC Region Name=%s\n", sname);
                datasize = subreg_size(z->idim, 1, sname);
                free(sname);
            }
        }
        else if (gclen) {
            sname = (char *)malloc(gclen + 1);
            if (sname == NULL)
                fatal_error("malloc failed for GridConnectivityName\n");
            if (cg_subreg_gcname_read(cgnsfn, cgnsbase, cgnszone, ns, sname))
                error_exit("cg_subreg_gcname_read");
            if (verbose)
                printf ("    Grid Connectivity Name=%s\n", sname);
            datasize = subreg_size(z->idim, 0, sname);
            free(sname);
        }
        else {
            error ("one of PointList, PointRange, BCRegionName or "
                   "GridConnectivityName not specified");
        }
    }
    else if (ptype == CGNS_ENUMV(PointRange) ||
             ptype == CGNS_ENUMV(PointList)) {
        if (verbose) {
            printf ("    Point Set Type=%s\n", cg_PointSetTypeName(ptype));
            printf ("    Number Points=%" PRIdCGSIZE "\n", npnts);
        }
        if (bclen || gclen)
            error("both PointSetType and BCRegionName or GridConnectivityName specified");
        ierr = 0;
        if (ptype == CGNS_ENUMV(PointRange)) {
            if (npnts != 2) {
                ierr++;
                error ("npts not equal to 2 for PointRange");
            }
        }
        else {
            if (npnts < 1) {
                ierr++;
                error ("npts is less than 1 for PointList");
            }
        }
        if (!ierr) {
            cgsize_t *pnts = (cgsize_t *)malloc(((size_t)(npnts * z->idim)) * sizeof(cgsize_t));
            if (pnts == NULL)
                fatal_error("check_subreg:malloc failed for points\n");
            if (cg_subreg_ptset_read(cgnsfn, cgnsbase, cgnszone, ns, pnts))
                error_exit("cg_subreg_ptset_read");
            if (verbose && ptype == CGNS_ENUMV(PointRange)) {
                printf ("    Range=[%" PRIdCGSIZE ":%" PRIdCGSIZE, pnts[0], pnts[z->idim]);
                for (n = 1; n < z->idim; n++)
                    printf (",%" PRIdCGSIZE ":%" PRIdCGSIZE, pnts[n], pnts[n+z->idim]);
                puts ("]");
            }
            datasize = check_interface (z, ptype, location, npnts, pnts, 0);
            free(pnts);
        }
    }
    else {
        error ("point set type not PointList or PointRange");
    }

    go_absolute ("Zone_t", cgnszone, "ZoneSubRegion_t", ns, NULL);

    /* rind */

    ierr = read_rind (rind);
    if (ierr) {
        if (ierr != CG_NODE_NOT_FOUND) error_exit("cg_rind_read");
        for (n = 0; n < 6; n++)
            rind[n] = 0;
    }
    else {
        if (verbose) {
            printf ("    Rind=[%d", rind[0]);
            for (n = 1; n < 2 * z->idim; n++)
                printf (",%d", rind[n]);
            puts ("]");
        }
        if (z->type == CGNS_ENUMV(Unstructured) && FileVersion < 2400)
            error ("rind not valid for unstructured zones");
    }

    /* family */

    ierr = cg_famname_read (name);
    if (ierr && ierr != CG_NODE_NOT_FOUND) error_exit("cg_famname_read");
    if (ierr == CG_OK) {
        if (verbose) printf ("    Family=\"%s\"\n", name);
        for (n = 0; n < NumFamily; n++) {
            if (0 == strcmp (name, Family[n])) break;
        }
        if (n == NumFamily &&
            (FileVersion >= 1200 || strcmp(name, "ORPHAN")))
            warning (2, "family name \"%s\" not found", name);
    }

    /* descriptors */

    if (verbose > 1) {
        char *desc;
        if (cg_ndescriptors (&nd)) error_exit("cg_ndescriptors");
        for (n = 1; n <= nd; n++) {
            if (cg_descriptor_read (n, name, &desc))
                error_exit("cg_descriptor_read");
            if (desc != NULL) {
                printf ("    Descriptor %s:\n%s\n", name, desc);
                cg_free (desc);
            }
        }
    }

    /* dataclass and dimensional units */

    dataclass = read_dataclass ();
    punits = read_units (units);
    if (verbose) {
        if (dataclass >= 0) print_dataclass (dataclass, 4);
        if (punits) print_units (punits, 4);
    }
    if (dataclass < 0) dataclass = z->dataclass;
    if (punits == NULL) punits = z->punits;

    check_user_data (dataclass, punits, 4);

    /* check data arrays */

    if (datasize) {
        if (verbose) printf("    Data Size=%" PRIdCGSIZE "\n", datasize);
        if (cg_narrays (&nd)) error_exit("cg_narrays");
        if (nd) check_arrays (dataclass, punits, 0, datasize, 4);
    }
}

/*-----------------------------------------------------------------------*/

static void check_zone_iter (void)
{
    char *p, *desc, name[33], buff[33];
    int ierr, n, na, nd, nn, ndim;
    cgsize_t dims[12], size;
    int dataclass, *punits, units[9];
    CGNS_ENUMT(DataType_t) datatype;
    ZONE *z = &Zones[cgnszone-1];

    go_absolute ("Zone_t", cgnszone, "ZoneIterativeData_t", 1, NULL);

    if (verbose > 1) {
        if (cg_ndescriptors (&nd)) error_exit("cg_ndescriptors");
        for (n = 1; n <= nd; n++) {
            if (cg_descriptor_read (n, name, &desc))
                error_exit("cg_descriptor_read");
            if (desc != NULL) {
                printf ("    Descriptor %s:\n%s\n", name, desc);
                cg_free (desc);
            }
        }
    }

    dataclass = read_dataclass ();
    punits = read_units (units);
    if (verbose) {
        if (dataclass >= 0) print_dataclass (dataclass, 4);
        if (punits) print_units (punits, 4);
    }
    if (dataclass < 0) dataclass = z->dataclass;
    if (!punits) punits = z->punits;

    if (cg_narrays (&na)) error_exit("cg_narrays");
    for (n = 1; n <= na; n++) {
        if (cg_array_info (n, name, &datatype, &ndim, dims))
            error_exit("cg_array_info");
        printf ("    checking zone iterative data \"%s\"\n", name);
        fflush (stdout);
        for (size = 1, nd = 0; nd < ndim; nd++)
            size *= dims[nd];
        if (0 == strcmp (name, "ArbitraryGridMotionPointers") ||
            0 == strcmp (name, "FlowSolutionPointers") ||
            0 == strcmp (name, "GridCoordinatesPointers") ||
            0 == strcmp (name, "RigidGridMotionPointers") ||
            0 == strcmp (name, "ZoneGridConnectivityPointers") ||
            0 == strcmp (name, "ZoneSubRegionPointers")) {
            if (ndim != 2 || dims[0] != 32 || size < 1 ||
               (NumSteps && dims[1] != NumSteps))
                error ("invalid dimension values");
            else {
                desc = (char *) malloc ((size_t)size);
                if (desc == NULL)
                    fatal_error("malloc failed for zone iter data\n");
                if (cg_array_read (n, desc)) error_exit("cg_array_read");
                ierr = 0;
                if (0 == strcmp (name, "ArbitraryGridMotionPointers")) {
                    for (nd = 0; nd < dims[1]; nd++) {
                        strncpy (buff, &desc[nd<<5], 32);
                        buff[32] = 0;
                        p = buff + strlen(buff);
                        while (--p >= buff && isspace(*p))
                            ;
                        *++p = 0;
                        for (nn = 0; nn < NumArbitraryGrid; nn++) {
                            if (0 == strcmp (buff, ArbitraryGrid[nn])) break;
                        }
                        if ((nn == NumArbitraryGrid) && (0 != strcmp (buff, "Null"))) ierr++;
                    }
                }
                else if (0 == strcmp (name, "FlowSolutionPointers")) {
                    for (nd = 0; nd < dims[1]; nd++) {
                        strncpy (buff, &desc[nd<<5], 32);
                        buff[32] = 0;
                        p = buff + strlen(buff);
                        while (--p >= buff && isspace(*p))
                            ;
                        *++p = 0;
                        for (nn = 0; nn < NumFlowSolution; nn++) {
                            if (0 == strcmp (buff, FlowSolution[nn])) break;
                        }
                        if ((nn == NumFlowSolution) && (0 != strcmp (buff, "Null"))) ierr++;
                    }
                }
                else if (0 == strcmp (name, "GridCoordinatesPointers")) {
                    for (nd = 0; nd < dims[1]; nd++) {
                        strncpy (buff, &desc[nd<<5], 32);
                        buff[32] = 0;
                        p = buff + strlen(buff);
                        while (--p >= buff && isspace(*p))
                            ;
                        *++p = 0;
                        for (nn = 0; nn < NumGridCoordinate; nn++) {
                            if (0 == strcmp (buff, GridCoordinate[nn])) break;
                        }
                        if ((nn == NumGridCoordinate) && (0 != strcmp (buff, "Null"))) ierr++;
                    }
                }
                else if (0 == strcmp (name, "RigidGridMotionPointers")) {
                    for (nd = 0; nd < dims[1]; nd++) {
                        strncpy (buff, &desc[nd<<5], 32);
                        buff[32] = 0;
                        p = buff + strlen(buff);
                        while (--p >= buff && isspace(*p))
                            ;
                        *++p = 0;
                        for (nn = 0; nn < NumRigidGrid; nn++) {
                            if (0 == strcmp (buff, RigidGrid[nn])) break;
                        }
                        if ((nn == NumRigidGrid) && (0 != strcmp (buff, "Null"))) ierr++;
                    }
                }
                else if (0 == strcmp (name, "ZoneGridConnectivityPointers")) {
                    for (nd = 0; nd < dims[1]; nd++) {
                        strncpy (buff, &desc[nd<<5], 32);
                        buff[32] = 0;
                        p = buff + strlen(buff);
                        while (--p >= buff && isspace(*p))
                            ;
                        *++p = 0;
                        for (nn = 0; nn < NumZoneConn; nn++) {
                            if (0 == strcmp (buff, ZoneConn[nn])) break;
                        }
                        if ((nn == NumZoneConn) && (0 != strcmp (buff, "Null"))) ierr++;
                    }
                }
                else {
                    for (nd = 0; nd < dims[1]; nd++) {
                        strncpy (buff, &desc[nd<<5], 32);
                        buff[32] = 0;
                        p = buff + strlen(buff);
                        while (--p >= buff && isspace(*p))
                            ;
                        *++p = 0;
                        for (nn = 0; nn < NumZoneSubReg; nn++) {
                            if (0 == strcmp (buff, ZoneSubReg[nn])) break;
                        }
                        if ((nn == NumZoneSubReg) && (0 != strcmp (buff, "Null"))) ierr++;
                    }
                }
                free (desc);
                if (ierr)
                    error ("%d %s are invalid", ierr, name);
            }
        }
        else {
            if (ndim < 1 || size < 1)
                error ("invalid dimension values");
            check_quantity (n, name, dataclass, punits, 0, 6);
        }
    }

    check_user_data (dataclass, punits, 4);
}

/*-----------------------------------------------------------------------*/

static void check_zone (void)
{
    char name[33], *desc;
    int n, nd, niter, ierr, eqset[7];
    float point[3], vector[3];
    ZONE *z = &Zones[cgnszone-1];
    static char indexname[] = "IJK";

    printf ("\nchecking zone \"%s\"\n", z->name);
    fflush (stdout);

    if (z->type == CGNS_ENUMV(Structured)) {
        for (n = 0; n < CellDim; n++) {
            if (z->dims[0][n] < 2) {
                error ("number of points in %c-direction < 2", indexname[n]);
                z->idim = 0;
            }
            if (z->dims[1][n] != z->dims[0][n] - 1) {
                error ("number of cells in %c-direction is %" PRIdCGSIZE " instead of %" PRIdCGSIZE,
                    indexname[n], z->dims[1][n], z->dims[0][n] - 1);
                z->dims[1][n] = z->dims[0][n] - 1;
            }
            if (z->dims[2][n] != 0)
                warning (1, "VertexSizeBoundary in %c-direction should be 0"
                    " for structured grid", indexname[n]);
        }
    }
    else if (z->type == CGNS_ENUMV(Unstructured)) {
        if (z->dims[0][0] < CellDim + 1) {
            error ("number of vertices < CellDim + 1");
            z->idim = 0;
        }
        if (z->dims[1][0] < 1) {
            warning (1, "number of cells < 1");
            z->idim = 0;
        }
        if (z->dims[2][0] > z->dims[0][0])
            error ("VertexBoundarySize > total number of vertices");
    }
    else
        error ("zone type is not Structured or Unstructured");
    if (z->idim == 0) return;

    /*----- descriptors -----*/

    go_absolute ("Zone_t", cgnszone, NULL);
    if (verbose > 1) {
        if (cg_ndescriptors (&nd)) error_exit("cg_ndescriptors");
        for (n = 1; n <= nd; n++) {
            if (cg_descriptor_read (n, name, &desc))
                error_exit("cg_descriptor_read");
            if (desc != NULL) {
                printf ("  Descriptor %s:\n%s\n", name, desc);
                cg_free (desc);
            }
        }
    }

    /*----- DataClass and DimensionalUnits -----*/

    z->dataclass = read_dataclass ();
    z->punits = read_units (z->units);
    if (verbose) {
        printf ("  Zone Type=%s\n", cg_ZoneTypeName(z->type));
        printf ("  Vertex Size=[%" PRIdCGSIZE, z->dims[0][0]);
        for (n = 1; n < z->idim; n++)
            printf (",%" PRIdCGSIZE, z->dims[0][n]);
        puts ("]");
        printf ("  Cell Size=[%" PRIdCGSIZE, z->dims[1][0]);
        for (n = 1; n < z->idim; n++)
            printf (",%" PRIdCGSIZE, z->dims[1][n]);
        puts ("]");
        if (z->dataclass >= 0) print_dataclass (z->dataclass, 2);
        if (z->punits) print_units (z->punits, 2);
    }
    if (z->dataclass < 0) z->dataclass = BaseClass;
    if (!z->punits) z->punits = pBaseUnits;

    /*----- FamilyName -----*/

    ierr = cg_famname_read (name);
    if (ierr && ierr != CG_NODE_NOT_FOUND) error_exit("cg_famname_read");
    if (ierr == CG_OK) {
        if (verbose) printf ("  Family=%s\n", name);
        for (n = 0; n < NumFamily; n++) {
            if (0 == strcmp (name, Family[n])) break;
        }
        if (n >= NumFamily &&
            (FileVersion >= 1200 || strcmp(name, "ORPHAN")))
            warning (2, "zone family name \"%s\" not found", name);
    }
    else if (ierr == CG_NODE_NOT_FOUND) {
        warning(2, "No family name declared for zone \"%s\"."
            "It is a recommended practice to associate one.", z->name);
    }

    /*----- ReferenceState -----*/

    ierr = cg_state_read (&desc);
    if (ierr && ierr != CG_NODE_NOT_FOUND) error_exit("cg_state_read");
    if (ierr == CG_OK) {
        puts ("  checking reference state");
        if (desc != NULL) {
            if (verbose > 1)
                printf ("    Descriptor:%s\n", desc);
            cg_free (desc);
        }
        fflush (stdout);
        go_relative ("ReferenceState_t", 1, NULL);
        check_arrays (BaseClass, pBaseUnits, 1, 0, 4);
    }

    /*----- FlowEquationSet -----*/

    go_absolute ("Zone_t", cgnszone, NULL);
    ierr = cg_equationset_read (&eqset[0], &eqset[1], &eqset[2],
        &eqset[3], &eqset[4], &eqset[5], &eqset[6]);
    if (ierr && ierr != CG_NODE_NOT_FOUND)
        error_exit("cg_equationset_read");
    if (ierr == CG_OK) {
        puts ("  checking equation set");
        fflush (stdout);
        check_equation_set (eqset, z->dataclass, z->punits, 4);
    }

    /*----- Coordinates -----*/

    if (cg_ngrids (cgnsfn, cgnsbase, cgnszone,
        &NumGridCoordinate)) error_exit("cg_ngrids");
    if (!NumGridCoordinate)
        error ("no grid coordinates defined");
    else {
        create_names (NumGridCoordinate, &MaxGridCoordinate, &GridCoordinate);
        for (n = 1; n <= NumGridCoordinate; n++)
            check_coordinates (n);
    }

    /*----- Elements -----*/

    if (z->nsets) check_elements ();

    /*----- ZoneBC -----*/

    check_zoneBC ();

    /*----- ZoneGridConnectivity -----*/

    if (cg_nzconns(cgnsfn, cgnsbase, cgnszone, &NumZoneConn))
        error_exit("cg_nzconns");
    create_names (NumZoneConn, &MaxZoneConn, &ZoneConn);
    for (n = 1; n <= NumZoneConn; n++)
        check_connectivity (n);

    /*----- RotatingCoordinates -----*/

    go_absolute ("Zone_t", cgnszone, NULL);
    ierr = cg_rotating_read (vector, point);
    if (ierr && ierr != CG_NODE_NOT_FOUND) error_exit("cg_rotating_read");
    if (ierr == CG_OK) {
        puts ("  checking rotating coordinates");
        fflush (stdout);
        check_rotating (point, vector, z->dataclass, z->punits, 4);
    }

    /*----- ArbitraryGridMotion -----*/

    if (cg_n_arbitrary_motions (cgnsfn, cgnsbase, cgnszone,
        &NumArbitraryGrid)) error_exit("cg_n_arbitrary_motions");
    create_names (NumArbitraryGrid, &MaxArbitraryGrid, &ArbitraryGrid);
    for (n = 1; n <= NumArbitraryGrid; n++)
        check_arbitrary_motion (n);

    /*----- RigidGridMotion -----*/

    if (cg_n_rigid_motions (cgnsfn, cgnsbase, cgnszone, &NumRigidGrid))
        error_exit("cg_n_rigid_motions");
    create_names (NumRigidGrid, &MaxRigidGrid, &RigidGrid);
    for (n = 1; n <= NumRigidGrid; n++)
        check_rigid_motion (n);

    /*----- FlowSolution -----*/

    if (cg_nsols (cgnsfn, cgnsbase, cgnszone, &NumFlowSolution))
        error_exit("cg_nsols");
    create_names (NumFlowSolution, &MaxFlowSolution, &FlowSolution);
    for (n = 1; n <= NumFlowSolution; n++)
        check_solution (n);

    /*----- SubRegions -----*/

    if (cg_nsubregs (cgnsfn, cgnsbase, cgnszone, &NumZoneSubReg))
        error_exit("cg_nsubregs");
    create_names (NumZoneSubReg, &MaxZoneSubReg, &ZoneSubReg);
    for (n = 1; n <= NumZoneSubReg; n++)
        check_subreg (n);

    /*----- ConvergenceHistory -----*/

    go_absolute ("Zone_t", cgnszone, NULL);
    ierr = cg_convergence_read (&niter, &desc);
    if (ierr) {
        if (ierr != CG_NODE_NOT_FOUND) error_exit("cg_convergence_read");
        niter = 0;
    }
    else {
        puts ("  checking zone convergence history");
        fflush (stdout);
        go_relative ("ConvergenceHistory_t", 1, NULL);
        check_convergence (niter, desc, z->dataclass, z->punits, 4);
        if (desc != NULL) cg_free (desc);
    }

    /*----- ZoneIterativeData -----*/

    ierr = cg_ziter_read (cgnsfn, cgnsbase, cgnszone, name);
    /* prior to 2.3 returned ERROR instead of NODE_NOT_FOUND */
    if (ierr && ierr != CG_NODE_NOT_FOUND && LibraryVersion >= 2300)
        error_exit("cg_ziter_read");
    if (ierr == CG_OK) {
        printf ("  checking zone iterative data \"%s\"\n", name);
        fflush (stdout);
        if (BaseIter)
            error ("ZoneIterativeData requires BaseIterativeData");
        check_zone_iter ();
    }

    /*----- IntegralData -----*/

    go_absolute ("Zone_t", cgnszone, NULL);
    check_integral (z->dataclass, z->punits, 2);

    /*----- UserDefinedData -----*/

    go_absolute ("Zone_t", cgnszone, NULL);
    check_user_data (z->dataclass, z->punits, 2);

    /*----- DiscreteData -----*/

    if (cg_ndiscrete (cgnsfn, cgnsbase, cgnszone, &nd))
        error_exit("cg_ndiscrete");
    for (n = 1; n <= nd; n++)
        check_discrete (n);
}

/*-----------------------------------------------------------------------*/

static void check_axisymmetry (float *point, float *vector)
{
    char name[33];
    int n, na, ndim;
    cgsize_t dims[12];
    int dataclass, *punits, units[9];
    CGNS_ENUMT(DataType_t) datatype;

    if (verbose) {
        printf ("  Reference Point=[%g,%g]\n", point[0], point[1]);
        printf ("  Axis Vector=[%g,%g]\n", vector[0], vector[1]);
    }

    go_absolute ("Axisymmetry_t", 1, NULL);

    if (verbose > 1) {
        int nd;
        char *desc;
        if (cg_ndescriptors (&nd)) error_exit("cg_ndescriptors");
        for (n = 1; n <= nd; n++) {
            if (cg_descriptor_read (n, name, &desc))
                error_exit("cg_descriptor_read");
            if (desc != NULL) {
                printf ("  Descriptor %s:\n%s\n", name, desc);
                cg_free (desc);
            }
        }
    }

    dataclass = read_dataclass ();
    punits = read_units (units);
    if (verbose) {
        if (dataclass >= 0) print_dataclass (dataclass, 2);
        if (punits) print_units (punits, 2);
    }
    if (dataclass < 0) dataclass = BaseClass;
    if (!punits) punits = pBaseUnits;

    if (cg_narrays (&na)) error_exit("cg_narrays");
    for (n = 1; n <= na; n++) {
        if (cg_array_info (n, name, &datatype, &ndim, dims))
            error_exit("cg_array_info");
        printf ("  checking axisymmetry data \"%s\"\n", name);
        fflush (stdout);
        if (0 == strcmp (name, "AxisymmetryAxisVector") ||
            0 == strcmp (name, "AxisymmetryReferencePoint")) {
            if (ndim != 1 || dims[0] != 2)
                error ("bad dimension values");
            if (datatype != CGNS_ENUMV(RealSingle))
                error ("data type not real");
            check_quantity (n, name, dataclass, punits, 1, 4);
        }
        else if (0 == strcmp (name, "AxisymmetryAngle")) {
            if (ndim != 1 || dims[0] != 1)
                error ("bad dimension values");
            if (datatype != CGNS_ENUMV(RealSingle))
                error ("data type not real");
            check_quantity (n, name, dataclass, punits, 1, 4);
        }
        else if (0 == strcmp (name, "CoordinateNames")) {
            if (ndim != 2 || dims[0] != 32 || dims[1] != 2)
                error ("bad dimension values");
            if (datatype != CGNS_ENUMV(Character))
                error ("data type not character");
        }
        else
            warning (1, "not valid as child of Axisymmetry");
    }

    check_user_data (dataclass, punits, 2);
}

/*-----------------------------------------------------------------------*/

static void check_gravity (float *vector)
{
    char *desc, name[33];
    int n, na, nd, ndim;
    cgsize_t dims[12];
    int dataclass, *punits, units[9];
    CGNS_ENUMT(DataType_t) datatype;

    if (verbose) {
        printf ("  Vector=[%g]", vector[0]);
        for (nd = 1; nd < PhyDim; nd++)
            printf (",%g", vector[nd]);
        puts ("]");
    }

    go_absolute ("Gravity_t", 1, NULL);

    if (verbose > 1) {
        if (cg_ndescriptors (&nd)) error_exit("cg_ndescriptors");
        for (n = 1; n <= nd; n++) {
            if (cg_descriptor_read (n, name, &desc))
                error_exit("cg_descriptor_read");
            if (desc != NULL) {
                printf ("  Descriptor %s:\n%s\n", name, desc);
                cg_free (desc);
            }
        }
    }

    dataclass = read_dataclass ();
    punits = read_units (units);
    if (verbose) {
        if (dataclass >= 0) print_dataclass (dataclass, 2);
        if (punits) print_units (punits, 2);
    }
    if (dataclass < 0) dataclass = BaseClass;
    if (!punits) punits = pBaseUnits;

    if (cg_narrays (&na)) error_exit("cg_narrays");
    for (n = 1; n <= na; n++) {
        if (cg_array_info (n, name, &datatype, &ndim, dims))
            error_exit("cg_array_info");
        printf ("  checking gravity data \"%s\"\n", name);
        fflush (stdout);
        if (0 == strcmp (name, "GravityVector")) {
            if (ndim != 1 || dims[0] != PhyDim)
                error ("invalid dimension values");
            if (datatype != CGNS_ENUMV(RealSingle))
                error ("data type is not RealSingle");
            check_quantity (n, name, dataclass, punits, 1, 4);
        }
        else
            warning (1, "not valid as child of Gravity");
    }

    check_user_data (dataclass, punits, 2);
}

/*-----------------------------------------------------------------------*/

static int check_element_nodes_ordering(CGNS_ENUMT(ElementType_t) type,
                                        int npe, double *u, double *v, double *w)
{
    CGNS_ENUMT(ElementType_t) btype;
    int ncorner;
    if (cg_element_basic_element_type(type,&btype) != CG_OK) {
        error("cg_element_basic_element_type");
        return CG_ERROR;
    }

    /* Each case below indexes u/v/w up to the basic type's corner count
     * (e.g. QUAD_4 reads u[0..3]).  At SpatialDegree=0 there is exactly one
     * stored point -- valid per CPEX-0045 -- and fewer than that in general
     * whenever npe is smaller than the corner count, which is a heap
     * over-read waiting to happen rather than an orderable case: a single
     * point cannot "be" four distinct corners, so the check does not apply. */
    if (cg_npe(btype, &ncorner) != CG_OK || npe < ncorner) return CG_OK;

    switch(btype)
    {
      case (CGNS_ENUMV(NODE)): return CG_OK;
      case (CGNS_ENUMV(BAR_2)): if(fabs(u[0]+1.0) > CG_HO_PARAM_COORD_TOL || fabs(u[1]-1.0) > CG_HO_PARAM_COORD_TOL ) return CG_ERROR;break;
      case (CGNS_ENUMV(TRI_3)): 
      {
          if(fabs(u[0]+1.0) > CG_HO_PARAM_COORD_TOL || fabs(u[1]-1.0) > CG_HO_PARAM_COORD_TOL || fabs(u[2]+1.0) > CG_HO_PARAM_COORD_TOL) return CG_ERROR;
          if(fabs(v[0]+1.0) > CG_HO_PARAM_COORD_TOL || fabs(v[1]+1.0) > CG_HO_PARAM_COORD_TOL || fabs(v[2]-1.0) > CG_HO_PARAM_COORD_TOL) return CG_ERROR;
          break;
      }
      case (CGNS_ENUMV(QUAD_4)): 
      {
          if(fabs(u[0]+1.0) > CG_HO_PARAM_COORD_TOL || fabs(u[1]-1.0) > CG_HO_PARAM_COORD_TOL || 
             fabs(u[2]-1.0) > CG_HO_PARAM_COORD_TOL || fabs(u[3]+1.0) > CG_HO_PARAM_COORD_TOL ) return CG_ERROR;
          if(fabs(v[0]+1.0) > CG_HO_PARAM_COORD_TOL || fabs(v[1]+1.0) > CG_HO_PARAM_COORD_TOL || 
             fabs(v[2]-1.0) > CG_HO_PARAM_COORD_TOL || fabs(v[3]-1.0) > CG_HO_PARAM_COORD_TOL ) return CG_ERROR;
          break;
      }
      case (CGNS_ENUMV(TETRA_4)): 
      {
          if(fabs(u[0]+1.0) > CG_HO_PARAM_COORD_TOL || fabs(u[1]-1.0) > CG_HO_PARAM_COORD_TOL || 
             fabs(u[2]+1.0) > CG_HO_PARAM_COORD_TOL || fabs(u[3]+1.0) > CG_HO_PARAM_COORD_TOL ) return CG_ERROR;
          if(fabs(v[0]+1.0) > CG_HO_PARAM_COORD_TOL || fabs(v[1]+1.0) > CG_HO_PARAM_COORD_TOL || 
             fabs(v[2]-1.0) > CG_HO_PARAM_COORD_TOL || fabs(v[3]+1.0) > CG_HO_PARAM_COORD_TOL ) return CG_ERROR;
          if(fabs(w[0]+1.0) > CG_HO_PARAM_COORD_TOL || fabs(w[1]+1.0) > CG_HO_PARAM_COORD_TOL || 
             fabs(w[2]+1.0) > CG_HO_PARAM_COORD_TOL || fabs(w[3]-1.0) > CG_HO_PARAM_COORD_TOL ) return CG_ERROR;
          break;
      }
      case (CGNS_ENUMV(HEXA_8)): 
      {
          if(fabs(u[0]+1.0) > CG_HO_PARAM_COORD_TOL || fabs(u[1]-1.0) > CG_HO_PARAM_COORD_TOL || 
             fabs(u[2]-1.0) > CG_HO_PARAM_COORD_TOL || fabs(u[3]+1.0) > CG_HO_PARAM_COORD_TOL ||
             fabs(u[4]+1.0) > CG_HO_PARAM_COORD_TOL || fabs(u[5]-1.0) > CG_HO_PARAM_COORD_TOL ||
             fabs(u[6]-1.0) > CG_HO_PARAM_COORD_TOL || fabs(u[7]+1.0) > CG_HO_PARAM_COORD_TOL ) return CG_ERROR;
          if(fabs(v[0]+1.0) > CG_HO_PARAM_COORD_TOL || fabs(v[1]+1.0) > CG_HO_PARAM_COORD_TOL || 
             fabs(v[2]-1.0) > CG_HO_PARAM_COORD_TOL || fabs(v[3]-1.0) > CG_HO_PARAM_COORD_TOL ||
             fabs(v[4]+1.0) > CG_HO_PARAM_COORD_TOL || fabs(v[5]+1.0) > CG_HO_PARAM_COORD_TOL ||
             fabs(v[6]-1.0) > CG_HO_PARAM_COORD_TOL || fabs(v[7]-1.0) > CG_HO_PARAM_COORD_TOL ) return CG_ERROR;
          if(fabs(w[0]+1.0) > CG_HO_PARAM_COORD_TOL || fabs(w[1]+1.0) > CG_HO_PARAM_COORD_TOL || 
             fabs(w[2]+1.0) > CG_HO_PARAM_COORD_TOL || fabs(w[3]+1.0) > CG_HO_PARAM_COORD_TOL ||
             fabs(w[4]-1.0) > CG_HO_PARAM_COORD_TOL || fabs(w[5]-1.0) > CG_HO_PARAM_COORD_TOL ||
             fabs(w[6]-1.0) > CG_HO_PARAM_COORD_TOL || fabs(w[7]-1.0) > CG_HO_PARAM_COORD_TOL ) return CG_ERROR;
          break;
      }
      case (CGNS_ENUMV(PENTA_6)): 
      {
          if(fabs(u[0]+1.0) > CG_HO_PARAM_COORD_TOL || fabs(u[1]-1.0) > CG_HO_PARAM_COORD_TOL || 
             fabs(u[2]+1.0) > CG_HO_PARAM_COORD_TOL || fabs(u[3]+1.0) > CG_HO_PARAM_COORD_TOL ||
             fabs(u[4]-1.0) > CG_HO_PARAM_COORD_TOL || fabs(u[5]+1.0) > CG_HO_PARAM_COORD_TOL ) return CG_ERROR;
          if(fabs(v[0]+1.0) > CG_HO_PARAM_COORD_TOL || fabs(v[1]+1.0) > CG_HO_PARAM_COORD_TOL || 
             fabs(v[2]-1.0) > CG_HO_PARAM_COORD_TOL || fabs(v[3]+1.0) > CG_HO_PARAM_COORD_TOL ||
             fabs(v[4]+1.0) > CG_HO_PARAM_COORD_TOL || fabs(v[5]-1.0) > CG_HO_PARAM_COORD_TOL ) return CG_ERROR;
          if(fabs(w[0]+1.0) > CG_HO_PARAM_COORD_TOL || fabs(w[1]+1.0) > CG_HO_PARAM_COORD_TOL || 
             fabs(w[2]+1.0) > CG_HO_PARAM_COORD_TOL || fabs(w[3]-1.0) > CG_HO_PARAM_COORD_TOL ||
             fabs(w[4]-1.0) > CG_HO_PARAM_COORD_TOL || fabs(w[5]-1.0) > CG_HO_PARAM_COORD_TOL ) return CG_ERROR;
          break;
      }
      case (CGNS_ENUMV(PYRA_5)): 
      {
          if(fabs(u[0]+1.0) > CG_HO_PARAM_COORD_TOL || fabs(u[1]-1.0) > CG_HO_PARAM_COORD_TOL || 
             fabs(u[2]-1.0) > CG_HO_PARAM_COORD_TOL || fabs(u[3]+1.0) > CG_HO_PARAM_COORD_TOL ||
             fabs(u[4]) > CG_HO_PARAM_COORD_TOL ) return CG_ERROR;
          if(fabs(v[0]+1.0) > CG_HO_PARAM_COORD_TOL || fabs(v[1]+1.0) > CG_HO_PARAM_COORD_TOL || 
             fabs(v[2]-1.0) > CG_HO_PARAM_COORD_TOL || fabs(v[3]-1.0) > CG_HO_PARAM_COORD_TOL ||
             fabs(v[4]) > CG_HO_PARAM_COORD_TOL ) return CG_ERROR;
          if(fabs(w[0]+1.0) > CG_HO_PARAM_COORD_TOL || fabs(w[1]+1.0) > CG_HO_PARAM_COORD_TOL || 
             fabs(w[2]+1.0) > CG_HO_PARAM_COORD_TOL || fabs(w[3]+1.0) > CG_HO_PARAM_COORD_TOL ||
             fabs(w[4]-1.0) > CG_HO_PARAM_COORD_TOL ) return CG_ERROR;
          break;
      }
      default: return CG_ERROR;
    }
    
    
    return CG_OK;
}
/*-----------------------------------------------------------------------*/

static void check_family (int fam)
{
    CGNS_ENUMT(ControlPointDistribution_t) sdist = CGNS_ENUMV(ControlPointDistributionNull);
    int sdist_ierr = CG_NODE_NOT_FOUND;
    char famname[33], name[33], cad[33], *filename;
    int ierr, j, n,ndim, nbc, ngeo, nparts;
    int ordinal;
    cgsize_t i;
    int npt, npts_stored;
    CGNS_ENUMT(BCType_t) bctype;
    CGNS_ENUMT(ElementType_t) etype,btype;
    CGNS_ENUMT(InterpolationType_t) it;
    int nds, dirichlet, neumann;
    float point[3], vector[3];
    int ninterp, os, ot;
    double *pu,*pv,*pw,*pt;

    if (cg_family_read (cgnsfn, cgnsbase, fam, famname, &nbc, &ngeo))
        error_exit("cg_family_read");
    printf ("checking family \"%s\"\n", famname);

    go_absolute ("Family_t", fam, NULL);
    if (verbose > 1) {
        int nd;
        char *desc;
        if (cg_ndescriptors (&nd)) error_exit("cg_ndescriptors");
        for (n = 1; n <= nd; n++) {
            if (cg_descriptor_read (n, name, &desc))
                error_exit("cg_descriptor_read");
            if (desc != NULL) {
                printf ("  Descriptor %s:\n%s\n", name, desc);
                cg_free (desc);
            }
        }
    }

    if (verbose)
        printf ("  Number BC=%d\n", nbc);
    if (nbc < 0 || nbc > 1)
        error ("number of BCs not 0 or 1 for %s", famname);
    for (n = 1; n <= nbc; n++) {
        if (cg_fambc_read (cgnsfn, cgnsbase, fam, n, name, &bctype))
            error_exit("cg_fambc_read");
        if (verbose) {
            printf ("    BC Name=\"%s\"\n", name);
            printf ("    BC Type=%s\n", cg_BCTypeName(bctype));
        }
        go_relative ("FamilyBC_t", n, NULL);
        ierr = cg_bcdataset_info (&nds);
        if (ierr && ierr != CG_NODE_NOT_FOUND)
            error_exit("cg_bcdataset_info");
        if (ierr == CG_OK && nds > 0) {
            for (i = 1; i <= nds; i++) {
                if (cg_bcdataset_read (i, name, &bctype, &dirichlet, &neumann))
                    error_exit("cg_bcdataset_read");
                printf ("  checking BC data set \"%s\"\n", name);
                fflush (stdout);
                if (FileVersion < 3100)
                    go_relative ("BCDataSet_t", i, NULL);
                else
                    go_relative ("FamilyBCDataSet_t", i, NULL);
                check_BCdata (bctype, dirichlet, neumann, 1,
                    BaseClass, pBaseUnits, 4);
                go_relative ("..", 1, NULL);
            }
        }
        go_relative ("..", 1, NULL);
    }

    if (verbose) printf ("  Number Geo=%d\n", ngeo);
    for (n = 1; n <= ngeo; n++) {
        if (cg_geo_read (cgnsfn, cgnsbase, fam, n, name, &filename,
                cad, &nparts)) error_exit("cg_geo_read");
        if (verbose) {
            printf ("    Geo Name=\"%s\"\n", name);
            printf ("    Geo File=\"%s\"\n",
                filename == NULL ? "<unknown>" : filename);
            printf ("    CAD=\"%s\"\n", cad);
            printf ("    Nparts=%d\n", nparts);
        }
        if (filename != NULL) cg_free (filename);
        for (i = 1; i <= nparts; i++) {
            if (cg_part_read (cgnsfn, cgnsbase, fam, n, i, name))
                error_exit("cg_part_read");
            if (verbose > 2)
                printf ("      Part %d Name=\"%s\"\n", i, name);
        }
    }

    ierr = read_ordinal (&ordinal);
    if (ierr && ierr != CG_NODE_NOT_FOUND) error_exit("cg_ordinal_read");

    ierr = cg_rotating_read (vector, point);
    if (ierr && ierr != CG_NODE_NOT_FOUND) error_exit("cg_rotating_read");
    if (ierr == CG_OK) {
        puts ("  checking rotating coordinates");
        fflush (stdout);
        check_rotating (point, vector, BaseClass, pBaseUnits, 4);
    }
    
    check_user_data (BaseClass, pBaseUnits, 2);
    
    if (cg_nelement_interpolation_read (cgnsfn, cgnsbase, fam, &ninterp))
        error_exit("cg_nelement_interpolation_read");

    if (verbose) printf ("  Number ElementInterpolation=%d\n", ninterp);
    for (n = 1; n <= ninterp; n++) {
        CGNS_ENUMT(InterpolationType_t) eit;
        CGNS_ENUMT(ControlPointDistribution_t) edist;
        int dist_ierr = CG_NODE_NOT_FOUND;
        if (cg_element_interpolation_read (cgnsfn, cgnsbase, fam, n, name, &etype) )
          error_exit("cg_element_interpolation_read");
        if (verbose) {
            printf ("    ElementInterpolation Name=\"%s\"\n", name);
            printf ("    ElementInterpolation type=\"%s\"\n", cg_ElementTypeName(etype));
        }

        /* CPEX-0045 "Absent attribute": when ControlPointDistribution is
         * absent the basis is built from the stored LagrangeControlPoints
         * directly, "and no warning is warranted, because nothing is
         * ambiguous" -- so absence is reported only under -v. */
        if (cg_element_interpolation_type_read(cgnsfn, cgnsbase, fam, n, &eit))
            error_exit("cg_element_interpolation_type_read");
        /* No note about "deliberately isoparametric" versus "not written yet":
         * per CPEX-0045 v4 those are not two states.  A node's type is exactly
         * the presence or absence of LagrangeControlPoints, so an absent array
         * means IsoParametric, full stop, and adding one later is a defined
         * type change rather than something this validator should flag. */
        if (eit == CGNS_ENUMV(ParametricLagrange)) {
            dist_ierr = cg_element_interpolation_distribution_read(cgnsfn, cgnsbase,
                                                                   fam, n, &edist);
            if (dist_ierr == CG_NODE_NOT_FOUND) {
                if (verbose)
                    printf ("    ElementInterpolation Distribution absent: the "
                            "basis is taken from the LagrangeControlPoints "
                            "coordinates\n");
            } else if (dist_ierr != CG_OK) {
                error_exit("cg_element_interpolation_distribution_read");
            } else if (verbose) {
                printf ("    ElementInterpolation Distribution=\"%s\"\n",
                        cg_ControlPointDistributionName(edist));
            }
        }

        /* Validate: Get expected size for this element type */
        int tmp_i;
        if (cg_element_lagrange_interpolation_size(etype,&tmp_i) != CG_OK) {
            error("ElementInterpolation \"%s\": cg_element_lagrange_interpolation_size "
                  "failed for element type %s", name, cg_ElementTypeName(etype));
            continue;
        }
        i = tmp_i;
        if (i <= 0) {
            error("ElementInterpolation \"%s\": Invalid size %lld for element type %s",
                  name, (long long)i, cg_ElementTypeName(etype));
            continue;
        }

        /* Validate: Get actual number of points from stored data */
        if (cg_npe(etype, &npt) != CG_OK) {
            error("ElementInterpolation \"%s\": invalid element type %s",
                  name, cg_ElementTypeName(etype));
        }
        else if (npt != i) {
            error("ElementInterpolation \"%s\": Point count mismatch - expected %lld for %s, got %lld",
                  name, (long long)i, cg_ElementTypeName(etype), (long long)npt);
        }

        pu = (double*) malloc((cgsize_t) i * sizeof(double) );
        pv = (double*) malloc((cgsize_t) i * sizeof(double) );
        pw = (double*) malloc((cgsize_t) i * sizeof(double) );
        if (!pu || !pv || !pw) {
            free(pu); free(pv); free(pw);
            error("ElementInterpolation \"%s\": memory allocation failed for %lld points",
                  name, (long long)i);
            continue;
        }

        ierr = cg_element_interpolation_points_read(cgnsfn, cgnsbase, fam, n, pu,pv,pw);
        if (ierr == CG_OK) {
            /* CPEX-0045: compare the stored coordinates against the named
             * distribution whenever both are present.  The geometric order of an
             * ElementInterpolation_t is carried by its element tag, so the degree
             * comes from cg_npe_ho rather than from a stored degree field. */
            if (dist_ierr == CG_OK) {
                CGNS_ENUMT(ElementType_t) dbtype;
                int dp, dnpe;
                /* The admitted incomplete (serendipity) tags.  They are told
                 * apart by tag, not by count: QUAD_P4_16 has the count of the
                 * complete QUAD at degree 3, and inferring the degree from
                 * the count would compare it against the wrong lattice. */
                int incomplete =
                    etype == CGNS_ENUMV(QUAD_8)  || etype == CGNS_ENUMV(QUAD_12) ||
                    etype == CGNS_ENUMV(QUAD_P4_16) ||
                    etype == CGNS_ENUMV(HEXA_20) || etype == CGNS_ENUMV(HEXA_32) ||
                    etype == CGNS_ENUMV(HEXA_44) || etype == CGNS_ENUMV(HEXA_56) ||
                    etype == CGNS_ENUMV(HEXA_98) ||
                    etype == CGNS_ENUMV(PENTA_15) || etype == CGNS_ENUMV(PYRA_13);
                if (incomplete)
                    warning (3, "ElementInterpolation \"%s\": %s is an incomplete "
                                "element; comparison against %s not performed.",
                             name, cg_ElementTypeName(etype),
                             cg_ControlPointDistributionName(edist));
                else if (cg_element_basic_element_type(etype, &dbtype) == CG_OK) {
                    for (dp = 1; dp <= 4; dp++) {
                        if (cg_npe_ho(dbtype, dp, &dnpe) == CG_OK && dnpe == npt) break;
                    }
                    if (dp <= 4)
                        ho_check_distribution("ElementInterpolation", name, etype,
                                              edist, dp, npt, pu, pv, pw);
                    else
                        warning (3, "ElementInterpolation \"%s\": the degree of "
                                    "%s could not be determined; comparison "
                                    "against %s not performed.", name,
                                 cg_ElementTypeName(etype),
                                 cg_ControlPointDistributionName(edist));
                }
            }

            /* Validate: Check element dimension and verify non-NULL coordinate arrays */
            cg_element_dimension(etype, &ndim);
            if (ndim < 1 || ndim > 3) {
                error("ElementInterpolation \"%s\": Invalid element dimension %d for type %s",
                      name, ndim, cg_ElementTypeName(etype));
            }

            /* CPEX-0045 S3.2.2 (ElementInterpolation_t): "it is assumed that
             * the first points correspond to the principal vertices of the
             * corresponding linear element, in the same order, cf. Figure 1."
             * This is a genuine conformance requirement, not a debugging aid,
             * so unlike the dump below it runs whether or not -v was given.
             * (The parallel check formerly applied to SolutionInterpolation_t
             * has been removed: S3.2.4/S5.2 state no ordering requirement
             * there -- that block is selected by (element type, order) alone,
             * not by array position.) */
            if (cg_element_basic_element_type(etype, &btype) != CG_OK) {
                error("ElementInterpolation \"%s\": cg_element_basic_element_type failed "
                      "for type %s", name, cg_ElementTypeName(etype));
            }
            else if (check_element_nodes_ordering(btype, npt, pu, pv, pw)) {
                if (strict_cpex45)
                    error("ElementInterpolation \"%s\": the leading control points do "
                          "not correspond to the corner nodes of %s in standard order.",
                          name, cg_ElementTypeName(btype));
                else
                    warning(1, "ElementInterpolation \"%s\": the leading control points "
                               "do not correspond to the corner nodes of %s in standard "
                               "order.", name, cg_ElementTypeName(btype));
            }

            if (verbose)
        {
            printf ("    ElementInterpolation Lagrange Points Defined \n");

            cg_element_dimension(etype,&ndim);
            printf("      Parametric Coordinates\n");
            if (cg_npe(etype,&npt) != CG_OK)
                error("ElementInterpolation \"%s\": invalid element type %s",
                      name, cg_ElementTypeName(etype));

            if (ndim>0) {
              printf("      u = ");
              for(j = 0; j < npt ; j++) printf("%e ",pu[j]);
              printf("\n");
            }
            if (ndim>1) {
              printf("      v = ");
              for(j = 0; j < npt ; j++) printf("%e ",pv[j]);
              printf("\n");
            }
            if (ndim>2) {
              printf("      w = ");
              for(j = 0; j < npt ; j++) printf("%e ",pw[j]);
              printf("\n");
            }
        }
        }
        else if (ierr == CG_ERROR)
          error_exit("cg_element_interpolation_points_read");
        free(pu);free(pv);free(pw);
    }
    
    if (cg_nsolution_interpolation_read (cgnsfn, cgnsbase, fam, &ninterp))
        error_exit("cg_nsolution_interpolation_read");
    
    if (verbose) printf ("  Number SolutionInterpolation=%d\n", ninterp);
    for (n = 1; n <= ninterp; n++) {
        if (cg_solution_interpolation_read (cgnsfn, cgnsbase, fam, n, name, &etype, &os, &ot,&it) )
          error_exit("cg_solution_interpolation_read");
        if (verbose) {
            printf ("    SolutionInterpolation Name=\"%s\"\n", name);
            printf ("    SolutionInterpolation type=\"%s\"\n", cg_ElementTypeName(etype));
            printf ("    SolutionInterpolation spatialDegree=%d\n", os);
            printf ("    SolutionInterpolation temporalDegree=%d\n", ot);
            printf ("    SolutionInterpolation InterpolationType=\"%s\"\n", cg_InterpolationTypeName(it));
        }

        /* Validate: Check InterpolationType.  UserDefined is a valid
         * enumerator ("outside this standard"), so it is not invalid -- but the
         * standard defines neither its basis nor its N_DOFs, so nothing about
         * it can be validated. */
        if (it == CGNS_ENUMV(InterpolationTypeUserDefined) ||
            it == CGNS_ENUMV(InterpolationTypeNull)) {
            warning(2, "SolutionInterpolation \"%s\": InterpolationType is "
                       "%s, whose basis and degree-of-freedom count "
                       "CPEX-0045 does not define; size and basis validation "
                       "was not performed.", name,
                       cg_InterpolationTypeName(it));
        }
        else if (it != CGNS_ENUMV(ParametricLagrange) &&
            it != CGNS_ENUMV(ParametricMonomialsPascal) &&
            it != CGNS_ENUMV(CartesianMonomialsPascal) &&
            it != CGNS_ENUMV(IsoParametric)) {
            error("SolutionInterpolation \"%s\": Invalid InterpolationType %d",
                  name, it);
        }

        /* CPEX-0045 v4: CartesianMonomialsPascal is defined only where the
         * base's CellDimension equals its PhysicalDimension, and a writer
         * must not use it otherwise (on a surface mesh the monomials in the
         * global coordinates are linearly dependent). */
        if (it == CGNS_ENUMV(CartesianMonomialsPascal) && CellDim != PhyDim) {
            if (strict_cpex45)
                error("SolutionInterpolation \"%s\": CartesianMonomialsPascal "
                      "requires CellDimension = PhysicalDimension, but this base "
                      "has CellDimension %d and PhysicalDimension %d.",
                      name, CellDim, PhyDim);
            else
                warning(1, "SolutionInterpolation \"%s\": CartesianMonomialsPascal "
                           "requires CellDimension = PhysicalDimension, but this "
                           "base has CellDimension %d and PhysicalDimension %d; the "
                           "basis is not defined here.", name, CellDim, PhyDim);
        }

        /* CPEX-0045 "Absent attribute": an absent ControlPointDistribution
         * means the basis is built from the stored coordinates, and "no
         * warning is warranted" -- reported only under -v. */
        sdist_ierr = CG_NODE_NOT_FOUND;
        if (it == CGNS_ENUMV(ParametricLagrange)) {
            sdist_ierr = cg_solution_interpolation_distribution_read(cgnsfn,
                                cgnsbase, fam, n, &sdist);
            if (sdist_ierr == CG_NODE_NOT_FOUND) {
                if (verbose)
                    printf ("    SolutionInterpolation Distribution absent: the "
                            "basis is taken from the LagrangeControlPoints "
                            "coordinates\n");
            } else if (sdist_ierr != CG_OK) {
                error_exit("cg_solution_interpolation_distribution_read");
            } else if (verbose) {
                printf ("    SolutionInterpolation Distribution=\"%s\"\n",
                        cg_ControlPointDistributionName(sdist));
            }
        }

        /* Validate: spatial and temporal degrees, in the same two tiers as the
         * FlowSolution-side check above -- representability is an error,
         * implausibility only ever a warning.  As there, the representability
         * tier is defense in depth and unreachable with the current library:
         * os/ot come from cg_solution_interpolation_read(), and cg_open()
         * already applied the same [0, CG_MAX_ORDER] bound in
         * cgi_read_solution_interpolation().  The plausibility tier is the
         * reachable one.  Previously this side had no upper bound at all,
         * silently relying on cg_solution_lagrange_interpolation_size() below
         * to reject an out-of-range degree with a generic "failed" message
         * instead of a diagnostic one. */
        if (os < 0 || os > CG_MAX_ORDER)
            error("SolutionInterpolation \"%s\": spatialDegree %d is outside the "
                  "representable range [0, %d]", name, os, CG_MAX_ORDER);
        else if (os > 100)
            warning(2, "SolutionInterpolation \"%s\": spatialDegree %d is outside "
                    "typical range [0-100]", name, os);

        if (ot < 0 || ot > CG_MAX_ORDER)
            error("SolutionInterpolation \"%s\": temporalDegree %d is outside the "
                  "representable range [0, %d]", name, ot, CG_MAX_ORDER);
        else if (ot > 10)
            warning(2, "SolutionInterpolation \"%s\": temporalDegree %d is outside "
                    "typical range [0-10]", name, ot);

        /* NGON_n/NFACE_n have no reference element: the only basis is
         * CartesianMonomialsPascal (cg_open enforces it), with N_DOFs from
         * the monomial count, and there are no control points to check. */
        if (etype == CGNS_ENUMV(NGON_n) || etype == CGNS_ENUMV(NFACE_n)) {
            int nmono;
            if (cg_solution_monomial_size(etype, os, ot, &nmono) != CG_OK)
                error("SolutionInterpolation \"%s\": monomial count for %s at "
                      "degrees (spatial=%d, temporal=%d) cannot be computed",
                      name, cg_ElementTypeName(etype), os, ot);
            else if (verbose)
                printf ("    SolutionInterpolation N_DOFs=%d (polytopal, "
                        "Cartesian monomials)\n", nmono);
            continue;
        }

        /* The standard defines neither basis nor count for these two, and
         * they store no points: nothing further can be checked. */
        if (it == CGNS_ENUMV(InterpolationTypeUserDefined) ||
            it == CGNS_ENUMV(InterpolationTypeNull))
            continue;

        /* A modal basis stores no points; its count is the monomial count,
         * not the Lagrange one. */
        if (it == CGNS_ENUMV(ParametricMonomialsPascal) ||
            it == CGNS_ENUMV(CartesianMonomialsPascal)) {
            int nmono;
            if (cg_solution_monomial_size(etype, os, ot, &nmono) != CG_OK)
                error("SolutionInterpolation \"%s\": monomial count for %s at "
                      "degrees (spatial=%d, temporal=%d) cannot be computed",
                      name, cg_ElementTypeName(etype), os, ot);
            else if (verbose)
                printf ("    SolutionInterpolation N_DOFs=%d (modal)\n", nmono);
            continue;
        }

        /* The stored point count sizes the buffers: for an incomplete
         * (serendipity) space it is smaller than the complete-space
         * cardinality.  CG_NODE_NOT_FOUND: no points are stored or
         * referenced.  CG_ERROR arises for an IsoParametric node whose family
         * holds several mesh nodes of the element family; that reference is
         * resolved per element and is legal, so it is not a defect of the
         * file. */
        npts_stored = 0;
        ierr = cg_solution_interpolation_npoints_read(cgnsfn, cgnsbase, fam, n,
                                                      &npts_stored);
        if (ierr == CG_ERROR && it == CGNS_ENUMV(IsoParametric)) {
            if (verbose)
                printf ("    SolutionInterpolation IsoParametric reference is "
                        "resolved per element (several mesh nodes in the "
                        "family)\n");
            continue;
        }
        if (ierr == CG_ERROR) {
            error("SolutionInterpolation \"%s\": the stored point count could "
                  "not be read: %s", name, cg_get_error());
            continue;
        }
        if (ierr != CG_OK || npts_stored <= 0) continue;
        i = npts_stored;

        pu = (double*) malloc((cgsize_t) i * sizeof(double) );
        pv = (double*) malloc((cgsize_t) i * sizeof(double) );
        pw = (double*) malloc((cgsize_t) i * sizeof(double) );
        pt = (double*) malloc((cgsize_t) i * sizeof(double) );
        if (!pu || !pv || !pw || !pt) {
            free(pu); free(pv); free(pw); free(pt);
            error("SolutionInterpolation \"%s\": memory allocation failed for %lld points",
                  name, (long long)i);
            continue;
        }

        ierr = cg_solution_interpolation_points_read(cgnsfn, cgnsbase, fam, n, pu,pv,pw,pt);
        if (ierr == CG_OK) {
            /* CPEX-0045: compare the stored coordinates against the named
             * distribution.  Purely spatial nodes only -- for a space-time node
             * the array holds N_spatial*(q+1) points and the spatial set is
             * replicated per time level, which the set comparison would not
             * resolve. */
            if (sdist_ierr == CG_OK) {
                if (ot == 0)
                    ho_check_distribution("SolutionInterpolation", name, etype,
                                          sdist, os, npts_stored, pu, pv, pw);
                else
                    warning (3, "SolutionInterpolation \"%s\": space-time node; the "
                                "stored coordinates are not checked against the named "
                                "distribution.", name);
            }

            /* Validate: Check element dimension */
            cg_element_dimension(etype, &ndim);
            if (ndim < 1 || ndim > 3) {
                error("SolutionInterpolation \"%s\": Invalid element dimension %d for type %s",
                      name, ndim, cg_ElementTypeName(etype));
            }

            /* Validate: For TemporalDegree=0, temporal coordinates should not be present;
             * for TemporalDegree>0, they must be present. Not checked here -- the pt
             * array's content was already validated in the library. */

            /* Unlike ElementInterpolation_t (CPEX-0045 S3.2.2: "it is assumed
             * that the first points correspond to the principal vertices ...
             * in the same order, cf. Figure 1"), the spec's SolutionInterpolation_t
             * text (S3.2.4, S5.2) states no ordering requirement on
             * LagrangeControlPoints -- the block is selected by (element type,
             * order) alone, not by position within the array.  So there is no
             * corner-ordering check here; btype is still needed below for the
             * verbose dump. */
            if (cg_element_basic_element_type(etype, &btype) != CG_OK) {
                error("SolutionInterpolation \"%s\": cg_element_basic_element_type failed "
                      "for type %s", name, cg_ElementTypeName(etype));
            }
            else if (verbose)
        {
            printf ("    SolutionInterpolation Lagrange Points Defined \n");

            cg_element_dimension(etype,&ndim);
            printf("      Parametric Coordinates\n");
            /* npts_stored, not the complete-space cardinality
             * cg_solution_lagrange_interpolation_size() would give: for an
             * incomplete (serendipity) space, cg_solution_interpolation_points_read()
             * (above) fills only npts_stored entries of pu/pv/pw, so looping to
             * the complete-space count here would print uninitialised heap --
             * the exact hazard the ho_check_distribution() call a few lines
             * above already avoids by using npts_stored instead of the
             * complete-space size. */
            npt = npts_stored;

            if (ndim>0) {
              printf("      u = ");
              for(j = 0; j < npt ; j++) printf("%e ",pu[j]);
              printf("\n");
            }
            if (ndim>1) {
              printf("      v = ");
              for(j = 0; j < npt ; j++) printf("%e ",pv[j]);
              printf("\n");
            }
            if (ndim>2) {
              printf("      w = ");
              for(j = 0; j < npt ; j++) printf("%e ",pw[j]);
              printf("\n");
            }
        }
        }
        else if (ierr == CG_ERROR)
          error("SolutionInterpolation \"%s\": control points could not be "
                "read: %s", name, cg_get_error());
        free(pu);free(pv);free(pw);free(pt);
    }

}

/*-----------------------------------------------------------------------*/

static void check_base_iter (void)
{
    char *p, *desc, name[33];
    int ierr, n, na, ns, nd, nmax, ndim;
    cgsize_t dims[12];
    int dataclass, *punits, units[9];
    int *icnt, nnf = 0, nfp = 0, nnz = 0, nzp = 0;
    CGNS_ENUMT(DataType_t) datatype;

    if (verbose) printf ("  Number Steps=%d\n", NumSteps);
    if (NumSteps < 1)
        warning (2, "number of time steps is not > 0");

    go_absolute ("BaseIterativeData_t", 1, NULL);
    if (verbose > 1) {
        if (cg_ndescriptors (&nd)) error_exit("cg_ndescriptors");
        for (n = 1; n <= nd; n++) {
            if (cg_descriptor_read (n, name, &desc))
                error_exit("cg_descriptor_read");
            if (desc != NULL) {
                printf ("  Descriptor %s:\n%s\n", name, desc);
                cg_free (desc);
            }
        }
    }

    dataclass = read_dataclass ();
    punits = read_units (units);
    if (verbose) {
        if (dataclass >= 0) print_dataclass (dataclass, 2);
        if (punits) print_units (punits, 2);
    }
    if (dataclass < 0) dataclass = BaseClass;
    if (!punits) punits = pBaseUnits;

    if (cg_narrays (&na)) error_exit("cg_narrays");
    ns = 0;
    for (n = 1; n <= na; n++) {
        if (cg_array_info (n, name, &datatype, &ndim, dims))
            error_exit("cg_array_info");
        if (0 == strcmp (name, "NumberOfFamilies")) {
            nnf = n;
            continue;
        }
        if (0 == strcmp (name, "FamilyPointers")) {
            nfp = n;
            continue;
        }
        if (0 == strcmp (name, "NumberOfZones")) {
            nnz = n;
            continue;
        }
        if (0 == strcmp (name, "ZonePointers")) {
            nzp = n;
            continue;
        }
        printf ("  checking \"%s\"\n", name);
        fflush (stdout);
        if (0 == strcmp (name, "IterationValues")) {
            if (ndim != 1 || dims[0] != NumSteps)
                error ("invalid dimension values");
            if (datatype != CGNS_ENUMV(Integer))
                error ("data type not integer");
            ns++;
        }
        else if (0 == strcmp (name, "TimeValues")) {
            if (ndim != 1 || dims[0] != NumSteps)
                error ("invalid dimension values");
            if (datatype != CGNS_ENUMV(RealSingle) &&
                datatype != CGNS_ENUMV(RealDouble))
                error ("data type not real or double");
            ns++;
        }
        else {
            check_quantity (n, name, dataclass, punits, 0, 4);
        }
    }
    if (!ns)
        error ("TimeValues and/or IterationValues is required");

    /* check family pointers */

    if (nnf && !nfp)
        error ("NumberOfFamilies given but not FamilyPointers");
    if (!nnf && nfp)
        error ("FamilyPointers given but not NumberOfFamilies");
    if (nnf && nfp) {
        ierr = nmax = 0;
        icnt = NULL;
        puts ("  checking \"NumberOfFamilies\"");
        fflush (stdout);
        if (cg_array_info (nnf, name, &datatype, &ndim, dims))
            error_exit("cg_array_info");
        if (ndim != 1 || dims[0] != NumSteps) {
            error ("invalid dimension values");
            ierr = 1;
        }
        if (datatype != CGNS_ENUMV(Integer)) {
            error ("data type not integer");
            ierr = 1;
        }
        if (!ierr && NumSteps > 0) {
            icnt = (int *) malloc (NumSteps * sizeof(int));
            if (icnt == NULL)
                fatal_error("malloc failed for number of families\n");
            if (cg_array_read (nnf, icnt)) error_exit("cg_array_read");
            for (ns = 0; ns < NumSteps; ns++) {
                if (icnt[ns] < 0 || icnt[ns] > NumFamily) ierr++;
                if (nmax < icnt[ns]) nmax = icnt[ns];
            }
            if (ierr)
                error ("there are %d invalid entries", ierr);
            if (nmax == 0)
                error ("max number of families is 0");
        }

        puts ("  checking \"FamilyPointers\"");
        fflush (stdout);
        if (cg_array_info (nfp, name, &datatype, &ndim, dims))
            error_exit("cg_array_info");
        if (ndim != 3 || dims[0] != 32 ||
            dims[1] != nmax || dims[2] != NumSteps) {
            error ("invalid dimension values");
            ierr = 1;
        }
        if (datatype != CGNS_ENUMV(Character)) {
            error ("data type not character");
            ierr = 1;
        }
        if (NumSteps > 0 && nmax > 0 && !ierr) {
            desc = (char *) malloc (32 * (cgsize_t)nmax * (cgsize_t)NumSteps * sizeof(char));
            if (NULL == desc)
                fatal_error("malloc failed for family pointers\n");
            if (cg_array_read (nfp, desc)) error_exit("cg_array_read");
            for (ierr = 0, n = 0, ns = 0; ns < NumSteps; ns++) {
                for (nd = 0; nd < icnt[ns]; nd++) {
                    strncpy (name, &desc[n + 32 * nd], 32);
                    name[32] = 0;
                    p = name + strlen(name);
                    while (--p >= name && isspace(*p))
                        ;
                    *++p = 0;
                    for (na = 0; na < NumFamily; na++) {
                        if (0 == strcmp (name, Family[na])) break;
                    }
                    if (na >= NumFamily) ierr++;
                }
                n += 32 * nmax;
            }
            free (desc);
            if (ierr)
                warning (1, "%d unknown families", ierr);
        }
        if (icnt != NULL) free (icnt);
    }

    /* check zone pointers */

    if (nnz && !nzp)
        error ("NumberOfZones given but not ZonePointers");
    if (!nnz && nzp)
        error ("ZonePointers given but not NumberOfZones");
    if (nnz && nzp) {
        ierr = nmax = 0;
        icnt = NULL;
        puts ("  checking \"NumberOfZones\"");
        fflush (stdout);
        if (cg_array_info (nnz, name, &datatype, &ndim, dims))
            error_exit("cg_array_info");
        if (ndim != 1 || dims[0] != NumSteps) {
            error ("invalid dimension values");
            ierr = 1;
        }
        if (datatype != CGNS_ENUMV(Integer)) {
            error ("data type not integer");
            ierr = 1;
        }
        if (!ierr && NumSteps > 0) {
            icnt = (int *) malloc (NumSteps * sizeof(int));
            if (icnt == NULL)
                fatal_error("malloc failed for number of zones\n");
            if (cg_array_read (nnz, icnt)) error_exit("cg_array_read");
            for (ns = 0; ns < NumSteps; ns++) {
                if (icnt[ns] < 0 || icnt[ns] > NumZones) ierr++;
                if (nmax < icnt[ns]) nmax = icnt[ns];
            }
            if (ierr)
                error ("there are %d invalid entries", ierr);
            if (nmax == 0)
                error ("max number of zones is 0");
        }

        printf ("  checking \"ZonePointers\"\n");
        fflush (stdout);
        if (cg_array_info (nzp, name, &datatype, &ndim, dims))
            error_exit("cg_array_info");
        if (ndim != 3 || dims[0] != 32 ||
            dims[1] != nmax || dims[2] != NumSteps) {
            error ("invalid dimension values");
            ierr = 1;
        }
        if (datatype != CGNS_ENUMV(Character)) {
            error ("data type not character");
            ierr = 1;
        }
        if (NumSteps > 0 && nmax > 0 && !ierr) {
            desc = (char *) malloc (32 * (cgsize_t)nmax * (cgsize_t)NumSteps * sizeof(char));
            if (NULL == desc)
                fatal_error("malloc failed for zone pointers\n");
            if (cg_array_read (nzp, desc)) error_exit("cg_array_read");
            for (ierr = 0, n = 0, ns = 0; ns < NumSteps; ns++) {
                for (nd = 0; nd < icnt[ns]; nd++) {
                    strncpy (name, &desc[n + 32 * nd], 32);
                    name[32] = 0;
                    p = name + strlen(name);
                    while (--p >= name && isspace(*p))
                        ;
                    *++p = 0;
                    for (na = 0; na < NumZones; na++) {
                        if (0 == strcmp (name, Zones[na].name)) break;
                    }
                    if (na >= NumZones) ierr++;
                }
                n += 32 * nmax;
            }
            free (desc);
            if (ierr)
                warning (1, "%d unknown zones", ierr);
        }
        if (icnt != NULL) free (icnt);
    }

    check_user_data (dataclass, punits, 2);
}

/*=======================================================================*/

void read_particle(int nz)
{
   char name[33];
   cgsize_t size[9];
   PARTICLE_ZONE *p = &ParticleZone[nz++];

   if (cg_particle_read (cgnsfn, cgnsbase, nz, name, size))
       error_exit("cg_particle_zone_read");

   printf ("reading particle zone \"%s\"\n", name);
   fflush (stdout);

   strcpy (p->name, name);
   p->nparticles = size[0];
   // 0-sized ParticleZones are okay as they indicate that there are no particles of this type in the base at the current time
   if(p->nparticles < 0)
      error_exit("invalid size for particle zone");
}

static void check_particle_equation_set (int *flags, int parclass, int *parunits, int indent)
{
    char *desc, name[33];
    int n, nd, dataclass, *punits, units[9];
    CGNS_ENUMT(ParticleGoverningEquationsType_t) governing;
    CGNS_ENUMT(ParticleModelType_t) model;

    go_relative ("ParticleEquationSet_t", 1, NULL);

    if (verbose > 1) {
        if (cg_ndescriptors (&nd)) error_exit("cg_ndescriptors");
        for (n = 1; n <= nd; n++) {
            if (cg_descriptor_read (n, name, &desc))
                error_exit("cg_descriptor_read");
            if (desc != NULL) {
                print_indent (indent);
                printf ("Descriptor %s:\n%s\n", name, desc);
                cg_free (desc);
            }
        }
    }

    dataclass = read_dataclass ();
    punits = read_units (units);
    if (verbose) {
        if (dataclass >= 0) print_dataclass (dataclass, indent);
        if (punits) print_units (punits, indent);
        print_indent (indent);
        printf ("Equation Dimension=%d\n", flags[0]);
    }
    if (dataclass < 0) dataclass = parclass;
    if (!punits) punits = parunits;

    if (flags[0] < 1)
        error ("equation dimension < 1");

    /* particle governing equations */

    if (flags[1]) {
        if (cg_particle_governing_read (&governing))
            error_exit("cg_particle_governing_read");
        go_relative ("ParticleGoverningEquations_t", 1, NULL);
        print_indent (indent);
        printf ("Particle Governing Equation=%s\n",
            cg_ParticleGoverningEquationsTypeName(governing));
        check_user_data (dataclass, punits, indent + 2);
        go_relative ("..", 1, NULL);
    }

    /* collision model */

    if (flags[2]) {
        if (cg_particle_model_read ("ParticleCollisionModel_t", &model))
            error_exit("cg_particle_model_read");
        print_indent (indent);
        printf ("Particle Collision Model=%s\n", cg_ParticleModelTypeName(model));
        go_relative ("ParticleCollisionModel_t", 1, NULL);
        check_arrays (dataclass, punits, 1, 0, indent + 2);
        check_user_data (dataclass, punits, indent + 2);
        go_relative ("..", 1, NULL);
    }

    /* breakup model */

    if (flags[3]) {
        if (cg_particle_model_read ("ParticleBreakupModel_t", &model))
            error_exit("cg_particle_model_read");
        print_indent (indent);
        printf ("Particle Breakup Model=%s\n", cg_ParticleModelTypeName(model));
        go_relative ("ParticleBreakupModel_t", 1, NULL);
        check_arrays (dataclass, punits, 1, 0, indent + 2);
        check_user_data (dataclass, punits, indent + 2);
        go_relative ("..", 1, NULL);
    }

    /* force model */

    if (flags[4]) {
       if (cg_particle_model_read ("ParticleForceModel_t", &model))
           error_exit("cg_particle_model_read");
       print_indent (indent);
       printf ("Particle Force Model=%s\n", cg_ParticleModelTypeName(model));
       go_relative ("ParticleForceModel_t", 1, NULL);
       check_arrays (dataclass, punits, 1, 0, indent + 2);
       check_user_data (dataclass, punits, indent + 2);
       go_relative ("..", 1, NULL);
    }

    /* wall interaction model */

    if (flags[5]) {
       if (cg_particle_model_read ("ParticleWallInteractionModel_t", &model))
           error_exit("cg_particle_model_read");
       print_indent (indent);
       printf ("Particle Wall Interaction Model=%s\n", cg_ParticleModelTypeName(model));
       go_relative ("ParticleWallInteractionModel_t", 1, NULL);
       check_arrays (dataclass, punits, 1, 0, indent + 2);
       check_user_data (dataclass, punits, indent + 2);
       go_relative ("..", 1, NULL);
    }

    /* phase change model */

    if (flags[6]) {
       if (cg_particle_model_read ("ParticlePhaseChangeModel_t", &model))
           error_exit("cg_particle_model_read");
       print_indent (indent);
       printf ("Particle Phase Change Model=%s\n", cg_ParticleModelTypeName(model));
       go_relative ("ParticlePhaseChangeModel_t", 1, NULL);
       check_arrays (dataclass, punits, 1, 0, indent + 2);
       check_user_data (dataclass, punits, indent + 2);
       go_relative ("..", 1, NULL);
    }

    go_relative ("..", 1, NULL);
}

/*-----------------------------------------------------------------------*/

static void check_particle_coordinates (int npc)
{
    char name[33];
    int n;
    /* dimensions is an array, not a scalar, even though a conformant
     * particle-coordinate array is always rank 1 (cg_particle_coord_write()
     * sets only dim_vals[0] = nparticles -- there is no per-zone index
     * dimension for particles the way there is for a Structured zone's
     * coordinates): cg_array_info() writes one value per dimension of
     * whatever rank the node actually has on disk, and this function's job
     * includes validating files that were not written by this library. See
     * the identical fix in check_coordinates() (this file) for the sibling
     * bug this pattern already caused on a Structured zone. Sized to
     * CGIO_MAX_DIMENSIONS, not just the rank=1 a conformant file has: a
     * hostile file can declare any rank up to the format's own limit. */
    cgsize_t np, dimensions[CGIO_MAX_DIMENSIONS];
    int nc, ncoords, mask, rank, coordset[4];
    int *punits, units[9], dataclass;
    float *coord, cmin, cmax;
    CGNS_ENUMT(DataType_t) datatype;
    PARTICLE_ZONE *p = &ParticleZone[cgnsparticle-1];

    /* Get number of coordinate nodes */
    if (cg_particle_coord_node_read (cgnsfn, cgnsbase, cgnsparticle, npc, name))
        error_exit("cg_particle_coord_node_read");
    strcpy (ParticleCoordinate[npc-1], name);
    printf ("  checking particle coordinates \"%s\"\n", name);
    fflush (stdout);

    go_absolute ("ParticleZone_t", cgnsparticle, "ParticleCoordinates_t", npc, NULL);

    /* Check Descriptor_t nodes if any */
    if (verbose > 1) {
        int nd;
        char *desc;
        if (cg_ndescriptors (&nd)) error_exit("cg_ndescriptors");
        for (n = 1; n <= nd; n++) {
            if (cg_descriptor_read (n, name, &desc))
                error_exit("cg_descriptor_read");
            if (desc != NULL) {
                printf ("    Descriptor %s:\n%s\n", name, desc);
                cg_free (desc);
            }
        }
    }

    dataclass = read_dataclass ();
    punits = read_units (units);
    if (verbose) {
        if (dataclass >= 0) print_dataclass (dataclass, 4);
        if (punits) print_units (punits, 4);
    }
    if (dataclass < 0) dataclass = p->dataclass;
    if (!punits) punits = p->punits;

    np = p->nparticles;

    if (NULL == (coord = (float *) malloc ((size_t)(np * sizeof(float)))))
        fatal_error("malloc failed for %" PRIdCGSIZE " coordinate values\n", np);

    go_absolute ("ParticleZone_t", cgnsparticle, "ParticleCoordinates_t", npc, NULL);

    if (cg_narrays (&ncoords))
        error_exit("cg_narrays");
    if (ncoords < PhyDim)
        error ("number coordinates < physical dimensions");
    for (n = 0; n < 4; n++)
        coordset[n] = 0;

    /* Check each particle coordinate node */
    for (nc = 1; nc <= ncoords; nc++) {
       if (cg_array_info (nc, name, &datatype, &rank, dimensions))
           error_exit("cg_array_info");
       if (cg_array_read_as (nc, CGNS_ENUMV(RealSingle), coord))
           error_exit("cg_array_read");
        printf ("    checking particle coordinate \"%s\"\n", name);
        fflush (stdout);
        cmin = cmax = coord[0];
        for (n = 1; n < np; n++) {
            if (cmin > coord[n]) cmin = coord[n];
            if (cmax < coord[n]) cmax = coord[n];
        }
        if (verbose)
            printf("      Coordinate Range=%g -> %g (%g)\n",
                cmin, cmax, cmax-cmin);
        if (compareValuesFloat(cmin, cmax))
            warning(1, "coordinate range is 0");
        if (0 == strcmp (name, "CoordinateX"))
            coordset[0] |= 1;
        else if (0 == strcmp (name, "CoordinateY"))
            coordset[0] |= 2;
        else if (0 == strcmp (name, "CoordinateZ")) {
            coordset[0] |= 4;
            coordset[1] |= 4;
        }
        else if (0 == strcmp (name, "CoordinateR"))
            coordset[1] |= 1;
        else if (0 == strcmp (name, "CoordinateTheta")) {
            coordset[1] |= 2;
            coordset[2] |= 2;
        }
        else if (0 == strcmp (name, "CoordinatePhi"))
            coordset[2] |= 4;
        else if (0 == strcmp (name, "CoordinateXi"))
            coordset[3] |= 1;
        else if (0 == strcmp (name, "CoordinateEta"))
            coordset[3] |= 2;
        else if (0 == strcmp (name, "CoordinateZeta"))
            coordset[3] |= 4;
        check_quantity (nc, name, dataclass, punits, 1, 6);
    }
    free (coord);

    for (mask = 0, n = 0; n < PhyDim; n++)
        mask |= (1 << n);
    for (n = 0; n < 4; n++) {
        if ((coordset[n] & mask) == mask) break;
    }
    if (n == 4)
        error ("a complete coordinate system was not found");
}

/*-----------------------------------------------------------------------*/

static void check_particle_solution (int ns)
{
    char name[33];
    int n, nf;
    int ndim;
    /* dim_vals is an array, not a scalar: cg_array_info() writes one value
     * per dimension of whatever rank the node actually has on disk, before
     * the ndim>1 check below ever runs, so a malformed field array with
     * ndim>1 would overflow a scalar slot first and only be rejected after
     * the fact. Same pattern, same fix, as check_coordinates() and
     * check_particle_coordinates() in this file. size is set from
     * dim_vals[0] afterward, which is correct for the only case the
     * following check accepts (ndim==1). Sized to CGIO_MAX_DIMENSIONS, not
     * just the rank=1 a conformant field has: a hostile file can declare any
     * rank up to the format's own limit. */
    cgsize_t datasize, size, dim_vals[CGIO_MAX_DIMENSIONS];
    int *punits, units[9], dataclass;
    CGNS_ENUMT(DataType_t) datatype;
    PARTICLE_ZONE *p= &ParticleZone[cgnsparticle-1];

    if (cg_particle_sol_info (cgnsfn, cgnsbase, cgnsparticle, ns, name))
        error_exit("cg_particle_sol_info");
    strcpy (ParticleSolution[ns-1], name);
    printf ("  checking particle solution \"%s\"\n", name);
    fflush (stdout);

    go_absolute ("ParticleZone_t", cgnsparticle, "ParticleSolution_t", ns, NULL);

    /* descriptors */

    if (verbose > 1) {
        char *desc;
        int nd;
        if (cg_ndescriptors (&nd)) error_exit("cg_ndescriptors");
        for (n = 1; n <= nd; n++) {
            if (cg_descriptor_read (n, name, &desc))
                error_exit("cg_descriptor_read");
            if (desc != NULL) {
                printf ("    Descriptor %s:\n%s\n", name, desc);
                cg_free (desc);
            }
        }
    }

    /* dataclass and dimensional units */

    dataclass = read_dataclass ();
    punits = read_units (units);
    if (verbose) {
        if (dataclass >= 0) print_dataclass (dataclass, 4);
        if (punits) print_units (punits, 4);
    }
    if (dataclass < 0) dataclass = p->dataclass;
    if (punits == NULL) punits = p->punits;

    /* get solution data size */

    CGNS_ENUMT(PointSetType_t) ptset_type;
    cgsize_t npnts;
    int ier = cg_particle_sol_ptset_info(cgnsfn, cgnsbase, cgnsparticle, ns, &ptset_type, &npnts);
    if(ier == CG_OK)
    {
       if(npnts > 0)
       {
          cgsize_t *pnts = (cgsize_t*)malloc(npnts*sizeof(cgsize_t));

          if(cg_particle_sol_ptset_read(cgnsfn, cgnsbase, cgnsparticle, ns, pnts))
             error_exit("cg_particle_sol_ptset_read");

          if(ptset_type == CGNS_ENUMV(PointList)) {
             datasize = npnts;
          }
          else { // ptset_type == PointRange
             datasize = pnts[1] - pnts[0] + 1;
          }

          free(pnts);
       }
       else // Not a point set
       {
          datasize = p->nparticles;
       }
    }
    else
    {
       error_exit("cg_particle_sol_info");
    }

    /* read solution data as arrays to get size */

    if (cg_particle_nfields (cgnsfn, cgnsbase, cgnsparticle, ns, &nf))
        error_exit("cg_nfields");
    if (nf == 0)
        warning (2, "no solution data arrays defined");

    for (n = 1; n <= nf; n++) {
        if (cg_array_info (n, name, &datatype, &ndim, dim_vals))
            error_exit("cg_array_info");
        size = dim_vals[0];
        printf ("    checking solution field \"%s\"\n", name);
        fflush (stdout);

        if (ndim > 1 || size < 1 || (datasize && size != datasize))
            error ("bad dimension values");
        check_quantity (n, name, dataclass, punits, 1, 6);
    }

    /* user data */

    check_user_data (dataclass, punits, 4);
}

/*-----------------------------------------------------------------------*/

static void check_particle_iter (void)
{
    char *p, *desc, name[33], buff[33];
    int ierr, n, na, nd, nn, ndim;
    cgsize_t dims[12], size;
    int dataclass, *punits, units[9];
    CGNS_ENUMT(DataType_t) datatype;
    PARTICLE_ZONE *pz = &ParticleZone[cgnsparticle-1];

    go_absolute ("ParticleZone_t", cgnsparticle, "ParticleIterativeData_t", 1, NULL);

    if (verbose > 1) {
        if (cg_ndescriptors (&nd)) error_exit("cg_ndescriptors");
        for (n = 1; n <= nd; n++) {
            if (cg_descriptor_read (n, name, &desc))
                error_exit("cg_descriptor_read");
            if (desc != NULL) {
                printf ("    Descriptor %s:\n%s\n", name, desc);
                cg_free (desc);
            }
        }
    }

    dataclass = read_dataclass ();
    punits = read_units (units);
    if (verbose) {
        if (dataclass >= 0) print_dataclass (dataclass, 4);
        if (punits) print_units (punits, 4);
    }
    if (dataclass < 0) dataclass = pz->dataclass;
    if (!punits) punits = pz->punits;

    if (cg_narrays (&na)) error_exit("cg_narrays");
    for (n = 1; n <= na; n++) {
        if (cg_array_info (n, name, &datatype, &ndim, dims))
            error_exit("cg_array_info");
        printf ("    checking particle zone iterative data \"%s\"\n", name);
        fflush (stdout);
        for (size = 1, nd = 0; nd < ndim; nd++)
            size *= dims[nd];
        if (0 == strcmp (name, "ParticleSolutionPointers")) {
            if (ndim != 2 || dims[0] != 32 || size < 1 ||
               (NumSteps && dims[1] != NumSteps))
                error ("invalid dimension values");
            else {
                desc = (char *) malloc ((size_t)size);
                if (desc == NULL)
                    fatal_error("malloc failed for particle iter data\n");
                if (cg_array_read (n, desc)) error_exit("cg_array_read");
                ierr = 0;
                if (0 == strcmp (name, "ParticleSolutionPointers")) {
                    for (nd = 0; nd < dims[1]; nd++) {
                        strncpy (buff, &desc[nd<<5], 32);
                        buff[32] = 0;
                        p = buff + strlen(buff);
                        while (--p >= buff && isspace(*p))
                            ;
                        *++p = 0;
                        for (nn = 0; nn < NumParticleSolution; nn++) {
                            if (0 == strcmp (buff, ParticleSolution[nn])) break;
                        }
                        if ((nn == NumParticleSolution) && 0 != strcmp (buff, "Null")) ierr++;
                    }
                }

                free (desc);
                if (ierr)
                    error ("%d %s are invalid", ierr, name);
            }
        }
        else {
            if (ndim < 1 || size < 1)
                error ("invalid dimension values");
            check_quantity (n, name, dataclass, punits, 0, 6);
        }
    }

    check_user_data (dataclass, punits, 4);
}

/*-----------------------------------------------------------------------*/

static void check_particle (void)
{
    char name[33], *desc;
    int n, nd, ierr, eqset[7];
    PARTICLE_ZONE *p = &ParticleZone[cgnsparticle-1];

    printf ("\nchecking particle zone \"%s\"\n", p->name);
    fflush (stdout);

    /*----- descriptors -----*/

    go_absolute ("ParticleZone_t", cgnsparticle, NULL);
    if (verbose > 1) {
        if (cg_ndescriptors (&nd)) error_exit("cg_ndescriptors");
        for (n = 1; n <= nd; n++) {
            if (cg_descriptor_read (n, name, &desc))
                error_exit("cg_descriptor_read");
            if (desc != NULL) {
                printf ("  Descriptor %s:\n%s\n", name, desc);
                cg_free (desc);
            }
        }
    }

    /*----- DataClass and DimensionalUnits -----*/

    p->dataclass = read_dataclass ();
    p->punits = read_units (p->units);
    if (verbose) {
        printf ("  Number of particles = %" PRIdCGSIZE, p->nparticles);
        if (p->dataclass >= 0) print_dataclass (p->dataclass, 2);
        if (p->punits) print_units (p->punits, 2);
    }
    if (p->dataclass < 0) p->dataclass = BaseClass;
    if (!p->punits) p->punits = pBaseUnits;

    /*----- FamilyName -----*/

    ierr = cg_famname_read (name);
    if (ierr && ierr != CG_NODE_NOT_FOUND) error_exit("cg_famname_read");
    if (ierr == CG_OK) {
        if (verbose) printf ("  Family=%s\n", name);
        for (n = 0; n < NumFamily; n++) {
            if (0 == strcmp (name, Family[n])) break;
        }
        if (n >= NumFamily &&
            (FileVersion >= 1200 || strcmp(name, "ORPHAN")))
            warning (2, "particle zone family name \"%s\" not found", name);
    }
    else if (ierr == CG_NODE_NOT_FOUND) {
        warning(2, "No family name declared for particle zone \"%s\"."
            "It is a recommended practice to associate one.", p->name);
    }

    /*----- ReferenceState -----*/

    ierr = cg_state_read (&desc);
    if (ierr && ierr != CG_NODE_NOT_FOUND) error_exit("cg_state_read");
    if (ierr == CG_OK) {
        puts ("  checking reference state");
        if (desc != NULL) {
            if (verbose > 1)
                printf ("    Descriptor:%s\n", desc);
            cg_free (desc);
        }
        fflush (stdout);
        go_relative ("ReferenceState_t", 1, NULL);
        check_arrays (BaseClass, pBaseUnits, 1, 0, 4);
    }

    /*----- ParticleEquationSet -----*/

    go_absolute ("ParticleZone_t", cgnsparticle, NULL);
    ierr = cg_particle_equationset_read (&eqset[0], &eqset[1], &eqset[2],
        &eqset[3], &eqset[4], &eqset[5], &eqset[6]);
    if (ierr && ierr != CG_NODE_NOT_FOUND)
        error_exit("cg_particle_equationset_read");
    if (ierr == CG_OK) {
        puts ("  checking particle equation set");
        fflush (stdout);
        check_particle_equation_set (eqset, p->dataclass, p->punits, 4);
    }

    /*----- ParticleCoordinates -----*/

    if (cg_particle_ncoord_nodes (cgnsfn, cgnsbase, cgnsparticle,
        &NumParticleCoordinate)) error_exit("cg_particle_ncoord_nodes");
    if(p->nparticles > 0)
    {
       if (!NumParticleCoordinate)
          error ("no particle coordinates defined");
       else {
          create_names (NumParticleCoordinate, &MaxParticleCoordinate, &ParticleCoordinate);
          for (n = 1; n <= NumParticleCoordinate; n++)
             check_particle_coordinates (n);
       }
    }

    /*----- ParticleSolution -----*/

    if (cg_particle_nsols (cgnsfn, cgnsbase, cgnsparticle, &NumParticleSolution))
        error_exit("cg_particle_nsols");
    create_names (NumParticleSolution, &MaxParticleSolution, &ParticleSolution);
    for (n = 1; n <= NumParticleSolution; n++)
        check_particle_solution (n);

    /*----- ParticleIterativeData -----*/

    ierr = cg_piter_read (cgnsfn, cgnsbase, cgnsparticle, name);
    /* prior to 2.3 returned ERROR instead of NODE_NOT_FOUND */
    if (ierr && ierr != CG_NODE_NOT_FOUND && LibraryVersion >= 2300)
        error_exit("cg_piter_read");
    if (ierr == CG_OK) {
        printf ("  checking particle iterative data \"%s\"\n", name);
        fflush (stdout);
        if (BaseIter)
            error ("ParticleIterativeData requires BaseIterativeData");
        check_particle_iter();
    }

    /*----- UserDefinedData -----*/

    go_absolute ("ParticleZone_t", cgnsparticle, NULL);
    check_user_data (p->dataclass, p->punits, 2);
}

/*=======================================================================*/

/* Release the per-zone buffers held from the base last read.
 *
 * check_base() calls this on entry, so the arrays it is about to overwrite are
 * the previous base's.  That leaves the final base's buffers held at exit --
 * harmless for a short-lived tool, but LeakSanitizer and valgrind both report
 * it (18 FACE objects on a MIXED-section fixture), which would fail the asan
 * and valgrind CI jobs on every run.  main() therefore calls it once more after
 * the last base.  Idempotent: NumZones is zeroed, so a second call frees
 * nothing. */
static void free_zones (void)
{
    int nz, n;

    for (nz = 0; nz < NumZones; nz++) {
        if (Zones[nz].nsets) {
            for (n = 0; n < Zones[nz].nsets; n++) {
                if (Zones[nz].sets[n].elements != NULL)
                    free (Zones[nz].sets[n].elements);
                if (Zones[nz].sets[n].parent != NULL)
                    free (Zones[nz].sets[n].parent);
                /* Only MIXED/NGON_n/NFACE_n sections allocate this, which is
                 * why it went unnoticed: the original cleanup freed elements
                 * and parent but never offsets. */
                if (Zones[nz].sets[n].offsets != NULL)
                    free (Zones[nz].sets[n].offsets);
            }
            free (Zones[nz].sets);
            Zones[nz].sets = NULL;
            Zones[nz].nsets = 0;
        }
        if (Zones[nz].faces) {
            HashDestroy (Zones[nz].faces, free);
            Zones[nz].faces = NULL;
        }
        if (Zones[nz].nextnodes) {
            free (Zones[nz].extnodes);
            Zones[nz].extnodes = NULL;
            Zones[nz].nextnodes = 0;
        }
    }
    NumZones = 0;
}

static void check_base (void)
{
    char basename[33], name[33], *desc1, *desc2, *desc3;
    int n, nz, np, ierr, nd, nf, eqset[7], particle_eqset[7];
    float point[3], vector[3];
    CGNS_ENUMT(SimulationType_t) simulation;

    /*----- base dimensions -----*/

    if (cg_base_read (cgnsfn, cgnsbase, basename, &CellDim, &PhyDim))
        error_exit("cg_base_read");
    printf ("\nreading base \"%s\"\n", basename);
    fflush (stdout);
    if (CellDim < 1) {
        error ("Cell Dimension < 1");
        return;
    }
    if (PhyDim < CellDim) {
        error ("Physical Dimension < Cell Dimension");
        return;
    }

    if (CellDim < 2 || CellDim > 3 || PhyDim < 2 || PhyDim > 3) {
        puts ("INTERNAL:can't handle CellDim and/or Phydim < 2 or > 3");
        return;
    }

    /*----- read zones -----*/

    free_zones ();

    if (cg_nzones (cgnsfn, cgnsbase, &NumZones)) error_exit("cg_nzones");
    if (NumZones > MaxZones) {
        if (MaxZones)
            Zones = (ZONE *) realloc (Zones, NumZones * sizeof(ZONE));
        else
            Zones = (ZONE *) malloc (NumZones * sizeof(ZONE));
        if (NULL == Zones)
            fatal_error("malloc failed for zones\n");
        MaxZones = NumZones;
    }

    for (nz = 0; nz < NumZones; nz++)
        read_zone (nz);
    cgnszone = 0;

    /*----- read particle zones -----*/
    if (cg_nparticle_zones(cgnsfn, cgnsbase, &NumParticleZone)) error_exit("cg_nparticle_zones");


    if (NumParticleZone > MaxParticleZone) {
        if (MaxParticleZone)
            ParticleZone = (PARTICLE_ZONE *) realloc (ParticleZone, NumParticleZone * sizeof(PARTICLE_ZONE));
        else
            ParticleZone = (PARTICLE_ZONE *) malloc (NumParticleZone * sizeof(PARTICLE_ZONE));
        if (NULL == ParticleZone)
            fatal_error("malloc failed for particle zones\n");
        MaxParticleZone = NumParticleZone;
    }

    for (np = 0; np < NumParticleZone; np++)
        read_particle(np);
    cgnsparticle = 0;

    /*----- read families -----*/

    if (cg_nfamilies (cgnsfn, cgnsbase, &NumFamily))
        error_exit("cg_nfamilies");
    if (NumFamily) {
        puts ("reading families");
        fflush (stdout);
        create_names (NumFamily, &MaxFamily, &Family);
        for (nf = 0; nf < NumFamily; nf++) {
            if (cg_family_read (cgnsfn, cgnsbase, nf + 1, name, &n, &nd))
                error_exit("cg_family_read");
            strcpy (Family[nf], name);
        }
    }

    /*----- check base -----*/

    printf ("\nchecking base \"%s\"\n", basename);
    if (verbose)
        printf ("  Cell Dimension=%d\n  Physical Dimension=%d\n",
            CellDim, PhyDim);
    fflush (stdout);

    go_absolute (NULL);

    /*----- base descriptors -----*/

    if (verbose > 1) {
        if (cg_ndescriptors (&nd)) error_exit("cg_ndescriptors");
        for (n = 1; n <= nd; n++) {
            if (cg_descriptor_read (n, name, &desc1))
                error_exit("cg_descriptor_read");
            if (desc1 != NULL) {
                printf ("  Descriptor %s:\n%s\n", name, desc1);
                cg_free (desc1);
            }
        }
    }

    /*----- SimulationType -----*/

    ierr = cg_simulation_type_read (cgnsfn, cgnsbase, &simulation);
    if (ierr && ierr != CG_NODE_NOT_FOUND)
        error_exit("cg_simulation_type_read");
    if (ierr == CG_OK && verbose)
        printf ("  Simulation Type=%s\n", cg_SimulationTypeName(simulation));

    /*----- data class, dimensional units -----*/

    BaseClass = read_dataclass ();
    pBaseUnits = read_units (BaseUnits);
    if (verbose) {
        if (BaseClass >= 0) print_dataclass (BaseClass, 2);
        if (pBaseUnits) print_units (pBaseUnits, 2);
    }

    /*----- ReferenceState -----*/

    ierr = cg_state_read (&desc2);
    if (ierr && ierr != CG_NODE_NOT_FOUND) error_exit("cg_state_read");
    if (ierr == CG_OK) {
        puts ("checking reference state");
        if (desc2 != NULL) {
            if (verbose > 1)
                printf ("  Descriptor:%s\n", desc2);
            cg_free (desc2);
        }
        fflush (stdout);
        go_absolute ("ReferenceState_t", 1, NULL);
        check_arrays (BaseClass, pBaseUnits, 1, 0, 2);
    }

    /*----- FlowEquationSet -----*/

    go_absolute (NULL);
    ierr = cg_equationset_read (&eqset[0], &eqset[1], &eqset[2],
        &eqset[3], &eqset[4], &eqset[5], &eqset[6]);
    if (ierr && ierr != CG_NODE_NOT_FOUND) error_exit("cg_equationset_read");
    if (ierr == CG_OK) {
        puts ("checking equation set");
        fflush (stdout);
        check_equation_set (eqset, BaseClass, pBaseUnits, 2);
    }

    /*----- ParticleEquationSet -----*/

    go_absolute (NULL);
    ierr = cg_particle_equationset_read (&particle_eqset[0], &particle_eqset[1], &particle_eqset[2],
        &particle_eqset[3], &particle_eqset[4], &particle_eqset[5], &particle_eqset[6]);
    if (ierr && ierr != CG_NODE_NOT_FOUND) error_exit("cg_particle_equationset_read");
    if (ierr == CG_OK) {
        puts ("checking particle equation set");
        fflush (stdout);
        check_particle_equation_set (particle_eqset, BaseClass, pBaseUnits, 2);
    }

    /*----- Families -----*/

    for (nf = 1; nf <= NumFamily; nf++)
        check_family (nf);

    /*----- Axisymmetry -----*/

    ierr = cg_axisym_read (cgnsfn, cgnsbase, point, vector);
    if (ierr && ierr != CG_NODE_NOT_FOUND) error_exit("cg_axisym_read");
    if (ierr == CG_OK) {
        if (PhyDim != 2)
            error ("axisymmetry is only valid for physical dimension of 2");
        else {
            puts ("checking axisymmetry");
            fflush (stdout);
            check_axisymmetry (point, vector);
        }
    }

    /*----- RotatingCoordinates -----*/

    go_absolute (NULL);
    ierr = cg_rotating_read (vector, point);
    if (ierr && ierr != CG_NODE_NOT_FOUND)
        error_exit("cg_rotating_read");
    if (ierr == CG_OK) {
        puts ("checking rotating coordinates");
        fflush (stdout);
        check_rotating (point, vector, BaseClass, pBaseUnits, 2);
    }

    /*----- Gravity -----*/

    ierr = cg_gravity_read (cgnsfn, cgnsbase, vector);
    if (ierr && ierr != CG_NODE_NOT_FOUND)
        error_exit("cg_gravity_read");
    if (ierr == CG_OK) {
        puts ("checking gravity");
        fflush (stdout);
        check_gravity (vector);
    }

    /*----- BaseIterativeData -----*/

    BaseIter = cg_biter_read (cgnsfn, cgnsbase, name, &NumSteps);
    if (BaseIter && BaseIter != CG_NODE_NOT_FOUND)
        error_exit("cg_biter_read");
    if (BaseIter == CG_OK) {
        printf ("checking base iterative data \"%s\"\n", name);
        fflush (stdout);
        check_base_iter ();
    }
    else
        NumSteps = 0;

    /*----- ConvergenceHistory -----*/

    go_absolute (NULL);
    desc3 = NULL;
    ierr = cg_convergence_read (&nd, &desc3);
    if (ierr && ierr != CG_NODE_NOT_FOUND)
        error_exit("cg_convergence_read");
    if (ierr == CG_OK && nd) {
        puts ("checking global convergence history");
        fflush (stdout);
        go_absolute ("ConvergenceHistory_t", 1, NULL);
        check_convergence (nd, desc3, BaseClass, pBaseUnits, 2);
    }
    if (desc3) cg_free(desc3);

    /*=----- IntegralData -----*/

    go_absolute (NULL);
    check_integral (BaseClass, pBaseUnits, 0);

    /*----- UserDefinedData -----*/

    go_absolute (NULL);
    check_user_data (BaseClass, pBaseUnits, 0);

    /*----- Zones -----*/

    if (NumZones == 0 && NumParticleZone == 0) {
        warning (1, "no zones or particle zones defined");
        return;
    }

    for (cgnszone = 1; cgnszone <= NumZones; cgnszone++)
        check_zone ();

    /*------ ParticleZones -----*/
    for (cgnsparticle = 1; cgnsparticle <= NumParticleZone; cgnsparticle++)
        check_particle ();
}

/*=======================================================================*/

void check_node_name_recursive(int cgio_num, double nodeid)
{

  int nchildren, child;
  int len;
  char_33 name;
  double *childids;
  char *slash_ptr = NULL;

  if (cgio_get_name(cgio_num, nodeid, name) != CG_OK) {
    return;
  }

  if (strlen(name) < 1) {
    return;
  }

  if (name[0] == '.') {
    error ("Invalid CGNS node name: node should not start with a dot");
  }
  slash_ptr = strchr(name, '/');
  if (slash_ptr != NULL) {
    error("Invalid CGNS node name: node should not have a slash");
  }

  cgio_number_children(cgio_num, nodeid, &nchildren);
  if (nchildren == 0) {
    return;
  }

  childids = (double *) malloc(nchildren*sizeof(double));
  cgio_children_ids(cgio_num, nodeid, 1, nchildren, &len, childids);
  if (len != nchildren) {
    free(childids);
    return;
  }

  for (child = 0; child < nchildren; child++) {
    check_node_name_recursive(cgio_num, childids[child]);
  }
  free(childids);
}

void check_node_names(void)
{
  int cgio_num;
  int nchildren, child, len;
  double rootid;
  double *childids;

  printf ("\nchecking node names\n");

  cg_get_cgio(cgnsfn, &cgio_num);
  cg_root_id(cgnsfn, &rootid);

  cgio_number_children(cgio_num, rootid, &nchildren);

  childids = (double *) malloc(nchildren*sizeof(double));
  cgio_children_ids(cgio_num, rootid, 1, nchildren, &len, childids);
  if (len != nchildren) {
    free(childids);
    return;
  }

  for (child = 0; child < nchildren; child++) {
    check_node_name_recursive(cgio_num, childids[child]);
  }
  free(childids);
}

/*=======================================================================*/

int main (int argc, char *argv[])
{
    char *cgnsfile;
    int n, nbases, update = 0;
    float file_version;

    if (argc < 2)
        print_usage (usgmsg, NULL);

    while ((n = getargs (argc, argv, options)) > 0) {
        switch (n) {
            case 'v':
                verbose = 1;
                break;
            case 'V':
                verbose = 2;
                break;
            case 'u':
            case 'U':
                update = n;
                break;
            case 'w':
                dowarn = atoi (argarg);
                break;
            case 'e':
                doerr = 0;
                break;
            case 's':
                strict_cpex45 = 1;
                break;
        }
    }

    if (argind == argc)
        print_usage (usgmsg, "CGNSfile not given");
    cgnsfile = argv[argind++];

    /* update CGNS file by opening it in modify mode */

    if (update) {
        char *newfile = argind < argc ? argv[argind] : NULL;
        cgnsfile = update_version (cgnsfile, newfile);
        if (update == 'U')
            exit (0);
    }

    printf ("reading CGNS file %s\n", cgnsfile);
    fflush (stdout);
    if (cg_open (cgnsfile, CG_MODE_READ, &cgnsfn)) error_exit("cg_open");

    /* get version */

    if (cg_version (cgnsfn, &file_version)) error_exit("cg_version");
    FileVersion = (int)(1000.0 * file_version + 0.5);
    if (LibraryVersion < FileVersion)
        warning (1, "CGNS file version is more recent than library version");
    if (verbose) {
        int precision;
        printf ("File Version=%g\n", file_version);
        cg_precision (cgnsfn, &precision);
        if (precision) printf ("File Precision=%d\n", precision);
    }

    /* get number of bases */

    if (cg_nbases (cgnsfn, &nbases)) error_exit("cg_nbases");
    if (nbases < 1) warning (1, "no bases defined in CGNS file");
    for (cgnsbase = 1; cgnsbase <= nbases; cgnsbase++)
        check_base ();

    /* check node name validity according to SIDS */
    check_node_names();

    /* Release the last base's zone buffers; check_base() only ever frees the
     * base before it, so without this they are still held at exit. */
    free_zones ();

    /* close CGNS file and exit */

    if (cg_close (cgnsfn)) error_exit("cg_close");
    puts ("\nchecking complete");
    if (totwarn) printf ("%d warnings (%d shown)\n", totwarn, nwarn);
    if (nerr) printf ("%d errors\n", nerr);

    /* Exit non-zero when the file failed validation, so cgnscheck can gate a
     * build or CI step.  This also makes the tool self-consistent: a defect
     * that trips a library call already exits 1 via error_exit(), so a defect
     * cgnscheck diagnoses itself must not report success.  Warnings alone do
     * not fail the run. */
    return nerr ? 1 : 0;
}
