/*-------------------------------------------------------------------------
This software is provided 'as-is', without any express or implied warranty.
In no event will the authors be held liable for any damages arising from
the use of this software.

Permission is granted to anyone to use this software for any purpose,
including commercial applications, and to alter it and redistribute it
freely, subject to the following restrictions:

1. The origin of this software must not be misrepresented; you must not
   claim that you wrote the original software. If you use this software
   in a product, an acknowledgment in the product documentation would be
   appreciated but is not required.

2. Altered source versions must be plainly marked as such, and must not
   be misrepresented as being the original software.

3. This notice may not be removed or altered from any source distribution.
-------------------------------------------------------------------------*/

#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <limits.h>
#include <time.h>
#include <sys/types.h>

#if !defined(_WIN32) || defined(__NUTC__)
#include <unistd.h>
#endif
#include "cgnsconfig.h"
#include "cgnslib.h"
#include "cgns_header.h"
#include "cgns_io.h"
#include "cg_hashmap.h"
#ifdef MEM_DEBUG
#include "cg_malloc.h"
#endif
#if CG_BUILD_HDF5
#include "adfh/ADFH.h"
#include "hdf5.h"
#endif

#if CG_BUILD_COMPLEX_C99_EXT
#include <complex.h>
#undef I
#if defined(_MSC_VER)
#define cg_complex_float _Fcomplex
#define cg_complex_double _Dcomplex
#define __real__(c)  c._Val[0]
#define __imag__(c)  c._Val[1]
#else
#define cg_complex_float float _Complex
#define cg_complex_double double _Complex
#endif
#endif

#define CGNS_NAN(x)  (!((x) < HUGE_VAL && (x) > -HUGE_VAL))


/* Flag for contiguous (0) or compact storage (1) */
extern int HDF5storage_type;


/***********************************************************************
 * global variable definitions
 ***********************************************************************/
int Idim;           /* current IndexDimension          */
int Cdim;           /* current CellDimension           */
int Pdim;           /* current PhysicalDimension           */
/* CurrentZonePtr removed: zone is now passed explicitly to cgi_read_sol */
cgsize_t CurrentDim[9]; /* current vertex, cell & bnd zone size*/
cgsize_t CurrentParticleSize; /* current size of ParticleZone_t node */
CGNS_ENUMT( ZoneType_t ) CurrentZoneType;     /* current zone type               */
int NumberOfSteps;      /* Number of steps             */

/*----- the goto stack -----*/

int posit_depth = 0;
cgns_posit posit_stack[CG_MAX_GOTO_DEPTH+1];

/***********************************************************************\
 *          Internal functions                 *
\***********************************************************************/

/* Largest block the library allocates. Objects larger than PTRDIFF_MAX
   cannot be indexed safely, and no valid CGNS node approaches it. The
   explicit comparison against it in each allocator also marks the size
   as bounded for static analysis. */
#define CGI_MAX_ALLOC_BYTES ((size_t)PTRDIFF_MAX)

#if CG_SIZEOF_SIZE == 32
#define CGI_MAX_CGSIZE ((cgsize_t)CG_MAX_INT32)
#else
#define CGI_MAX_CGSIZE ((cgsize_t)0x7FFFFFFFFFFFFFFFLL)
#endif

#ifdef CG_TEST_ALLOC_FAILURE
/* Test hook: make allocations through cgi_malloc/cgi_realloc fail. After
   'after' more successful allocations, the next 'count' fail (count < 0
   fails all of them). after < 0 disables failures. */
static long cgi_alloc_fail_after = -1;
static long cgi_alloc_fail_count = 0;
static long cgi_alloc_calls = 0;

void cgi_test_fail_alloc(long after, long count)
{
    cgi_alloc_fail_after = after;
    cgi_alloc_fail_count = count;
    cgi_alloc_calls = 0;
}

long cgi_test_alloc_count(void)
{
    return cgi_alloc_calls;
}

static int cgi_test_alloc_fails(void)
{
    cgi_alloc_calls++;
    if (cgi_alloc_fail_after < 0) return 0;
    if (cgi_alloc_fail_after > 0) {
        cgi_alloc_fail_after--;
        return 0;
    }
    if (cgi_alloc_fail_count == 0) return 0;
    if (cgi_alloc_fail_count > 0) cgi_alloc_fail_count--;
    return 1;
}
#define CGI_TEST_ALLOC_FAILS() cgi_test_alloc_fails()
#else
#define CGI_TEST_ALLOC_FAILS() 0
#endif

/* Checked product a*b. Returns 0 and stores the product, or 1 if it
   overflows size_t. */
int cgi_mul_size(size_t a, size_t b, size_t *prod)
{
    if (a != 0 && b > SIZE_MAX / a) return 1;
    *prod = a * b;
    return 0;
}

/* Number of values in a node with the given dimensions, read from the
   file. Every dimension must be positive and the product must fit in
   cgsize_t; no dimensions means a single value. Sets the error message
   and returns CG_ERROR otherwise. */
int cgi_dims_count(int ndim, const cgsize_t *dims, cgsize_t *count)
{
    int n;
    cgsize_t total = 1;

    if (ndim < 0 || ndim > CGIO_MAX_DIMENSIONS) {
        cgi_error("invalid number of dimensions (%d)", ndim);
        return CG_ERROR;
    }
    for (n = 0; n < ndim; n++) {
        if (dims[n] <= 0) {
            cgi_error("invalid dimension value (%" PRIdCGSIZE ")", dims[n]);
            return CG_ERROR;
        }
        if (total > CGI_MAX_CGSIZE / dims[n]) {
            cgi_error("node dimensions overflow the data size");
            return CG_ERROR;
        }
        total *= dims[n];
    }
    *count = total;
    return CG_OK;
}

/* Check that count values of data_type can be read from node_id into
   memory: the byte count must not overflow and must be consistent with
   what the file stores for the node. Call before allocating a buffer
   whose size comes from the node's dimensions. */
int cgi_check_node_data_size(double node_id, const char *data_type,
                             cgsize_t count)
{
    size_t elem = size_of(data_type), nbytes;

    if (elem == 0 || count < 0 ||
        cgi_mul_size((size_t)count, elem, &nbytes) ||
        nbytes > CGI_MAX_ALLOC_BYTES) {
        cgi_error("node data size of %" PRIdCGSIZE " '%s' values is invalid",
                  count, data_type);
        return CG_ERROR;
    }
    if (cgio_check_data_size(cg->cgio, node_id, (cglong_t)nbytes)) {
        cgi_error("node claims %" PRIdCGSIZE " '%s' values, more than the "
                  "file stores for it", count, data_type);
        return CG_ERROR;
    }
    return CG_OK;
}

/* Zeroed allocation of cnt elements of size bytes. Returns NULL with the
   error message set on failure; never exits. A zero count allocates one
   element so that success is never reported as NULL. */
void *cgi_malloc(size_t cnt, size_t size)
{
    void *buf;

    if (cnt == 0) cnt = 1;
    if (size == 0) size = 1;
    if (cnt > CGI_MAX_ALLOC_BYTES / size) {
        cgi_error("allocation of %zu values of size %zu is too large",
                  cnt, size);
        return NULL;
    }
    buf = CGI_TEST_ALLOC_FAILS() ? NULL : calloc(cnt, size);
    if (buf == NULL)
        cgi_error("calloc failed for %zu values of size %zu", cnt, size);
    return buf;
}

/* realloc that returns NULL with the error message set on failure,
   leaving oldbuf allocated; never exits. */
void *cgi_realloc(void *oldbuf, size_t bytes)
{
    void *buf;

    if (bytes == 0) bytes = 1;
    if (bytes > CGI_MAX_ALLOC_BYTES) {
        cgi_error("reallocation of %zu bytes is too large", bytes);
        return NULL;
    }
    buf = CGI_TEST_ALLOC_FAILS() ? NULL : realloc(oldbuf, bytes);
    if (buf == NULL)
        cgi_error("realloc failed for %zu bytes", bytes);
    return buf;
}

/* cgi_malloc for a signed count, as CGNS_NEW passes it. A negative count
   is an error, not a huge unsigned value. */
void *cgi_malloc_count(cglong_t cnt, size_t size)
{
    if (cnt < 0) {
        cgi_error("invalid allocation count %" PRIdCGSIZE, (cgsize_t)cnt);
        return NULL;
    }
    if ((cglong_t)(size_t)cnt != cnt) {
        cgi_error("allocation count too large for this platform");
        return NULL;
    }
    return cgi_malloc((size_t)cnt, size);
}

/* cgi_realloc for cnt elements of size bytes with checked arithmetic,
   as CGNS_RENEW passes it. */
void *cgi_realloc_count(void *oldbuf, cglong_t cnt, size_t size)
{
    size_t bytes;

    if (cnt < 0 || (cglong_t)(size_t)cnt != cnt ||
        cgi_mul_size((size_t)cnt, size, &bytes)) {
        cgi_error("invalid reallocation count");
        return NULL;
    }
    return cgi_realloc(oldbuf, bytes);
}

/***********************************************************************\
 *    Read CGNS file and store in internal data structures         *
\***********************************************************************/

int cgi_read()
{
    int b;
    double *id;
    
    /* initialize global state */

    /* Retrieve the Root Node ID from the open file handle (cg->cgio) */
    if (cgio_get_root_id(cg->cgio, &cg->rootid)) {
        cgi_error("Error getting root ID");
        return CG_ERROR;
    }

     /* get number of CGNSBase_t nodes and their ID */
    if (cgi_get_nodes(cg->rootid, "CGNSBase_t", &cg->nbases, &id)) return CG_ERROR;

    if (cg->nbases==0) return CG_OK;
    cg->base = CGNS_NEW(cgns_base,cg->nbases);
    if (cg->base == NULL) {
        cg->nbases = 0;
        CGNS_FREE(id);
        return CG_ERROR;
    }
    for (b=0; b<cg->nbases; b++) cg->base[b].id = id[b];
    CGNS_FREE(id);

     /* read and save CGNSBase_t data */
    for (b=0; b<cg->nbases; b++) if (cgi_read_base(&cg->base[b])) return CG_ERROR;

    return CG_OK;
}

/* helpers to parse CGNSBase_t node */
typedef enum {
    LabelNull_t,
    LabelFamily_t,
    LabelReferenceState_t,
    LabelGravity_t,
    LabelAxisymmetry_t,
    LabelRotatingCoordinates_t,
    LabelConvergenceHistory_t,
    LabelDescriptor_t,
    LabelDataClass_t,
    LabelDimensionalUnits_t,
    LabelFlowEquationSet_t,
    LabelIntegralData_t,
    LabelSimulationType_t,
    LabelBaseIterativeData_t,
    LabelUserDefinedData_t,
    LabelZone_t,
    LabelParticleZone_t,
    LabelParticleEquationSet_t
} BaseLabel_t;

#define NofBaseLabel 18

static int get_base_label_type_as_enum(const char* nodelabel) {
    if (0 == strcmp(nodelabel, "Zone_t")) {
        return LabelZone_t;
    }
    else if (0 == strcmp(nodelabel, "Family_t")) {
        return LabelFamily_t;
    }
    else if (0 == strcmp(nodelabel, "ReferenceState_t")) {
        return LabelReferenceState_t;
    }
    else if (0 == strcmp(nodelabel, "Gravity_t")) {
        return LabelGravity_t;
    }
    else if (0 == strcmp(nodelabel, "Axisymmetry_t")) {
        return LabelAxisymmetry_t;
    }
    else if (0 == strcmp(nodelabel, "RotatingCoordinates_t")) {
        return LabelRotatingCoordinates_t;
    }
    else if (0 == strcmp(nodelabel, "ConvergenceHistory_t")) {
        return LabelConvergenceHistory_t;
    }
    else if (0 == strcmp(nodelabel, "Descriptor_t")) {
        return LabelDescriptor_t;
    }
    else if (0 == strcmp(nodelabel, "DataClass_t")) {
        return LabelDataClass_t;
    }
    else if (0 == strcmp(nodelabel, "DimensionalUnits_t")) {
        return LabelDimensionalUnits_t;
    }
    else if (0 == strcmp(nodelabel, "FlowEquationSet_t")) {
        return LabelFlowEquationSet_t;
    }
    else if (0 == strcmp(nodelabel, "IntegralData_t")) {
        return LabelIntegralData_t;
    }
    else if (0 == strcmp(nodelabel, "SimulationType_t")) {
        return LabelSimulationType_t;
    }
    else if (0 == strcmp(nodelabel, "BaseIterativeData_t")) {
        return LabelBaseIterativeData_t;
    }
    else if (0 == strcmp(nodelabel, "UserDefinedData_t")) {
        return LabelUserDefinedData_t;
    }
    else if (0 == strcmp(nodelabel, "ParticleZone_t")) {
        return LabelParticleZone_t;
    }
    else if (0 == strcmp(nodelabel, "ParticleEquationSet_t")) {
        return LabelParticleEquationSet_t;
    }
    else {
        return LabelNull_t;
    }
}

typedef struct _childnode {
    double id;
    int type;
    char_33 name;
} _childnode_t;

static int sort_childnode_names(const void* v1, const void* v2)
{
    _childnode_t* p1 = (_childnode_t*)v1;
    _childnode_t* p2 = (_childnode_t*)v2;

    return (strcmp(p1->name, p2->name));
}

int cgi_read_all_base_children(double base_id, int* nnodes, _childnode_t** childnodes) {
    int nid, n, nchildren, len;
    char nodelabel[CGIO_MAX_NAME_LENGTH + 1];
    double* idlist;
    _childnode_t* childlist;
    *nnodes = 0;

    if (cgio_number_children(cg->cgio, base_id, &nchildren)) {
        cg_io_error("cgio_number_children");
        return CG_ERROR;
    }
    if (nchildren < 1) return CG_OK;
    idlist = CGNS_NEW(double, nchildren);
    if (idlist == NULL) return CG_ERROR;
    if (cgio_children_ids(cg->cgio, base_id, 1, nchildren,
        &len, idlist)) {
        cg_io_error("cgio_children_ids");
        CGNS_FREE(idlist);
        return CG_ERROR;
    }
    if (len != nchildren) {
        CGNS_FREE(idlist);
        cgi_error("mismatch in number of base children and child IDs read");
        return CG_ERROR;
    }
    childlist = CGNS_NEW(_childnode_t, nchildren);
    if (childlist == NULL) {
        CGNS_FREE(idlist);
        return CG_ERROR;
    }
    nid = 0;
    for (nid = 0, n = 0; n < nchildren; n++) {
        /* Get the node label */
        if (cgio_get_label(cg->cgio, idlist[n], nodelabel)) {
            cg_io_error("cgio_get_label");
            CGNS_FREE(idlist);
            CGNS_FREE(childlist);
            return CG_ERROR;
        }
        childlist[n].type = get_base_label_type_as_enum(nodelabel);

        if (childlist[n].type != LabelNull_t) {
            childlist[nid].id = idlist[n];
            if (nid < n) {
                childlist[nid].type = childlist[n].type;
            }
            /* Get also the node name */
            if (cgio_get_name(cg->cgio, idlist[n], childlist[nid].name)) {
                cg_io_error("cgio_get_name");
                CGNS_FREE(idlist);
                CGNS_FREE(childlist);
                return CG_ERROR;
            }
            nid++;
        }
        else {
            cgio_release_id(cg->cgio, idlist[n]);
        }
    }
    CGNS_FREE(idlist);
    if (nid > 0) {
        *childnodes = childlist;
        *nnodes = nid;
    }
    else {
        CGNS_FREE(childlist);
    }
    return CG_OK;
}

int cgi_read_equations_from_list(int in_link, _childnode_t* nodelist, int nnodes, cgns_equations** equations);
int cgi_read_particle_equations_from_list(int in_link, _childnode_t* nodelist, int nnodes, cgns_pequations** equations);
int cgi_read_state_from_list(int in_link, const _childnode_t* nodelist, int nnodes, cgns_state** state);
int cgi_read_gravity_from_list(int in_link, const _childnode_t* nodelist, const int nnodes, cgns_gravity** gravity);
int cgi_read_axisym_from_list(int in_link, _childnode_t* nodelist, int nnodes, cgns_axisym** axisym);
int cgi_read_rotating_from_list(int in_link, _childnode_t* nodelist, int nnodes, cgns_rotating** rotating);
int cgi_read_converg_from_list(int in_link, _childnode_t* nodelist, int nnodes, cgns_converg** converg);
int cgi_read_integral_from_list(int in_link, _childnode_t* nodelist, int nnodes, int* nintegrals, cgns_integral** integral);
int cgi_read_DDD_from_list(int in_link, _childnode_t* nodebylabel[NofBaseLabel], int ndescr, int ndata_class, int ndimensional_units, cgns_descr** descr, CGNS_ENUMV(DataClass_t)* data_class, cgns_units** units);
int cgi_read_simulation_from_list(_childnode_t* nodelist, int nnodes, CGNS_ENUMT(SimulationType_t)* type, double* type_id);
int cgi_read_biter_from_list(int in_link, _childnode_t* nodelist, int nnodes, cgns_biter** biter);
int cgi_read_user_data_from_list(int in_link, _childnode_t* nodelist, int nnodes, int* nuser_data, cgns_user_data** user_data);
/* end of helpers */
#define call_base_func(error) \
    if (error) { \
        for (m = 0; m < NofBaseLabel; m++) { \
            if (childbylabel[m] == NULL) continue; \
            CGNS_FREE(childbylabel[m]); \
        } \
        return CG_ERROR; \
    }

int cgi_read_base(cgns_base *base)
{
    char_33 data_type;
    int ndim, *index;
    int n, m;
    void *vdata = NULL;
    cgsize_t dim_vals[12];
    int nchildren;
    _childnode_t* childlist = NULL;
    int nchildbylabel[NofBaseLabel];
    _childnode_t* childbylabel[NofBaseLabel];

    for (n = 0; n < NofBaseLabel; n++) {
        childbylabel[n] = NULL;
        nchildbylabel[n] = 0;
    }

     /* Read CGNSBase_t Node */
    if (cgi_read_node(base->id, base->name, data_type, &ndim, dim_vals,
            &vdata, READ_DATA)) {
        cgi_error("Error reading base");
        return CG_ERROR;
    }

    if ( (index = (int *)vdata) == NULL) {
        cgi_error("Base dimension data missing");
        return CG_ERROR;
    }

     /* check data type */
    if (strcmp(data_type,"I4")!=0) {
        cgi_error("Unexpected data type for dimension data of base %s='%s'",
               base->name, data_type);
        return CG_ERROR;
    }
    if ((cg->version==1050 && (ndim != 1 || dim_vals[0]!=1)) ||
        (cg->version >= 1100 && (ndim != 1 || dim_vals[0]!=2))) {
        cgi_error("Wrong definition of Base Dimensions.");
        return CG_ERROR;
    }
    if (cg->version == 1050) {  /* old multiblock format */
        base->cell_dim = base->phys_dim = index[0];
    } else {
        base->cell_dim = index[0];

        /* Check if there is a second dimension value before accessing it */
        if (dim_vals[0] >= 2) {
            base->phys_dim = index[1];
        } else {
            /* 
             * Fallback for transitional versions (1050 < version < 1100).
             * These files may only contain 1 value. In this case, 
             * PhysicalDimension defaults to CellDimension.
             */ 
            base->phys_dim = base->cell_dim;
        }
    }
    CGNS_FREE(vdata);

    if (base->cell_dim<1 || base->cell_dim>3) {
        cgi_error("Invalid value for base cell dimension (=%d)",
               base->cell_dim);
        return CG_ERROR;
    }
    if (base->phys_dim<1 || base->phys_dim>3) {
        cgi_error("Invalid value for base physical dimension(=%d)",
            base->phys_dim);
        return CG_ERROR;
    }

     /* set Global variable */
    Cdim = base->cell_dim;
    Pdim = base->phys_dim;

    /* update version */
    if (cg->mode == CG_MODE_MODIFY && cg->version < 1100) {
        dim_vals[0] = 2;
        if (cgio_set_dimensions(cg->cgio, base->id, "I4", 1, dim_vals)) {
            cg_io_error("cgio_set_dimensions");
            return CG_ERROR;
        }
        dim_vals[0] = base->cell_dim;
        dim_vals[1] = base->phys_dim;
        if (cgio_write_all_data(cg->cgio, base->id, dim_vals)) {
            cg_io_error("cgio_write_all_data");
            return CG_ERROR;
        }
    }

    if (cgi_read_all_base_children(base->id, &nchildren, &childlist)) return CG_ERROR;
    /* we now have all ids with label and name */
    /* store them by label */
    for (n = 0; n < nchildren; n++) {
        nchildbylabel[childlist[n].type]++;
    }
    for (n = 0; n < NofBaseLabel; n++) {
        if (nchildbylabel[n] == 0) continue;
        childbylabel[n] = CGNS_NEW(_childnode_t, nchildbylabel[n]);
        if (childbylabel[n] == NULL) {
            CGNS_FREE(childlist);
            call_base_func(1)
        }
        nchildbylabel[n] = 0;
    }
    for (n = 0; n < nchildren; n++) {
        memcpy((void *)&(childbylabel[childlist[n].type][nchildbylabel[childlist[n].type]]),
            ((void *)&childlist[n]), sizeof(_childnode_t));
        nchildbylabel[childlist[n].type] ++;
    }
    CGNS_FREE(childlist);
    /* now consume the childbylabel array for each label */

    /* Family_t */ /* -- FAMILY TREE -- */
    base->nfamilies = nchildbylabel[LabelFamily_t];
    if (base->nfamilies > 0) {
        /* read & save families */
        base->family = CGNS_NEW(cgns_family, base->nfamilies);
        if (base->family == NULL) {
            base->nfamilies = 0;
            call_base_func(1)
        }
        for (n=0; n<base->nfamilies; n++) {
            base->family[n].id = childbylabel[LabelFamily_t][n].id;
            base->family[n].link = cgi_read_link(childbylabel[LabelFamily_t][n].id);
            base->family[n].in_link = 0;
            call_base_func(cgi_read_family(&base->family[n]))
        }
    }

    /* ReferenceState_t */
    call_base_func(cgi_read_state_from_list(0, childbylabel[LabelReferenceState_t],
        nchildbylabel[LabelReferenceState_t], &base->state))

     /* Gravity_t */
    call_base_func(cgi_read_gravity_from_list(0, childbylabel[LabelGravity_t],
        nchildbylabel[LabelGravity_t], &base->gravity))

     /* Axisymmetry_t */
    call_base_func(cgi_read_axisym_from_list(0, childbylabel[LabelAxisymmetry_t],
        nchildbylabel[LabelAxisymmetry_t], &base->axisym))

     /* RotatingCoordinates_t */
    call_base_func(cgi_read_rotating_from_list(0, childbylabel[LabelRotatingCoordinates_t], 
        nchildbylabel[LabelRotatingCoordinates_t], &base->rotating))

     /* ConvergenceHistory_t */
    call_base_func(cgi_read_converg_from_list(0, childbylabel[LabelConvergenceHistory_t],
        nchildbylabel[LabelConvergenceHistory_t], &base->converg))

     /* Descriptor_t, DataClass_t, DimensionalUnits_t */
    base->ndescr = nchildbylabel[LabelDescriptor_t];
    n = cgi_read_DDD_from_list(0, childbylabel, nchildbylabel[LabelDescriptor_t],
        nchildbylabel[LabelDataClass_t], nchildbylabel[LabelDimensionalUnits_t],  &base->descr,
        &base->data_class, &base->units);
    if (base->descr == NULL) base->ndescr = 0;
    call_base_func(n)

     /* FlowEquationSet_t */
    call_base_func(cgi_read_equations_from_list(0, childbylabel[LabelFlowEquationSet_t],
        nchildbylabel[LabelFlowEquationSet_t], &base->equations))

     /* ParticleEquationSet_t */
    call_base_func(cgi_read_particle_equations_from_list(0, childbylabel[LabelParticleEquationSet_t],
        nchildbylabel[LabelParticleEquationSet_t], &base->pequations))

     /* IntegralData_t */
    call_base_func(cgi_read_integral_from_list(0, childbylabel[LabelIntegralData_t],
        nchildbylabel[LabelIntegralData_t], &base->nintegrals, &base->integral))

     /* SimulationType_t */
    call_base_func(cgi_read_simulation_from_list(childbylabel[LabelSimulationType_t],
        nchildbylabel[LabelSimulationType_t], &base->type, &base->type_id))

     /* BaseIterativeData_t */
    call_base_func(cgi_read_biter_from_list(0, childbylabel[LabelBaseIterativeData_t],
        nchildbylabel[LabelBaseIterativeData_t], &base->biter))

     /* UserDefinedData_t */
    call_base_func(cgi_read_user_data_from_list(0, childbylabel[LabelUserDefinedData_t],
        nchildbylabel[LabelUserDefinedData_t], &base->nuser_data,
        &base->user_data))

     /* Zone_t (depends on NumberOfSteps) */
    childlist = childbylabel[LabelZone_t];
    base->nzones = nchildbylabel[LabelZone_t];
    if (base->nzones>0) {
         /* Order zones alpha-numerically */
        qsort(childlist, base->nzones, sizeof(_childnode_t), sort_childnode_names);
         /* populate zones in sorted order */
        base->zone = CGNS_NEW(cgns_zone, base->nzones);
        if (base->zone == NULL) {
            base->nzones = 0;
            call_base_func(1)
        }
        for (n=0; n<base->nzones; n++) {
            base->zone[n].id = childlist[n].id;
            base->zone[n].link = cgi_read_link(childlist[n].id);
            base->zone[n].in_link = 0;
            snprintf(base->zone[n].name, sizeof(base->zone[n].name), "%s", childlist[n].name);
        }
    }

     /* ParticleZone_t (depends on NumberOfSteps) */
    childlist = childbylabel[LabelParticleZone_t];
    base->npzones = nchildbylabel[LabelParticleZone_t];
    if (base->npzones>0) {
         /* Order particle zone names alpha-numerically */
        qsort(childlist, base->npzones, sizeof(_childnode_t), sort_childnode_names);
         /* populate particle zones in sorted order */
        base->pzone = CGNS_NEW(cgns_pzone, base->npzones);
        if (base->pzone == NULL) {
            base->npzones = 0;
            call_base_func(1)
        }
        for (n=0; n<base->npzones; n++) {

            base->pzone[n].id = childlist[n].id;
            base->pzone[n].link = cgi_read_link(childlist[n].id);
            base->pzone[n].in_link = 0;
            snprintf(base->pzone[n].name, sizeof(base->pzone[n].name), "%s", childlist[n].name);
        }
    }

    for (m = 0; m < NofBaseLabel; m++) {
        if (childbylabel[m] == NULL) continue;
        CGNS_FREE(childbylabel[m]);
    }
    /* read zones */
    for (n = 0; n < base->nzones; n++) {
        if (cgi_read_zone(base, &base->zone[n])) return CG_ERROR;
    }

    /* read particle zones */
    for (n = 0; n < base->npzones; n++) {
       if (cgi_read_particle(&base->pzone[n])) return CG_ERROR;
    }
    return CG_OK;
}

int cgi_read_zone(const cgns_base *base, cgns_zone *zone)
{
    int n, ndim;
    int in_link = zone->link ? 1 : zone->in_link;
    char_33 data_type;
    void *vdata = NULL;
    double *id;
    cgsize_t dim_vals[12];

     /* Zone_t, assume zone->name is already read */
    if (cgi_read_node_data(zone->id, data_type, &ndim, dim_vals, &vdata)) {
        cgi_error("Error reading node Zone_t");
        return CG_ERROR;
    }

     /* verify data read */
    if (ndim!=2) {
        cgi_error("Wrong number of dimension for a Zone_t node");
        CGNS_FREE(vdata);
        return CG_ERROR;
    }
     /* ZoneType_t */
    if (cgi_read_zonetype(zone->id, zone->name, &zone->type)) {
        CGNS_FREE(vdata);
        return CG_ERROR;
    }

     /* Set IndexDimension of zone */
    if (zone->type==CGNS_ENUMV(Structured)) zone->index_dim=Cdim;
    else zone->index_dim=1;

     /* save Global Variable Idim */
    Idim = zone->index_dim;

    if (dim_vals[0]!=zone->index_dim || ((cg->version==1050 && dim_vals[1]!=2)
        || (cg->version>=1100 && dim_vals[1]!=3))) {
        cgi_error("Wrong number of dimension values for Zone_t %s",zone->name);
        CGNS_FREE(vdata);
        return CG_ERROR;
    }

     /* allocate memory to record zone size */
    zone->nijk=CGNS_NEW(cgsize_t, zone->index_dim*3);
    if (zone->nijk == NULL) return CG_ERROR;

    if (0 == strcmp(data_type, "I8")) {
        cglong_t *mesh_dim = (cglong_t *)vdata;
#if CG_SIZEOF_SIZE == 32
        /*if (cgi_check_dimensions(zone->index_dim, mesh_dim)) return CG_ERROR;*/
        /*
            Modified by zbhfut <zhangbing_end@163.com>, 2017-11-09
            For unstructured mesh, mesh_dim = {nnode,nelem}, the multiply product
            of mesh_dim may be exceed the limit of 32-bit integer. We don't need 
            check the product actually but the component of mesh_dim. 
        */
        if (zone->type == CGNS_ENUMV(Structured)) {
            if (cgi_check_dimensions(zone->index_dim, mesh_dim)) {
                CGNS_FREE(vdata);
                return 1;
            }
        }
        else{
            for (n=0; n<zone->index_dim; ++n) {
                if (mesh_dim[n] > CG_MAX_INT32) {
                    cgi_error("array size exceeds that for a 32-bit integer");
                    CGNS_FREE(vdata);
                    return 1;
                }
            }
        }
#endif
        for (n=0; n<zone->index_dim; n++) {
            zone->nijk[n] = (cgsize_t)mesh_dim[n];
            zone->nijk[n+Idim] = (cgsize_t)mesh_dim[n+Idim];
            if (cg->version==1050) zone->nijk[n+2*Idim] = (cgsize_t)0;
            else zone->nijk[n+2*Idim]  = (cgsize_t)mesh_dim[n+2*Idim];
        }
    }
    else if (0 == strcmp(data_type, "I4")) {
        int *mesh_dim = (int *)vdata;
        for (n=0; n<zone->index_dim; n++) {
            zone->nijk[n] = (cgsize_t)mesh_dim[n];
            zone->nijk[n+Idim] = (cgsize_t)mesh_dim[n+Idim];
            if (cg->version==1050) zone->nijk[n+2*Idim] = (cgsize_t)0;
            else zone->nijk[n+2*Idim]  = (cgsize_t)mesh_dim[n+2*Idim];
        }
    }
    else {
        cgi_error("Unsupported data type for Zone_t node %s= %s",
               zone->name, data_type);
        CGNS_FREE(vdata);
        return CG_ERROR;
    }
    CGNS_FREE(vdata);

     /* save Global Variables */
    for (n=0; n<Idim*3; n++) CurrentDim[n] = zone->nijk[n];
    CurrentZoneType = zone->type;
    /* verify data */
    if (zone->type==CGNS_ENUMV(Structured)) {
        for (n=0; n<zone->index_dim; n++) {
            if (zone->nijk[n] <=0 || zone->nijk[n]!=zone->nijk[n+Idim]+1) {
                cgi_error("Invalid structured zone dimensions");
                return CG_ERROR;
            }
        }
    } else {
        if (zone->nijk[0]<0 || zone->nijk[1]<0 ||
            zone->nijk[2]>zone->nijk[0]) {
            cgi_error("Invalid unstructured zone dimensions");
            return CG_ERROR;
        }
    }

    /* update version */
    if (cg->mode == CG_MODE_MODIFY && cg->version < 1100 && !in_link) {
        dim_vals[0] = zone->index_dim;
        dim_vals[1] = 3;
        if (cgio_set_dimensions(cg->cgio, zone->id, CG_SIZE_DATATYPE, 2, dim_vals)) {
            cg_io_error("cgio_set_dimensions");
            return CG_ERROR;
        }
        if (cgio_write_all_data(cg->cgio, zone->id, zone->nijk)) {
            cg_io_error("cgio_write_all_data");
            return CG_ERROR;
        }
    }

     /* GridCoordinates_t */
    if (cgi_read_zcoor(in_link, zone->id, &zone->nzcoor, &zone->zcoor))
        return CG_ERROR;

     /* Elements_t: Only for Unstructured zones */
    if (cgi_read_section(in_link, zone->id, &zone->nsections, &zone->section))
        return CG_ERROR;
    if (zone->type==CGNS_ENUMV( Structured ) && zone->nsections!=0) {
        cgi_error("Elements_t nodes is valid only for unstructured zones");
        return CG_ERROR;
    }

     /* FamilyName_t */ /* -- FAMILY TREE -- */
    if (cgi_read_family_name(in_link, zone->id, zone->name, zone->family_name))
        return CG_ERROR;

    /* CPEX 0034 */ /* -- FAMILY TREE -- */
    if (cgi_get_nodes(zone->id, "AdditionalFamilyName_t", &zone->nfamname, &id))
        return CG_ERROR;
    if (zone->nfamname > 0) {
        char *fam;
        zone->famname = CGNS_NEW(cgns_famname, zone->nfamname);
        if (zone->famname == NULL) {
            zone->nfamname = 0;
            CGNS_FREE(id);
            return CG_ERROR;
        }
        for (n = 0; n < zone->nfamname; n++) {
            zone->famname[n].id = id[n];
            if (cgi_read_string(id[n], zone->famname[n].name, &fam)) return CG_ERROR;
            snprintf(zone->famname[n].family, CG_FULL_PATH_BUFFER_SIZE, "%s", fam);
            CGNS_FREE(fam);
        }
        CGNS_FREE(id);
    }

     /* FlowSolution_t */
    if (cgi_read_sol(in_link, zone->id, &zone->nsols, &zone->sol, base, zone))
        return CG_ERROR;

     /* ZoneGridConnectivity_t */
    if (cgi_read_zconn(in_link, zone->id, &zone->nzconn, &zone->zconn)) return CG_ERROR;

     /* ZoneBC_t */
    if (cgi_read_zboco(in_link, zone->id, &zone->zboco)) return CG_ERROR;

     /* Descriptor_t, DataClass_t, DimensionalUnits_t */
    if (cgi_read_DDD(in_link, zone->id, &zone->ndescr, &zone->descr,
        &zone->data_class, &zone->units)) return CG_ERROR;

     /* DiscreteData_t */
    if (cgi_read_discrete(in_link, zone->id, &zone->ndiscrete,
        &zone->discrete)) return CG_ERROR;

     /* IntegralData_t */
    if (cgi_read_integral(in_link, zone->id, &zone->nintegrals,
        &zone->integral)) return CG_ERROR;

     /* ReferenceState_t */
    if (cgi_read_state(in_link, zone->id, &zone->state)) return CG_ERROR;

     /* ConvergenceHistory_t */
    if (cgi_read_converg(in_link, zone->id, &zone->converg)) return CG_ERROR;

     /* FlowEquationSet_t */
    if (cgi_read_equations(in_link, zone->id, &zone->equations)) return CG_ERROR;

     /* Ordinal_t */
    if (cgi_read_ordinal(zone->id, &zone->ordinal)) return CG_ERROR;

     /* RigidGridMotion_t */
    if (cgi_read_rmotion(in_link, zone->id, &zone->nrmotions,
        &zone->rmotion)) return CG_ERROR;

     /* ArbitraryGridMotion_t */
    if (cgi_read_amotion(in_link, zone->id, &zone->namotions,
        &zone->amotion)) return CG_ERROR;

     /* ZoneIterativeData_t can only exist if BaseIterativeData_t exist because
    it depends on it */
    if (NumberOfSteps) {
        if (cgi_read_ziter(in_link, zone->id, &zone->ziter)) return CG_ERROR;
    } else zone->ziter = 0;

     /* UserDefinedData_t */
    if (cgi_read_user_data(in_link, zone->id, &zone->nuser_data,
        &zone->user_data)) return CG_ERROR;

     /* RotatingCoordinates_t */
    if (cgi_read_rotating(in_link, zone->id, &zone->rotating)) return CG_ERROR;

     /* ZoneSubRegion_t */
    if (cgi_read_subregion(in_link, zone->id, &zone->nsubreg,
        &zone->subreg)) return CG_ERROR;

    return CG_OK;
}

int cgi_read_family(cgns_family *family) /* ** FAMILY TREE ** */
{
    int n, linked, in_link = family->link ? 1 : family->in_link;
    double *id;
    char *boconame;

     /* Family name */
    if (cgio_get_name(cg->cgio, family->id, family->name)) {
        cg_io_error("cgio_get_name");
        return CG_ERROR;
    }

    /* CPEX 0033 */
    if (cgi_get_nodes(family->id, "FamilyName_t", &family->nfamname, &id))
        return CG_ERROR;
    if (family->nfamname > 0) {
        char *fam;
        family->famname = CGNS_NEW(cgns_famname, family->nfamname);
        if (family->famname == NULL) {
            family->nfamname = 0;
            CGNS_FREE(id);
            return CG_ERROR;
        }
        for (n = 0; n < family->nfamname; n++) {
            family->famname[n].id = id[n];
            if (cgi_read_string(id[n], family->famname[n].name, &fam)) return CG_ERROR;
            snprintf(family->famname[n].family, CG_FULL_PATH_BUFFER_SIZE, "%s", fam);
            CGNS_FREE(fam);
        }
        CGNS_FREE(id);
    }

     /* FamilyBC_t */
    if (cgi_get_nodes(family->id, "FamilyBC_t", &family->nfambc, &id))
        return CG_ERROR;
    if (family->nfambc>0) {
        family->fambc = CGNS_NEW(cgns_fambc, family->nfambc);
        if (family->fambc == NULL) {
            family->nfambc = 0;
            CGNS_FREE(id);
            return CG_ERROR;
        }
        for (n=0; n<family->nfambc; n++) {
            family->fambc[n].id = id[n];
            family->fambc[n].link = cgi_read_link(id[n]);
            family->fambc[n].in_link = in_link;
            if (cgi_read_string(id[n], family->fambc[n].name, &boconame))
                return CG_ERROR;
             /* get BCType */
            if (cgi_BCType(boconame, &family->fambc[n].type)) return CG_ERROR;
            CGNS_FREE(boconame);
            /* FamilyBCDataSet_t */
            linked = family->fambc[n].link ? 1 : in_link;
            if (cgi_read_family_dataset(linked, family->fambc[n].id,
                                        &family->fambc[n].ndataset,
                                        &family->fambc[n].dataset))
                return CG_ERROR;
        }
        CGNS_FREE(id);
    }

     /* GeometryReference_t */
    if (cgi_get_nodes(family->id, "GeometryReference_t", &family->ngeos, &id))
        return CG_ERROR;
    if (family->ngeos>0) {
        family->geo = CGNS_NEW(cgns_geo, family->ngeos);
        if (family->geo == NULL) {
            family->ngeos = 0;
            CGNS_FREE(id);
            return CG_ERROR;
        }
        for (n=0; n<family->ngeos; n++) {
            family->geo[n].id = id[n];
            family->geo[n].link = cgi_read_link(id[n]);
            family->geo[n].in_link = in_link;

             /* GeometryReference Name */
            if (cgio_get_name(cg->cgio, family->geo[n].id,
                    family->geo[n].name)) {
                cg_io_error("cgio_get_name");
                return CG_ERROR;
            }

            /* UserDefinedData_t */
            linked = family->geo[n].link ? 1 : in_link;
            if (cgi_read_user_data(linked, family->geo[n].id,
                &family->geo[n].nuser_data, &family->geo[n].user_data))
                return CG_ERROR;
        }
        CGNS_FREE(id);
    }

     /* GeometryReference_t Children */

    for (n=0; n<family->ngeos; n++) {
        int i, flag;
        char_33 dummy_name;
        cgns_geo *geo = &family->geo[n];

         /* Descriptor_t */
        if (cgi_get_nodes(geo->id, "Descriptor_t", &geo->ndescr, &id))
            return CG_ERROR;
        if (geo->ndescr>0) {
            geo->descr = CGNS_NEW(cgns_descr, geo->ndescr);
            if (geo->descr == NULL) {
                geo->ndescr = 0;
                CGNS_FREE(id);
                return CG_ERROR;
            }
            for (i=0; i<geo->ndescr; i++) {
                geo->descr[i].id = id[i];
                geo->descr[i].link = cgi_read_link(id[i]);
                geo->descr[i].in_link = in_link;
                if (cgi_read_string(id[i], geo->descr[i].name,
                    &geo->descr[i].text)) return CG_ERROR;
            }
            CGNS_FREE(id);
        }

     /* GeometryFile_t */
        if (cgi_get_nodes(geo->id, "GeometryFile_t", &flag, &id)) return CG_ERROR;
        if (flag==1) {
            if (cgi_read_string(id[0], dummy_name, &geo->file)) return CG_ERROR;
        } else {
            cgi_error("Incorrect definition of GeometryFile_t");
            return CG_ERROR;
        }
        if (flag) CGNS_FREE(id);

     /* GeometryFormat_t */
        if (cgi_get_nodes(geo->id, "GeometryFormat_t", &flag, &id)) return CG_ERROR;
        if (flag==1) {
            char *geoformat;
            if (cgi_read_string(id[0], dummy_name, &geoformat)) return CG_ERROR;
            if (strlen(geoformat)>32) {
                cgi_error("Geometry File Format is limited to 32 characters");
                return CG_ERROR;
            } else snprintf(geo->format, sizeof(geo->format), "%s", geoformat);
            CGNS_FREE(geoformat);
        } else {
            cgi_error("Incorrect definition of GeometryFormat_t");
            return CG_ERROR;
        }
        if (flag) CGNS_FREE(id);

     /* GeometryEntity_t */
        if (cgi_get_nodes(geo->id, "GeometryEntity_t", &geo->npart, &id))
            return CG_ERROR;
        if (geo->npart>0) {
            geo->part = CGNS_NEW(cgns_part, geo->npart);
            if (geo->part == NULL) {
                geo->npart = 0;
                CGNS_FREE(id);
                return CG_ERROR;
            }
            for (i=0; i<geo->npart; i++) {
                geo->part[i].id = id[i];
                geo->part[i].link = cgi_read_link(id[i]);
                geo->part[i].in_link = in_link;
                if (cgio_get_name(cg->cgio, id[i], geo->part[i].name)) {
                    cg_io_error("cgio_get_name");
                    return CG_ERROR;
                }
            }
            CGNS_FREE(id);
        }
    }   /* loop through ngeos */

     /* Descriptor_t under Family_t */
    if (cgi_get_nodes(family->id, "Descriptor_t", &family->ndescr, &id))
        return CG_ERROR;
    if (family->ndescr>0) {
        family->descr = CGNS_NEW(cgns_descr, family->ndescr);
        if (family->descr == NULL) {
            family->ndescr = 0;
            CGNS_FREE(id);
            return CG_ERROR;
        }
        for (n=0; n<family->ndescr; n++) {
            family->descr[n].id = id[n];
            family->descr[n].link = cgi_read_link(id[n]);
            family->descr[n].in_link = in_link;
            if (cgi_read_string(id[n], family->descr[n].name,
                &family->descr[n].text)) return CG_ERROR;
        }
        CGNS_FREE(id);
    }

    /* Family_t */ /* ** FAMILY TREE ** */
    if (cgi_get_nodes(family->id, "Family_t", &family->nfamilies, &id)) return CG_ERROR;
    if (family->nfamilies>0) {
         /* read & save families */
        family->family = CGNS_NEW(cgns_family, family->nfamilies);
        if (family->family == NULL) {
            family->nfamilies = 0;
            CGNS_FREE(id);
            return CG_ERROR;
        }
        for (n=0; n<family->nfamilies; n++) {
            family->family[n].id = id[n];
            family->family[n].link = cgi_read_link(id[n]);
            family->family[n].in_link = 0;
            if (cgi_read_family(&family->family[n])) return CG_ERROR;
        }
        CGNS_FREE(id);
    }

    /* Ordinal_t */
    if (cgi_read_ordinal(family->id, &family->ordinal)) return CG_ERROR;

     /* UserDefinedData_t */
    if (cgi_read_user_data(in_link, family->id, &family->nuser_data,
        &family->user_data)) return CG_ERROR;

    /* RotatingCoordinates_t */
    if (cgi_read_rotating(in_link, family->id, &family->rotating)) return CG_ERROR;
  
    /* CPEX 045 */
    /* ElementInterpolation_t*/
    if (cgi_get_nodes(family->id, "ElementInterpolation_t", &family->nelementinterpolation, &id)) return CG_ERROR;
    if (family->nelementinterpolation>0) {
        int m;
         /* read & save ElementInterpolation_t */
        family->elementinterpolations = CGNS_NEW(cgns_elementInterpolation, family->nelementinterpolation);
        if (family->elementinterpolations == NULL) {
            family->nelementinterpolation = 0;
            CGNS_FREE(id);
            return CG_ERROR;
        }
        for (n=0; n<family->nelementinterpolation; n++) {
            family->elementinterpolations[n].id = id[n];
            if (cgi_read_element_interpolation(&family->elementinterpolations[n])) {
                CGNS_FREE(id);
                return CG_ERROR;
            }
        }
        CGNS_FREE(id);
        /* Check Uniqueness of the ElementInterpolation_t nodes */
        for (n=0; n<family->nelementinterpolation; n++) {
            for (m=0; m<family->nelementinterpolation; m++) {
              if (n != m) {
                  if (family->elementinterpolations[n].type == family->elementinterpolations[m].type) {
                      cgi_error("Only a single ElementInterpolation_t node per Element_t is allowed.");
                      return CG_ERROR;
                  }
              }
            }
        }
    }
    /* CPEX 045 */
    /* SolutionInterpolation_t*/
    if (cgi_get_nodes(family->id, "SolutionInterpolation_t", &family->nsolutioninterpolation, &id)) return CG_ERROR;
    if (family->nsolutioninterpolation>0) {
        int m;
         /* read & save ElementInterpolation_t */
        family->solutioninterpolations = CGNS_NEW(cgns_solutionInterpolation, family->nsolutioninterpolation);
        if (family->solutioninterpolations == NULL) {
            family->nsolutioninterpolation = 0;
            CGNS_FREE(id);
            return CG_ERROR;
        }
        for (n=0; n<family->nsolutioninterpolation; n++) {
            family->solutioninterpolations[n].id = id[n];
            if (cgi_read_solution_interpolation(&family->solutioninterpolations[n])) {
                CGNS_FREE(id);
                return CG_ERROR;
            }
        }
        CGNS_FREE(id);
        /* Check uniqueness of the (basic type, p, q) key, the same rule
         * cg_solution_interpolation_write() enforces.  The reader has already
         * normalised each stored tag to its basic type, so two nodes written
         * as QUAD_4 and QUAD_9 at the same degrees collide here. */
        for (n=0; n<family->nsolutioninterpolation; n++) {
            const cgns_solutionInterpolation *a = &family->solutioninterpolations[n];
            for (m=n+1; m<family->nsolutioninterpolation; m++) {
                const cgns_solutionInterpolation *b = &family->solutioninterpolations[m];
                if (a->type == b->type &&
                    a->spatialDegree  == b->spatialDegree &&
                    a->temporalDegree == b->temporalDegree) {
                    cgi_error("SolutionInterpolation_t nodes '%s' and '%s' under "
                              "Family_t '%s' both define (%s, %d, %d); only one "
                              "SolutionInterpolation_t is allowed per (basic "
                              "ElementType_t, SpatialDegree, TemporalDegree)",
                              a->name, b->name, family->name,
                              cg_ElementTypeName(a->type), a->spatialDegree,
                              a->temporalDegree);
                    return CG_ERROR;
                }
            }
        }
        
    }
    
    
    return CG_OK;
}

int cgi_read_family_dataset(int in_link, double parent_id, int *ndataset,
                            cgns_dataset **pdataset)
{
    int n, i, nnod, linked;
    double *id, *ids;
    char_33 name;
    char *string_data;
    int modified = 0;
    cgns_dataset *dataset;

     /* FamilyBCDataSet_t */
    if (cgi_get_nodes(parent_id, "FamilyBCDataSet_t", ndataset, &id))
        return CG_ERROR;

     /* if not found, check for BCDataSet_t (pre 3.1.3) */
    if (*ndataset <= 0) {
        if (cgi_get_nodes(parent_id, "BCDataSet_t", ndataset, &id))
            return CG_ERROR;
        modified = (cg->filetype != CG_FILE_ADF2);
    }
    if (*ndataset <= 0) {
        *pdataset = NULL;
        return CG_OK;
    }
    dataset = CGNS_NEW(cgns_dataset, (*ndataset));
    if (dataset == NULL) {
        *ndataset = 0;
        CGNS_FREE(id);
        return CG_ERROR;
    }
    *pdataset = dataset;

    for (n = 0; n < *ndataset; n++) {
        dataset[n].id = id[n];
        dataset[n].link = cgi_read_link(id[n]);
        dataset[n].in_link = in_link;
        linked = dataset[n].link ? 1 : in_link;

        if (cgi_read_string(dataset[n].id, dataset[n].name, &string_data) ||
            cgi_BCType(string_data, &dataset[n].type)) return CG_ERROR;
        CGNS_FREE(string_data);

     /* Descriptor_t, DataClass_t, DimensionalUnits_t */
        if (cgi_read_DDD(linked, dataset[n].id, &dataset[n].ndescr,
            &dataset[n].descr, &dataset[n].data_class,
            &dataset[n].units)) return CG_ERROR;

     /* ReferenceState_t */
        if (cgi_read_state(linked, dataset[n].id, &dataset[n].state))
            return CG_ERROR;

     /* BCData_t */
        dataset[n].dirichlet = dataset[n].neumann = NULL;
        if (cgi_get_nodes(dataset[n].id, "BCData_t", &nnod, &ids)) return CG_ERROR;
        if (nnod > 0) {
            for (i = 0; i < nnod; i++) {
                /* Name */
                if (cgio_get_name(cg->cgio, ids[i], name)) {
                    cg_io_error("cgio_get_name");
                    return CG_ERROR;
                }
                if (strcmp(name, "DirichletData")==0) {
                    if (dataset[n].dirichlet!=0) {
                        cgi_error("Dirichet Data defined more than once...");
                        return CG_ERROR;
                    }
                    dataset[n].dirichlet=CGNS_NEW(cgns_bcdata, 1);
                    if (dataset[n].dirichlet == NULL) {
                        CGNS_FREE(ids);
                        return CG_ERROR;
                    }
                    dataset[n].dirichlet->id = ids[i];
                    dataset[n].dirichlet->link = cgi_read_link(ids[i]);
                    dataset[n].dirichlet->in_link = linked;
                    strcpy(dataset[n].dirichlet->name,"DirichletData");
                    if (cgi_read_bcdata(dataset[n].dirichlet)) return CG_ERROR;
                } else if (strcmp(name, "NeumannData")==0) {
                    if (dataset[n].neumann!=0) {
                        cgi_error("Neumann Data defined more than once...");
                        return CG_ERROR;
                    }
                    dataset[n].neumann=CGNS_NEW(cgns_bcdata, 1);
                    if (dataset[n].neumann == NULL) {
                        CGNS_FREE(ids);
                        return CG_ERROR;
                    }

                    dataset[n].neumann->id = ids[i];
                    dataset[n].neumann->link = cgi_read_link(ids[i]);
                    dataset[n].neumann->in_link = linked;
                    strcpy(dataset[n].neumann->name,"NeumannData");
                    if (cgi_read_bcdata(dataset[n].neumann)) return CG_ERROR;
                }
            }
            CGNS_FREE(ids);
        }

        /* UserDefinedData_t */
        if (cgi_read_user_data(linked, dataset[n].id,
            &dataset[n].nuser_data, &dataset[n].user_data)) return CG_ERROR;

        /* fix label if needed */
        if (modified && !linked && cg->mode == CG_MODE_MODIFY) {
            if (cgio_set_label(cg->cgio, id[n], "FamilyBCDataSet_t")) {
                cg_io_error("cgio_set_label");
                return CG_ERROR;
            }
        }
    }
    CGNS_FREE(id);

    return CG_OK;
}

/* ** FAMILY TREE ** */
int cgi_read_family_name(int in_link, double parent_id, char_33 parent_name,
                         char_md family_name)
{
    int fam_flag;
    double *id;
    char_33 NodeName;
    char *FamilyName=0;     /* allocated in cgi_read_node */

    family_name[0]='\0';
    if (cgi_get_nodes(parent_id, "FamilyName_t", &fam_flag, &id)) return CG_ERROR;
    if (fam_flag==1) {

        if (cg->version>1200) {

         /* FamilyName in data field of the ADF node */
            if (cgi_read_string(id[0], NodeName, &FamilyName)) return CG_ERROR;
            snprintf(family_name, CG_FULL_PATH_BUFFER_SIZE, "%s", FamilyName);
            if (FamilyName) CGNS_FREE(FamilyName);

        } else {
         /* FamilyName is the ADF node name */
            if (cgio_get_name(cg->cgio, id[0], family_name)) {
                cg_io_error("cgio_get_name");
                return CG_ERROR;
            }
            /* update version */
            if (cg->mode == CG_MODE_MODIFY && !in_link) {
                double dummy_id;
                cgsize_t len = (cgsize_t)strlen(family_name);
                if (cgi_delete_node(parent_id, id[0])) return CG_ERROR;
                if (cgi_new_node(parent_id, "FamilyName", "FamilyName_t",
                    &dummy_id, "C1", 1, &len, (void *)family_name))
                    return CG_ERROR;
            }
        }
        CGNS_FREE(id);

    } else if (fam_flag<0 || fam_flag>1) {
        cgi_error("Family name defined incorrectly under '%s',",parent_name);
        return CG_ERROR;
    }
    return CG_OK;
}

int cgi_read_zcoor(int in_link, double parent_id, int *nzcoor, cgns_zcoor **zcoor)
{
    double *idg, *id;
    int g, z, n, linked;
    cgsize_t DataSize[3];

    if (cgi_get_nodes(parent_id, "GridCoordinates_t", nzcoor, &idg)) return CG_ERROR;
    if ((*nzcoor)<=0) return CG_OK;

    zcoor[0] = CGNS_NEW(cgns_zcoor, (*nzcoor));
    if (zcoor[0] == NULL) {
        (*nzcoor) = 0;
        CGNS_FREE(idg);
        return CG_ERROR;
    }

    for (g=0; g<(*nzcoor); g++) {
        zcoor[0][g].id = idg[g];
        zcoor[0][g].link = cgi_read_link(idg[g]);
        zcoor[0][g].in_link = in_link;
        linked = zcoor[0][g].link ? 1 : in_link;

         /* Name */
        if (cgio_get_name(cg->cgio, zcoor[0][g].id, zcoor[0][g].name)) {
            cg_io_error("cgio_get_name");
            return CG_ERROR;
        }

         /* Rind Planes */
        if (cgi_read_rind(zcoor[0][g].id, &zcoor[0][g].rind_planes)) return CG_ERROR;

         /* Assume that the coordinates are always at the node */
        if (cgi_datasize(Idim, CurrentDim, CGNS_ENUMV(Vertex), zcoor[0][g].rind_planes,
            DataSize)) return CG_ERROR;

         /* DataArray_t */
        if (cgi_get_nodes(zcoor[0][g].id, "DataArray_t", &zcoor[0][g].ncoords,
            &id)) return CG_ERROR;
        if (zcoor[0][g].ncoords > 0) {
            zcoor[0][g].coord = CGNS_NEW(cgns_array, zcoor[0][g].ncoords);
            if (zcoor[0][g].coord == NULL) {
                zcoor[0][g].ncoords = 0;
                CGNS_FREE(id);
                CGNS_FREE(idg);
                return CG_ERROR;

            }
            for (z=0; z<zcoor[0][g].ncoords; z++) {
                zcoor[0][g].coord[z].id = id[z];
                zcoor[0][g].coord[z].link = cgi_read_link(id[z]);
                zcoor[0][g].coord[z].in_link = linked;
                if (cgi_read_array(&zcoor[0][g].coord[z],"GridCoordinates_t",
                    zcoor[0][g].id)) return CG_ERROR;

                 /* check data */
                if (zcoor[0][g].coord[z].data_dim != Idim) {
                    cgi_error("Wrong number of dimension in DataArray %s",zcoor[0][g].coord[z].name);
                    return CG_ERROR;
                }
                for (n=0; n<Idim; n++) {
                    if (zcoor[0][g].coord[z].dim_vals[n] != DataSize[n]) {
                        cgi_error("Invalid coordinates array dimension");
                        return CG_ERROR;
                    }
                }
                if (strcmp(zcoor[0][g].coord[z].data_type,"R4") &&
                    strcmp(zcoor[0][g].coord[z].data_type,"R8")) {
                    cgi_error("Datatype %s not supported for coordinates",zcoor[0][g].coord[z].data_type);
                    return CG_ERROR;
                }
            }
            CGNS_FREE(id);
        }

         /* Descriptor_t, DataClass_t, DimensionalUnits_t */
        if (cgi_read_DDD(linked, zcoor[0][g].id, &zcoor[0][g].ndescr,
            &zcoor[0][g].descr, &zcoor[0][g].data_class, &zcoor[0][g].units))
            return CG_ERROR;

         /* UserDefinedData_t */
        if (cgi_read_user_data(linked, zcoor[0][g].id, &zcoor[0][g].nuser_data,
            &zcoor[0][g].user_data)) return CG_ERROR;

    }
    CGNS_FREE(idg);

    return CG_OK;
}

int cgi_read_section(int in_link, double parent_id, int *nsections,
                     cgns_section **section)
{
    double *id, *idi;
    int n, i, linked;
    int ndim, nchild, changed;
    int npe;
    int *edata;
    CGNS_ENUMT(ElementType_t) el_type;
    char_33 data_type, temp_name;
    void *vdata;
    cgsize_t pdata_cnt, nelements, dim_vals[12];

    if (cgi_get_nodes(parent_id, "Elements_t", nsections, &id)) return CG_ERROR;
    if (*nsections<=0) {
        section[0] = 0;
        return CG_OK;
    }

    section[0] = CGNS_NEW(cgns_section, (*nsections));
    if (section[0] == NULL) {
        (*nsections) = 0;
        CGNS_FREE(id);
        return CG_ERROR;
    }
    for (n=0; n<(*nsections); n++) {
        section[0][n].id = id[n];
        section[0][n].link = cgi_read_link(id[n]);
        section[0][n].in_link = in_link;
        linked = section[0][n].link ? 1 : in_link;

     /* Elements_t */
        if (cgi_read_node(section[0][n].id, section[0][n].name, data_type,
                &ndim, dim_vals, &vdata, READ_DATA)) {
            cgi_error("Error reading Elements_t node");
            return CG_ERROR;
        }

     /* verify data read */
        if (strcmp(data_type,"I4")!=0) {
            cgi_error("Unsupported data type for Elements_t node %s= %s",
                   section[0][n].name, data_type);
            return CG_ERROR;
        }
        if (ndim!=1) {
            cgi_error("Wrong number of dimension for Elements_t node '%s'.",
                section[0][n].name);
            return CG_ERROR;
        }
        if (dim_vals[0]!=2) {
            cgi_error("Wrong dimension value for Elements_t node '%s'.",
                 section[0][n].name);
            return CG_ERROR;
        }
        edata = (int *)vdata;
        el_type = (CGNS_ENUMT(ElementType_t))edata[0];
        /* additional element types added in 3 */
        changed = 0;
        if (cg->version < 3100) {
            if (cg->version < 3000) {
                if (el_type > CGNS_ENUMV(MIXED)) {
                    cgi_error("Element Type %s not supported in:'%s'",
                        cg_ElementTypeName(el_type), section[0][n].name);
                    return CG_ERROR;
                }
            }
            /* reordered in 3.1 */
            else if (el_type > CGNS_ENUMV(PYRA_5) &&
                     el_type < CGNS_ENUMV(NGON_n)) {
                if (el_type == CGNS_ENUMV(PYRA_14))
                    el_type = CGNS_ENUMV(PYRA_13);
                else
                    el_type--;
                changed++;
            }
        }
        section[0][n].el_type = el_type;
        section[0][n].el_bound = edata[1];
        CGNS_FREE(vdata);

        if (INVALID_ENUM(el_type,NofValidElementTypes)) {
            cgi_error("Invalid Element Type for Elements_t :'%s'",
                section[0][n].name);
            return CG_ERROR;
        }

     /* Descriptor_t */
        if (cgi_get_nodes(section[0][n].id, "Descriptor_t",
            &section[0][n].ndescr, &idi)) return CG_ERROR;
        if (section[0][n].ndescr>0) {
            section[0][n].descr = CGNS_NEW(cgns_descr, section[0][n].ndescr);
            if (section[0][n].descr == NULL) {
                section[0][n].ndescr = 0;
                CGNS_FREE(idi);
                return CG_ERROR;
            }
            for (i=0; i<section[0][n].ndescr; i++) {
                section[0][n].descr[i].id = idi[i];
                section[0][n].descr[i].link = cgi_read_link(idi[i]);
                section[0][n].descr[i].in_link = linked;
                if (cgi_read_string(idi[i], section[0][n].descr[i].name,
                    &section[0][n].descr[i].text)) return CG_ERROR;
            }
            CGNS_FREE(idi);
        }

     /* IndexRange_t */
        if (cgi_get_nodes(section[0][n].id, "IndexRange_t", &nchild, &idi))
            return CG_ERROR;
        if (nchild==1) {
            if (cgi_read_node(idi[0], temp_name, data_type, &ndim, dim_vals,
                    &vdata, READ_DATA)) {
                cgi_error("Error reading element range");
                return CG_ERROR;
            }
        } else {
            cgi_error("Error exit: ElementRange incorrectly defined");
            return CG_ERROR;
        }
        if (nchild) CGNS_FREE(idi);

     /* verify that the name matches the type intended */
        if (strcmp(temp_name,"ElementRange")) {
            cgi_error("Invalid point set type: '%s'",temp_name);
            return CG_ERROR;
        }
     /* verify dimension vector */
        if (ndim!=1 || dim_vals[0]!=2) {
            cgi_error("Invalid dimensions in definition of ElementRange");
            return CG_ERROR;
        }

     /* nelements */
        if (0 == strcmp(data_type, "I8")) {
            cglong_t *data = (cglong_t *)vdata;
#if CG_SIZEOF_SIZE == 32
            if (cgio_check_dimensions(ndim, data)) {
                cg_io_error("cgio_check_dimensions");
                return CG_ERROR;
            }
#endif
            section[0][n].range[0] = (cgsize_t)data[0];
            section[0][n].range[1] = (cgsize_t)data[1];
        }
        else if (0 == strcmp(data_type, "I4")) {
            int *data = (int *)vdata;
            section[0][n].range[0] = (cgsize_t)data[0];
            section[0][n].range[1] = (cgsize_t)data[1];
        }
        else {
            cgi_error("Data type %s not supported for ElementRange", data_type);
            return CG_ERROR;
        }
        nelements = section[0][n].range[1] - section[0][n].range[0] + 1;
        CGNS_FREE(vdata);

     /* rind elements */
        if (cgi_read_rind(section[0][n].id, &section[0][n].rind_planes))
            return CG_ERROR;

     /* initialize */
        section[0][n].connect = 0;
        section[0][n].parelem = 0;
        section[0][n].parface = 0;

     /* DataArray_t:  ElementConnectivity & ParentData DataArray_t */
        if (cgi_get_nodes(section[0][n].id, "DataArray_t", &nchild, &idi))
            return CG_ERROR;
        for (i=0; i<nchild; i++) {
            if (cgio_get_name(cg->cgio, idi[i], temp_name)) {
                cg_io_error("cgio_get_name");
                return CG_ERROR;
            }

         /* ElementConnectivity */
            if (strcmp(temp_name,"ElementConnectivity")==0) {
                if (section[0][n].connect) {
                    cgi_error("Error:  ElementConnectivity defined more than once");
                    return CG_ERROR;
                }
                section[0][n].connect = CGNS_NEW(cgns_array, 1);
                if (section[0][n].connect == NULL) {
                    CGNS_FREE(idi);
                    return CG_ERROR;
                }
                section[0][n].connect->id = idi[i];
                section[0][n].connect->link = cgi_read_link(idi[i]);
                section[0][n].connect->in_link = linked;
                if (cgi_read_array(section[0][n].connect, "Elements_t",
                    section[0][n].id)) return CG_ERROR;

             /* check data */
                if (strcmp(section[0][n].connect->data_type,"I4") &&
                    strcmp(section[0][n].connect->data_type,"I8")) {
                    cgi_error("Datatype %s not supported for element connectivity",
                        section[0][n].connect->data_type);
                    return CG_ERROR;
                }
                if (cg_npe(section[0][n].el_type, &npe)) return CG_ERROR;

                if (cg->version <= 1100) {
                    if (section[0][n].connect->dim_vals[0] != npe ||
                        section[0][n].connect->dim_vals[1] != nelements ||
                        section[0][n].connect->data_dim != 2 ) {
                        cgi_error("Error exit:  Element connectivity incorrectly defined");
                        return CG_ERROR;
                    }
                 /* Rewrite with new data array parameters starting with version 1200 */
                    section[0][n].connect->data_dim = 1;
                    section[0][n].connect->dim_vals[0] = npe*nelements;
                    section[0][n].connect->dim_vals[1] = 0;
                    if (cg->mode == CG_MODE_MODIFY && !linked) {
                        /* read the data into memory */
                        if (cgi_read_node(section[0][n].connect->id,
                                section[0][n].connect->name,
                                section[0][n].connect->data_type,
                                &ndim, dim_vals, &vdata, READ_DATA)) return CG_ERROR;
                        if (cgio_set_dimensions(cg->cgio,
                                section[0][n].connect->id, "I4",
                                1, section[0][n].connect->dim_vals)) {
                            cg_io_error("cgio_set_dimensions");
                            return CG_ERROR;
                        }
                        if (cgio_write_all_data(cg->cgio,
                                section[0][n].connect->id, vdata)) {
                            cg_io_error("cgio_write_all_data");
                            return CG_ERROR;
                        }
                        CGNS_FREE(vdata);
                    }

                } else if (cg->version < 3100) {
                    cgsize_t size, *elem_data = 0;
                    int modified = 0;
                    if (section[0][n].el_type == CGNS_ENUMV(MIXED)) {
                        int ne;
                        cgsize_t total = section[0][n].connect->dim_vals[0];
                        if (cgi_check_node_data_size(section[0][n].connect->id,
                                CG_SIZE_DATATYPE, total)) return CG_ERROR;
                        elem_data = CGNS_NEW(cgsize_t, total);
                        if (elem_data == NULL) return CG_ERROR;
                        if (cgi_read_int_data(section[0][n].connect->id,
                                section[0][n].connect->data_type,
                                total, elem_data)) {
                            CGNS_FREE(elem_data);
                            return CG_ERROR;
                        }
                        for (size = 0, ne = 0; ne < nelements; ne++) {
                            if (size >= total) {
                                cgi_error("Error exit: MIXED element connectivity too short");
                                CGNS_FREE(elem_data);
                                return CG_ERROR;
                            }
                            el_type = (CGNS_ENUMT(ElementType_t))elem_data[size];
                            if (cg->version < 3000) {
                                if (el_type > CGNS_ENUMV(MIXED)) {
                                    modified++;
                                    el_type++;
                                    elem_data[size] = el_type;
                                }
                            }
                            else {
                                if (el_type > CGNS_ENUMV(PYRA_5) &&
                                    el_type < CGNS_ENUMV(NGON_n)) {
                                    if (el_type == CGNS_ENUMV(PYRA_14))
                                        el_type = CGNS_ENUMV(PYRA_13);
                                    else
                                        el_type--;
                                    modified++;
                                    elem_data[size] = el_type;
                                }
                            }
                            if (el_type > CGNS_ENUMV(NGON_n))
                                npe = el_type - CGNS_ENUMV(NGON_n);
                            else
                                cg_npe (el_type, &npe);
                            if (npe <= 0) {
                                cgi_error("Error exit: invalid element type in MIXED elements");
                                CGNS_FREE(elem_data);
                                return CG_ERROR;
                            }
                            size += (npe + 1);
                        }
                        if (!modified) {
                            CGNS_FREE(elem_data);
                            elem_data = 0;
                        }
                    }
                    size = cgi_element_data_size(section[0][n].el_type,
                                                 nelements, elem_data, NULL);
                    if (size < 0) return CG_ERROR;
                    /* size may be zero, since elements not read */
                    if ((size && section[0][n].connect->dim_vals[0] != size) ||
                        section[0][n].connect->data_dim != 1) {
                        cgi_error("Error exit:  Element connectivity incorrectly defined");
                        return CG_ERROR;
                    }
                    /* rewrite if needed */
                    if ((changed || modified) &&
                        cg->mode == CG_MODE_MODIFY && !linked) {
                        if (changed) {
                            dim_vals[0] = (cgsize_t)section[0][n].el_type;
                            dim_vals[1] = (cgsize_t)section[0][n].el_bound;
                            if (cgio_write_all_data(cg->cgio,
                                    section[0][n].id, dim_vals)) {
                                cg_io_error("cgio_write_all_data");
                                return CG_ERROR;
                            }
                            changed = 0;
                        }
                        if (modified) {
                            if (strcmp(section[0][n].connect->data_type, CG_SIZE_DATATYPE)) {
                                if (cgio_set_dimensions(cg->cgio,
                                        section[0][n].connect->id, CG_SIZE_DATATYPE,
                                        1, section[0][n].connect->dim_vals)) {
                                    cg_io_error("cgio_set_dimensions");
                                    return CG_ERROR;
                                }
                                strcpy(section[0][n].connect->data_type, CG_SIZE_DATATYPE);
                            }
                            if (cgio_write_all_data(cg->cgio,
                                    section[0][n].connect->id, elem_data)) {
                                cg_io_error("cgio_write_all_data");
                                return CG_ERROR;
                            }
                            CGNS_FREE(elem_data);
                            elem_data = 0;
                        }
                    }
                    if (elem_data) {
                        strcpy(section[0][n].connect->data_type, CG_SIZE_DATATYPE);
                        section[0][n].connect->data = (void *)elem_data;
                    }
                }
                if (cg->version < 4000 && cg->version != 3400) {
                    cgsize_t size, *elem_data = 0;
                    if (section[0][n].el_type == CGNS_ENUMV(NGON_n) ||
                        section[0][n].el_type == CGNS_ENUMV(NFACE_n) ) {
                        cgsize_t size_offset, size_connect;
                        cgsize_t *connect_offset = 0;
                        cgsize_t *connect_new = 0;
                        cgsize_t ne;

                        cgsize_t total = section[0][n].connect->dim_vals[0];
                        /* each element stores at least its count */
                        if (nelements < 0 || nelements > total) {
                            cgi_error("Error exit:  Element connectivity incorrectly defined");
                            return CG_ERROR;
                        }
                        if (cgi_check_node_data_size(section[0][n].connect->id,
                                CG_SIZE_DATATYPE, total)) return CG_ERROR;
                        elem_data = CGNS_NEW(cgsize_t, total);
                        if (elem_data == NULL) return CG_ERROR;
                        if (cgi_read_int_data(section[0][n].connect->id,
                                section[0][n].connect->data_type,
                                total, elem_data)) {
                            CGNS_FREE(elem_data);
                            return CG_ERROR;
                        }
                        size_offset = nelements +1;
                        connect_offset = CGNS_NEW(cgsize_t, size_offset);
                        if (connect_offset == NULL) {
                            CGNS_FREE(elem_data);
                            return CG_ERROR;
                        }
                        connect_offset[0] = 0;
                        for (size = 0, size_connect = 0, ne = 0; ne < nelements; ne++) {
                            int idx = 0;
                            npe = (int) elem_data[size++];
                            if (npe < 0 || npe > total - size) {
                                cgi_error("Error exit:  Element connectivity incorrectly defined");
                                CGNS_FREE(elem_data);
                                CGNS_FREE(connect_offset);
                                return CG_ERROR;
                            }
                            connect_offset[ne + 1] = connect_offset[ne] + npe;
                            for (idx = 0; idx < npe; idx++) {
                                elem_data[size_connect] = elem_data[size];
                                size_connect++;
                                size++;
                            }
                        }
                        if (section[0][n].connect_offset) {
                            CGNS_FREE(section[0][n].connect_offset);
                            section[0][n].connect_offset = 0;
                        }
                        section[0][n].connect_offset = CGNS_NEW(cgns_array, 1);
                        if (section[0][n].connect_offset == NULL) {
                            CGNS_FREE(elem_data);
                            CGNS_FREE(connect_offset);
                            return CG_ERROR;
                        }
                        memset(section[0][n].connect_offset, 0, sizeof(cgns_array));
                        strcpy(section[0][n].connect_offset->data_type, CG_SIZE_DATATYPE);
                        strcpy(section[0][n].connect_offset->name, "ElementStartOffset");
                        section[0][n].connect_offset->data_dim = 1;
                        section[0][n].connect_offset->dim_vals[0] = size_offset;
                        section[0][n].connect_offset->data = (void *)connect_offset;

                        if (cg->mode == CG_MODE_MODIFY && !linked) {
                            section[0][n].connect->dim_vals[0] = size_connect;
                            if (cgio_set_dimensions(cg->cgio,
                                section[0][n].connect->id, CG_SIZE_DATATYPE,
                                1, section[0][n].connect->dim_vals)) {
                                cg_io_error("cgio_set_dimensions");
                                return CG_ERROR;
                            }
                            strcpy(section[0][n].connect->data_type, CG_SIZE_DATATYPE);
                            if (cgio_write_all_data(cg->cgio,
                                    section[0][n].connect->id, elem_data)) {
                                cg_io_error("cgio_write_all_data");
                                return CG_ERROR;
                            }
                            CGNS_FREE(elem_data);
                            elem_data = 0;
                            cgi_write_array(section[0][n].id, section[0][n].connect_offset);
                            section[0][n].connect_offset->data = 0;
                            CGNS_FREE(connect_offset);
                            connect_offset = 0;
                        } else {
                            connect_new = CGNS_NEW(cgsize_t, size_connect);
                            if (connect_new == NULL) {
                                CGNS_FREE(elem_data);
                                return CG_ERROR;
                            }
                            memcpy(connect_new, elem_data, size_connect*sizeof(cgsize_t));
                            strcpy(section[0][n].connect->data_type, CG_SIZE_DATATYPE);
                            section[0][n].connect->dim_vals[0] = size_connect;
                            section[0][n].connect->data = (void *) connect_new;
                            CGNS_FREE(elem_data);
                            elem_data = 0;
                        }
                    }
                    if (section[0][n].el_type == CGNS_ENUMV(MIXED)) {
                        cgsize_t size_offset;
                        cgsize_t *elem_offset = 0;
                        int ne;
                        cgsize_t total = section[0][n].connect->dim_vals[0];
                        /* each element stores at least its type */
                        if (nelements < 0 || nelements > total) {
                            cgi_error("Error exit:  Element connectivity incorrectly defined");
                            return CG_ERROR;
                        }
                        if (cgi_check_node_data_size(section[0][n].connect->id,
                                CG_SIZE_DATATYPE, total)) return CG_ERROR;
                        elem_data = CGNS_NEW(cgsize_t, total);
                        if (elem_data == NULL) return CG_ERROR;
                        if (cgi_read_int_data(section[0][n].connect->id,
                                section[0][n].connect->data_type,
                                total, elem_data)) {
                            CGNS_FREE(elem_data);
                            return CG_ERROR;
                        }
                        size_offset = nelements +1;
                        elem_offset = CGNS_NEW(cgsize_t, size_offset);
                        if (elem_offset == NULL) {
                            CGNS_FREE(elem_data);
                            return CG_ERROR;
                        }
                        elem_offset[0] = 0;
                        for (size = 0, ne = 0; ne < nelements; ne++) {
                            if (size < total &&
                                elem_data[size] > CGNS_ENUMV(NGON_n))
                                npe = (int)(elem_data[size] - CGNS_ENUMV(NGON_n));
                            else if (size < total)
                                cg_npe((CGNS_ENUMT(ElementType_t))elem_data[size], &npe);
                            if (size >= total || npe < 0 || npe >= total - size) {

                                cgi_error("Error exit:  Element connectivity incorrectly defined");
                                CGNS_FREE(elem_data);
                                CGNS_FREE(elem_offset);
                                return CG_ERROR;
                            }
                            elem_offset[ne + 1] = elem_offset[ne] + (npe + 1);
                            size += (npe + 1);
                        }
                        CGNS_FREE(elem_data);
                        elem_data = 0;
                        /* check */
                        if (section[0][n].connect_offset) {
                            CGNS_FREE(section[0][n].connect_offset);
                            section[0][n].connect_offset = 0;
                        }
                        section[0][n].connect_offset = CGNS_NEW(cgns_array, 1);
                        if (section[0][n].connect_offset == NULL) {
                            CGNS_FREE(elem_offset);
                            return CG_ERROR;
                        }
                        memset(section[0][n].connect_offset, 0, sizeof(cgns_array));
                        strcpy(section[0][n].connect_offset->data_type, CG_SIZE_DATATYPE);
                        strcpy(section[0][n].connect_offset->name, "ElementStartOffset");
                        section[0][n].connect_offset->data_dim = 1;
                        section[0][n].connect_offset->dim_vals[0] = size_offset;
                        section[0][n].connect_offset->data = (void *)elem_offset;

                        if (cg->mode == CG_MODE_MODIFY && !linked) {
                            cgi_write_array(section[0][n].id, section[0][n].connect_offset);
                            section[0][n].connect_offset->data = 0;
                            CGNS_FREE(elem_offset);
                            elem_offset = 0;
                        }
                    }
                }

            } else if (strcmp(temp_name,"ElementStartOffset")==0) {
                if (section[0][n].connect_offset) {
                    cgi_error("Error:  ElementStartOffset defined more than once");
                    return CG_ERROR;
                }
                section[0][n].connect_offset = CGNS_NEW(cgns_array, 1);
                if (section[0][n].connect_offset == NULL) {
                    CGNS_FREE(idi);
                    return CG_ERROR;
                }
                section[0][n].connect_offset->id = idi[i];
                section[0][n].connect_offset->link = cgi_read_link(idi[i]);
                section[0][n].connect_offset->in_link = linked;
                if (cgi_read_array(section[0][n].connect_offset, "Elements_t",
                    section[0][n].id)) return CG_ERROR;
                /* check data */
                if (strcmp(section[0][n].connect_offset->data_type,"I4") &&
                    strcmp(section[0][n].connect_offset->data_type,"I8")) {
                    cgi_error("Datatype %s not supported for element 'ElementStartOffset'",
                        section[0][n].connect_offset->data_type);
                    return CG_ERROR;
                }
            } else if (strcmp(temp_name,"ParentData")==0) {
                if (section[0][n].parelem) {
                    cgi_error("Error:  Element ParentData defined more than once");
                    return CG_ERROR;
                }
                section[0][n].parelem = CGNS_NEW(cgns_array, 1);
                if (section[0][n].parelem == NULL) {
                    CGNS_FREE(idi);
                    return CG_ERROR;
                }
                section[0][n].parelem->id = idi[i];
                section[0][n].parelem->link = cgi_read_link(idi[i]);
                section[0][n].parelem->in_link = linked;
                if (cgi_read_array(section[0][n].parelem, "Elements_t",
                    section[0][n].id)) return CG_ERROR;

                /* check data */
                if (strcmp(section[0][n].parelem->data_type,"I4") &&
                    strcmp(section[0][n].parelem->data_type,"I8")) {
                    cgi_error("Datatype %s not supported for element 'ParentData'",
                        section[0][n].parelem->data_type);
                    return CG_ERROR;
                }
                if(section[0][n].parelem->range[0] > 0 &&
                    section[0][n].parelem->range[1] > 0)
                    pdata_cnt = section[0][n].parelem->range[1] -
                            section[0][n].parelem->range[0] + 1;
                else
                    pdata_cnt = nelements;

                if (section[0][n].parelem->dim_vals[0] != pdata_cnt ||
                    section[0][n].parelem->dim_vals[1] != 4 ||
                    section[0][n].parelem->data_dim != 2 ) {
                    cgi_error("Error exit:  Element 'ParentData' incorrectly defined");
                    return CG_ERROR;
                }

            } else if (strcmp(temp_name,"ParentElements")==0) {
                if (section[0][n].parelem) {
                    cgi_error("Error:  Element ParentElements defined more than once");
                    return CG_ERROR;
                }
                section[0][n].parelem = CGNS_NEW(cgns_array, 1);
                if (section[0][n].parelem == NULL) {
                    CGNS_FREE(idi);
                    return CG_ERROR;
                }
                section[0][n].parelem->id = idi[i];
                section[0][n].parelem->link = cgi_read_link(idi[i]);
                section[0][n].parelem->in_link = linked;
                if (cgi_read_array(section[0][n].parelem, "Elements_t",
                    section[0][n].id)) return CG_ERROR;

                /* check data */
                if (strcmp(section[0][n].parelem->data_type,"I4") &&
                    strcmp(section[0][n].parelem->data_type,"I8")) {
                    cgi_error("Datatype %s not supported for element 'ParentElements'",
                        section[0][n].parelem->data_type);
                    return CG_ERROR;
                }
                if(section[0][n].parelem->range[0] > 0 &&
                    section[0][n].parelem->range[1] > 0)
                    pdata_cnt = section[0][n].parelem->range[1] -
                            section[0][n].parelem->range[0] + 1;
                else
                    pdata_cnt = nelements;

                if (section[0][n].parelem->dim_vals[0] != pdata_cnt ||
                    section[0][n].parelem->dim_vals[1] != 2 ||
                    section[0][n].parelem->data_dim != 2 ) {
                    cgi_error("Error exit:  Element 'ParentElements' incorrectly defined");
                    return CG_ERROR;
                }
            } else if (strcmp(temp_name,"ParentElementsPosition")==0) {
                if (section[0][n].parface) {
                    cgi_error("Error:  Element ParentElementsPosition defined more than once");
                    return CG_ERROR;
                }
                section[0][n].parface = CGNS_NEW(cgns_array, 1);
                if (section[0][n].parface == NULL) {
                    CGNS_FREE(idi);
                    return CG_ERROR;
                }
                section[0][n].parface->id = idi[i];
                section[0][n].parface->link = cgi_read_link(idi[i]);
                section[0][n].parface->in_link = linked;
                if (cgi_read_array(section[0][n].parface, "Elements_t",
                    section[0][n].id)) return CG_ERROR;

                /* check data */
                if (strcmp(section[0][n].parface->data_type,"I4") &&
                    strcmp(section[0][n].parface->data_type,"I8")) {
                    cgi_error("Datatype %s not supported for element 'ParentElementsPosition'",
                        section[0][n].parelem->data_type);
                    return CG_ERROR;
                }
                if(section[0][n].parface->range[0] > 0 &&
                    section[0][n].parface->range[1] > 0)
                    pdata_cnt = section[0][n].parface->range[1] -
                            section[0][n].parface->range[0] + 1;
                else
                    pdata_cnt = nelements;

                if (section[0][n].parface->dim_vals[0] != pdata_cnt ||
                    section[0][n].parface->dim_vals[1] != 2 ||
                    section[0][n].parface->data_dim != 2 ) {
                    cgi_error("Error exit:  Element 'ParentElementsPosition' incorrectly defined");
                    return CG_ERROR;
                }
            }
        }   /* loop through DataArray_t */
/* check
        cgi_array_print("connect",section[0][n].connect);
        if (section[0][n].parent) cgi_array_print("parent",section[0][n].parent);
*/
        if (nchild) CGNS_FREE(idi);
        if (section[0][n].connect == 0) {
            cgi_error("Error exit: ElementConnectivity undefined in Element_t node '%s'.",
                section[0][n].name);
            return CG_ERROR;
        }

     /* UserDefinedData_t */
        if (cgi_read_user_data(linked, section[0][n].id,
            &section[0][n].nuser_data, &section[0][n].user_data)) return CG_ERROR;

	if (section[0][n].parelem != NULL &&
	    0 == strcmp(section[0][n].parelem->name, "ParentData") &&
            cg->mode == CG_MODE_MODIFY && !linked &&
            cg->filetype != CG_FILE_ADF2) {
	    void *pardata;
	    pdata_cnt = section[0][n].parelem->dim_vals[0];
	    strcpy(data_type, section[0][n].parelem->data_type);
	    /* the node holds pdata_cnt x 4 values, checked above */
	    if (pdata_cnt > CG_MAX_INT32 ||
	        cgi_check_node_data_size(section[0][n].parelem->id, data_type,
	                                 pdata_cnt * 4))
	        return CG_ERROR;
	    if (0 == strcmp(data_type, "I8")) {
	        pardata = malloc((size_t)(pdata_cnt * 4 * sizeof(cglong_t)));
		vdata = (void *)(((cglong_t *)pardata) + (pdata_cnt * 2));
	    } else {
	        pardata = malloc((size_t)(pdata_cnt * 4 * sizeof(int)));
		vdata = (void *)(((int *)pardata) + (pdata_cnt * 2));
	    }
	    if (pardata == NULL) {
		cgi_error("malloc failed for ParentData conversion array");
		return CG_ERROR;
	    }
	    if (cgio_read_all_data_type(cg->cgio, section[0][n].parelem->id, data_type, pardata)) {
                cg_io_error("cgio_read_all_data_type");
		free(pardata);
		return CG_ERROR;
	    }
	    if (cgi_delete_node(section[0][n].id, section[0][n].parelem->id)) {
		free(pardata);
		return CG_ERROR;
	    }

	    memset(section[0][n].parelem, 0, sizeof(cgns_array));
            strcpy(section[0][n].parelem->data_type, data_type);
            strcpy(section[0][n].parelem->name, "ParentElements");
            section[0][n].parelem->data_dim =2;
            section[0][n].parelem->dim_vals[0]=pdata_cnt;
            section[0][n].parelem->dim_vals[1]=2;
            if (cgi_write_array(section[0][n].id, section[0][n].parelem)) {
                free(pardata);
                return CG_ERROR;
            }
            if (cgio_write_all_data(cg->cgio, section[0][n].parelem->id, pardata)) {
                cg_io_error("cgio_write_all_data");
		free(pardata);
		return CG_ERROR;
	    }


            section[0][n].parface = CGNS_NEW(cgns_array, 1);
            if (section[0][n].parface == NULL) {
                free(pardata);
                return CG_ERROR;
            }
            strcpy(section[0][n].parface->data_type, data_type);

            strcpy(section[0][n].parface->name, "ParentElementsPosition");
            section[0][n].parface->data_dim =2;
            section[0][n].parface->dim_vals[0]=pdata_cnt;
            section[0][n].parface->dim_vals[1]=2;
            if (cgi_write_array(section[0][n].id, section[0][n].parface)) {
                free(pardata);
                return CG_ERROR;
            }
            if (cgio_write_all_data(cg->cgio, section[0][n].parface->id, vdata)) {
                cg_io_error("cgio_write_all_data");
		free(pardata);
		return CG_ERROR;
	    }
	    free(pardata);
	}


    }   /* loop through element sections */
    CGNS_FREE(id);

    return CG_OK;
}

/* CPEX-0045 v4: interpolation metadata is held in a UserDefinedData_t child of
 * FlowSolution_t named "InterpolationMetadata", not among the DataArray_t
 * children.  Every DataArray_t child of a FlowSolution_t is therefore a solution
 * field again, and cg_nfields keeps its established meaning -- no name-based
 * exclusion, and none of the per-file cost of looking for one.
 *
 * Shape validation runs here, at open time, so a malformed node is caught when
 * the file is opened rather than when someone happens to read it.  It works from
 * the structures cgi_read_user_data has already populated, so unlike the v3
 * arrangement it issues no cgio calls of its own. */
/* |E| of a high-order block, the element count CharacteristicLength must
 * cover: the size of the point set, or every cell (element dimension ==
 * CellDimension) of the zone for a whole-zone block.  CG_NODE_NOT_FOUND when
 * the zone has no sections, so there is nothing to compare against. */
int cgi_charlen_block_nelem(const cgns_sol *sol, const cgns_zone *zone,
                            int cell_dim, cgsize_t *nelem)
{
    *nelem = 0;
    if (sol->ptset != NULL) {
        *nelem = sol->ptset->size_of_patch;
        return CG_OK;
    }
    if (zone == NULL || zone->nsections <= 0) return CG_NODE_NOT_FOUND;
    return cgi_ho_zone_ncells(zone, cell_dim, nelem);
}

static int cgi_check_interp_metadata(const cgns_sol *sol, const cgns_zone *zone,
                                     int phys_dim, int cell_dim)
{
    int u, a;

    /* Scoped like the v3-layout rule (cgi_check_charlen_field): on a solution
     * without InterpolationDegrees, a UserDefinedData_t of this name is
     * ordinary user data. */
    if (sol->spatialDegree < 0) return CG_OK;

    for (u = 0; u < sol->nuser_data; u++) {
        const cgns_user_data *ud = &sol->user_data[u];
        const cgns_array *cl = NULL;

        if (strcmp(ud->name, "InterpolationMetadata")) continue;

        for (a = 0; a < ud->narrays; a++) {
            if (0 == strcmp(ud->array[a].name, "CharacteristicLength"))
                cl = &ud->array[a];
            else {
                cgi_error("InterpolationMetadata in FlowSolution '%s' may not "
                          "contain '%s'", sol->name, ud->array[a].name);
                return CG_ERROR;
            }
        }
        if (cl == NULL) {
            cgi_error("InterpolationMetadata in FlowSolution '%s' must contain "
                      "CharacteristicLength", sol->name);
            return CG_ERROR;
        }

        if (strcmp(cl->data_type, "R8")) {
            cgi_error("CharacteristicLength in FlowSolution '%s' must be "
                      "R8, got %s", sol->name, cl->data_type);
            return CG_ERROR;
        }
        if (cl->data_dim != 1 && cl->data_dim != 2) {
            cgi_error("CharacteristicLength in FlowSolution '%s' must have "
                      "rank 1 (isotropic) or 2 (per-axis), got %d",
                      sol->name, cl->data_dim);
            return CG_ERROR;
        }
        if (cl->data_dim == 2 && cl->dim_vals[0] != 1 &&
            cl->dim_vals[0] != (cgsize_t)phys_dim) {
            cgi_error("CharacteristicLength in FlowSolution '%s': nscale must "
                      "be 1 or PhysDim=%d, got %"PRIdCGSIZE,
                      sol->name, phys_dim, cl->dim_vals[0]);
            return CG_ERROR;
        }

        /* Element count must agree with the block (cgi_charlen_block_nelem). */
        {
            cgsize_t nelem = (cl->data_dim == 1) ? cl->dim_vals[0]
                                                 : cl->dim_vals[1];
            cgsize_t want = 0;
            int ier = cgi_charlen_block_nelem(sol, zone, cell_dim, &want);
            if (ier == CG_ERROR) return CG_ERROR;
            if (ier == CG_OK && nelem != want) {
                cgi_error("CharacteristicLength in FlowSolution '%s' covers %"
                          PRIdCGSIZE " elements but the block has %"
                          PRIdCGSIZE, sol->name, nelem, want);
                return CG_ERROR;
            }
        }
    }
    return CG_OK;
}

/* CPEX-0045 DataSize(): the interpolation clause keys on the presence of
 * InterpolationDegrees, not on GridLocation, so that it also governs the
 * CellCenter files of earlier drafts.  A Structured zone has no element list
 * to sum over; InterpolationPoints is rejected there by cgi_check_location,
 * and a stray InterpolationDegrees on one falls back to the v2 rules. */
int cgi_sol_has_ho_basis(const cgns_sol *sol, const cgns_zone *zone)
{
    if (sol == NULL || sol->spatialDegree < 0) return 0;
    if (zone != NULL && zone->type == CGNS_ENUMV(Structured)) return 0;
    return 1;
}

/* CPEX-0045: the Lagrange spaces a point count may identify, for a basic
 * element type at spatial degree p.  The complete space is always admitted;
 * the only incomplete ones are
 *   QUAD edge serendipity, p >= 2:  4p          (QUAD_8, QUAD_12, QUAD_P4_16)
 *   HEXA edge serendipity, p >= 2:  12p - 4     (HEXA_20, HEXA_32, HEXA_44)
 *   HEXA face serendipity, p >= 2:  (p+1)^3 - (p-1)^3   (HEXA_56, HEXA_98;
 *                                   26 at p = 2 has no tag)
 *   PENTA edge serendipity, p = 2:  15          (PENTA_15)
 *   PYRA edge serendipity, p = 2:   13          (PYRA_13)
 * At p = 1 every one of them coincides with the complete space.  Returns 1
 * when n is admitted, 0 otherwise; sets no error. */
int cgi_lagrange_count_admitted(CGNS_ENUMT(ElementType_t) basic, int p,
                                cgsize_t n)
{
    long long P = p, complete;

    if (p < 0 || p > CG_MAX_ORDER) return 0;
    switch (basic) {
    case CGNS_ENUMV(BAR_2):   complete = P + 1; break;
    case CGNS_ENUMV(TRI_3):   complete = (P + 1) * (P + 2) / 2; break;
    case CGNS_ENUMV(QUAD_4):  complete = (P + 1) * (P + 1); break;
    case CGNS_ENUMV(TETRA_4): complete = (P + 1) * (P + 2) * (P + 3) / 6; break;
    case CGNS_ENUMV(PYRA_5):  complete = (P + 1) * (P + 2) * (2 * P + 3) / 6; break;
    case CGNS_ENUMV(PENTA_6): complete = (P + 1) * (P + 1) * (P + 2) / 2; break;
    case CGNS_ENUMV(HEXA_8):  complete = (P + 1) * (P + 1) * (P + 1); break;
    default: return 0;
    }
    if ((long long)n == complete) return 1;
    if (p < 2) return 0;
    switch (basic) {
    case CGNS_ENUMV(QUAD_4):
        return (long long)n == 4 * P;
    case CGNS_ENUMV(HEXA_8):
        return (long long)n == 12 * P - 4 ||
               (long long)n == (P + 1) * (P + 1) * (P + 1) - (P - 1) * (P - 1) * (P - 1);
    case CGNS_ENUMV(PENTA_6):
        return p == 2 && n == 15;
    case CGNS_ENUMV(PYRA_5):
        return p == 2 && n == 13;
    default:
        return 0;
    }
}

/* 1 when et is an incomplete element tag with no defined interpolation space
 * (TRI_9, TRI_12, TETRA_16/22/34, PENTA_24/33/38/66, PYRA_21/29/P4_29/50): an
 * IsoParametric basis does not resolve for such an element.  0 otherwise,
 * including for tags outside the seven families. */
int cgi_iso_tag_undefined(CGNS_ENUMT(ElementType_t) et)
{
    CGNS_ENUMT(ElementType_t) basic;
    int npe = 0;

    if (INVALID_ENUM(et, NofValidElementTypes)) return 0;
    basic = cgi_element_basic_type(et);
    switch (basic) {
    case CGNS_ENUMV(BAR_2):  case CGNS_ENUMV(TRI_3):   case CGNS_ENUMV(QUAD_4):
    case CGNS_ENUMV(TETRA_4): case CGNS_ENUMV(PYRA_5): case CGNS_ENUMV(PENTA_6):
    case CGNS_ENUMV(HEXA_8):
        break;
    default:
        return 0;
    }
    npe = cgi_element_traits[et].npe;
    return !cgi_lagrange_count_admitted(basic, cgi_element_order(et), npe);
}

/* CPEX-0045: which element tags an interpolation node may be keyed by.
 *   - the BAR, TRI, QUAD, TETRA, PYRA, PENTA and HEXA families: any type;
 *   - NGON_n and NFACE_n (polygonal / polyhedral cells): a
 *     SolutionInterpolation_t with CartesianMonomialsPascal only, since they
 *     have no reference element; never an ElementInterpolation_t;
 *   - anything else (MIXED, NODE, Null, UserDefined): never.
 * is_solution selects the SolutionInterpolation_t rule, it is its
 * InterpolationType (ignored otherwise), and node names the node in the error
 * (NULL for a size query).
 * Shared by the writers and the readers so both apply one rule. */
int cgi_check_interp_key(CGNS_ENUMT(ElementType_t) et, int is_solution,
                         CGNS_ENUMT(InterpolationType_t) it, const char *node)
{
    char who[80];
    CGNS_ENUMT(ElementType_t) basic;

    /* node == NULL: a size query, not a node */
    if (node != NULL)
        snprintf(who, sizeof(who), "%s '%s'", is_solution ?
                 "SolutionInterpolation_t" : "ElementInterpolation_t", node);
    else
        snprintf(who, sizeof(who), "%s", is_solution ?
                 "Solution interpolation" : "Element interpolation");

    if (INVALID_ENUM(et, NofValidElementTypes)) {
        cgi_error("%s: invalid element type %d", who, (int)et);
        return CG_ERROR;
    }
    basic = cgi_element_basic_type(et);
    switch (basic) {
    case CGNS_ENUMV(BAR_2):
    case CGNS_ENUMV(TRI_3):
    case CGNS_ENUMV(QUAD_4):
    case CGNS_ENUMV(TETRA_4):
    case CGNS_ENUMV(PYRA_5):
    case CGNS_ENUMV(PENTA_6):
    case CGNS_ENUMV(HEXA_8):
        /* Mesh side: an incomplete tag is allowed only when its node count
         * is an admitted space at the tag's order (TRI_9, TETRA_16, ... have
         * none).  The solution side keys by the basic tag, so the count is
         * checked when its LagrangeControlPoints are written or read. */
        if (!is_solution) {
            int npe = 0, order = cgi_element_order(et);
            if (cg_npe(et, &npe) != CG_OK) return CG_ERROR;
            if (!cgi_lagrange_count_admitted(basic, order, npe)) {
                cgi_error("%s: %s is an incomplete element with no defined "
                          "interpolation space", who, cg_ElementTypeName(et));
                return CG_ERROR;
            }
        }
        return CG_OK;
    case CGNS_ENUMV(NGON_n):
    case CGNS_ENUMV(NFACE_n):
        if (is_solution && it == CGNS_ENUMV(CartesianMonomialsPascal))
            return CG_OK;
        if (is_solution)
            cgi_error("%s: %s supports only CartesianMonomialsPascal, not %s",
                      who, cg_ElementTypeName(et), cg_InterpolationTypeName(it));
        else
            cgi_error("%s: %s has no reference element, so no mesh "
                      "interpolation", who, cg_ElementTypeName(et));
        return CG_ERROR;
    default:
        cgi_error("%s: interpolation is not defined for element type %s",
                  who, cg_ElementTypeName(et));
        return CG_ERROR;
    }
}

/* CPEX-0045 v4: CharacteristicLength is a child of the InterpolationMetadata
 * UserDefinedData_t, never a DataArray_t directly under FlowSolution_t (the
 * superseded v3 position).  Scoped to a FlowSolution_t carrying
 * InterpolationDegrees: on an ordinary solution the name is an ordinary user
 * field, which files predating CPEX-0045 may legitimately contain.  Used by
 * both the reader and the field writers, so they reject the same layout. */
int cgi_check_charlen_field(const cgns_sol *sol, const char *fieldname)
{
    if (sol == NULL || fieldname == NULL || sol->spatialDegree < 0) return CG_OK;
    if (strcmp(fieldname, "CharacteristicLength") != 0) return CG_OK;
    cgi_error("FlowSolution '%s': CharacteristicLength belongs in "
              "InterpolationMetadata, not directly under a high-order "
              "FlowSolution_t (superseded CPEX-0045 v3 layout)", sol->name);
    return CG_ERROR;
}

/* Report why the field length of a high-order block cannot be derived.  The
 * standard requires a reader to name the cause -- no family binding, no such
 * family, or no SolutionInterpolation_t for the triplet -- and a node whose
 * InterpolationType lies outside the standard (UserDefined, Null) leaves
 * N_DOFs undefined in the same way.  as_error selects cgi_error (writers,
 * which must reject) over cgi_warning (readers, which must not). */
void cgi_ho_report_unsizable(const cgns_sol *sol, const cgns_zone *zone,
                             const cgns_family *hofam, int as_error)
{
    char msg[1024];
    int n;

    if (zone == NULL || zone->family_name[0] == '\0') {
        snprintf(msg, sizeof(msg), "FlowSolution '%s': zone has no FamilyName_t, "
                 "so no SolutionInterpolation_t can be located and "
                 "high-order field lengths cannot be derived", sol->name);
    }
    else if (hofam == NULL) {
        snprintf(msg, sizeof(msg), "FlowSolution '%s': zone family '%s' does not "
                 "resolve to a Family_t, so high-order field lengths cannot be "
                 "derived", sol->name, zone->family_name);
    }
    else {
        const cgns_solutionInterpolation *odd = NULL, *nopts = NULL;
        for (n = 0; n < hofam->nsolutioninterpolation; n++) {
            const cgns_solutionInterpolation *c = &hofam->solutioninterpolations[n];
            if (c->spatialDegree != sol->spatialDegree ||
                c->temporalDegree != sol->temporalDegree) continue;
            if (c->interpolationName < CGNS_ENUMV(ParametricLagrange) ||
                c->interpolationName >= NofValidInterpolationTypes) {
                odd = c;
                break;
            }
            if (c->interpolationName == CGNS_ENUMV(ParametricLagrange) &&
                c->lagrangePts == NULL && nopts == NULL)
                nopts = c;
        }
        /* An IsoParametric node at this degree that does not resolve for a
         * section whose tag has no defined space. */
        const cgns_solutionInterpolation *iso = NULL;
        CGNS_ENUMT(ElementType_t) isotag = CGNS_ENUMV(ElementTypeNull);
        for (n = 0; odd == NULL && n < hofam->nsolutioninterpolation; n++) {
            const cgns_solutionInterpolation *c = &hofam->solutioninterpolations[n];
            if (c->spatialDegree == sol->spatialDegree &&
                c->temporalDegree == sol->temporalDegree &&
                c->interpolationName == CGNS_ENUMV(IsoParametric)) {
                int k;
                for (k = 0; k < zone->nsections; k++) {
                    CGNS_ENUMT(ElementType_t) t = zone->section[k].el_type;
                    if (cgi_element_basic_type(t) == c->type &&
                        cgi_iso_tag_undefined(t)) {
                        iso = c; isotag = t;
                        break;
                    }
                }
                if (iso != NULL) break;
            }
        }
        if (odd == NULL && iso != NULL)
            snprintf(msg, sizeof(msg), "FlowSolution '%s': IsoParametric "
                     "SolutionInterpolation_t '%s' does not resolve for %s "
                     "elements (no defined interpolation space), so high-order "
                     "field lengths cannot be derived", sol->name, iso->name,
                     cg_ElementTypeName(isotag));
        else if (odd == NULL && nopts != NULL)
            snprintf(msg, sizeof(msg), "FlowSolution '%s': ParametricLagrange "
                     "SolutionInterpolation_t '%s' has no LagrangeControlPoints "
                     "(required; they fix N_DOFs), so high-order field lengths "
                     "cannot be derived", sol->name, nopts->name);
        else if (odd != NULL)
            snprintf(msg, sizeof(msg), "FlowSolution '%s': SolutionInterpolation_t "
                     "'%s' has InterpolationType %s, whose degree-of-freedom count "
                     "this standard does not define, so high-order field lengths "
                     "cannot be derived", sol->name, odd->name,
                     cg_InterpolationTypeName(odd->interpolationName));
        else
            snprintf(msg, sizeof(msg), "FlowSolution '%s': no SolutionInterpolation_t "
                     "under family '%s' matches this block's elements at degree "
                     "(%d,%d), so high-order field lengths cannot be derived",
                     sol->name, zone->family_name, sol->spatialDegree,
                     sol->temporalDegree);
    }
    if (as_error) cgi_error("%s", msg);
    else cgi_warning("%s; field lengths are not validated", msg);
}

int cgi_read_sol(int in_link, double parent_id, int *nsols, cgns_sol **sol,
                 const cgns_base *base, const cgns_zone *zone)
{
    double *id, *idf;
    int s, z, n, j, linked;
    cgsize_t DataSize[3], DataCount = 0;
    const cgns_family *hofam = cgi_ho_find_family(base, zone ? zone->family_name : NULL);

    if (cgi_get_nodes(parent_id, "FlowSolution_t", nsols, &id))
        return CG_ERROR;
    if (*nsols<=0) {
        sol[0] = 0;
        return CG_OK;
    }

    sol[0] = CGNS_NEW(cgns_sol, (*nsols));
    if (sol[0] == NULL) {
        (*nsols) = 0;
        CGNS_FREE(id);
        return CG_ERROR;
    }
    for (s=0; s<(*nsols); s++) {
        /* Per-solution: a zone whose first FlowSolution_t cannot be size
         * checked must not disable checking for the remaining ones. */
        short checksize = 1;
        sol[0][s].id = id[s];
        sol[0][s].link = cgi_read_link(id[s]);
        sol[0][s].in_link = in_link;
        linked = sol[0][s].link ? 1 : in_link;

     /* FlowSolution_t Name */
        if (cgio_get_name(cg->cgio, sol[0][s].id, sol[0][s].name)) {
            cg_io_error("cgio_get_name");
            goto error_free_id;
        }

     /* GridLocation */
        if (cgi_read_location(sol[0][s].id, sol[0][s].name,
            &sol[0][s].location)) goto error_free_id;
        
     /* CPEX 045 */
     /* read spatial and temporal degrees IndexArray_t */
        if (cgi_read_solution_order(&sol[0][s])) goto error_free_id;
        
     /* Rind Planes */
        if (cgi_read_rind(sol[0][s].id, &sol[0][s].rind_planes)) goto error_free_id;
        
     /* CPEX 045 */
     /* PointList/PointRange is read before the data size is determined: a
      * high-order block with a point set is sized over the listed elements
      * only.  Sizing it over the whole zone first fails for every element type
      * the block does not cover -- the normal case under variable-degree
      * p-adaptation -- and disabled validation for a conforming file. */
        if (cgi_read_one_ptset(linked, sol[0][s].id,
                &sol[0][s].ptset)) goto error_free_id;
        if (sol[0][s].ptset != NULL) {
            if (sol[0][s].ptset->type == CGNS_ENUMV(ElementList) ||
                sol[0][s].ptset->type == CGNS_ENUMV(ElementRange)) {
                cgi_error("ElementList/Range not supported under FlowSolution");
                goto error_free_id;
            }
            DataCount = sol[0][s].ptset->size_of_patch;
            sol[0][s].ho_ptset_datasize = -1;
        }

        /* CPEX-0045: the field length is a sum over an element list, which a
         * Structured zone does not have; cgi_check_location refuses this on
         * write.  Without this check the reader failed later in cgi_datasize
         * with an "Internal error". */
        if (sol[0][s].location == CGNS_ENUMV(InterpolationPoints) &&
            zone != NULL && zone->type == CGNS_ENUMV(Structured)) {
            cgi_error("FlowSolution '%s': GridLocation InterpolationPoints is "
                      "not valid in Structured zone '%s'", sol[0][s].name,
                      zone->name);
            goto error_free_id;
        }
        if (sol[0][s].location == CGNS_ENUMV(InterpolationPoints) &&
            sol[0][s].spatialDegree < 0) {
            cgi_error("FlowSolution: InterpolationPoints solution requires an InterpolationDegrees child node");
            goto error_free_id;
        }
        /* The converse, matching cg_sol_interpolation_degree_write():
         * InterpolationDegrees is valid only with GridLocation
         * InterpolationPoints, or CellCenter with a point set (the earlier
         * drafts' variable-degree layout).  Anything else would be sized as a
         * high-order block that cg_sol_interpolation_degree_read refuses. */
        if (sol[0][s].spatialDegree >= 0 &&
            sol[0][s].location != CGNS_ENUMV(InterpolationPoints) &&
            !(sol[0][s].location == CGNS_ENUMV(CellCenter) &&
              sol[0][s].ptset != NULL)) {
            cgi_error("FlowSolution '%s': InterpolationDegrees requires "
                      "GridLocation InterpolationPoints, or CellCenter with a "
                      "point set; got %s", sol[0][s].name,
                      cg_GridLocationName(sol[0][s].location));
            goto error_free_id;
        }

     /* Determine data size.  The interpolation clause of DataSize() keys on
      * InterpolationDegrees, not on GridLocation (cgi_sol_has_ho_basis). */
        if (cgi_sol_has_ho_basis(&sol[0][s], zone)) {
            int ret = CG_OK;

            if (sol[0][s].ptset == NULL) {
                ret = cgi_ho_datasize(Idim,Cdim,zone,hofam,sol[0][s].spatialDegree,
                                      sol[0][s].temporalDegree, DataSize);
            }
            else if (sol[0][s].ptset->type == CGNS_ENUMV(PointRange)) {
                cgsize_t range_min[12] = {0}, range_max[12] = {0};
                
                if (cgi_ptset_range(sol[0][s].ptset,range_min,range_max)) {
                    goto error_free_id;
                }
                
                ret = cgi_ho_datasize_range(Idim,Cdim,zone,hofam,sol[0][s].spatialDegree,
                                  sol[0][s].temporalDegree, range_min[0],
                                  range_max[0], &DataCount);
            }
            else if (sol[0][s].ptset->type == CGNS_ENUMV(PointList)) {
                /* The node holds Idim indices per point, and
                 * cgi_read_int_data() reads the node's entire declared
                 * payload regardless of the count passed to it, so the
                 * on-disk shape must be validated -- not assumed to be
                 * npts * Idim -- before the buffer is sized. */
                int pl_ndim;
                cgsize_t pl_dim_vals[CGIO_MAX_DIMENSIONS], pl_cnt;
                cgsize_t *pnts;

                if (cgio_get_dimensions(cg->cgio, sol[0][s].ptset->id,
                        &pl_ndim, pl_dim_vals)) {
                  cg_io_error("cgio_get_dimensions");
                  goto error_free_id;
                }
                if (pl_ndim != 2 || pl_dim_vals[0] != Idim ||
                    pl_dim_vals[1] != sol[0][s].ptset->npts) {
                  cgi_error("Invalid dimensions for PointList '%s': "
                      "expected [%d, %" PRIdCGSIZE "]", sol[0][s].ptset->name,
                      Idim, sol[0][s].ptset->npts);
                  goto error_free_id;
                }

                if (cgi_dims_count(pl_ndim, pl_dim_vals, &pl_cnt) ||
                    cgi_check_node_data_size(sol[0][s].ptset->id,
                        CG_SIZE_DATATYPE, pl_cnt))
                  goto error_free_id;
                pnts = CGNS_NEW(cgsize_t, pl_cnt);
                if (pnts == NULL) goto error_free_id;

                ret = cgi_read_int_data(sol[0][s].ptset->id, sol[0][s].ptset->data_type,
                                        pl_cnt, pnts);

                if (ret == CG_ERROR) {
                  CGNS_FREE(pnts);
                  goto error_free_id;
                }

                ret = cgi_ho_datasize_list(Idim,Cdim,zone,hofam,sol[0][s].spatialDegree,
                                  sol[0][s].temporalDegree, pnts,
                                  sol[0][s].ptset->npts, &DataCount);

                CGNS_FREE(pnts);
            }

            if (ret == CG_ERROR) goto error_free_id;
            if (ret == CG_NODE_NOT_FOUND) {
                /* A reader meeting such a file must name the cause and continue
                 * with field-length validation disabled: it must not reject the
                 * file (the extents are on disk) and must not assume a default
                 * count.  The file is still non-conformant; cgnscheck -s
                 * reports it. */
                cgi_ho_report_unsizable(&sol[0][s], zone, hofam, 0);
                checksize = 0;
            }
            else if (sol[0][s].ptset != NULL) {
                sol[0][s].ho_ptset_datasize = DataCount; /* cache for write path */
            }

            /* No rind contribution.  CPEX-0045 gives Rind_t no meaning under
             * InterpolationPoints -- rind planes are an index-space concept and
             * the field array is a flat degree-of-freedom list -- and a
             * conforming writer must not emit one.  Adding the planes here would
             * give the node the meaning the standard denies it, and would make
             * the library disagree with cgnscheck, which reports its presence.
             *
             * A file that carries one was written to a rule this standard does
             * not define, so its field length cannot be checked against L.  That
             * disables the check rather than failing the open, for the reason
             * the unresolvable-basis branch above gives: the extents are on
             * disk, so what is lost is the ability to verify the length, not the
             * ability to read the arrays. */
            for (j=0; j<2*Idim; j++) {
                if (sol[0][s].rind_planes[j] != 0) {
                    cgi_warning("FlowSolution '%s': Rind_t has no meaning under "
                                "GridLocation=InterpolationPoints and must not be "
                                "written; field lengths are not validated",
                                sol[0][s].name);
                    checksize = 0;
                    break;
                }
            }
        }
        else {
     /* Determine data size (1st Order solution) */
            if (cgi_datasize(Idim, CurrentDim, sol[0][s].location,
                    sol[0][s].rind_planes, DataSize)) goto error_free_id;
        }

     /* DataArray_t */
        if (cgi_get_nodes(sol[0][s].id, "DataArray_t", &sol[0][s].nfields,
            &idf)) goto error_free_id;

        if (sol[0][s].nfields > 0) {
            sol[0][s].field = CGNS_NEW(cgns_array, sol[0][s].nfields);
            if (sol[0][s].field == NULL) {
                sol[0][s].nfields = 0;
                goto error_free_idf;
            }
            for (z=0; z<sol[0][s].nfields; z++) {
                sol[0][s].field[z].id = idf[z];
                sol[0][s].field[z].link = cgi_read_link(idf[z]);
                sol[0][s].field[z].in_link = linked;

                if (cgi_read_array(&sol[0][s].field[z],"FlowSolution_t",

                    sol[0][s].id)) goto error_free_idf;

                if (cgi_check_charlen_field(&sol[0][s], sol[0][s].field[z].name))
                    goto error_free_idf;

             /* check data */
                if (checksize) {
                    if (sol[0][s].ptset == NULL) {
                        if (sol[0][s].field[z].data_dim != Idim) {
                            cgi_error("Wrong number of dimension in DataArray %s",
                                sol[0][s].field[z].name);
                            goto error_free_idf;
                        }
                        for (n=0; n<Idim; n++) {
                            if (sol[0][s].field[z].dim_vals[n]!=DataSize[n]) {
                                cgi_error("Invalid field array size for dimension %d. Given %"PRIdCGSIZE", requested %"PRIdCGSIZE,
                                  n, sol[0][s].field[z].dim_vals[n], DataSize[n]);
                                goto error_free_idf;
                            }
                        }
                    } else {
                        if (sol[0][s].field[z].data_dim != 1 ||
                            sol[0][s].field[z].dim_vals[0] != DataCount) {
                            cgi_error("Invalid field array dimension for ptset solution. Given %"PRIdCGSIZE", requested %"PRIdCGSIZE,
                              sol[0][s].field[z].dim_vals[0],DataCount);
                            goto error_free_idf;
                        }
                    }
                }
                else
                  cgi_warning("Data Size checking disabled for solution reading !");
                  
                if (strcmp(sol[0][s].field[z].data_type,"I4") &&
                    strcmp(sol[0][s].field[z].data_type,"I8") &&
                    strcmp(sol[0][s].field[z].data_type,"R4") &&
                    strcmp(sol[0][s].field[z].data_type,"R8") &&
                    strcmp(sol[0][s].field[z].data_type,"X4") &&
                    strcmp(sol[0][s].field[z].data_type,"X8")) {
                    cgi_error("Datatype %s not supported for flow solutions",sol[0][s].field[z].data_type);
                    goto error_free_idf;
                }
            }
            CGNS_FREE(idf);
        }

     /* Descriptor_t, DataClass_t, DimensionalUnits_t */
        if (cgi_read_DDD(linked, sol[0][s].id, &sol[0][s].ndescr,
            &sol[0][s].descr, &sol[0][s].data_class, &sol[0][s].units))
            goto error_free_id;

     /* UserDefinedData_t */
        if (cgi_read_user_data(linked, sol[0][s].id, &sol[0][s].nuser_data,
            &sol[0][s].user_data)) goto error_free_id;

     /* CPEX-0045 v4: validate InterpolationMetadata now that its arrays are
      * in memory.  No cgio traffic: everything inspected was read above. */
        if (cgi_check_interp_metadata(&sol[0][s], zone, Pdim, Cdim))
            goto error_free_id;
    }

    CGNS_FREE(id);

    return CG_OK;

/* id (the FlowSolution_t node list from cgi_get_nodes() at function entry)
 * was leaked on every one of this loop's ~20 error returns: only the
 * fall-through success path freed it. idf (the per-solution DataArray_t node
 * list) has the same issue, but is live only inside the nfields>0 block --
 * every return in there must free it too, before id. Reachable from any
 * malformed FlowSolution_t, not just CPEX-0045-specific ones; caught by
 * LeakSanitizer via a corrupted-PointRange fixture written for an unrelated
 * regression test (see test_ptset_range_shape_mismatch,
 * test_error_handling.c), which is exactly the ASan CI gap that finding
 * flagged. */
error_free_idf:
    CGNS_FREE(idf);
error_free_id:
    CGNS_FREE(id);
    return CG_ERROR;
}


/* CPEX 045 */
int cgi_read_solution_order(cgns_sol *sol)
{
    double *idf;
    int n, nIA, ndim;
    cgsize_t dim_vals[12];
    void *vdata;
    int *edata;
    char_33 temp_name,data_type;
    
    
    // Set default values: spatialDegree<0 means "no InterpolationDegrees child"
    sol->spatialDegree  = -1;
    sol->temporalDegree = 0;
    
    /* spatial and temporal degrees IndexArray_t */
    if (cgi_get_nodes(sol->id, "IndexArray_t", &nIA, &idf)) return CG_ERROR;
    
    /* Check ZoneType and existence of Orders node.  A FlowSolution_t on any
     * zone can carry IndexArray_t children (PointList is one), so the list has
     * to be released whether or not this branch is taken. */
    if (nIA > 0 && ( CurrentZoneType ==  CGNS_ENUMV( Unstructured ) ) )
    {
        for (n=0;n<nIA;n++) {
            if (cgio_get_name(cg->cgio, idf[n], temp_name)) {
                cg_io_error("cgio_get_name");
                CGNS_FREE(idf);
                return CG_ERROR;
            }

            /* Test the name before reading the payload.  A FlowSolution_t can
             * carry other IndexArray_t children -- PointList, notably -- and
             * reading their data here allocated a buffer that only the
             * InterpolationDegrees branch below ever freed, leaking on every
             * successful read of a variable-order solution. */
            if (strcmp(temp_name, "InterpolationDegrees")) continue;

            if (cgi_read_node(idf[n],temp_name,data_type,&ndim,dim_vals,&vdata,READ_DATA)) {
                CGNS_FREE(idf);
                return CG_ERROR;
            }
            {
                if (strcmp(data_type,"I4")) {
                    cgi_error("InterpolationDegrees in FlowSolution '%s': expected I4 data type, got %s",
                              sol->name, data_type);
                    if (vdata) CGNS_FREE(vdata);
                    CGNS_FREE(idf);
                    return CG_ERROR;
                }
                if (ndim != 1) {
                    cgi_error("InterpolationDegrees in FlowSolution '%s': expected ndim=1, got %d",
                              sol->name, ndim);
                    if (vdata) CGNS_FREE(vdata);
                    CGNS_FREE(idf);
                    return CG_ERROR;
                }
                if (dim_vals[0] != 2) {
                    cgi_error("InterpolationDegrees in FlowSolution '%s': expected 2 values, got %"PRIdCGSIZE,
                              sol->name, dim_vals[0]);
                    if (vdata) CGNS_FREE(vdata);
                    CGNS_FREE(idf);
                    return CG_ERROR;
                }
                edata = (int*)vdata;
                /* spatialDegree >= 0 implies InterpolationDegrees was present. */
                sol->spatialDegree  = edata[0];
                sol->temporalDegree = edata[1];
                CGNS_FREE(vdata);
                /* Bound as they leave the file, mirroring
                 * cgi_read_solution_interpolation(): these values size and
                 * divide downstream (cgi_ho_ndofs), so an out-of-range or
                 * negative-but-not-sentinel value must be rejected here
                 * rather than trusted at the trust boundary. */
                if (sol->spatialDegree  < 0 ||
                    sol->spatialDegree  > CG_MAX_ORDER ||
                    sol->temporalDegree < 0 ||
                    sol->temporalDegree > CG_MAX_ORDER) {
                    cgi_error("InterpolationDegrees (spatial=%d, temporal=%d) "
                              "of FlowSolution '%s' out of valid range [0, %d]",
                              sol->spatialDegree, sol->temporalDegree,
                              sol->name, CG_MAX_ORDER);
                    CGNS_FREE(idf);
                    return CG_ERROR;
                }
            }
        }
    }
    if (nIA > 0) CGNS_FREE(idf);
    return CG_OK;
}

int cgi_read_zconn(int in_link, double parent_id, int *nzconn, cgns_zconn **zconn)
{
    int i, n, linked;
    double *ids, *id;
    cgns_zconn *zc;

    if (cgi_get_nodes(parent_id, "ZoneGridConnectivity_t", nzconn, &ids))
        return CG_ERROR;
    if (*nzconn<=0) {
        *zconn = 0;
        return CG_OK;
    }
    zc = CGNS_NEW(cgns_zconn, *nzconn);
    if (zc == NULL) {
        *nzconn = 0;
        CGNS_FREE(ids);
        return CG_ERROR;
    }

    *zconn = zc;

    for (i = 0; i < *nzconn; i++) {
        zc[i].id = ids[i];
        zc[i].link = cgi_read_link(ids[i]);
        zc[i].in_link = in_link;
        linked = zc[i].link ? 1 : in_link;

        /* Name */
        if (cgio_get_name(cg->cgio, zc[i].id, zc[i].name)) {
            cg_io_error("cgio_get_name");
            return CG_ERROR;
        }

        /* OversetHoles_t */
        if (cgi_get_nodes(zc[i].id, "OversetHoles_t", &zc[i].nholes, &id))
            return CG_ERROR;
        if (zc[i].nholes > 0) {
            zc[i].hole = CGNS_NEW(cgns_hole,zc[i].nholes);
            if (zc[i].hole == NULL) {
                zc[i].nholes = 0;
                CGNS_FREE(id);
                return CG_ERROR;
            }
            for (n=0; n<zc[i].nholes; n++) {
                zc[i].hole[n].id = id[n];
                zc[i].hole[n].link = cgi_read_link(id[n]);
                zc[i].hole[n].in_link = linked;
                if (cgi_read_hole(&zc[i].hole[n])) return CG_ERROR;
            }
            CGNS_FREE(id);
        }

        /* GridConnectivity_t */
        if (cgi_get_nodes(zc[i].id, "GridConnectivity_t",
            &zc[i].nconns, &id)) return CG_ERROR;
        if (zc[i].nconns > 0) {
            zc[i].conn = CGNS_NEW(cgns_conn,zc[i].nconns);
            if (zc[i].conn == NULL) {
                zc[i].nconns = 0;
                CGNS_FREE(id);
                return CG_ERROR;
            }
            for (n=0; n<zc[i].nconns; n++) {
                zc[i].conn[n].id = id[n];
                zc[i].conn[n].link = cgi_read_link(id[n]);
                zc[i].conn[n].in_link = linked;
                if (cgi_read_conn(&zc[i].conn[n])) return CG_ERROR;
            }
            CGNS_FREE(id);
        }

        /* GridConnectivity1to1_t */
        if (cgi_get_nodes(zc[i].id, "GridConnectivity1to1_t",
            &zc[i].n1to1, &id)) return CG_ERROR;
        if (zc[i].n1to1 >0) {
            zc[i].one21 = CGNS_NEW(cgns_1to1, zc[i].n1to1);
            if (zc[i].one21 == NULL) {
                zc[i].n1to1 = 0;
                CGNS_FREE(id);
                return CG_ERROR;
            }
            for (n=0; n<zc[i].n1to1; n++) {
                zc[i].one21[n].id = id[n];
                zc[i].one21[n].link = cgi_read_link(id[n]);
                zc[i].one21[n].in_link = linked;
                if (cgi_read_1to1(&zc[i].one21[n])) return CG_ERROR;
            }
            CGNS_FREE(id);
        }

        /* Descriptor_t */
        if (cgi_get_nodes(zc[i].id, "Descriptor_t",
            &zc[i].ndescr, &id)) return CG_ERROR;
        if (zc[i].ndescr>0) {
            zc[i].descr = CGNS_NEW(cgns_descr, zc[i].ndescr);
            if (zc[i].descr == NULL) {
                zc[i].ndescr = 0;
                CGNS_FREE(id);
                return CG_ERROR;
            }
            for (n=0; n<zc[i].ndescr; n++) {
                zc[i].descr[n].id = id[n];
                zc[i].descr[n].link = cgi_read_link(id[n]);
                zc[i].descr[n].in_link = linked;
                if (cgi_read_string(id[n], zc[i].descr[n].name,
                    &zc[i].descr[n].text)) return CG_ERROR;
            }
            CGNS_FREE(id);
        }

        /* UserDefinedData_t */
        if (cgi_read_user_data(linked, zc[i].id, &zc[i].nuser_data,
            &zc[i].user_data)) return CG_ERROR;
    }

    CGNS_FREE(ids);
    return CG_OK;
}

int cgi_read_1to1(cgns_1to1 *one21)
{
    int i, n, ndim;
    int nIA_t, nIR_t;
    int linked = one21->link ? 1 : one21->in_link;
    double *IA_id, *IR_id, *id;
    char_33 name, data_type;
    char *string_data;
    void *vdata;
    cgsize_t dim_vals[12];

     /* get donor name */
    if (cgi_read_string(one21->id, one21->name, &string_data)) return CG_ERROR;
    snprintf(one21->donor, CG_FULL_PATH_BUFFER_SIZE, "%s", string_data);
    CGNS_FREE(string_data);

     /* get ADF-ID of point sets for donor and receiver */
    one21->ptset.id=0;
    one21->ptset.link=0;
    one21->dptset.id=0;
    one21->dptset.link=0;
    if (cgi_get_nodes(one21->id, "IndexRange_t", &nIR_t, &IR_id)) return CG_ERROR;
    for (i=0; i<nIR_t; i++) {
        if (cgio_get_name(cg->cgio, IR_id[i], name)) {
            cg_io_error("cgio_get_name");
            return CG_ERROR;
        }
        if (strcmp(name, "PointRange")==0) {
            if (one21->ptset.id==0) {
                one21->ptset.id=IR_id[i];
                one21->ptset.link=cgi_read_link(IR_id[i]);
                one21->ptset.in_link=linked;
                one21->ptset.type=CGNS_ENUMV(PointRange);
            } else {
                cgi_error("Multiple PointRange definition for %s",one21->name);
                return CG_ERROR;
            }
        } else if (strcmp(name, "PointRangeDonor")==0) {
            if (one21->dptset.id==0) {
                one21->dptset.id=IR_id[i];
                one21->dptset.link=cgi_read_link(IR_id[i]);
                one21->dptset.in_link=linked;
                one21->dptset.type=CGNS_ENUMV(PointRangeDonor);
            } else {
                cgi_error("Multiple PointRangeDonor definition for %s",one21->name);
                return CG_ERROR;
            }
        }
    }
    if (nIR_t>0) CGNS_FREE(IR_id);

    if (cg->filetype == CGIO_FILE_ADF || cg->filetype == CGIO_FILE_ADF2) {
      if (one21->ptset.id==0 || one21->dptset.id==0) {
        cgi_error("PointRange or PointRangeDonor undefined for %s",one21->name);
        return CG_ERROR;
      }
    }
#if CG_BUILD_HDF5
    else if (cg->filetype == CGIO_FILE_HDF5) {
    /*
     * Convert the double id to a hid_t id and compare that to 0 instead of
     * comparing doubles, this avoids issues with comparing doubles when
     * compiler optimization is enabled.
     */
      hid_t hid_ptset, hid_dptset;
      to_HDF_ID(one21->ptset.id,hid_ptset);
      to_HDF_ID(one21->dptset.id,hid_dptset);

      if (hid_ptset==0 || hid_dptset==0) {
        cgi_error("PointRange or PointRangeDonor undefined for %s",one21->name);
        return CG_ERROR;
      }
    }
#endif
    else {
        return CG_ERROR;
    }

     /* Read Point set Receiver */
    if (cgi_read_ptset(one21->id, &one21->ptset)) return CG_ERROR;

     /* Read Point set Donor */
    if (cgi_read_ptset(one21->id, &one21->dptset)) return CG_ERROR;

     /* Get "int[IndexDimension]" children */
    if (cgi_get_nodes(one21->id, "\"int[IndexDimension]\"", &nIA_t, &IA_id))
        return CG_ERROR;

    if (nIA_t==0) {
        one21->transform = CGNS_NEW(int, Idim);
        if (one21->transform == NULL) return CG_ERROR;
     /* set default transformation matrix to 1,2,3 */
        for (i=0; i<Idim; i++) one21->transform[i]=i+1;

    } else if (nIA_t<0 || nIA_t>1) {
        cgi_error("Invalid definition of transformation matrix for %s",one21->name);
        return CG_ERROR;

    } else if (nIA_t==1) {
        if (cgi_read_node(IA_id[0], name, data_type, &ndim, dim_vals,
                &vdata, READ_DATA)) {
            cgi_error("Error reading 1to1-connectivity transformation matrix");
            return CG_ERROR;
        }
        one21->transform = (int *)vdata;
    /* verify plausibility of data */
        if (strcmp("Transform", name)) {
            cgi_error("The ADF name should be 'Transform' and not '%s'",name);
            return CG_ERROR;
        }
        if (strcmp(data_type, "I4")!=0) {
            cgi_error("Data type '%s' not supported for Transform",data_type);
            return CG_ERROR;
        }
        if (ndim != 1 || dim_vals[0] != Idim) {
            cgi_error("Error in dimension for node type Transform");
            return CG_ERROR;
        }
        for (i=0; i<Idim; i++) {
            if (one21->transform[i] >Idim || one21->transform[i] <(-1*Idim)) {
                cgi_error("Invalid transformation matrix");
                return CG_ERROR;
            }
        }
        CGNS_FREE(IA_id);
    }
     /* Ordinal_t */
    if (cgi_read_ordinal(one21->id, &one21->ordinal)) return CG_ERROR;

     /* Descriptor_t */
    if (cgi_get_nodes(one21->id, "Descriptor_t", &one21->ndescr, &id))
        return CG_ERROR;
    if (one21->ndescr>0) {
        one21->descr = CGNS_NEW(cgns_descr, one21->ndescr);
        if (one21->descr == NULL) {
            one21->ndescr = 0;
            CGNS_FREE(id);
            return CG_ERROR;
        }
        for (n=0; n<one21->ndescr; n++) {
            one21->descr[n].id = id[n];
            one21->descr[n].link = cgi_read_link(id[n]);
            one21->descr[n].in_link = linked;
            if (cgi_read_string(id[n], one21->descr[n].name,
                &one21->descr[n].text)) return CG_ERROR;
        }
        CGNS_FREE(id);
    }

     /* UserDefinedData_t */
    if (cgi_read_user_data(linked, one21->id, &one21->nuser_data,
        &one21->user_data)) return CG_ERROR;

    /* GridConnectivityProperty_t */
    if (cgi_read_cprop(linked, one21->id, &one21->cprop)) return CG_ERROR;

    return CG_OK;
}

int cgi_read_conn(cgns_conn *conn)
{
    int i, nchild;
    int linked = conn->link ? 1 : conn->in_link;
    char_33 name, parent_label;
    double *id, parent_id;
    char *string_data;      /* allocated in cgi_read_node */

     /* get donor name */
    if (cgi_read_string(conn->id, conn->name, &string_data)) return CG_ERROR;
    if (cgi_check_strlen(string_data)) return CG_ERROR;
    snprintf(conn->donor, CGIO_MAX_NAME_LENGTH+1, "%s", string_data);
    CGNS_FREE(string_data);

     /* GridLocation */
    if (cgi_read_location(conn->id, conn->name, &conn->location)) return CG_ERROR;
    if (conn->location != CGNS_ENUMV(Vertex) &&
        conn->location != CGNS_ENUMV(CellCenter) &&
        conn->location != CGNS_ENUMV(FaceCenter) &&
        conn->location != CGNS_ENUMV(IFaceCenter) &&
        conn->location != CGNS_ENUMV(JFaceCenter) &&
        conn->location != CGNS_ENUMV(KFaceCenter)) {
        cgi_error("Unsupported GridLocation %s for Connectivity %s",
            cg_GridLocationName(conn->location), conn->name);
        return CG_ERROR;
    }

     /* Receiver IndexArray_t ? */
    conn->ptset.id=0;
    conn->ptset.link=0;
    if (cgi_get_nodes(conn->id, "IndexArray_t", &nchild, &id)) return CG_ERROR;
    for (i=0; i<nchild; i++) {
        if (cgio_get_name(cg->cgio, id[i], name)) {
            cg_io_error("cgio_get_name");
            return CG_ERROR;
        }
        if (strcmp(name, "PointList")==0) {
            if (conn->ptset.id==0) {
                conn->ptset.id=id[i];
                conn->ptset.link=cgi_read_link(id[i]);
                conn->ptset.in_link=linked;
                conn->ptset.type=CGNS_ENUMV( PointList );
                if (cgi_read_ptset(conn->id, &conn->ptset)) return CG_ERROR;
            } else {
                cgi_error("Multiple PointList definition for %s",conn->name);
                return CG_ERROR;
            }
        }
    }
    if (nchild>0) CGNS_FREE(id);

     /* Receiver IndexRange_t ? */
    if (cgi_get_nodes(conn->id, "IndexRange_t", &nchild, &id)) return CG_ERROR;
    for (i=0; i<nchild; i++) {
        if (cgio_get_name(cg->cgio, id[i], name)) {
            cg_io_error("cgio_get_name");
            return CG_ERROR;
        }
        if (strcmp(name, "PointRange")==0) {
            if (conn->ptset.id==0) {
                conn->ptset.id=id[i];
                conn->ptset.link=cgi_read_link(id[i]);
                conn->ptset.in_link=linked;
                conn->ptset.type=CGNS_ENUMV( PointRange );
                if (cgi_read_ptset(conn->id, &conn->ptset)) return CG_ERROR;
            } else {
                cgi_error("Multiple PointSet definition for %s",conn->name);
                return CG_ERROR;
            }
        }
    }
    if (nchild>0) CGNS_FREE(id);

     /* check */
    if (cg->filetype == CGIO_FILE_ADF || cg->filetype == CGIO_FILE_ADF2) {
      if (conn->ptset.id==0) {
        cgi_error("Neither PointRange nor PointList defined for GridConnectivity_t '%s'",
		  conn->name);
        return CG_ERROR;
      }
    }
#if CG_BUILD_HDF5
    else if (cg->filetype == CGIO_FILE_HDF5) {
      hid_t hid;
      to_HDF_ID(conn->ptset.id, hid);
      if (hid==0) {
        cgi_error("Neither PointRange nor PointList defined for GridConnectivity_t '%s'",
		  conn->name);
        return CG_ERROR;
      }
    }
#endif
    else {
      return CG_ERROR;
    }

     /* Find the parent node for Donor IndexArray_t */
    parent_id = 0;
    parent_label[0]='\0';
    if (cg->version <1100 || cg->version>1200) {
     /* Version 1.05 and 1.27+ put IndexArray_t directly under GridConnectivity_t */
        parent_id = conn->id;
        strcpy(parent_label,"GridConnectivity_t");

    } else {
     /* version 1.1 to 1.20 used intermediate structures StructuredDonor_t & UnstructuredDonor_t */
        if (cgi_get_nodes(conn->id, "StructuredDonor_t", &nchild, &id))
            return CG_ERROR;
        if (nchild>1) {
            cgi_error("StructuredDonor_t defined more than once for GridConnectivity_t '%s'",
                conn->name);
            return CG_ERROR;
        } else if (nchild==1) {
            parent_id = id[0];
            strcpy(parent_label,"StructuredDonor_t");
            CGNS_FREE(id);
        }
        if (cgi_get_nodes(conn->id, "UnstructuredDonor_t", &nchild, &id))
            return CG_ERROR;
        if (nchild>1) {
            cgi_error("UnstructuredDonor_t defined more than once for GridConnectivity_t '%s'",
                conn->name);
            return CG_ERROR;
        } else if (nchild==1) {
            if (parent_id) {
                cgi_error("Multiple donors found under GridConnectivity_t '%s'",conn->name);
                return CG_ERROR;
            }
            parent_id = id[0];
            strcpy(parent_label,"UnstructuredDonor_t");
            CGNS_FREE(id);
        }
        if (!parent_id) {
            cgi_error("Error:  Donor data undefined for GridConnectivity_t '%s'", conn->name);
            return CG_ERROR;
        }
    }

     /* Read Donor IndexArray_t */
    conn->dptset.id=0;
    conn->dptset.link=0;
    if (cgi_get_nodes(parent_id, "IndexArray_t", &nchild, &id)) return CG_ERROR;

    for (i=0; i<nchild; i++) {
        if (cgio_get_name(cg->cgio, id[i], name)) {
            cg_io_error("cgio_get_name");
            return CG_ERROR;
        }
        if (strcmp(name, "PointListDonor") && strcmp(name, "CellListDonor"))
            continue;
        if (conn->dptset.id==0) {
            conn->dptset.id=id[i];
            conn->dptset.link=cgi_read_link(id[i]);
            conn->dptset.in_link=linked;
            if (strcmp(name, "PointListDonor")==0)
              conn->dptset.type=CGNS_ENUMV( PointListDonor );
            else {
                if (strcmp(parent_label,"StructuredDonor_t")==0) {
                    cgi_error("StructuredDonor_t doesn't support CellListDonor");
                    return CG_ERROR;
                }
                conn->dptset.type=CGNS_ENUMV( CellListDonor );
            }
            if (cgi_read_ptset(parent_id, &conn->dptset)) return CG_ERROR;
        } else {
            cgi_error("Multiple PointListDonor/CellListDonor definition for %s",conn->name);
            return CG_ERROR;
        }
    }
    if (nchild>0) CGNS_FREE(id);
/*
    if (conn->dptset.id==0) {
        cgi_error("Error:  Donor patch undefined for GridConnectivity_t '%s'", conn->name);
        return CG_ERROR;
    }
*/

     /* Read InterpolantsDonor if it exist */
    conn->interpolants=0;
    conn->narrays = 0;
    if (strcmp(parent_label,"StructuredDonor_t")) {
        if (cgi_get_nodes(parent_id, "DataArray_t", &nchild, &id)) return CG_ERROR;
        conn->narrays = nchild;
        for (i=0; i<nchild; i++) {
            if (cgio_get_name(cg->cgio, id[i], name)) {
                cg_io_error("cgio_get_name");
                return CG_ERROR;
            }
            if (strcmp(name, "InterpolantsDonor")) continue;
            if (conn->interpolants==0) {
                conn->interpolants = CGNS_NEW(cgns_array, 1);
                if (conn->interpolants == NULL) {
                    CGNS_FREE(id);
                    return CG_ERROR;
                }
                conn->interpolants->id = id[0];
                conn->interpolants->link = cgi_read_link(id[0]);
                conn->interpolants->in_link = linked;
                if (cgi_read_array(conn->interpolants, parent_label, parent_id))
                    return CG_ERROR;
            } else {
                cgi_error("InterpolantsDonor defined more than once for GridConnectivity_t '%s'",
                       conn->name);
                return CG_ERROR;
            }
        }
        if (nchild) CGNS_FREE(id);
    }

     /* Get GridConnectivityType_t (conn->type) */
    if (cgi_get_nodes(conn->id, "GridConnectivityType_t", &nchild, &id))
        return CG_ERROR;

    if (nchild==0) {
      conn->type = CGNS_ENUMV( Overset );
    } else if (nchild<0 || nchild>1) {
        cgi_error("Invalid definition of GridConnectivityType_t for %s",conn->name);
        return CG_ERROR;
    } else if (nchild==1) {
     /* Read the grid connectivity type value in the GridConnectivityType_t node */
        if (cgi_read_string(id[0], name, &string_data)) return CG_ERROR;
        if (cgi_GridConnectivityType(string_data, &conn->type)) return CG_ERROR;
        CGNS_FREE(string_data);
    }
    if (nchild) CGNS_FREE(id);

    /* update the version */
    if (cg->mode == CG_MODE_MODIFY && !linked &&
        cg->version >= 1100 && cg->version <= 1200) {
        if (cgio_move_node(cg->cgio, parent_id,
                conn->dptset.id, conn->id)) {
            cg_io_error("cgio_move_node");
            return CG_ERROR;
        }
        if (conn->interpolants) {
            if (cgio_move_node(cg->cgio, parent_id,
                    conn->interpolants->id, conn->id)) {
                cg_io_error("cgio_move_node");
                return CG_ERROR;
            }
        }
        if (cgi_delete_node(conn->id, parent_id)) return CG_ERROR;
    }

     /* Ordinal_t */
    conn->ordinal=0;
    if (cgi_read_ordinal(conn->id, &conn->ordinal)) return CG_ERROR;

     /* Descriptor_t */
    if (cgi_get_nodes(conn->id, "Descriptor_t", &conn->ndescr, &id)) return CG_ERROR;
    if (conn->ndescr>0) {
        conn->descr = CGNS_NEW(cgns_descr, conn->ndescr);
        if (conn->descr == NULL) {
            conn->ndescr = 0;
            CGNS_FREE(id);
            return CG_ERROR;
        }
        for (i=0; i<conn->ndescr; i++) {
            conn->descr[i].id = id[i];
            conn->descr[i].link = cgi_read_link(id[i]);
            conn->descr[i].in_link = linked;
            if (cgi_read_string(id[i], conn->descr[i].name,
                &conn->descr[i].text)) return CG_ERROR;
        }
        CGNS_FREE(id);
    }

     /* GridConnectivityProperty_t */
    if (cgi_read_cprop(linked, conn->id, &conn->cprop)) return CG_ERROR;

     /* UserDefinedData_t */
    if (cgi_read_user_data(linked, conn->id, &conn->nuser_data,
        &conn->user_data)) return CG_ERROR;

    return CG_OK;
}

int cgi_read_cprop(int in_link, double parent_id, cgns_cprop **cprop)
{
    int nchild, n, linked;
    double *id;
    char *type_name;    /* allocated in cgi_read_node */
    char_33 name;

     /* get number of GridConnectivityProperty_t nodes and their ID */
    if (cgi_get_nodes(parent_id, "GridConnectivityProperty_t", &nchild, &id)) return CG_ERROR;
    if (nchild<=0) {
        cprop[0]=0;
        return CG_OK;
    } else if (nchild>1) {
        cgi_error("Error: Multiple GridConnectivityProperty_t found...");
        CGNS_FREE(id);
        return CG_ERROR;
    }
    cprop[0] = CGNS_NEW(cgns_cprop, 1);
    if (cprop[0] == NULL) {
        CGNS_FREE(id);
        return CG_ERROR;
    }
    cprop[0]->id = id[0];
    cprop[0]->link = cgi_read_link(id[0]);
    cprop[0]->in_link = in_link;
    linked = cprop[0]->link ? 1 : in_link;
    CGNS_FREE(id);

     /* Descriptor_t */
    if (cgi_get_nodes(cprop[0]->id, "Descriptor_t", &nchild, &id)) return CG_ERROR;
    cprop[0]->ndescr = 0;
    if (nchild>0) {
        cprop[0]->ndescr = nchild;
        cprop[0]->descr = CGNS_NEW(cgns_descr, nchild);
        if (cprop[0]->descr == NULL) {
            cprop[0]->ndescr = 0;
            CGNS_FREE(id);
            return CG_ERROR;
        }
        for (n=0; n<nchild; n++) {
            cprop[0]->descr[n].id = id[n];
            cprop[0]->descr[n].link = cgi_read_link(id[n]);
            cprop[0]->descr[n].in_link = linked;
            if (cgi_read_string(id[n], cprop[0]->descr[n].name,
                &cprop[0]->descr[n].text)) return CG_ERROR;
        }
        CGNS_FREE(id);
    }

     /* UserDefinedData_t */
    if (cgi_read_user_data(linked, cprop[0]->id, &cprop[0]->nuser_data,
        &cprop[0]->user_data)) return CG_ERROR;

     /* AverageInterface_t */
    if (cgi_get_nodes(cprop[0]->id, "AverageInterface_t", &nchild, &id))
        return CG_ERROR;
    if (nchild<=0) {
        cprop[0]->caverage = 0;
    } else if (nchild>1) {
        cgi_error("Error: Multiple AverageInterface_t found...");
        CGNS_FREE(id);
        return CG_ERROR;
    } else {
        cprop[0]->caverage = CGNS_NEW(cgns_caverage, 1);
        if (cprop[0]->caverage == NULL) {
            CGNS_FREE(id);
            return CG_ERROR;
        }
        cprop[0]->caverage->id = id[0];
        cprop[0]->caverage->link = cgi_read_link(id[0]);
        cprop[0]->caverage->in_link = linked;
        in_link = cprop[0]->caverage->link ? 1 : linked;
        CGNS_FREE(id);

     /* Descriptor_t */
        if (cgi_get_nodes(cprop[0]->caverage->id, "Descriptor_t", &nchild, &id))
            return CG_ERROR;
        cprop[0]->caverage->ndescr = 0;
        if (nchild>0) {
            cprop[0]->caverage->ndescr = nchild;
            cprop[0]->caverage->descr = CGNS_NEW(cgns_descr, nchild);
            if (cprop[0]->caverage->descr == NULL) {
                cprop[0]->caverage->ndescr = 0;
                CGNS_FREE(id);
                return CG_ERROR;
            }
            for (n=0; n<nchild; n++) {
                cprop[0]->caverage->descr[n].id = id[n];
                cprop[0]->caverage->descr[n].link = cgi_read_link(id[n]);
                cprop[0]->caverage->descr[n].in_link = in_link;
                if (cgi_read_string(id[n], cprop[0]->caverage->descr[n].name,
                    &cprop[0]->caverage->descr[n].text)) return CG_ERROR;
            }
            CGNS_FREE(id);
        }

     /* UserDefinedData_t */
        if (cgi_read_user_data(in_link, cprop[0]->caverage->id,
            &cprop[0]->caverage->nuser_data, &cprop[0]->caverage->user_data))
            return CG_ERROR;

     /* AverageInterfaceType_t */
        if (cgi_get_nodes(cprop[0]->caverage->id, "AverageInterfaceType_t",
            &nchild, &id)) return CG_ERROR;
        if (nchild==0) {
            cgi_error("Error: AverageInterfaceType_t missing under AverageInterface_t");
            return CG_ERROR;
        } else if (nchild >1) {
            cgi_error("File incorrect: multiple definition of AverageInterfaceType");
            CGNS_FREE(id);
            return CG_ERROR;
        } else {
            if (cgi_read_string(id[0], name, &type_name)) return CG_ERROR;
            CGNS_FREE(id);
            if (cgi_AverageInterfaceType(type_name, &cprop[0]->caverage->type))
                return CG_ERROR;
            CGNS_FREE(type_name);
        }
    }

     /* Periodic_t */
    if (cgi_get_nodes(cprop[0]->id, "Periodic_t", &nchild, &id)) return CG_ERROR;
    if (nchild<=0) {
        cprop[0]->cperio = 0;
    } else if (nchild>1) {
        cgi_error("Error: Multiple Periodic_t found...");
        CGNS_FREE(id);
        return CG_ERROR;
    } else {
        cprop[0]->cperio = CGNS_NEW(cgns_cperio, 1);
        if (cprop[0]->cperio == NULL) {
            CGNS_FREE(id);
            return CG_ERROR;
        }
        cprop[0]->cperio->id = id[0];
        cprop[0]->cperio->link = cgi_read_link(id[0]);
        cprop[0]->cperio->in_link = linked;
        in_link = cprop[0]->cperio->link ? 1 : linked;
        CGNS_FREE(id);

     /* Descriptor_t, DataClass_t, DimensionalUnits_t */
        if (cgi_read_DDD(in_link, cprop[0]->cperio->id,
            &cprop[0]->cperio->ndescr, &cprop[0]->cperio->descr,
            &cprop[0]->cperio->data_class, &cprop[0]->cperio->units))
            return CG_ERROR;

     /* UserDefinedData_t */
        if (cgi_read_user_data(in_link, cprop[0]->cperio->id,
            &cprop[0]->cperio->nuser_data, &cprop[0]->cperio->user_data))
            return CG_ERROR;

     /* DataArray_t: RotationCenter, RotationAngle, Translation: <real, 1, PhysicalDimension> */
        if (cgi_get_nodes(cprop[0]->cperio->id, "DataArray_t", &nchild, &id))
            return CG_ERROR;
        if (nchild==0) {
            cgi_error("Error: Three DataArray_t nodes missing under Periodic_t");
            return CG_ERROR;
        } else if (nchild!=3) {
            cgi_error("Error: 3 DataArray_t required under Periodic_t");
            CGNS_FREE(id);
            return CG_ERROR;
        }
        cprop[0]->cperio->narrays = nchild;
        cprop[0]->cperio->array = CGNS_NEW(cgns_array, cprop[0]->cperio->narrays);
        if (cprop[0]->cperio->array == NULL) {
            cprop[0]->cperio->narrays = 0;
            CGNS_FREE(id);
            return CG_ERROR;
        }

        for (n=0; n<(cprop[0]->cperio->narrays); n++) {
            cgns_array *array;
            cprop[0]->cperio->array[n].id = id[n];
            cprop[0]->cperio->array[n].link = cgi_read_link(id[n]);
            cprop[0]->cperio->array[n].in_link = in_link;

            if (cgi_read_array(&cprop[0]->cperio->array[n], "Periodic_t",
                cprop[0]->cperio->id)) return CG_ERROR;

            array = &cprop[0]->cperio->array[n];

             /* check data */
            if (strcmp("RotationCenter",array->name) &&
                strcmp("RotationAngle",array->name) &&
                strcmp("Translation",array->name)) {
                cgi_error("Error: Wrong DataArray_t found under Periodic_t: '%s'",array->name);
                CGNS_FREE(id);
                return CG_ERROR;
            } else if (strcmp(array->data_type,"R4") || array->data_dim!=1
                || array->dim_vals[0]!=Pdim) {
                cgi_error("Error: Array '%s' incorrectly sized",array->name);
                CGNS_FREE(id);
                return CG_ERROR;
            }
        } /* loop through arrays */
        CGNS_FREE(id);
    }
    return CG_OK;
}

int cgi_read_hole(cgns_hole *hole)
{
    int linked = hole->link ? 1 : hole->in_link;
    int nIA_t, nIR_t;
    double *IA_id, *IR_id, *id;
    int set, n;

     /* name of OversetHoles_t Node */
    if (cgio_get_name(cg->cgio, hole->id, hole->name)) {
        cg_io_error("cgio_get_name");
        return CG_ERROR;
    }

     /* GridLocation */
    if (cgi_read_location(hole->id, hole->name, &hole->location)) return CG_ERROR;
    if (hole->location != CGNS_ENUMV( Vertex ) &&
        hole->location != CGNS_ENUMV( CellCenter )) {
        cgi_error("Unsupported GridLocation %s for Overset Hole %s",
            cg_GridLocationName(hole->location), hole->name);
        return CG_ERROR;
    }

     /* get number of IndexArray_t and IndexRange_t nodes and their ID */
    if (cgi_get_nodes(hole->id, "IndexArray_t", &nIA_t, &IA_id)) return CG_ERROR;
    if (cgi_get_nodes(hole->id, "IndexRange_t", &nIR_t, &IR_id)) return CG_ERROR;

     /* Hole defined with several PointRange */
    if (nIA_t==0 && nIR_t>0) {
        hole->nptsets = nIR_t;
        hole->ptset = CGNS_NEW(cgns_ptset, nIR_t);
        if (hole->ptset == NULL) {
            hole->nptsets = 0;
            CGNS_FREE(IR_id);
            return CG_ERROR;
        }
        for (set=0; set<nIR_t; set++) {
            hole->ptset[set].id = IR_id[set];
            hole->ptset[set].link = cgi_read_link(IR_id[set]);
            hole->ptset[set].in_link = linked;
            hole->ptset[set].type = CGNS_ENUMV( PointRange );
            if (cgi_read_ptset(hole->id, &hole->ptset[set])) return CG_ERROR;
        }
        CGNS_FREE(IR_id);

     /* Hole defined with one single PointList */
    } else if (nIA_t==1 && nIR_t==0) {
        hole->nptsets = 1;
        hole->ptset = CGNS_NEW(cgns_ptset, 1);
        if (hole->ptset == NULL) {
            hole->nptsets = 0;
            CGNS_FREE(IA_id);
            return CG_ERROR;
        }
        hole->ptset[0].id = IA_id[0];
        hole->ptset[0].link = cgi_read_link(IA_id[0]);
        hole->ptset[0].in_link = linked;
        hole->ptset[0].type = CGNS_ENUMV( PointList );
        if (cgi_read_ptset(hole->id, &hole->ptset[0])) return CG_ERROR;
        CGNS_FREE(IA_id);

     /* Empty hole (requested by Cetin) */
    } else if (nIA_t==0 && nIR_t==0) {
        hole->nptsets = 1;
        hole->ptset = CGNS_NEW(cgns_ptset, 1);
        if (hole->ptset == NULL) {
            hole->nptsets = 0;
            return CG_ERROR;
        }
        hole->ptset[0].npts = 0;

        hole->ptset[0].type = CGNS_ENUMV( PointList ); /* initialize */
        strcpy(hole->ptset[0].data_type, "I4");
        hole->ptset[0].id = 0;
        hole->ptset[0].link = 0;
        hole->ptset[0].in_link = linked;
        strcpy(hole->ptset[0].name,"Empty");
    } else {
        cgi_error("Overset hole '%s' defined incorrectly with %d IndexArray_t and %d IndexRange_t.",
               hole->name, nIA_t, nIR_t);
        return CG_ERROR;
    }

     /* Descriptor_t */
    if (cgi_get_nodes(hole->id, "Descriptor_t", &hole->ndescr, &id)) return CG_ERROR;
    if (hole->ndescr>0) {
        hole->descr = CGNS_NEW(cgns_descr, hole->ndescr);
        if (hole->descr == NULL) {
            hole->ndescr = 0;
            CGNS_FREE(id);
            return CG_ERROR;
        }
        for (n=0; n<hole->ndescr; n++) {
            hole->descr[n].id = id[n];
            hole->descr[n].link = cgi_read_link(id[n]);
            hole->descr[n].in_link = linked;
            if (cgi_read_string(id[n], hole->descr[n].name,
                &hole->descr[n].text)) return CG_ERROR;
        }
        CGNS_FREE(id);
    }

     /* UserDefinedData_t */
    if (cgi_read_user_data(linked, hole->id, &hole->nuser_data,
        &hole->user_data)) return CG_ERROR;

    return CG_OK;
}

int cgi_read_zboco(int in_link, double parent_id, cgns_zboco **zboco)
{
    int nnod, n, linked;
    double *id;

    if (cgi_get_nodes(parent_id, "ZoneBC_t", &nnod, &id)) return CG_ERROR;
    if (nnod<=0) {
        zboco[0] = 0;
        return CG_OK;
    }
    zboco[0] = CGNS_NEW(cgns_zboco, 1);
    if (zboco[0] == NULL) {
        CGNS_FREE(id);
        return CG_ERROR;
    }
    zboco[0]->id = id[0];
    zboco[0]->link = cgi_read_link(id[0]);
    zboco[0]->in_link = in_link;
    linked = zboco[0]->link ? 1 : in_link;
    CGNS_FREE(id);

     /* Name */
    if (cgio_get_name(cg->cgio, zboco[0]->id, zboco[0]->name)) {
        cg_io_error("cgio_get_name");
        return CG_ERROR;
    }

     /* get number of BC_t */
    if (cgi_get_nodes(zboco[0]->id, "BC_t", &zboco[0]->nbocos, &id)) return CG_ERROR;
    if (zboco[0]->nbocos > 0) {
        zboco[0]->boco = CGNS_NEW(cgns_boco,zboco[0]->nbocos);
        if (zboco[0]->boco == NULL) {
            zboco[0]->nbocos = 0;
            CGNS_FREE(id);
            return CG_ERROR;
        }
        for (n=0; n<zboco[0]->nbocos; n++) {
            zboco[0]->boco[n].id = id[n];
            zboco[0]->boco[n].link = cgi_read_link(id[n]);
            zboco[0]->boco[n].in_link = linked;
            if (cgi_read_boco(&zboco[0]->boco[n])) {
                CGNS_FREE(id);
                return CG_ERROR;
            }
        }               /* loop through BC_t nodes      */
        CGNS_FREE(id);
    }

     /* Descriptor_t, DataClass_t, DimensionalUnits_t */
    if (cgi_read_DDD(linked, zboco[0]->id, &zboco[0]->ndescr, &zboco[0]->descr,
        &zboco[0]->data_class, &zboco[0]->units)) return CG_ERROR;

     /* ReferenceState_t */
    if (cgi_read_state(linked, zboco[0]->id, &zboco[0]->state)) return CG_ERROR;

     /* UserDefinedData_t */
    if (cgi_read_user_data(linked, zboco[0]->id, &zboco[0]->nuser_data,
        &zboco[0]->user_data)) return CG_ERROR;

    return CG_OK;
}

int cgi_read_boco(cgns_boco *boco)
{
    int ierr=0, modified = 0;
    int linked = boco->link ? 1 : boco->in_link;
    int nIA_t, n, i;
    double *IA_id, *id;
    char *boconame;
    char_33 name, data_type;
    cgns_ptset *ptset;
    int ndim;
    cgsize_t dim_vals[12];
    void *vdata;

     /* get BC_t */
    if (cgi_read_string(boco->id, boco->name, &boconame) ||
        cgi_BCType(boconame, &boco->type)) return CG_ERROR;
    CGNS_FREE(boconame);

    /* GridLocation_t */
    if (cg->version > 1200) {
        if (cgi_read_location(boco->id, boco->name, &boco->location)) return CG_ERROR;
    } else {
     /* Until version 1.2, GridLocation was under BCDataSet_t */
        if (boco->ndataset) {   /* Wild assumption that all BCDataSet have same
                       GridLocation_t value */
            if (cgi_read_location(boco->dataset[0].id, boco->dataset[0].name,
                &boco->location)) return CG_ERROR;
        } else {
            boco->location= CGNS_ENUMV(Vertex);
        }
    }

     /* read point set */
    if (cgi_read_one_ptset(linked, boco->id, &boco->ptset)) return CG_ERROR;
    if (boco->ptset == 0) {
        cgi_error("Boundary condition patch '%s' not defined",boco->name);
        return CG_ERROR;
    }

#ifdef CG_FIX_ELEMENTLIST_RANGE
    /* fix ElementList/Range - no longer allowed (CPEX 0031) */
    if (boco->ptset->type == CGNS_ENUMV(ElementList) ||
        boco->ptset->type == CGNS_ENUMV(ElementRange)) {
        modified++;
        if (boco->ptset->type == CGNS_ENUMV(ElementList)) {
            boco->ptset->type = CGNS_ENUMV(PointList);
            strcpy(boco->ptset->name, "PointList");
        } else {
            boco->ptset->type = CGNS_ENUMV(PointRange);
            strcpy(boco->ptset->name, "PointRange");
        }
        if (Cdim == 1) boco->location = CGNS_ENUMV(Vertex);
        else if (Cdim == 2) boco->location = CGNS_ENUMV(EdgeCenter);
        else boco->location = CGNS_ENUMV(FaceCenter);
    }
#endif

    /* fix GridLocation */
#ifdef CG_FIX_BC_CELL_CENTER
    if (boco->location == CGNS_ENUMV(CellCenter)) {
        if (Cdim == 1) boco->location = CGNS_ENUMV(Vertex);
        else if (Cdim == 2) boco->location = CGNS_ENUMV(EdgeCenter);
        else boco->location = CGNS_ENUMV(FaceCenter);
        cgi_warning("GridLocation CellCenter for BC_t is deprecated - "
            "changed to %s", GridLocationName[boco->location]);
        modified++;
    }
#endif

     /* FamilyName_t */ /* -- FAMILY TREE -- */
    if (cgi_read_family_name(linked, boco->id, boco->name, boco->family_name))
        return CG_ERROR;

    /* CPEX 0034 */
    if (cgi_get_nodes(boco->id, "AdditionalFamilyName_t", &boco->nfamname, &id))
        return CG_ERROR;
    if (boco->nfamname > 0) {
        char *fam;
        boco->famname = CGNS_NEW(cgns_famname, boco->nfamname);
        if (boco->famname == NULL) {
            boco->nfamname = 0;
            CGNS_FREE(id);
            return CG_ERROR;
        }
        for (n = 0; n < boco->nfamname; n++) {
            boco->famname[n].id = id[n];
            if (cgi_read_string(id[n], boco->famname[n].name, &fam)) return CG_ERROR;
            snprintf(boco->famname[n].family, CG_FULL_PATH_BUFFER_SIZE, "%s", fam);
            CGNS_FREE(fam);
        }
        CGNS_FREE(id);
    }

     /* InwardNormalList */
    boco->normal = 0;
    if (cgi_get_nodes(boco->id, "IndexArray_t", &nIA_t, &IA_id))
        return CG_ERROR;
    for (n=0; n<nIA_t; n++) {
        if (cgio_get_name(cg->cgio, IA_id[n], name)) {
            cg_io_error("cgio_get_name");
            return CG_ERROR;
        }
        if (strcmp(name, "InwardNormalList")) continue;

        boco->normal = CGNS_NEW(cgns_array, 1);
        if (boco->normal == NULL) return CG_ERROR;
        boco->normal->id = IA_id[n];
        boco->normal->link = cgi_read_link(IA_id[n]);
        boco->normal->in_link = linked;
        if (cgi_read_node(IA_id[n], boco->normal->name, boco->normal->data_type,
            &boco->normal->data_dim, boco->normal->dim_vals, &boco->normal->data,
            READ_DATA)) {
            cgi_error("Error reading boco->normal");
            return CG_ERROR;
        }

     /* set to NULL useless elements of data structure */
        boco->normal->ndescr = 0;
        boco->normal->units = 0;
        boco->normal->exponents = 0;
        boco->normal->convert = 0;

     /* data verify */
        if (boco->normal->data_dim!=2 || boco->normal->dim_vals[0]!=Pdim ||
            boco->normal->dim_vals[1]!=boco->ptset->size_of_patch ||
            (strcmp(boco->normal->data_type,"R4") &&
             strcmp(boco->normal->data_type,"R8"))) {
            /*printf("boco->normal->dim_vals[1]=%d, boco->ptset->size_of_patch=%d\n",
                boco->normal->dim_vals[1],boco->ptset->size_of_patch);*/
            cgi_error("InwardNormalList incorrectly defined for BC_t '%s'",boco->name);
            return CG_ERROR;
        }
        break;
    }
    if (nIA_t) CGNS_FREE(IA_id);

     /* InwardNormalIndex */
    boco->Nindex = 0;
    if (cgi_get_nodes(boco->id, "\"int[IndexDimension]\"", &nIA_t, &IA_id))
        return CG_ERROR;
    for (n=0; n<nIA_t; n++) {

        if (cgio_get_name(cg->cgio, IA_id[n], name)) {
            cg_io_error("cgio_get_name");
            return CG_ERROR;
        }
        if (strcmp(name, "InwardNormalIndex")) continue;

        boco->index_id=IA_id[n];

        if (cgi_read_node(IA_id[n], name, data_type, &ndim, dim_vals,
                &vdata, READ_DATA)) return CG_ERROR;
        if (strcmp(data_type,"I4")!=0 || dim_vals[0]!=Idim) {
            cgi_error("InwardNormalIndex incorrectly defined for BC_t '%s'",boco->name);
            return CG_ERROR;
        }
        boco->Nindex = (int *)vdata;
        break;
    }
    if (nIA_t) CGNS_FREE(IA_id);

     /* BCDataSet_t */
    if (cgi_read_dataset(linked, boco->id, &boco->ndataset, &boco->dataset))
        return CG_ERROR;

     /* Verify that BCData for Dirichlet/Neumann contains the right number of data */
    for (n=0; n<boco->ndataset; n++) {
        ptset = boco->dataset[n].ptset ? boco->dataset[n].ptset : boco->ptset;
        if (boco->dataset[n].dirichlet) {
            for (i=0; i<boco->dataset[n].dirichlet->narrays; i++) {
                cgns_array array = boco->dataset[n].dirichlet->array[i];
                if (array.data_dim!=1 || (array.dim_vals[0] != 1 &&
                    array.dim_vals[0] != ptset->size_of_patch)) {
                    cgi_error("Wrong array size for Dirichlet data");
                    return CG_ERROR;
                }
            }
        }
        if (boco->dataset[n].neumann) {
            for (i=0; i<boco->dataset[n].neumann->narrays; i++) {
                cgns_array array = boco->dataset[n].neumann->array[i];
                if (array.data_dim!=1 || (array.dim_vals[0] != 1 &&
                    array.dim_vals[0] != ptset->size_of_patch)) {
                    cgi_error("Wrong array size for Neumann data");
                    return CG_ERROR;
                }
            }
        }
    }

    if ((cg->version <= 1270 || modified) &&
        cg->mode == CG_MODE_MODIFY && !linked) {
        double dummy_id;
        /* fix point set name */
        if (cgio_get_name(cg->cgio, boco->ptset->id, name) ||
            strcmp(name, boco->ptset->name)) {
            if (cgio_set_name(cg->cgio, boco->id, boco->ptset->id,
                    boco->ptset->name)) {
                cg_io_error("cgio_set_name");
                return CG_ERROR;
            }
        }
        /* fix grid location */
        ierr = cgio_get_node_id(cg->cgio, boco->id, "GridLocation",
                                &dummy_id);
        if (!ierr) cgi_delete_node(boco->id, dummy_id);
        if (boco->location != CGNS_ENUMV(Vertex)) {
            const char *locname = GridLocationName[boco->location];
            cgsize_t len = (cgsize_t)strlen(locname);
            if (cgi_new_node(boco->id, "GridLocation", "GridLocation_t",
                    &dummy_id, "C1", 1, &len, locname))
                return CG_ERROR;
        }
    }

     /* Descriptor_t, DataClass_t, DimensionalUnits_t */
    if (cgi_read_DDD(linked, boco->id, &boco->ndescr, &boco->descr,
        &boco->data_class, &boco->units)) return CG_ERROR;

     /* ReferenceState_t */
    if (cgi_read_state(linked, boco->id, &boco->state)) return CG_ERROR;

     /* Ordinal_t */
    if (cgi_read_ordinal(boco->id, &boco->ordinal)) return CG_ERROR;

     /* BCProperty_t */
    if (cgi_read_bprop(linked, boco->id, &boco->bprop)) return CG_ERROR;

     /* UserDefinedData_t */
    if (cgi_read_user_data(linked, boco->id, &boco->nuser_data,
        &boco->user_data)) return CG_ERROR;

    return CG_OK;
}

int cgi_read_bprop(int in_link, double parent_id, cgns_bprop **bprop)
{
    int nchild, n, linked;
    double *id;
    char *type_name;    /* allocated in cgi_read_node */
    char_33 name;

     /* get number of BCProperty_t nodes and their ID */
    if (cgi_get_nodes(parent_id, "BCProperty_t", &nchild, &id)) return CG_ERROR;
    if (nchild<=0) {
        bprop[0]=0;
        return CG_OK;
    } else if (nchild>1) {
        cgi_error("Error: Multiple BCProperty_t found...");
        CGNS_FREE(id);
        return CG_ERROR;
    }
    bprop[0] = CGNS_NEW(cgns_bprop, 1);
    if (bprop[0] == NULL) {
        CGNS_FREE(id);
        return CG_ERROR;
    }
    bprop[0]->id = id[0];
    bprop[0]->link = cgi_read_link(id[0]);
    bprop[0]->in_link = in_link;
    linked = bprop[0]->link ? 1 : in_link;
    CGNS_FREE(id);

     /* Descriptor_t */
    if (cgi_get_nodes(bprop[0]->id, "Descriptor_t", &nchild, &id)) return CG_ERROR;
    bprop[0]->ndescr = 0;
    if (nchild>0) {
        bprop[0]->ndescr = nchild;
        bprop[0]->descr = CGNS_NEW(cgns_descr, nchild);
        if (bprop[0]->descr == NULL) {
            bprop[0]->ndescr = 0;
            CGNS_FREE(id);
            return CG_ERROR;
        }
        for (n=0; n<nchild; n++) {
            bprop[0]->descr[n].id = id[n];
            bprop[0]->descr[n].link = cgi_read_link(id[n]);
            bprop[0]->descr[n].in_link = linked;
            if (cgi_read_string(id[n], bprop[0]->descr[n].name,
                &bprop[0]->descr[n].text)) return CG_ERROR;
        }
        CGNS_FREE(id);
    }

     /* UserDefinedData_t */
    if (cgi_read_user_data(linked, bprop[0]->id, &bprop[0]->nuser_data,
        &bprop[0]->user_data)) return CG_ERROR;

     /* WallFunction_t */
    if (cgi_get_nodes(bprop[0]->id, "WallFunction_t", &nchild, &id)) return CG_ERROR;
    if (nchild<=0) {
        bprop[0]->bcwall = 0;
    } else if (nchild>1) {
        cgi_error("Error: Multiple WallFunction_t found...");
        CGNS_FREE(id);
        return CG_ERROR;
    } else {
        bprop[0]->bcwall = CGNS_NEW(cgns_bcwall, 1);
        if (bprop[0]->bcwall == NULL) {
            CGNS_FREE(id);
            return CG_ERROR;
        }
        bprop[0]->bcwall->id = id[0];
        bprop[0]->bcwall->link = cgi_read_link(id[0]);
        bprop[0]->bcwall->in_link = linked;
        in_link = bprop[0]->bcwall->link ? 1 : linked;
        CGNS_FREE(id);

     /* Descriptor_t */
        if (cgi_get_nodes(bprop[0]->bcwall->id, "Descriptor_t", &nchild, &id))
            return CG_ERROR;
        bprop[0]->bcwall->ndescr = 0;
        if (nchild>0) {
            bprop[0]->bcwall->ndescr = nchild;
            bprop[0]->bcwall->descr = CGNS_NEW(cgns_descr, nchild);
            if (bprop[0]->bcwall->descr == NULL) {
                bprop[0]->bcwall->ndescr = 0;
                CGNS_FREE(id);
                return CG_ERROR;
            }
            for (n=0; n<nchild; n++) {
                bprop[0]->bcwall->descr[n].id = id[n];
                bprop[0]->bcwall->descr[n].link = cgi_read_link(id[n]);
                bprop[0]->bcwall->descr[n].in_link = in_link;
                if (cgi_read_string(id[n], bprop[0]->bcwall->descr[n].name,
                    &bprop[0]->bcwall->descr[n].text)) return CG_ERROR;
            }
            CGNS_FREE(id);
        }

     /* UserDefinedData_t */
        if (cgi_read_user_data(in_link, bprop[0]->bcwall->id,
            &bprop[0]->bcwall->nuser_data, &bprop[0]->bcwall->user_data))
            return CG_ERROR;

     /* WallFunctionType_t */
        if (cgi_get_nodes(bprop[0]->bcwall->id, "WallFunctionType_t",
            &nchild, &id)) return CG_ERROR;
        if (nchild==0) {
            cgi_error("Error: WallFunctionType_t missing under WallFunction_t");
            return CG_ERROR;
        } else if (nchild >1) {
            cgi_error("File incorrect: multiple definition of WallFunctionType");
            CGNS_FREE(id);
            return CG_ERROR;
        } else {
            if (cgi_read_string(id[0], name, &type_name)) return CG_ERROR;
            CGNS_FREE(id);
            if (cgi_WallFunctionType(type_name, &bprop[0]->bcwall->type)) return CG_ERROR;
            CGNS_FREE(type_name);
        }
    }

     /* Area_t */
    if (cgi_get_nodes(bprop[0]->id, "Area_t", &nchild, &id)) return CG_ERROR;
    if (nchild<=0) {
        bprop[0]->bcarea = 0;
    } else if (nchild>1) {
        cgi_error("Error: Multiple Area_t found...");
        CGNS_FREE(id);
        return CG_ERROR;
    } else {
        bprop[0]->bcarea = CGNS_NEW(cgns_bcarea, 1);
        if (bprop[0]->bcarea == NULL) {
            CGNS_FREE(id);
            return CG_ERROR;
        }
        bprop[0]->bcarea->id = id[0];
        bprop[0]->bcarea->link = cgi_read_link(id[0]);
        bprop[0]->bcarea->in_link = linked;
        in_link = bprop[0]->bcarea->link ? 1 : linked;
        CGNS_FREE(id);

     /* Descriptor_t */
        if (cgi_get_nodes(bprop[0]->bcarea->id, "Descriptor_t", &nchild, &id))
            return CG_ERROR;
        bprop[0]->bcarea->ndescr = 0;
        if (nchild>0) {
            bprop[0]->bcarea->ndescr = nchild;
            bprop[0]->bcarea->descr = CGNS_NEW(cgns_descr, nchild);
            if (bprop[0]->bcarea->descr == NULL) {
                bprop[0]->bcarea->ndescr = 0;
                CGNS_FREE(id);
                return CG_ERROR;
            }
            for (n=0; n<nchild; n++) {
                bprop[0]->bcarea->descr[n].id = id[n];
                bprop[0]->bcarea->descr[n].link = cgi_read_link(id[n]);
                bprop[0]->bcarea->descr[n].in_link = in_link;
                if (cgi_read_string(id[n], bprop[0]->bcarea->descr[n].name,
                    &bprop[0]->bcarea->descr[n].text)) return CG_ERROR;
            }
            CGNS_FREE(id);
        }

     /* UserDefinedData_t */
        if (cgi_read_user_data(in_link, bprop[0]->bcarea->id,
            &bprop[0]->bcarea->nuser_data, &bprop[0]->bcarea->user_data))
            return CG_ERROR;

     /* AreaType_t */
        if (cgi_get_nodes(bprop[0]->bcarea->id, "AreaType_t", &nchild, &id))
            return CG_ERROR;
        if (nchild==0) {
            cgi_error("Error: AreaType_t missing under Area_t");
            return CG_ERROR;
        } else if (nchild >1) {
            cgi_error("File incorrect: multiple definition of AreaType");
            CGNS_FREE(id);
            return CG_ERROR;
        } else {
            if (cgi_read_string(id[0], name, &type_name)) return CG_ERROR;
            CGNS_FREE(id);
            if (cgi_AreaType(type_name, &bprop[0]->bcarea->type)) return CG_ERROR;
            CGNS_FREE(type_name);
        }

     /* DataArray_t: SurfaceArea <real,1,1>, RegionName <char, 1, 32> */
        if (cgi_get_nodes(bprop[0]->bcarea->id, "DataArray_t", &nchild, &id))
            return CG_ERROR;
        if (nchild==0) {
            cgi_error("Error: SurfaceArea and RegionName missing under Area_t");
            return CG_ERROR;
        } else if (nchild!=2) {
            cgi_error("Error: 2 DataArray_t (SurfaceArea & RegionName) required under Area_t");
            CGNS_FREE(id);
            return CG_ERROR;
        }
        bprop[0]->bcarea->narrays = nchild;
        bprop[0]->bcarea->array = CGNS_NEW(cgns_array, bprop[0]->bcarea->narrays);
        if (bprop[0]->bcarea->array == NULL) {
            bprop[0]->bcarea->narrays = 0;
            CGNS_FREE(id);
            return CG_ERROR;
        }

        for (n=0; n<(bprop[0]->bcarea->narrays); n++) {
            cgns_array *array;
            bprop[0]->bcarea->array[n].id = id[n];
            bprop[0]->bcarea->array[n].link = cgi_read_link(id[n]);
            bprop[0]->bcarea->array[n].in_link = in_link;

            if (cgi_read_array(&bprop[0]->bcarea->array[n], "Area_t",
                bprop[0]->bcarea->id)) return CG_ERROR;

             /* check data */
            array = &bprop[0]->bcarea->array[n];
            if ((strcmp("SurfaceArea",array->name)==0 && (strcmp(array->data_type,"R4")
                || array->data_dim!=1 || array->dim_vals[0]!=1)) ||
                (strcmp("RegionName",array->name)==0 && (strcmp(array->data_type,"C1")
                || array->data_dim!=1 || array->dim_vals[0]!=32)) ){
                cgi_error("Error: Array '%s' incorrectly sized",array->name);
                CGNS_FREE(id);
                return CG_ERROR;
            } else if (strcmp("SurfaceArea",array->name) && strcmp("RegionName",array->name)) {
                cgi_error("Error: Wrong DataArray_t found under Area_t: '%s'",array->name);
                CGNS_FREE(id);
                return CG_ERROR;
            }
        } /* loop through arrays */
        CGNS_FREE(id);
    }
    return CG_OK;
}

int cgi_read_dataset(int in_link, double parent_id, int *ndataset,
                     cgns_dataset **dataset)
{
    int n, i, nnod, linked;
    double *id, *ids;
    char_33 name;
    char *string_data;
    double *IA_id, *IR_id;
    int nIA_t, nIR_t, nn;

     /* BCDataSet_t */
    if (cgi_get_nodes(parent_id, "BCDataSet_t", ndataset, &id)) return CG_ERROR;
    if (*ndataset<=0) {
        dataset[0]=0;
        return CG_OK;
    }
    dataset[0]=CGNS_NEW(cgns_dataset, (*ndataset));
    if (dataset[0] == NULL) {
        (*ndataset) = 0;
        CGNS_FREE(id);
        return CG_ERROR;
    }
    for (n=0; n<*ndataset; n++) {
        dataset[0][n].id = id[n];
        dataset[0][n].link = cgi_read_link(id[n]);
        dataset[0][n].in_link = in_link;
        linked = dataset[0][n].link ? 1 : in_link;
        if (cgi_read_string(dataset[0][n].id, dataset[0][n].name, &string_data) ||
            cgi_BCType(string_data, &dataset[0][n].type)) return CG_ERROR;
        CGNS_FREE(string_data);

     /* Descriptor_t, DataClass_t, DimensionalUnits_t */
        if (cgi_read_DDD(linked, dataset[0][n].id, &dataset[0][n].ndescr,
            &dataset[0][n].descr, &dataset[0][n].data_class,
            &dataset[0][n].units)) return CG_ERROR;

     /* ReferenceState_t */
        if (cgi_read_state(linked, dataset[0][n].id, &dataset[0][n].state))
            return CG_ERROR;

     /* BCData_t */
        dataset[0][n].dirichlet=dataset[0][n].neumann=0;
        if (cgi_get_nodes(dataset[0][n].id, "BCData_t", &nnod, &ids)) return CG_ERROR;
        if (nnod>0) {

            for (i=0; i<nnod; i++) {
             /* Name */
                if (cgio_get_name(cg->cgio, ids[i], name)) {
                    cg_io_error("cgio_get_name");
                    return CG_ERROR;
                }
                if (strcmp(name,"DirichletData")==0) {
                    if (dataset[0][n].dirichlet!=0) {
                        cgi_error("Dirichet Data defined more than once...");
                        return CG_ERROR;
                    }
                    dataset[0][n].dirichlet=CGNS_NEW(cgns_bcdata, 1);
                    if (dataset[0][n].dirichlet == NULL) return CG_ERROR;
                    dataset[0][n].dirichlet->id = ids[i];
                    dataset[0][n].dirichlet->link = cgi_read_link(ids[i]);
                    dataset[0][n].dirichlet->in_link = linked;
                    strcpy(dataset[0][n].dirichlet->name,"DirichletData");
                    if (cgi_read_bcdata(dataset[0][n].dirichlet)) return CG_ERROR;
                } else if (strcmp(name,"NeumannData")==0) {
                    if (dataset[0][n].neumann!=0) {
                        cgi_error("Neumann Data defined more than once...");
                        return CG_ERROR;
                    }
                    dataset[0][n].neumann=CGNS_NEW(cgns_bcdata, 1);
                    if (dataset[0][n].neumann == NULL) return CG_ERROR;
                    dataset[0][n].neumann->id = ids[i];
                    dataset[0][n].neumann->link = cgi_read_link(ids[i]);
                    dataset[0][n].neumann->in_link = linked;
                    strcpy(dataset[0][n].neumann->name,"NeumannData");
                    if (cgi_read_bcdata(dataset[0][n].neumann)) return CG_ERROR;
                }
            }
            CGNS_FREE(ids);
        }

     /* UserDefinedData_t */
        if (cgi_read_user_data(linked, dataset[0][n].id,
            &dataset[0][n].nuser_data, &dataset[0][n].user_data)) return CG_ERROR;

     /* GridLocation_t */
        if (cgi_read_location(dataset[0][n].id, dataset[0][n].name,
            &dataset[0][n].location)) return CG_ERROR;

     /* PointSet */
        /* get number of IndexArray_t and IndexRange_t nodes and their
         * ID
         */
        if (cgi_get_nodes(dataset[0][n].id, "IndexArray_t", &nIA_t,
                          &IA_id)) return CG_ERROR;
        if (cgi_get_nodes(dataset[0][n].id, "IndexRange_t", &nIR_t,
                          &IR_id)) return CG_ERROR;

        /* initialized */
        dataset[0][n].ptset = 0;

        for (nn=0; nn<nIR_t; nn++)
        {
            if (cgio_get_name(cg->cgio, IR_id[nn], name)) {
                cg_io_error("cgio_get_name");
                return CG_ERROR;
            }

            if (strcmp(name,"PointRange") && strcmp(name,"ElementRange"))
            {
                cgi_error("Invalid name for IndexRange_t");
                return CG_ERROR;
            }
            if (dataset[0][n].ptset!=0) {
                cgi_error("Multiple definition of boundary patch found");
                return CG_ERROR;
            }
            dataset[0][n].ptset = CGNS_NEW(cgns_ptset, 1);
            if (dataset[0][n].ptset == NULL) return CG_ERROR;
            if (strcmp(name,"ElementRange")==0)
              dataset[0][n].ptset->type = CGNS_ENUMV(ElementRange);
            else
              dataset[0][n].ptset->type = CGNS_ENUMV(PointRange);
            dataset[0][n].ptset->id=IR_id[nn];
            dataset[0][n].ptset->link=cgi_read_link(IR_id[nn]);
            dataset[0][n].ptset->in_link=linked;
            if (cgi_read_ptset(dataset[0][n].id, dataset[0][n].ptset))
                return CG_ERROR;
        }
        if (nIR_t) CGNS_FREE(IR_id);

        for (nn=0; nn<nIA_t; nn++)
        {
            if (cgio_get_name(cg->cgio, IA_id[nn], name)) {
                cg_io_error("cgio_get_name");
                return CG_ERROR;
            }
            if (strcmp(name, "PointList") && strcmp(name,"ElementList"))
                continue;

            if (dataset[0][n].ptset!=0) {
                cgi_error("Multiple definition of boundary patch found");
                return CG_ERROR;
            }
            dataset[0][n].ptset = CGNS_NEW(cgns_ptset, 1);
            if (dataset[0][n].ptset == NULL) return CG_ERROR;
            if (strcmp(name,"ElementList")==0)
              dataset[0][n].ptset->type = CGNS_ENUMV( ElementList );
            else
              dataset[0][n].ptset->type = CGNS_ENUMV( PointList );
            dataset[0][n].ptset->id = IA_id[nn];
            dataset[0][n].ptset->link = cgi_read_link(IA_id[nn]);
            dataset[0][n].ptset->in_link = linked;
            if (cgi_read_ptset(dataset[0][n].id, dataset[0][n].ptset))
                return CG_ERROR;
        }

        if (nIA_t) CGNS_FREE(IA_id);

    }
    CGNS_FREE(id);

    return CG_OK;
}

int cgi_read_bcdata(cgns_bcdata *bcdata)
{
    int n, linked = bcdata->link ? 1 : bcdata->in_link;
    double *id;

     /* DataArray_t */
    if (cgi_get_nodes(bcdata->id, "DataArray_t", &bcdata->narrays, &id))
        return CG_ERROR;
    if (bcdata->narrays>0) {
        bcdata->array = CGNS_NEW(cgns_array, bcdata->narrays);
        if (bcdata->array == NULL) {
            bcdata->narrays = 0;
            CGNS_FREE(id);
            return CG_ERROR;
        }

        for (n=0; n<bcdata->narrays; n++) {
            bcdata->array[n].id = id[n];
            bcdata->array[n].link = cgi_read_link(id[n]);
            bcdata->array[n].in_link = linked;
            cgi_read_array(&bcdata->array[n],"BCData_t",bcdata->id);
        }
        CGNS_FREE(id);
    }

     /* Descriptor_t, DataClass_t, DimensionalUnits_t */
    if (cgi_read_DDD(linked, bcdata->id, &bcdata->ndescr, &bcdata->descr,
        &bcdata->data_class, &bcdata->units)) return CG_ERROR;

     /* UserDefinedData_t */
    if (cgi_read_user_data(linked, bcdata->id, &bcdata->nuser_data,
        &bcdata->user_data)) return CG_ERROR;

    return CG_OK;
}

int cgi_read_one_ptset(int linked, double parent_id, cgns_ptset **pptset)
{
    int i, nI_t;
    double *I_id;
    char_33 name;
    cgns_ptset *ptset = NULL;

    /* Every early exit below goes through error_free rather than returning
     * directly, so I_id (from whichever of the two cgi_get_nodes calls is
     * currently open) and ptset (if one was already parsed, from either
     * loop) are both released exactly once.  Before this, six of the eight
     * error paths here leaked I_id, and the "IndexRange_t" cgi_get_nodes
     * failure additionally leaked a ptset already parsed from the
     * IndexArray_t loop -- pre-existing, but only ever reachable when
     * cgi_read_ptset() itself fails, which nothing exercised until the
     * PointRange npts-shape validation added in cgi_read_ptset() this
     * session (confirmed under ASan: LeakSanitizer flagged exactly this
     * call chain once that validation started actually rejecting a
     * malformed file here). nI_t is reliably 0 whenever the I_id it guards
     * is not valid, including on a cgi_get_nodes failure (it sets *nnodes=0
     * unconditionally before anything else can fail), so "if (nI_t)" is a
     * safe guard at error_free even though nI_t is reused across both
     * loops. */
    if (cgi_get_nodes(parent_id, "IndexArray_t", &nI_t, &I_id))
        return CG_ERROR;
    for (i = 0; i < nI_t; i++) {
        if (cgio_get_name(cg->cgio, I_id[i], name)) {
            cg_io_error("cgio_get_name for PointList");
            goto error_free;
        }
        if (strcmp(name, "PointList") && strcmp(name, "ElementList"))
            continue;
        if (ptset != NULL) {
            cgi_error("Multiple definitions of PointList/PointRange");
            goto error_free;
        }
        ptset = CGNS_NEW(cgns_ptset, 1);
        if (ptset == NULL) goto error_free;
        if (0 == strcmp(name, "ElementList"))
            ptset->type = CGNS_ENUMV(ElementList);
        else
            ptset->type = CGNS_ENUMV(PointList);
        ptset->id=I_id[i];
        ptset->link=cgi_read_link(I_id[i]);
        ptset->in_link=linked;
        if (cgi_read_ptset(I_id[i], ptset))
            goto error_free;
    }
    if (nI_t) CGNS_FREE(I_id);

    /* nI_t is 0 here if cgi_get_nodes fails, so error_free does not
       free I_id twice */
    if (cgi_get_nodes(parent_id, "IndexRange_t", &nI_t, &I_id))
        goto error_free;
    for (i = 0; i < nI_t; i++) {
        if (cgio_get_name(cg->cgio, I_id[i], name)) {
            cg_io_error("cgio_get_name for PointRange");
            goto error_free;
        }
        if (strcmp(name, "PointRange") && strcmp(name, "ElementRange"))
            continue;
        if (ptset != NULL) {
            cgi_error("Multiple definitions of PointList/PointRange");
            goto error_free;
        }
        ptset = CGNS_NEW(cgns_ptset, 1);
        if (ptset == NULL) goto error_free;
        if (0 == strcmp(name, "ElementRange"))

            ptset->type = CGNS_ENUMV(ElementRange);
        else
            ptset->type = CGNS_ENUMV(PointRange);
        ptset->id=I_id[i];
        ptset->link=cgi_read_link(I_id[i]);
        ptset->in_link=linked;
        if (cgi_read_ptset(I_id[i], ptset))
            goto error_free;
    }
    if (nI_t) CGNS_FREE(I_id);

    *pptset = ptset;
    return CG_OK;

error_free:
    if (nI_t) CGNS_FREE(I_id);
    CGNS_FREE(ptset);
    return CG_ERROR;
}

int cgi_read_ptset(double parent_id, cgns_ptset *ptset)
{
    int ndim;
    cgsize_t dim_vals[12];
    void **dummy=0;

     /* Get name of point set just to verify consistency */
    if (cgi_read_node(ptset->id, ptset->name, ptset->data_type, &ndim, dim_vals,
        dummy, SKIP_DATA)) {
        cgi_error("Error reading ptset");
        return CG_ERROR;
    }

     /* change read data for ElementList/Range stuff */
    if (cg->version <= 1200 && ndim == 1 &&
        (ptset->type == CGNS_ENUMV(ElementRange) ||
         ptset->type == CGNS_ENUMV(ElementList))) {
        ndim = 2;
        dim_vals[1]=dim_vals[0];
        dim_vals[0]=Idim;
        if (cg->mode == CG_MODE_MODIFY && ptset->link == 0 &&
            ptset->in_link == 0) {
            if (cgio_set_dimensions(cg->cgio, ptset->id, CG_SIZE_DATATYPE,
                    2, dim_vals)) {
                cg_io_error("cgio_set_dimensions");
                return CG_ERROR;
            }
        }
    }

     /* verify that the name matches the type intended */
    if (INVALID_ENUM(ptset->type,NofValidPointSetTypes)) {
        cgi_error("Invalid point set type: '%s'",ptset->name);
        return CG_ERROR;
    }

     /* verify data type */
    if (strcmp(ptset->data_type,"I4") && strcmp(ptset->data_type,"I8")) {
        cgi_error("Data type %s not supported for point set type %d",
            ptset->data_type, ptset->type);
        return CG_ERROR;
    }

     /* verify dimension vector */
    if (!(ndim==2 && dim_vals[0]>0 && dim_vals[1]>0)) {
        cgi_error("Invalid definition of point set:  ptset->type='%s', ndim=%d, dim_vals[0]=%" PRIdCGSIZE ,
            PointSetTypeName[ptset->type], ndim, dim_vals[0]);
        return CG_ERROR;
    }

     /* npts */
    ptset->npts = dim_vals[1];

     /* size_of_patch */
    if (ptset->type == CGNS_ENUMV(PointList) ||
        ptset->type == CGNS_ENUMV(ElementList) ||
        ptset->type == CGNS_ENUMV(PointListDonor) ||
        ptset->type == CGNS_ENUMV(CellListDonor)) {
        ptset->size_of_patch = ptset->npts;
    }
    else {
     /* read points to calculate size_of_patch */
        /* A range holds two corners of rdim values each. Use the node's
           own rdim rather than Idim, which can be stale outside a zone,
           and check the shape before reading the second corner. */
        int i;
        cgsize_t rdim = dim_vals[0];
        if (dim_vals[1] != 2 || rdim > CGIO_MAX_DIMENSIONS) {
            cgi_error("Invalid definition of point set '%s' (type=%s): "
                      "expected shape [%" PRIdCGSIZE ", 2], got [%"
                      PRIdCGSIZE ", %" PRIdCGSIZE "]", ptset->name,
                      PointSetTypeName[ptset->type], rdim,
                      dim_vals[0], dim_vals[1]);
            return CG_ERROR;
        }
        if (0 == strcmp(ptset->data_type,"I8")) {
            cglong_t total = 1;
            cglong_t *pnts = CGNS_NEW(cglong_t, 2*rdim);
            if (pnts == NULL) return CG_ERROR;
            if (cgio_read_all_data_type(cg->cgio, ptset->id, ptset->data_type, pnts)) {
                cg_io_error("cgio_read_all_data_type");
                CGNS_FREE(pnts);
                return CG_ERROR;
            }
#if CG_SIZEOF_SIZE == 32
            if (cgio_check_dimensions((int)(2*rdim), pnts)) {
                cg_io_error("cgio_check_dimensions");
                CGNS_FREE(pnts);
                return CG_ERROR;
            }
#endif
            for (i=0; i<rdim; i++) total *= (pnts[i+rdim]-pnts[i]+1);
            CGNS_FREE(pnts);
#if CG_SIZEOF_SIZE == 32
            if (total > CG_MAX_INT32) {
                cgi_error("patch size too large for a 32-bit integer");
                return CG_ERROR;
            }
#endif
            ptset->size_of_patch = (cgsize_t)total;
        }
        else if (0 == strcmp(ptset->data_type,"I4")) {
            int *pnts = CGNS_NEW(int, 2*rdim);
            if (pnts == NULL) return CG_ERROR;
            if (cgio_read_all_data_type(cg->cgio, ptset->id, ptset->data_type, pnts)) {

                cg_io_error("cgio_read_all_data_type");
                CGNS_FREE(pnts);
                return CG_ERROR;
            }
            // Compute size
            ptset->size_of_patch = 1;
            for (i=0; i<rdim; i++) ptset->size_of_patch *= (pnts[i+rdim]-pnts[i]+1);
            CGNS_FREE(pnts);
        }
        else {
            cgi_error("Invalid datatype for a range pointset");
            return CG_ERROR;
        }
    }
    return CG_OK;
}

int cgi_read_equations_node(int linked, cgns_equations** equations)
{
    double* id;
    int n, nnod, ndim;
    char* string_data;
    char_33 name, data_type;
    cgsize_t dim_vals[12];
    void* vdata;

    /* GoverningEquations_t */
    equations[0]->governing = 0;
    if (cgi_get_nodes(equations[0]->id, "GoverningEquations_t", &nnod, &id))
        return CG_ERROR;
    if (nnod > 0) {
        equations[0]->governing = CGNS_NEW(cgns_governing, 1);
        if (equations[0]->governing == NULL) {
            CGNS_FREE(id);
            return CG_ERROR;
        }
        equations[0]->governing->id = id[0];
        equations[0]->governing->link = cgi_read_link(id[0]);
        equations[0]->governing->in_link = linked;
        if (cgi_read_string(id[0], equations[0]->governing->name, &string_data) ||
            cgi_GoverningEquationsType(string_data, &equations[0]->governing->type))
            return CG_ERROR;
        CGNS_FREE(string_data);
        CGNS_FREE(id);

        /* initialize dependants */
        equations[0]->governing->diffusion_model = 0;

        /* DiffusionModel */
        if (cgi_get_nodes(equations[0]->governing->id,
            "\"int[1+...+IndexDimension]\"", &nnod, &id)) return CG_ERROR;
        if (nnod > 0) {
            if (cgi_read_node(id[0], name, data_type, &ndim,
                dim_vals, &vdata, READ_DATA)) {
                cgi_error("Error reading diffusion model");
                return CG_ERROR;
            }
            if (ndim != 1 || dim_vals[0] <= 0 ||
                strcmp(data_type, "I4")) {
                cgi_error("Diffusion Model '%s' defined incorrectly", name);
                return CG_ERROR;
            }
            equations[0]->governing->dim_vals = (int)dim_vals[0],
                equations[0]->governing->diffusion_model = (int*)vdata;
            CGNS_FREE(id);
        }

        /* Descriptor_t */
        if (cgi_get_nodes(equations[0]->governing->id, "Descriptor_t",
            &equations[0]->governing->ndescr, &id)) return CG_ERROR;
        if (equations[0]->governing->ndescr > 0) {
            equations[0]->governing->descr = CGNS_NEW(cgns_descr, equations[0]->governing->ndescr);
            if (equations[0]->governing->descr == NULL) {
                equations[0]->governing->ndescr = 0;
                CGNS_FREE(id);
                return CG_ERROR;
            }
            for (n = 0; n < equations[0]->governing->ndescr; n++) {
                equations[0]->governing->descr[n].id = id[n];
                equations[0]->governing->descr[n].link = cgi_read_link(id[n]);
                equations[0]->governing->descr[n].in_link = linked;
                if (cgi_read_string(id[n], equations[0]->governing->descr[n].name,
                    &equations[0]->governing->descr[n].text)) return CG_ERROR;
            }
            CGNS_FREE(id);
        }

        /* UserDefinedData_t */
        if (cgi_read_user_data(linked, equations[0]->governing->id,
            &equations[0]->governing->nuser_data,
            &equations[0]->governing->user_data)) return CG_ERROR;
    }

    /* GasModel_t */
    if (cgi_read_model(linked, equations[0]->id, "GasModel_t",
        &equations[0]->gas)) return CG_ERROR;

    /* ViscosityModel_t */
    if (cgi_read_model(linked, equations[0]->id, "ViscosityModel_t",
        &equations[0]->visc)) return CG_ERROR;

    /* ThermalConductivityModel_t */
    if (cgi_read_model(linked, equations[0]->id, "ThermalConductivityModel_t",
        &equations[0]->conduct)) return CG_ERROR;

    /* TurbulenceClosure_t */
    if (cgi_read_model(linked, equations[0]->id, "TurbulenceClosure_t",
        &equations[0]->closure)) return CG_ERROR;

    /* TurbulenceModel_t */
    if (cgi_read_model(linked, equations[0]->id, "TurbulenceModel_t",
        &equations[0]->turbulence)) return CG_ERROR;

    /* initialize dependants */
    if (equations[0]->turbulence) {
        equations[0]->turbulence->diffusion_model = 0;

        /* DiffusionModel */
        if (cgi_get_nodes(equations[0]->turbulence->id,
            "\"int[1+...+IndexDimension]\"", &nnod, &id)) return CG_ERROR;
        if (nnod > 0) {
            if (cgi_read_node(id[0], name, data_type, &ndim,
                dim_vals, &vdata, READ_DATA)) {
                cgi_error("Error reading Turbulence Diffusion Model");
                return CG_ERROR;
            }
            if (ndim != 1 || dim_vals[0] <= 0 ||
                strcmp(data_type, "I4")) {
                cgi_error("Diffusion Model '%s' defined incorrectly", name);
                return CG_ERROR;
            }
            equations[0]->turbulence->dim_vals = (int)dim_vals[0],
                equations[0]->turbulence->diffusion_model = (int*)vdata;
            CGNS_FREE(id);
        }
    }

    /* ThermalRelaxationModel_t */
    if (cgi_read_model(linked, equations[0]->id, "ThermalRelaxationModel_t",
        &equations[0]->relaxation)) return CG_ERROR;

    /* ChemicalKineticsModel_t */
    if (cgi_read_model(linked, equations[0]->id, "ChemicalKineticsModel_t",
        &equations[0]->chemkin)) return CG_ERROR;

    /* EquationDimension */
    equations[0]->equation_dim = 0;
    if (cgi_get_nodes(equations[0]->id, "\"int\"", &nnod, &id)) return CG_ERROR;
    if (nnod > 0) {
        if (cgi_read_node(id[0], name, data_type, &ndim, dim_vals,
            &vdata, READ_DATA)) {
            cgi_error("Error reading base");
            return CG_ERROR;
        }
        /* verify data */
        if (strcmp(name, "EquationDimension") || strcmp(data_type, "I4") ||
            ndim != 1 || dim_vals[0] != 1) {
            cgi_error("Error reading equation dimension for Flow Equation Set");
            return CG_ERROR;
        }
        equations[0]->equation_dim = *((int*)vdata);
        CGNS_FREE(vdata);
        CGNS_FREE(id);
    }

    /* Descriptor_t, DataClass_t, DimensionalUnits_t */
    if (cgi_read_DDD(linked, equations[0]->id, &equations[0]->ndescr,
        &equations[0]->descr, &equations[0]->data_class, &equations[0]->units))
        return CG_ERROR;

    /* UserDefinedData_t */
    if (cgi_read_user_data(linked, equations[0]->id, &equations[0]->nuser_data,
        &equations[0]->user_data)) return CG_ERROR;

    /* EMElectricFieldModel_t */
    if (cgi_read_model(linked, equations[0]->id, "EMElectricFieldModel_t",
        &equations[0]->elecfield)) return CG_ERROR;

    /* EMMagneticFieldModel_t */
    if (cgi_read_model(linked, equations[0]->id, "EMMagneticFieldModel_t",
        &equations[0]->magnfield)) return CG_ERROR;

    /* EMConductivityModel_t */
    if (cgi_read_model(linked, equations[0]->id, "EMConductivityModel_t",
        &equations[0]->emconduct)) return CG_ERROR;

    return CG_OK;

}

int cgi_read_equations_from_list(int in_link, _childnode_t* nodelist, int nnodes,
    cgns_equations** equations)
{
    int nnod, start, linked;

    nnod = nnodes;
    start = 0;
    if (nnod <= 0) {
        equations[0] = 0;
        return CG_OK;
    }
    equations[0] = CGNS_NEW(cgns_equations, 1);
    if (equations[0] == NULL) return CG_ERROR;
    equations[0]->id = nodelist[start].id;
    equations[0]->link = cgi_read_link(nodelist[start].id);
    equations[0]->in_link = in_link;
    linked = equations[0]->link ? 1 : in_link;
    strcpy(equations[0]->name, "FlowEquationSet");

    if (cgi_read_equations_node(linked, equations)) return CG_ERROR;
    return  CG_OK;
}

int cgi_read_equations(int in_link, double parent_id,
                       cgns_equations **equations)
{
    double *id;
    int nnod, linked;

    if (cgi_get_nodes(parent_id, "FlowEquationSet_t", &nnod, &id)) return CG_ERROR;
    if (nnod<=0) {
        equations[0]=0;
        return CG_OK;
    }
    equations[0] = CGNS_NEW(cgns_equations, 1);
    if (equations[0] == NULL) {
        CGNS_FREE(id);
        return CG_ERROR;
    }
    equations[0]->id = id[0];
    equations[0]->link = cgi_read_link(id[0]);
    equations[0]->in_link = in_link;
    linked = equations[0]->link ? 1 : in_link;
    CGNS_FREE(id);
    strcpy(equations[0]->name, "FlowEquationSet");

    if (cgi_read_equations_node(linked, equations)) return CG_ERROR;

    return CG_OK;
}

int cgi_read_model(int in_link, double parent_id, char *label,
                   cgns_model **model)
{
    int n, nnod, linked;
    double *id;
    char *string_data;

    if (cgi_get_nodes(parent_id, label, &nnod, &id)) return CG_ERROR;

    if (nnod<=0) {
        model[0]=0;
        return CG_OK;
    }
    model[0] = CGNS_NEW(cgns_model,1);
    if (model[0] == NULL) {
        CGNS_FREE(id);
        return CG_ERROR;
    }
    model[0]->id = id[0];
    model[0]->link = cgi_read_link(id[0]);
    model[0]->in_link = in_link;
    linked = model[0]->link ? 1 : in_link;
    CGNS_FREE(id);

     /* Model Type */
    if (cgi_read_string(model[0]->id, model[0]->name, &string_data)) return CG_ERROR;
    if (cgi_ModelType(string_data, &model[0]->type)) return CG_ERROR;
    CGNS_FREE(string_data);

     /* Descriptor_t, DataClass_t, DimensionalUnits_t */
    if (cgi_read_DDD(linked, model[0]->id, &model[0]->ndescr,
        &model[0]->descr, &model[0]->data_class, &model[0]->units)) return CG_ERROR;

     /* DataArray_t */
    if (cgi_get_nodes(model[0]->id, "DataArray_t", &model[0]->narrays, &id))
        return CG_ERROR;

    if (model[0]->narrays>0) {
        model[0]->array = CGNS_NEW(cgns_array, model[0]->narrays);
        if (model[0]->array == NULL) {
            model[0]->narrays = 0;
            CGNS_FREE(id);
            return CG_ERROR;
        }
        for (n=0; n<model[0]->narrays; n++) {
            model[0]->array[n].id = id[n];
            model[0]->array[n].link = cgi_read_link(id[n]);
            model[0]->array[n].in_link = linked;
            if (cgi_read_array(&model[0]->array[n],"Model_t",
                model[0]->id)) return CG_ERROR;

             /* verify data */
            if (model[0]->array[n].data_dim!=1 ||
                model[0]->array[n].dim_vals[0]!=1) {
                cgi_error("Wrong data dimension in %s definition",model[0]->name);
                return CG_ERROR;
            }
        }
        CGNS_FREE(id);
    }

     /* UserDefinedData_t */
    if (cgi_read_user_data(linked, model[0]->id, &model[0]->nuser_data,
        &model[0]->user_data)) return CG_ERROR;

    return CG_OK;
}

int cgi_read_state_from_list(int in_link, const _childnode_t *nodelist, int nnodes, cgns_state** state)
{
    char_33 name;
    int n, nnod, defined = 0, linked;
    int start = 0;
    char* string_data;
    double* id;
    
    nnod = nnodes;    
    if (nnod <= 0) {
        state[0] = 0;
        return CG_OK;
    }
    state[0] = CGNS_NEW(cgns_state, 1);
    if (state[0] == NULL) return CG_ERROR;
    state[0]->id = nodelist[start].id;
    state[0]->link = cgi_read_link(nodelist[start].id);
    state[0]->in_link = in_link;
    linked = state[0]->link ? 1 : in_link;

    /* Name */
    snprintf(state[0]->name, sizeof(state[0]->name), "%s", nodelist[start].name);

    /* initialize dependents */
    state[0]->data_class = CGNS_ENUMV(DataClassNull);
    state[0]->StateDescription = 0;
    state[0]->ndescr = 0;

    /* Descriptor_t and ReferenceStateDescription */
    if (cgi_get_nodes(state[0]->id, "Descriptor_t", &nnod, &id)) return CG_ERROR;

    if (nnod > 0) {

        for (n = 0; n < nnod; n++) {
            if (cgio_get_name(cg->cgio, id[n], name)) {
                cg_io_error("cgio_get_name");
                return CG_ERROR;
            }
            if (strcmp(name, "ReferenceStateDescription")) {
                cgns_descr *grown = state[0]->ndescr == 0 ? CGNS_NEW(cgns_descr, 1) :
                    CGNS_RENEW(cgns_descr, state[0]->ndescr + 1, state[0]->descr);
                if (grown == NULL) {
                    CGNS_FREE(id);
                    return CG_ERROR;
                }
                state[0]->descr = grown;

                state[0]->descr[state[0]->ndescr].id = id[n];
                state[0]->descr[state[0]->ndescr].link = cgi_read_link(id[n]);
                state[0]->descr[state[0]->ndescr].in_link = linked;
                if (cgi_read_string(id[n], state[0]->descr[state[0]->ndescr].name,
                    &state[0]->descr[state[0]->ndescr].text)) return CG_ERROR;
                state[0]->ndescr++;
            }
            else {
                if (defined) {
                    cgi_error("Reference State node may only hold one ReferenceStateDescription");
                    return CG_ERROR;
                }
                state[0]->StateDescription = CGNS_NEW(cgns_descr, 1);
                if (state[0]->StateDescription == NULL) {
                    CGNS_FREE(id);
                    return CG_ERROR;
                }
                state[0]->StateDescription->id = id[n];
                state[0]->StateDescription->link = cgi_read_link(id[n]);
                state[0]->StateDescription->in_link = linked;
                if (cgi_read_string(id[n], state[0]->StateDescription->name,
                    &state[0]->StateDescription->text)) return CG_ERROR;
                defined++;
            }
        }
        CGNS_FREE(id);
    }

    /* DataClass_t */
    if (cgi_get_nodes(state[0]->id, "DataClass_t", &nnod, &id)) return CG_ERROR;
    if (nnod > 0) {
        if (cgi_read_string(id[0], name, &string_data)) return CG_ERROR;
        cgi_DataClass(string_data, &state[0]->data_class);
        CGNS_FREE(string_data);
        CGNS_FREE(id);
    }

    /* DimensionalUnits_t */
    if (cgi_read_units(linked, state[0]->id, &state[0]->units)) return CG_ERROR;


    /* DataArray_t */
    if (cgi_get_nodes(state[0]->id, "DataArray_t", &state[0]->narrays, &id))
        return CG_ERROR;
    if (state[0]->narrays > 0) {
        state[0]->array = CGNS_NEW(cgns_array, state[0]->narrays);
        if (state[0]->array == NULL) {
            state[0]->narrays = 0;
            CGNS_FREE(id);
            return CG_ERROR;
        }
        for (n = 0; n < state[0]->narrays; n++) {
            state[0]->array[n].id = id[n];
            state[0]->array[n].link = cgi_read_link(id[n]);
            state[0]->array[n].in_link = linked;
            if (cgi_read_array(&state[0]->array[n], "ReferenceState_t",
                state[0]->id)) return CG_ERROR;

            /* verify data */
            if (state[0]->array[n].data_dim != 1 ||
                state[0]->array[n].dim_vals[0] != 1) {
                cgi_error("Wrong data dimension in Reference State definition");
                return CG_ERROR;
            }
        }
        CGNS_FREE(id);
    }

    /* UserDefinedData_t */
    if (cgi_read_user_data(linked, state[0]->id, &state[0]->nuser_data,
        &state[0]->user_data)) return CG_ERROR;

    return CG_OK;
}


int cgi_read_state(int in_link, double parent_id, cgns_state **state)
{
    char_33 name;
    int n, nnod, defined=0, linked;
    double *id;
    char *string_data;

    if (cgi_get_nodes(parent_id, "ReferenceState_t", &nnod, &id)) return CG_ERROR;
    if (nnod<=0) {
        state[0]=0;
        return CG_OK;
    }
    state[0] = CGNS_NEW(cgns_state, 1);
    if (state[0] == NULL) {
        CGNS_FREE(id);
        return CG_ERROR;
    }
    state[0]->id=id[0];
    state[0]->link=cgi_read_link(id[0]);
    state[0]->in_link=in_link;
    linked = state[0]->link ? 1 : in_link;
    CGNS_FREE(id);

     /* Name */
    if (cgio_get_name(cg->cgio, state[0]->id, state[0]->name)) {
        cg_io_error("cgio_get_name");
        return CG_ERROR;
    }

     /* initialize dependents */
    state[0]->data_class = CGNS_ENUMV( DataClassNull );
    state[0]->StateDescription = 0;
    state[0]->ndescr=0;

     /* Descriptor_t and ReferenceStateDescription */
    if (cgi_get_nodes(state[0]->id, "Descriptor_t", &nnod, &id)) return CG_ERROR;

    if (nnod>0) {

        for (n=0; n<nnod; n++) {
            if (cgio_get_name(cg->cgio, id[n], name)) {
                cg_io_error("cgio_get_name");
                return CG_ERROR;
            }
            if (strcmp(name,"ReferenceStateDescription")) {
                cgns_descr *grown = state[0]->ndescr == 0 ? CGNS_NEW(cgns_descr, 1) :
                    CGNS_RENEW(cgns_descr, state[0]->ndescr + 1, state[0]->descr);
                if (grown == NULL) {
                    CGNS_FREE(id);
                    return CG_ERROR;
                }
                state[0]->descr = grown;

                state[0]->descr[state[0]->ndescr].id = id[n];
                state[0]->descr[state[0]->ndescr].link = cgi_read_link(id[n]);
                state[0]->descr[state[0]->ndescr].in_link = linked;
                if (cgi_read_string(id[n], state[0]->descr[state[0]->ndescr].name,
                    &state[0]->descr[state[0]->ndescr].text)) return CG_ERROR;
                state[0]->ndescr++;
            } else {
                if (defined) {
                    cgi_error("Reference State node may only hold one ReferenceStateDescription");
                    return CG_ERROR;
                }
                state[0]->StateDescription= CGNS_NEW(cgns_descr, 1);
                if (state[0]->StateDescription == NULL) {
                    CGNS_FREE(id);
                    return CG_ERROR;
                }
                state[0]->StateDescription->id = id[n];
                state[0]->StateDescription->link = cgi_read_link(id[n]);
                state[0]->StateDescription->in_link = linked;
                if (cgi_read_string(id[n], state[0]->StateDescription->name,
                    &state[0]->StateDescription->text)) return CG_ERROR;
                defined ++;
            }
        }
        CGNS_FREE(id);
    }

     /* DataClass_t */
    if (cgi_get_nodes(state[0]->id, "DataClass_t", &nnod, &id)) return CG_ERROR;
    if (nnod>0) {
        if (cgi_read_string(id[0], name, &string_data)) return CG_ERROR;
        cgi_DataClass(string_data, &state[0]->data_class);
        CGNS_FREE(string_data);
        CGNS_FREE(id);
    }

     /* DimensionalUnits_t */
    if (cgi_read_units(linked, state[0]->id, &state[0]->units)) return CG_ERROR;


     /* DataArray_t */
    if (cgi_get_nodes(state[0]->id, "DataArray_t", &state[0]->narrays, &id))
        return CG_ERROR;
    if (state[0]->narrays>0) {
        state[0]->array = CGNS_NEW(cgns_array, state[0]->narrays);
        if (state[0]->array == NULL) {
            state[0]->narrays = 0;
            CGNS_FREE(id);
            return CG_ERROR;
        }
        for (n=0; n<state[0]->narrays; n++) {
            state[0]->array[n].id = id[n];
            state[0]->array[n].link = cgi_read_link(id[n]);
            state[0]->array[n].in_link = linked;
            if (cgi_read_array(&state[0]->array[n],"ReferenceState_t",
                state[0]->id)) return CG_ERROR;

             /* verify data */
            if (state[0]->array[n].data_dim!=1 ||
                state[0]->array[n].dim_vals[0]!=1) {
                cgi_error("Wrong data dimension in Reference State definition");
                return CG_ERROR;
            }
        }
        CGNS_FREE(id);
    }

     /* UserDefinedData_t */
    if (cgi_read_user_data(linked, state[0]->id, &state[0]->nuser_data,
        &state[0]->user_data)) return CG_ERROR;

    return CG_OK;
}

int cgi_read_gravity_from_list(int in_link, const _childnode_t *nodelist, const int nnodes, cgns_gravity** gravity)
{
    int i, nnod, linked;
    double* id;
    char_33 temp_name;
    
    //Assume nodelist is full of LabelGravity_t
    nnod = nnodes;
    if (nnod <= 0) {
        gravity[0] = 0;
        return CG_OK;
    }
    gravity[0] = CGNS_NEW(cgns_gravity, 1);
    if (gravity[0] == NULL) return CG_ERROR;
    gravity[0]->id = nodelist[0].id;
    gravity[0]->link = cgi_read_link(nodelist[0].id);
    gravity[0]->in_link = in_link;
    linked = gravity[0]->link ? 1 : in_link;

    /* Name */
    snprintf(gravity[0]->name, sizeof(gravity[0]->name), "%s", nodelist[0].name);

    /* initialize dependents */
    gravity[0]->vector = 0;
    gravity[0]->narrays = 0;

    /* Descriptor_t, DataClass_t, DimensionalUnits_t */
    if (cgi_read_DDD(linked, gravity[0]->id, &gravity[0]->ndescr,
        &gravity[0]->descr, &gravity[0]->data_class, &gravity[0]->units))
        return CG_ERROR;

    /* DataArray_t:  GravityVector */
    if (cgi_get_nodes(gravity[0]->id, "DataArray_t", &nnod, &id)) return CG_ERROR;
    for (i = 0; i < nnod; i++) {
        if (cgio_get_name(cg->cgio, id[i], temp_name)) {
            cg_io_error("cgio_get_name");
            return CG_ERROR;
        }

        /* GravityVector */
        if (strcmp(temp_name, "GravityVector") == 0) {
            gravity[0]->vector = CGNS_NEW(cgns_array, 1);
            if (gravity[0]->vector == NULL) {
                CGNS_FREE(id);
                return CG_ERROR;
            }
            gravity[0]->vector->id = id[i];
            gravity[0]->vector->link = cgi_read_link(id[i]);
            gravity[0]->vector->in_link = linked;
            if (cgi_read_array(gravity[0]->vector, "Gravity_t",
                gravity[0]->id)) return CG_ERROR;
            gravity[0]->narrays = 1;

            /* check data */
            if (strcmp(gravity[0]->vector->data_type, "R4")) {
                cgi_error("Datatype %s not supported for gravity vector", gravity[0]->vector->data_type);
                return CG_ERROR;
            }
            if (gravity[0]->vector->data_dim != 1 || gravity[0]->vector->dim_vals[0] != Pdim) {
                cgi_error("Error exit:  Gravity vector incorrectly dimensioned");
                return CG_ERROR;
            }
        }
    }   /* loop through DataArray_t */
    if (nnod) CGNS_FREE(id);

    /* check data */
    if (gravity[0]->vector == 0) {
        cgi_error("Error exit: Gravity vector undefined in Gravity_t node");
        return CG_ERROR;
    }

    /* UserDefinedData_t */
    if (cgi_read_user_data(linked, gravity[0]->id, &gravity[0]->nuser_data,
        &gravity[0]->user_data)) return CG_ERROR;

    return CG_OK;
}


int cgi_read_gravity(int in_link, double parent_id, cgns_gravity **gravity)
{
    int i, nnod, linked;
    double *id;
    char_33 temp_name;

    if (cgi_get_nodes(parent_id, "Gravity_t", &nnod, &id)) return CG_ERROR;
    if (nnod<=0) {
        gravity[0]=0;
        return CG_OK;
    }
    gravity[0] = CGNS_NEW(cgns_gravity, 1);
    if (gravity[0] == NULL) {
        CGNS_FREE(id);
        return CG_ERROR;
    }
    gravity[0]->id=id[0];

    gravity[0]->link=cgi_read_link(id[0]);
    gravity[0]->in_link=in_link;
    linked = gravity[0]->link ? 1 : in_link;
    CGNS_FREE(id);

     /* Name */
    if (cgio_get_name(cg->cgio, gravity[0]->id, gravity[0]->name)) {
        cg_io_error("cgio_get_name");
        return CG_ERROR;
    }

     /* initialize dependents */
    gravity[0]->vector=0;
    gravity[0]->narrays = 0;

     /* Descriptor_t, DataClass_t, DimensionalUnits_t */
    if (cgi_read_DDD(linked, gravity[0]->id, &gravity[0]->ndescr,
        &gravity[0]->descr, &gravity[0]->data_class, &gravity[0]->units))
        return CG_ERROR;

     /* DataArray_t:  GravityVector */
    if (cgi_get_nodes(gravity[0]->id, "DataArray_t", &nnod, &id)) return CG_ERROR;
    for (i=0; i<nnod; i++) {
        if (cgio_get_name(cg->cgio, id[i], temp_name)) {
            cg_io_error("cgio_get_name");
            return CG_ERROR;
        }

     /* GravityVector */
        if (strcmp(temp_name,"GravityVector")==0) {
            gravity[0]->vector = CGNS_NEW(cgns_array, 1);
            if (gravity[0]->vector == NULL) {
                CGNS_FREE(id);
                return CG_ERROR;
            }
            gravity[0]->vector->id = id[i];
            gravity[0]->vector->link = cgi_read_link(id[i]);
            gravity[0]->vector->in_link = linked;
            if (cgi_read_array(gravity[0]->vector, "Gravity_t",
                gravity[0]->id)) return CG_ERROR;
            gravity[0]->narrays = 1;

             /* check data */
            if (strcmp(gravity[0]->vector->data_type,"R4")) {
                cgi_error("Datatype %s not supported for gravity vector",gravity[0]->vector->data_type);
                return CG_ERROR;
            }
            if (gravity[0]->vector->data_dim != 1 || gravity[0]->vector->dim_vals[0] != Pdim) {
                cgi_error("Error exit:  Gravity vector incorrectly dimensioned");
                return CG_ERROR;
            }
        }
    }   /* loop through DataArray_t */
    if (nnod) CGNS_FREE(id);

     /* check data */
    if (gravity[0]->vector == 0) {
        cgi_error("Error exit: Gravity vector undefined in Gravity_t node");
        return CG_ERROR;
    }

     /* UserDefinedData_t */
    if (cgi_read_user_data(linked, gravity[0]->id, &gravity[0]->nuser_data,
        &gravity[0]->user_data)) return CG_ERROR;

    return CG_OK;
}

int cgi_read_axisym_from_list(int in_link, _childnode_t* nodelist, int nnodes, cgns_axisym** axisym)
{
    int i, nnod, linked, ref_point_flag = 0, axis_flag = 0;
    double* id;
    char_33 temp_name;

    nnod = nnodes;
    if (nnod <= 0) {
        axisym[0] = 0;
        return CG_OK;
    }
    if (Pdim != 2) {
        cgi_error("Error: Axisymmetry_t can only be defined for 2D data model");
        return CG_ERROR;
    }
    axisym[0] = CGNS_NEW(cgns_axisym, 1);
    if (axisym[0] == NULL) return CG_ERROR;
    axisym[0]->id = nodelist[0].id;
    axisym[0]->link = cgi_read_link(nodelist[0].id);
    axisym[0]->in_link = in_link;
    linked = axisym[0]->link ? 1 : in_link;

    /* Name */
    snprintf(axisym[0]->name, sizeof(axisym[0]->name), "%s", nodelist[0].name);
    
    /* initialize dependents */
    axisym[0]->narrays = 0;

    /* Descriptor_t, DataClass_t, DimensionalUnits_t */
    if (cgi_read_DDD(linked, axisym[0]->id, &axisym[0]->ndescr,
        &axisym[0]->descr, &axisym[0]->data_class, &axisym[0]->units))
        return CG_ERROR;

    /* DataArray_t:
    Required: AxisymmetryReferencePoint, AxisymmetryAxisVector
    Optional: AxisymmetryAngle, CoordinateNames
     */
    if (cgi_get_nodes(axisym[0]->id, "DataArray_t", &nnod, &id)) return CG_ERROR;
    if (nnod > 0) {
        axisym[0]->array = CGNS_NEW(cgns_array, nnod);
        if (axisym[0]->array == NULL) {
            CGNS_FREE(id);
            return CG_ERROR;
        }
    }

    for (i = 0; i < nnod; i++) {
        if (cgio_get_name(cg->cgio, id[i], temp_name)) {
            cg_io_error("cgio_get_name");
            return CG_ERROR;
        }
        /* AxisymmetryReferencePoint & AxisymmetryAxisVector */
        if (strcmp(temp_name, "AxisymmetryReferencePoint") == 0 ||
            strcmp(temp_name, "AxisymmetryAxisVector") == 0) {

            if (strcmp(temp_name, "AxisymmetryReferencePoint") == 0) ref_point_flag = 1;
            else if (strcmp(temp_name, "AxisymmetryAxisVector") == 0) axis_flag = 1;

            axisym[0]->array[axisym[0]->narrays].id = id[i];
            axisym[0]->array[axisym[0]->narrays].link = cgi_read_link(id[i]);
            axisym[0]->array[axisym[0]->narrays].in_link = linked;
            if (cgi_read_array(&axisym[0]->array[axisym[0]->narrays],
                "Axisymmetry_t", axisym[0]->id)) return CG_ERROR;

            /* check data */
            if (strcmp(axisym[0]->array[axisym[0]->narrays].data_type, "R4")) {
                cgi_error("Error: Datatype %s not supported for %s",
                    axisym[0]->array[axisym[0]->narrays].data_type, temp_name);
                return CG_ERROR;
            }
            if (axisym[0]->array[axisym[0]->narrays].data_dim != 1 ||
                axisym[0]->array[axisym[0]->narrays].dim_vals[0] != Pdim) {
                cgi_error("Error: %s incorrectly dimensioned", temp_name);
                return CG_ERROR;
            }
            axisym[0]->narrays++;
        }
        /* AxisymmetryAngle */
        else if (strcmp(temp_name, "AxisymmetryAngle") == 0) {
            axisym[0]->array[axisym[0]->narrays].id = id[i];
            axisym[0]->array[axisym[0]->narrays].link = cgi_read_link(id[i]);
            axisym[0]->array[axisym[0]->narrays].in_link = linked;
            if (cgi_read_array(&axisym[0]->array[axisym[0]->narrays],
                "Axisymmetry_t", axisym[0]->id)) return CG_ERROR;

            /* check data */
            if (strcmp(axisym[0]->array[axisym[0]->narrays].data_type, "R4")) {
                cgi_error("Error: Datatype %s not supported for %s",
                    axisym[0]->array[axisym[0]->narrays].data_type, temp_name);
                return CG_ERROR;
            }
            if (axisym[0]->array[axisym[0]->narrays].data_dim != 1 ||
                axisym[0]->array[axisym[0]->narrays].dim_vals[0] != 1) {
                cgi_error("Error: %s incorrectly dimensioned", temp_name);
                return CG_ERROR;
            }
            axisym[0]->narrays++;
        }
        /* CoordinateNames */
        else if (strcmp(temp_name, "CoordinateNames") == 0) {
            axisym[0]->array[axisym[0]->narrays].id = id[i];
            axisym[0]->array[axisym[0]->narrays].link = cgi_read_link(id[i]);
            axisym[0]->array[axisym[0]->narrays].in_link = linked;
            if (cgi_read_array(&axisym[0]->array[axisym[0]->narrays],
                "Axisymmetry_t", axisym[0]->id)) return CG_ERROR;

            /* check data */
            if (strcmp(axisym[0]->array[axisym[0]->narrays].data_type, "C1")) {
                cgi_error("Error: Datatype %s not supported for %s",
                    axisym[0]->array[axisym[0]->narrays].data_type, temp_name);
                return CG_ERROR;
            }
            if (axisym[0]->array[axisym[0]->narrays].data_dim != 2 ||
                axisym[0]->array[axisym[0]->narrays].dim_vals[0] != 32 ||
                axisym[0]->array[axisym[0]->narrays].dim_vals[1] != 2) {
                cgi_error("Error: %s incorrectly dimensioned", temp_name);
                return CG_ERROR;
            }
            axisym[0]->narrays++;
        }
    }   /* loop through DataArray_t */
    if (nnod) CGNS_FREE(id);

    /* check data */
    if (!ref_point_flag || !axis_flag) {
        cgi_error("Error: AxisymmetryReferencePoint & AxisymmetryAxisVector are required");
        return CG_ERROR;
    }

    /* UserDefinedData_t */
    if (cgi_read_user_data(linked, axisym[0]->id, &axisym[0]->nuser_data,
        &axisym[0]->user_data)) return CG_ERROR;

    return CG_OK;
}

int cgi_read_axisym(int in_link, double parent_id, cgns_axisym **axisym)
{
    int i, nnod, linked, ref_point_flag=0, axis_flag=0;
    double *id;
    char_33 temp_name;

    if (cgi_get_nodes(parent_id, "Axisymmetry_t", &nnod, &id)) return CG_ERROR;
    if (nnod<=0) {
        axisym[0]=0;
        return CG_OK;
    }
    if (Pdim !=2) {
        cgi_error("Error: Axisymmetry_t can only be defined for 2D data model");
        return CG_ERROR;
    }
    axisym[0] = CGNS_NEW(cgns_axisym, 1);
    if (axisym[0] == NULL) {
        CGNS_FREE(id);
        return CG_ERROR;
    }
    axisym[0]->id=id[0];
    axisym[0]->link=cgi_read_link(id[0]);
    axisym[0]->in_link=in_link;
    linked = axisym[0]->link ? 1 : in_link;
    CGNS_FREE(id);

     /* Name */
    if (cgio_get_name(cg->cgio, axisym[0]->id, axisym[0]->name)) {
        cg_io_error("cgio_get_name");
        return CG_ERROR;
    }

     /* initialize dependents */
    axisym[0]->narrays=0;

     /* Descriptor_t, DataClass_t, DimensionalUnits_t */
    if (cgi_read_DDD(linked, axisym[0]->id, &axisym[0]->ndescr,
        &axisym[0]->descr, &axisym[0]->data_class, &axisym[0]->units))
        return CG_ERROR;

     /* DataArray_t:
     Required: AxisymmetryReferencePoint, AxisymmetryAxisVector
     Optional: AxisymmetryAngle, CoordinateNames
      */
    if (cgi_get_nodes(axisym[0]->id, "DataArray_t", &nnod, &id)) return CG_ERROR;
    if (nnod > 0) {
        axisym[0]->array = CGNS_NEW(cgns_array, nnod);
        if (axisym[0]->array == NULL) {
            CGNS_FREE(id);
            return CG_ERROR;
        }
    }

    for (i=0; i<nnod; i++) {
        if (cgio_get_name(cg->cgio, id[i], temp_name)) {
            cg_io_error("cgio_get_name");
            return CG_ERROR;
        }
     /* AxisymmetryReferencePoint & AxisymmetryAxisVector */
        if (strcmp(temp_name,"AxisymmetryReferencePoint")==0 ||
            strcmp(temp_name,"AxisymmetryAxisVector")==0) {

            if (strcmp(temp_name,"AxisymmetryReferencePoint")==0) ref_point_flag = 1;
            else if (strcmp(temp_name,"AxisymmetryAxisVector")==0) axis_flag = 1;

            axisym[0]->array[axisym[0]->narrays].id = id[i];
            axisym[0]->array[axisym[0]->narrays].link = cgi_read_link(id[i]);
            axisym[0]->array[axisym[0]->narrays].in_link = linked;
            if (cgi_read_array(&axisym[0]->array[axisym[0]->narrays],
                "Axisymmetry_t", axisym[0]->id)) return CG_ERROR;

             /* check data */
            if (strcmp(axisym[0]->array[axisym[0]->narrays].data_type,"R4")) {
                cgi_error("Error: Datatype %s not supported for %s",
                axisym[0]->array[axisym[0]->narrays].data_type, temp_name);
                return CG_ERROR;
            }
            if (axisym[0]->array[axisym[0]->narrays].data_dim != 1 ||
                axisym[0]->array[axisym[0]->narrays].dim_vals[0] != Pdim) {
                cgi_error("Error: %s incorrectly dimensioned",temp_name);
                return CG_ERROR;
            }
            axisym[0]->narrays ++;
        }
     /* AxisymmetryAngle */
        else if (strcmp(temp_name,"AxisymmetryAngle")==0) {
            axisym[0]->array[axisym[0]->narrays].id = id[i];
            axisym[0]->array[axisym[0]->narrays].link = cgi_read_link(id[i]);
            axisym[0]->array[axisym[0]->narrays].in_link = linked;
            if (cgi_read_array(&axisym[0]->array[axisym[0]->narrays],
                "Axisymmetry_t", axisym[0]->id)) return CG_ERROR;

             /* check data */
            if (strcmp(axisym[0]->array[axisym[0]->narrays].data_type,"R4")) {
                cgi_error("Error: Datatype %s not supported for %s",
                axisym[0]->array[axisym[0]->narrays].data_type, temp_name);
                return CG_ERROR;
            }
            if (axisym[0]->array[axisym[0]->narrays].data_dim != 1 ||
                axisym[0]->array[axisym[0]->narrays].dim_vals[0] != 1) {
                cgi_error("Error: %s incorrectly dimensioned",temp_name);
                return CG_ERROR;
            }
            axisym[0]->narrays ++;
        }
     /* CoordinateNames */
        else if (strcmp(temp_name,"CoordinateNames")==0) {
            axisym[0]->array[axisym[0]->narrays].id = id[i];
            axisym[0]->array[axisym[0]->narrays].link = cgi_read_link(id[i]);
            axisym[0]->array[axisym[0]->narrays].in_link = linked;
            if (cgi_read_array(&axisym[0]->array[axisym[0]->narrays],
                "Axisymmetry_t", axisym[0]->id)) return CG_ERROR;

             /* check data */
            if (strcmp(axisym[0]->array[axisym[0]->narrays].data_type,"C1")) {
                cgi_error("Error: Datatype %s not supported for %s",
                axisym[0]->array[axisym[0]->narrays].data_type, temp_name);
                return CG_ERROR;
            }
            if (axisym[0]->array[axisym[0]->narrays].data_dim != 2 ||
                axisym[0]->array[axisym[0]->narrays].dim_vals[0] != 32 ||
                axisym[0]->array[axisym[0]->narrays].dim_vals[1] != 2) {
                cgi_error("Error: %s incorrectly dimensioned",temp_name);
                return CG_ERROR;
            }
            axisym[0]->narrays ++;
        }
    }   /* loop through DataArray_t */
    if (nnod) CGNS_FREE(id);

     /* check data */
    if (!ref_point_flag || !axis_flag) {
        cgi_error("Error: AxisymmetryReferencePoint & AxisymmetryAxisVector are required");
        return CG_ERROR;
    }

     /* UserDefinedData_t */
    if (cgi_read_user_data(linked, axisym[0]->id, &axisym[0]->nuser_data,
        &axisym[0]->user_data)) return CG_ERROR;

    return CG_OK;
}

int cgi_read_rotating_from_list(int in_link, _childnode_t* nodelist, int nnodes, cgns_rotating** rotating)
{
    int i, nnod, linked, rot_rate_flag = 0, rot_center_flag = 0;
    double* id;
    char_33 temp_name;

    nnod = nnodes;
    if (nnod <= 0) {
        rotating[0] = 0;
        return CG_OK;
    }
    rotating[0] = CGNS_NEW(cgns_rotating, 1);
    if (rotating[0] == NULL) return CG_ERROR;
    rotating[0]->id = nodelist[0].id;
    rotating[0]->link = cgi_read_link(nodelist[0].id);
    rotating[0]->in_link = in_link;
    linked = rotating[0]->link ? 1 : in_link;

    /* Name */
    snprintf(rotating[0]->name, sizeof(rotating[0]->name), "%s", nodelist[0].name);
    
    /* initialize dependents */
    rotating[0]->narrays = 0;

    /* Descriptor_t, DataClass_t, DimensionalUnits_t */
    if (cgi_read_DDD(linked, rotating[0]->id, &rotating[0]->ndescr,
        &rotating[0]->descr, &rotating[0]->data_class, &rotating[0]->units))
        return CG_ERROR;

    /* DataArray_t:
    Required: RotationCenter, RotationRateVector
    Optional: none
     */
    if (cgi_get_nodes(rotating[0]->id, "DataArray_t", &nnod, &id)) return CG_ERROR;
    if (nnod > 0) {
        rotating[0]->array = CGNS_NEW(cgns_array, nnod);
        if (rotating[0]->array == NULL) {
            CGNS_FREE(id);
            return CG_ERROR;
        }
    }

    for (i = 0; i < nnod; i++) {
        if (cgio_get_name(cg->cgio, id[i], temp_name)) {
            cg_io_error("cgio_get_name");
            return CG_ERROR;
        }
        /* RotationCenter, RotationRateVector */
        if (strcmp(temp_name, "RotationCenter") == 0 ||
            strcmp(temp_name, "RotationRateVector") == 0) {

            if (strcmp(temp_name, "RotationCenter") == 0) rot_center_flag = 1;
            else if (strcmp(temp_name, "RotationRateVector") == 0) rot_rate_flag = 1;

            rotating[0]->array[rotating[0]->narrays].id = id[i];
            rotating[0]->array[rotating[0]->narrays].link = cgi_read_link(id[i]);
            rotating[0]->array[rotating[0]->narrays].in_link = linked;
            if (cgi_read_array(&rotating[0]->array[rotating[0]->narrays],
                "RotatingCoordinates_t", rotating[0]->id)) return CG_ERROR;

            /* check data */
            if (strcmp(rotating[0]->array[rotating[0]->narrays].data_type, "R4")) {
                cgi_error("Error: Datatype %s not supported for %s",
                    rotating[0]->array[rotating[0]->narrays].data_type, temp_name);
                return CG_ERROR;
            }
            if (rotating[0]->array[rotating[0]->narrays].data_dim != 1 ||
                rotating[0]->array[rotating[0]->narrays].dim_vals[0] != Pdim) {
                cgi_error("Error: %s incorrectly dimensioned", temp_name);
                return CG_ERROR;
            }
            rotating[0]->narrays++;
        }
    }   /* loop through DataArray_t */
    if (nnod) CGNS_FREE(id);

    /* check data */
    if (!rot_rate_flag || !rot_center_flag) {
        cgi_error("Error: RotationCenter & RotationRateVector are required");
        return CG_ERROR;
    }

    /* UserDefinedData_t */
    if (cgi_read_user_data(linked, rotating[0]->id, &rotating[0]->nuser_data,
        &rotating[0]->user_data)) return CG_ERROR;

    return CG_OK;
}

int cgi_read_rotating(int in_link, double parent_id, cgns_rotating **rotating)
{
    int i, nnod, linked, rot_rate_flag=0, rot_center_flag=0;
    double *id;
    char_33 temp_name;

    if (cgi_get_nodes(parent_id, "RotatingCoordinates_t", &nnod, &id)) return CG_ERROR;
    if (nnod<=0) {
        rotating[0]=0;
        return CG_OK;
    }
    rotating[0] = CGNS_NEW(cgns_rotating, 1);
    if (rotating[0] == NULL) {
        CGNS_FREE(id);
        return CG_ERROR;
    }
    rotating[0]->id=id[0];

    rotating[0]->link=cgi_read_link(id[0]);
    rotating[0]->in_link=in_link;
    linked = rotating[0]->link ? 1 : in_link;
    CGNS_FREE(id);

     /* Name */
    if (cgio_get_name(cg->cgio, rotating[0]->id, rotating[0]->name)) {
        cg_io_error("cgio_get_name");
        return CG_ERROR;
    }

     /* initialize dependents */
    rotating[0]->narrays=0;

     /* Descriptor_t, DataClass_t, DimensionalUnits_t */
    if (cgi_read_DDD(linked, rotating[0]->id, &rotating[0]->ndescr,
        &rotating[0]->descr, &rotating[0]->data_class, &rotating[0]->units))
        return CG_ERROR;

     /* DataArray_t:
     Required: RotationCenter, RotationRateVector
     Optional: none
      */
    if (cgi_get_nodes(rotating[0]->id, "DataArray_t", &nnod, &id)) return CG_ERROR;
    if (nnod > 0) {
        rotating[0]->array = CGNS_NEW(cgns_array, nnod);
        if (rotating[0]->array == NULL) {
            CGNS_FREE(id);
            return CG_ERROR;
        }
    }

    for (i=0; i<nnod; i++) {
        if (cgio_get_name(cg->cgio, id[i], temp_name)) {
            cg_io_error("cgio_get_name");
            return CG_ERROR;
        }
     /* RotationCenter, RotationRateVector */
        if (strcmp(temp_name,"RotationCenter")==0 ||
            strcmp(temp_name,"RotationRateVector")==0) {

            if (strcmp(temp_name,"RotationCenter")==0) rot_center_flag = 1;
            else if (strcmp(temp_name,"RotationRateVector")==0) rot_rate_flag = 1;

            rotating[0]->array[rotating[0]->narrays].id = id[i];
            rotating[0]->array[rotating[0]->narrays].link = cgi_read_link(id[i]);
            rotating[0]->array[rotating[0]->narrays].in_link = linked;
            if (cgi_read_array(&rotating[0]->array[rotating[0]->narrays],
                "RotatingCoordinates_t", rotating[0]->id)) return CG_ERROR;

             /* check data */
            if (strcmp(rotating[0]->array[rotating[0]->narrays].data_type,"R4")) {
                cgi_error("Error: Datatype %s not supported for %s",
                rotating[0]->array[rotating[0]->narrays].data_type, temp_name);
                return CG_ERROR;
            }
            if (rotating[0]->array[rotating[0]->narrays].data_dim != 1 ||
                rotating[0]->array[rotating[0]->narrays].dim_vals[0] != Pdim) {
                cgi_error("Error: %s incorrectly dimensioned",temp_name);
                return CG_ERROR;
            }
            rotating[0]->narrays ++;
        }
    }   /* loop through DataArray_t */
    if (nnod) CGNS_FREE(id);

     /* check data */
    if (!rot_rate_flag || !rot_center_flag) {
        cgi_error("Error: RotationCenter & RotationRateVector are required");
        return CG_ERROR;
    }

     /* UserDefinedData_t */
    if (cgi_read_user_data(linked, rotating[0]->id, &rotating[0]->nuser_data,
        &rotating[0]->user_data)) return CG_ERROR;

    return CG_OK;
}

/* CPEX 045 */
/* CPEX-0045: read the optional ControlPointDistribution child.
 *
 * The attribute is a *labelled enumeration* node -- name
 * "ControlPointDistribution", label "ControlPointDistribution_t", whose payload
 * is the enumerator's name as a C1 string, exactly as GridLocation_t and
 * DataClass_t are stored -- and deliberately not the name-matched DataArray_t
 * convention used by the sibling LagrangeControlPoints.  It is held in memory
 * decoded, as an I4 scalar.
 *
 * Absence is normal and carries no meaning beyond "not recorded": the stored
 * coordinates alone determine the basis, so no warning is warranted.
 */
static int cgi_read_distribution_node(double parent_id, const char *parent_label,
                                      const char *parent_name, cgns_array **dist)
{
    double *id = 0;
    int nnod = 0;
    char_33 name;
    char *dist_name = 0;    /* allocated in cgi_read_string */
    CGNS_ENUMT(ControlPointDistribution_t) val;
    int *vdata = 0;

    *dist = 0;
    if (cgi_get_nodes(parent_id, "ControlPointDistribution_t", &nnod, &id))
        return CG_ERROR;
    if (nnod == 0) return CG_OK;
    if (nnod > 1) {
        cgi_error("At most one ControlPointDistribution child is "
                  "permitted under %s '%s'; found %d",
                  parent_label, parent_name, nnod);
        CGNS_FREE(id);
        return CG_ERROR;
    }

    if (cgio_get_name(cg->cgio, id[0], name)) {
        cg_io_error("cgio_get_name");
        CGNS_FREE(id);
        return CG_ERROR;
    }
    if (strcmp(name, "ControlPointDistribution")) {
        cgi_error("The control-point distribution child of %s '%s' must be named "
                  "'ControlPointDistribution', not '%s'",
                  parent_label, parent_name, name);
        CGNS_FREE(id);
        return CG_ERROR;
    }

    /* C1 payload: cgi_read_string rejects anything else and NUL-terminates. */
    if (cgi_read_string(id[0], name, &dist_name)) {
        cgi_error("Error reading ControlPointDistribution under %s '%s'",
                  parent_label, parent_name);
        CGNS_FREE(id);
        return CG_ERROR;
    }
    if (cgi_ControlPointDistribution(dist_name, &val)) {
        CGNS_FREE(dist_name);
        CGNS_FREE(id);
        return CG_ERROR;
    }
    CGNS_FREE(dist_name);

    vdata = CGNS_NEW(int, 1);
    if (vdata == NULL) {
        CGNS_FREE(id);
        return CG_ERROR;
    }
    vdata[0] = (int)val;

    *dist = CGNS_NEW(cgns_array, 1);
    if (*dist == NULL) {
        CGNS_FREE(vdata);
        CGNS_FREE(id);
        return CG_ERROR;
    }
    (*dist)->id = id[0];
    (*dist)->link = cgi_read_link(id[0]);
    (*dist)->in_link = 0;
    snprintf((*dist)->name, sizeof((*dist)->name), "%s", name);
    snprintf((*dist)->data_type, sizeof((*dist)->data_type), "%s", "I4");
    (*dist)->data_dim = 1;
    (*dist)->dim_vals[0] = 1;
    (*dist)->data = vdata;   /* ownership transfers to the struct */

    CGNS_FREE(id);
    return CG_OK;
}

int cgi_read_element_interpolation(cgns_elementInterpolation *eltinterpolation)
{
    int i, nnod,ndim;
    double *id;
    /* Must hold CGIO_MAX_DIMENSIONS: cgi_read_node() -> cgio_get_dimensions()
     * writes one value per dimension actually present in the file, and the
     * "ndim != 1" check below only runs after that call has returned. */
    cgsize_t dim_vals[CGIO_MAX_DIMENSIONS];
    void *vdata;
    int *edata;
    char_33 temp_name,data_type;

    /* Name */
    if (cgio_get_name(cg->cgio, eltinterpolation->id, eltinterpolation->name)) {
        cg_io_error("cgio_get_name");
        return CG_ERROR;
    }
    
     /* ElementType_t:
     Required: ElementType_t
      */
    if (cgi_read_node(eltinterpolation->id, eltinterpolation->name, data_type,
            &ndim, &dim_vals[0], &vdata, READ_DATA)) {
        cgi_error("Error reading ElementInterpolation_t node");
        return CG_ERROR;
    }

     /* verify data and add in structure */
    if (strcmp(data_type,"I4")!=0) {
        cgi_error("Unsupported data type for ElementInterpolation_t node = %s",
                data_type);
        if (vdata) CGNS_FREE(vdata);
        return CG_ERROR;
    }
    if (ndim!=1) {
        cgi_error("Wrong number of dimension for ElementInterpolation_t node =%d != 1",
            ndim);
        if (vdata) CGNS_FREE(vdata);
        return CG_ERROR;
    }
    if (dim_vals[0]!=1) {
        cgi_error("Wrong dimension value for ElementInterpolation_t node.");
        if (vdata) CGNS_FREE(vdata);
        return CG_ERROR;
    }
    edata = (int *)vdata;
    eltinterpolation->type = (CGNS_ENUMT(ElementType_t))edata[0];
    CGNS_FREE(vdata);
    if (INVALID_ENUM(eltinterpolation->type, NofValidElementTypes)) {
        cgi_error("Invalid element type %d in ElementInterpolation_t node '%s'",
                  (int)eltinterpolation->type, eltinterpolation->name);
        return CG_ERROR;
    }
    if (cgi_check_interp_key(eltinterpolation->type, 0,
            CGNS_ENUMV(InterpolationTypeNull), eltinterpolation->name))
        return CG_ERROR;

     /* DataArray_t:
     Required: none
     Optional: LagrangeControlPoints
     (ControlPointDistribution is a ControlPointDistribution_t node, not a
     DataArray_t; it is read separately.)
     Not permitted: MonomialCoefficients -- mesh interpolation is nodal only.
      */
    nnod = 0;
    eltinterpolation->lagrangePts = 0;
    eltinterpolation->lagrangeDist = 0;
    /* cgi_get_nodes() sets nnod = 0 before any of its own failure returns, so an
     * unchecked failure here simply skips the loop below.  id is only allocated
     * when nnod > 0, hence the "if (nnod)" on every free.  Errors inside the loop
     * must go through err_free or the id list leaks -- this is the path an
     * old-format file takes, so it is not a rare one. */
    if (cgi_get_nodes(eltinterpolation->id, "DataArray_t", &nnod, &id))
        goto err_free;
    if (nnod > 3) {
        cgi_error("Too many DataArray_t nodes (%d, max 3) under ElementInterpolation_t '%s'",
                  nnod, eltinterpolation->name);
        goto err_free;
    }

    for (i = 0; i < nnod; i++) {
        if (cgio_get_name(cg->cgio, id[i], temp_name)) {
            cg_io_error("cgio_get_name");
            goto err_free;
        }

     /* LagrangeControlPoints */
        if (strcmp(temp_name,"LagrangeControlPoints")==0) {
            eltinterpolation->lagrangePts = CGNS_NEW(cgns_array, 1);
            if (eltinterpolation->lagrangePts == NULL) goto err_free;
            eltinterpolation->lagrangePts[0].id = id[i];
            eltinterpolation->lagrangePts[0].link = cgi_read_link(id[i]);
            eltinterpolation->lagrangePts[0].in_link = 0;
            if (cgi_read_array(&eltinterpolation->lagrangePts[0],
                "LagrangeControlPoints", eltinterpolation->id)) goto err_free;

             /* check data */
            if (strcmp(eltinterpolation->lagrangePts[0].data_type,"R8")) {
                cgi_error("Error: Datatype %s not supported for %s",
                eltinterpolation->lagrangePts[0].data_type, temp_name);
                goto err_free;
            }
            /* check dimension */
            if (eltinterpolation->lagrangePts[0].data_dim != 2) {
                cgi_error("Error: %s incorrectly dimensioned node 'LagrangeControlPoints'",temp_name);
                goto err_free;
            }
            /* CPEX-0045: the extents must agree with the node that declares
             * them.  Mesh interpolation is purely spatial, so the fast axis is
             * the element dimension and the slow axis is the node count of the
             * element's own tag -- which is exact here, serendipity element
             * types carrying their own tag and hence their own cg_npe. */
            {
                int edim = 0, enpe = 0;
                if (cg_element_dimension(eltinterpolation->type, &edim) == CG_OK &&
                    eltinterpolation->lagrangePts[0].dim_vals[0] != (cgsize_t)edim) {
                    cgi_error("Error: LagrangeControlPoints of '%s' has %"PRIdCGSIZE
                              " coordinates per point, expected %d for element type %s",
                              eltinterpolation->name,
                              eltinterpolation->lagrangePts[0].dim_vals[0], edim,
                              cg_ElementTypeName(eltinterpolation->type));
                    goto err_free;
                }
                if (cg_npe(eltinterpolation->type, &enpe) == CG_OK && enpe > 0 &&
                    eltinterpolation->lagrangePts[0].dim_vals[1] != (cgsize_t)enpe) {
                    cgi_error("Error: LagrangeControlPoints of '%s' has %"PRIdCGSIZE
                              " points, expected %d for element type %s",
                              eltinterpolation->name,
                              eltinterpolation->lagrangePts[0].dim_vals[1], enpe,
                              cg_ElementTypeName(eltinterpolation->type));
                    goto err_free;
                }
            }
        }
     /* MonomialCoefficients is not permitted here: mesh interpolation is nodal
      * only (CPEX-0045, the third v2 principle -- the mesh is always defined by
      * control points in parametric space), so modal coefficients belong to
      * SolutionInterpolation_t alone. */
        else if (strcmp(temp_name,"MonomialCoefficients")==0) {
            cgi_error("Error: 'MonomialCoefficients' is not a valid child of an ElementInterpolation_t node; mesh interpolation is nodal only and modal coefficients are solution-only.");
            goto err_free;
        }
        else
        {
            cgi_error("Invalid DataArray_t node '%s' for ElementInterpolation_t node (expected 'LagrangeControlPoints').", temp_name);
            goto err_free;
        }
    }   /* loop through DataArray_t */
    if (nnod) CGNS_FREE(id);

 /* ControlPointDistribution: a labelled enumeration node, following the
  * same convention as InterpolationType_t -- NOT the name-matched DataArray_t
  * convention used by the sibling LagrangeControlPoints. */
    if (cgi_read_distribution_node(eltinterpolation->id, "ElementInterpolation_t",
            eltinterpolation->name, &eltinterpolation->lagrangeDist)) {
        /* lagrangePts was already read successfully above; this return does
         * not go through err_free, so it must free it here itself. */
        cgi_free_element_interpolation(eltinterpolation);
        return CG_ERROR;
    }

    return CG_OK;

err_free:
    if (nnod) CGNS_FREE(id);
    /* lagrangePts may have been allocated and partially populated by
     * cgi_read_array() above before a later validation check failed; every
     * error return past that point must free it symmetrically, the same way
     * cgi_free_element_interpolation() does when the caller tears down the
     * whole struct. */
    cgi_free_element_interpolation(eltinterpolation);
    return CG_ERROR;
}
int cgi_read_solution_interpolation(cgns_solutionInterpolation *sltinterpolation)
{
    int i, nnod,ndim;
    double *id;
    /* see cgi_read_element_interpolation: sized for the file's rank, not ours */
    cgsize_t dim_vals[CGIO_MAX_DIMENSIONS];
    void *vdata;
    int *edata;
    char_33 temp_name,data_type;

    /* Name */
    if (cgio_get_name(cg->cgio, sltinterpolation->id, sltinterpolation->name)) {
        cg_io_error("cgio_get_name");
        return CG_ERROR;
    }
    
     /* Data:
     Required: ElementType_t,spatialDegree,temporalDegree
      */
    sltinterpolation->spatialDegree  = 1;
    sltinterpolation->temporalDegree = 0;
    if (cgi_read_node(sltinterpolation->id, sltinterpolation->name, data_type,
            &ndim, dim_vals, &vdata, READ_DATA)) {
        cgi_error("Error reading SolutionInterpolation_t node");
        return CG_ERROR;
    }

     /* verify data and add in structure */
    if (strcmp(data_type,"I4")!=0) {
        cgi_error("Unsupported data type for SolutionInterpolation_t node = %s",
                data_type);
        if (vdata) CGNS_FREE(vdata);
        return CG_ERROR;
    }
    if (ndim!=1) {
        cgi_error("Wrong number of dimension for SolutionInterpolation_t node =%d != 1",
            ndim);
        if (vdata) CGNS_FREE(vdata);
        return CG_ERROR;
    }
    if (dim_vals[0]!=3) {
        cgi_error("Wrong dimension value for SolutionInterpolation_t node. requires 3 values");
        if (vdata) CGNS_FREE(vdata);
        return CG_ERROR;
    }
    edata = (int *)vdata;
    sltinterpolation->type = (CGNS_ENUMT(ElementType_t))edata[0];
    sltinterpolation->spatialDegree = edata[1];
    sltinterpolation->temporalDegree = edata[2];
    CGNS_FREE(vdata);
    if (INVALID_ENUM(sltinterpolation->type, NofValidElementTypes)) {
        cgi_error("Invalid element type %d in SolutionInterpolation_t node '%s'",
                  (int)sltinterpolation->type, sltinterpolation->name);
        return CG_ERROR;
    }
    /* CPEX-0045: the stored tag is the basic (linear) one, which is what
     * cg_solution_interpolation_write() stores.  Files from pre-adoption
     * drafts may carry a high-order tag (e.g. TETRA_10); normalise it so that
     * every lookup and the (basic, p, q) uniqueness rule see the same key the
     * writer uses, rather than refusing to open the file. */
    {
        CGNS_ENUMT(ElementType_t) basic;
        if (cg_element_basic_element_type(sltinterpolation->type, &basic) != CG_OK) {
            cgi_error("SolutionInterpolation_t node '%s': element type %s has "
                      "no basic element type", sltinterpolation->name,
                      cg_ElementTypeName(sltinterpolation->type));
            return CG_ERROR;
        }
        if (basic != sltinterpolation->type) {
            cgi_warning("SolutionInterpolation_t node '%s' stores element type "
                        "%s; CPEX-0045 stores the basic type, read as %s",
                        sltinterpolation->name,
                        cg_ElementTypeName(sltinterpolation->type),
                        cg_ElementTypeName(basic));
            sltinterpolation->type = basic;
        }
    }
    /* Bound the degrees as they leave the file, mirroring the check
     * cg_solution_interpolation_write() applies as they enter it.  Both are
     * used below to size and divide: the extent check divides by
     * TemporalDegree+1, so a stored -1 would be a division by zero rather
     * than a diagnosable error. */
    if (sltinterpolation->spatialDegree  < 0 ||
        sltinterpolation->spatialDegree  > CG_MAX_ORDER ||
        sltinterpolation->temporalDegree < 0 ||
        sltinterpolation->temporalDegree > CG_MAX_ORDER) {
        cgi_error("Interpolation degrees (spatial=%d, temporal=%d) of "
                  "SolutionInterpolation_t node '%s' out of valid range [0, %d]",
                  sltinterpolation->spatialDegree,
                  sltinterpolation->temporalDegree,
                  sltinterpolation->name, CG_MAX_ORDER);
        return CG_ERROR;
    }

     /* InterpolationType_t:
     Required: InterpolationType
      */
    nnod = 0;
    if (cgi_get_nodes(sltinterpolation->id, "InterpolationType_t", &nnod, &id))
        goto err_free;
    if (nnod != 1) {
      cgi_error("InterpolationType_t node required in SolutionInterpolation_t node.");
      goto err_free;
    }
    else {
        if (cgio_get_name(cg->cgio, id[0], temp_name)) {
            cg_io_error("cgio_get_name");
            goto err_free;
        }
        if (strcmp(temp_name,"InterpolationType")==0) {

            /* A labelled enumeration node: the payload is the enumerator's name
             * as a C1 string, exactly as GridLocation_t and DataClass_t are
             * stored.  cgi_read_string rejects any other datatype and
             * NUL-terminates, so nothing here dereferences an unchecked
             * payload. */
            char *it_name = 0;
            if (cgi_read_string(id[0], temp_name, &it_name)) {
                cgi_error("Error reading InterpolationType_t node");
                goto err_free;
            }
            if (cgi_InterpolationType(it_name,
                    &sltinterpolation->interpolationName)) {
                CGNS_FREE(it_name);
                goto err_free;
            }
            CGNS_FREE(it_name);
            if (INVALID_ENUM(sltinterpolation->interpolationName, NofValidInterpolationTypes)) {
                cgi_error("Invalid interpolation type %d in SolutionInterpolation_t node '%s'",
                          (int)sltinterpolation->interpolationName, sltinterpolation->name);
                goto err_free;
            }
        }
        else {
            cgi_error("Only 'InterpolationType' named node of type InterpolationType_t allowed for SolutionInterpolation_t node.");
            goto err_free;
        }
    }
    if(nnod) CGNS_FREE(id);

    /* The element tag and the InterpolationType are both known only now. */
    if (cgi_check_interp_key(sltinterpolation->type, 1,
            sltinterpolation->interpolationName, sltinterpolation->name))
        return CG_ERROR;
    
     /* DataArray_t:
     Required: none
     Optional: LagrangeControlPoints
     (ControlPointDistribution is a ControlPointDistribution_t node, read above.)

     MonomialCoefficients is withdrawn: a modal basis is fixed entirely by the
     element dimension, the two degrees and the Pascal traversal order, so it
     stores no array, and is rejected like any name other than
     LagrangeControlPoints.  Node names are unique under a parent, so the loop
     below also bounds the count.
      */
    nnod = 0;
    sltinterpolation->lagrangePts = 0;
    sltinterpolation->lagrangeDist = 0;
    if (cgi_get_nodes(sltinterpolation->id, "DataArray_t", &nnod, &id))
        goto err_free;

    for (i = 0; i < nnod; i++) {
        if (cgio_get_name(cg->cgio, id[i], temp_name)) {
            cg_io_error("cgio_get_name");
            goto err_free;
        }

     /* LagrangeControlPoints */
        if (strcmp(temp_name,"LagrangeControlPoints")==0) {
            sltinterpolation->lagrangePts = CGNS_NEW(cgns_array, 1);
            if (sltinterpolation->lagrangePts == NULL) goto err_free;
            sltinterpolation->lagrangePts->id = id[i];
            sltinterpolation->lagrangePts->link = cgi_read_link(id[i]);
            sltinterpolation->lagrangePts->in_link = 0;
            if (cgi_read_array(sltinterpolation->lagrangePts,
                "LagrangeControlPoints", sltinterpolation->id)) goto err_free;

             /* check data */
            if (strcmp(sltinterpolation->lagrangePts->data_type,"R8")) {
                cgi_error("Error: Datatype %s not supported for %s",
                sltinterpolation->lagrangePts->data_type, temp_name);
                goto err_free;
            }
            if (sltinterpolation->lagrangePts->data_dim != 2) {
                cgi_error("Error: %s incorrectly dimensioned node 'LagrangeControlPoints'",temp_name);
                goto err_free;
            }
            /* CPEX-0045: three exactly-checkable extent conditions.  The last
             * is that the spatial count identifies a space: the complete one or
             * an admitted incomplete (serendipity) one, e.g. 4p = 8 for the
             * edge-serendipity QUAD at p=2 against (p+1)^2 = 9. */
            {
                int edim = 0, q = sltinterpolation->temporalDegree;
                int want;
                cgsize_t npts = sltinterpolation->lagrangePts->dim_vals[1];

                if (cg_element_dimension(sltinterpolation->type, &edim)) goto err_free;
                want = edim + (q > 0 ? 1 : 0);
                if (sltinterpolation->lagrangePts->dim_vals[0] != (cgsize_t)want) {
                    cgi_error("Error: LagrangeControlPoints of '%s' has %"PRIdCGSIZE
                              " coordinates per point, expected %d (element dimension"
                              "%s)", sltinterpolation->name,
                              sltinterpolation->lagrangePts->dim_vals[0], want,
                              q > 0 ? " plus one for parametric time" : "");
                    goto err_free;
                }
                if (npts <= 0 || npts % (cgsize_t)(q + 1) != 0) {
                    cgi_error("Error: LagrangeControlPoints of '%s' has %"PRIdCGSIZE
                              " points, which is not a positive multiple of "
                              "TemporalDegree+1 = %d", sltinterpolation->name,
                              npts, q + 1);
                    goto err_free;
                }
                /* The spatial count identifies the space: the complete one,
                 * or an admitted incomplete one (cgi_lagrange_count_admitted). */
                if (!cgi_lagrange_count_admitted(sltinterpolation->type,
                        sltinterpolation->spatialDegree, npts / (cgsize_t)(q + 1))) {
                    cgi_error("Error: LagrangeControlPoints of '%s' has %"PRIdCGSIZE
                              " spatial points, which is neither the complete nor "
                              "an admitted incomplete %s space at degree %d",
                              sltinterpolation->name, npts / (cgsize_t)(q + 1),
                              cg_ElementTypeName(sltinterpolation->type),
                              sltinterpolation->spatialDegree);
                    goto err_free;
                }
            }
        }
     /* MonomialCoefficients is withdrawn (see above). */
        else if (strcmp(temp_name,"MonomialCoefficients")==0) {
            cgi_error("Error: 'MonomialCoefficients' is not a valid child of "
                      "SolutionInterpolation_t '%s'; a modal basis is determined "
                      "by the element dimension, the degrees and the Pascal "
                      "traversal order and stores no array",
                      sltinterpolation->name);
            goto err_free;
        }
        else
        {
            cgi_error("Invalid DataArray_t node '%s' for SolutionInterpolation_t node (expected 'LagrangeControlPoints').", temp_name);
            goto err_free;
        }
    }   /* loop through DataArray_t */
    if (nnod) CGNS_FREE(id);

 /* CPEX-0045: LagrangeControlPoints is required on every ParametricLagrange
  * node -- the count identifies the space and the coordinates place the
  * points -- and forbidden on every other type.  The DataArray_t loop above
  * only sees arrays that are present, so both directions are checked here. */
    if (sltinterpolation->interpolationName == CGNS_ENUMV(ParametricLagrange) &&
        sltinterpolation->lagrangePts == NULL) {
        cgi_error("ParametricLagrange SolutionInterpolation_t '%s' has no "
                  "LagrangeControlPoints, which are required", sltinterpolation->name);
        return CG_ERROR;
    }
    if (sltinterpolation->interpolationName != CGNS_ENUMV(ParametricLagrange) &&
        sltinterpolation->lagrangePts != NULL) {
        cgi_error("SolutionInterpolation_t '%s' has InterpolationType %s, which "
                  "stores no LagrangeControlPoints", sltinterpolation->name,
                  cg_InterpolationTypeName(sltinterpolation->interpolationName));
        /* lagrangePts was read successfully above (that is how this branch
         * was reached); this return does not go through err_free, so it must
         * free it here itself. */
        cgi_free_solution_interpolation(sltinterpolation);
        return CG_ERROR;
    }

 /* IsoParametric takes the mesh basis, which is spatial only, so its
  * TemporalDegree must be 0.  The writer enforces it; a reader is not required
  * to reject, and the per-element count still follows the stored degree. */
    if (sltinterpolation->interpolationName == CGNS_ENUMV(IsoParametric) &&
        sltinterpolation->temporalDegree != 0) {
        cgi_warning("SolutionInterpolation_t '%s' is IsoParametric with "
                    "TemporalDegree %d; it must be 0, mesh interpolation being "
                    "spatial only", sltinterpolation->name,
                    sltinterpolation->temporalDegree);
    }

 /* CartesianMonomialsPascal is defined only where CellDimension == PhysDim
  * (v4 item 21).  A writer must not use it otherwise; a reader is not required
  * to reject, so report it.  Cdim/Pdim are the enclosing base's, set by
  * cgi_read_base before its families are read. */
    if (sltinterpolation->interpolationName == CGNS_ENUMV(CartesianMonomialsPascal) &&
        Cdim != Pdim) {
        cgi_warning("SolutionInterpolation_t '%s' is CartesianMonomialsPascal on "
                    "a base with CellDimension %d and PhysDim %d; the type is "
                    "defined only where they are equal", sltinterpolation->name,
                    Cdim, Pdim);
    }

 /* ControlPointDistribution: labelled enumeration node (see the
  * element-side reader for the convention). */
    if (cgi_read_distribution_node(sltinterpolation->id, "SolutionInterpolation_t",
            sltinterpolation->name, &sltinterpolation->lagrangeDist)) {
        cgi_free_solution_interpolation(sltinterpolation);
        return CG_ERROR;
    }

    return CG_OK;

/* nnod is reset to 0 before each cgi_get_nodes(), and id is only allocated when
 * nnod > 0, so this frees whichever id list is currently live -- and nothing
 * after the corresponding "if (nnod) CGNS_FREE(id)" has already run.
 * lagrangePts may also have been allocated and partially populated by
 * cgi_read_array() before a later validation check failed; every error return
 * past that point must free it symmetrically, the same way
 * cgi_free_solution_interpolation() does when the caller tears down the whole
 * struct. */
err_free:
    if (nnod) CGNS_FREE(id);
    cgi_free_solution_interpolation(sltinterpolation);
    return CG_ERROR;
}
int cgi_read_converg_from_list(int in_link, _childnode_t *nodelist, int nnodes, cgns_converg** converg)
{
    char_33 data_type, name;
    int ndim, n, nnod;
    double* id;
    char* string_data;
    void* iterations;
    int nnorm = 0, linked;
    cgsize_t dim_vals[12];

    nnod = nnodes;
    if (nnod <= 0) {
        converg[0] = 0;
        return CG_OK;
    }
    converg[0] = CGNS_NEW(cgns_converg, 1);
    if (converg[0] == NULL) return CG_ERROR;
    converg[0]->id = nodelist[0].id;
    converg[0]->link = cgi_read_link(nodelist[0].id);
    converg[0]->in_link = in_link;
    linked = converg[0]->link ? 1 : in_link;

    if (cgi_read_node(converg[0]->id, converg[0]->name, data_type, &ndim,
        dim_vals, &iterations, READ_DATA)) {
        cgi_error("Error reading Convergence History node");
        return CG_ERROR;
    }
     /* The check was modified because Bob was storing other type of data
    at the level.  This is a temporary changed */
    if (strcmp(data_type, "I4") == 0 && dim_vals[0] >= 1) {
        converg[0]->iterations = *((int*)iterations);
        CGNS_FREE(iterations);
    }
    else converg[0]->iterations = 0;

    /* initialize dependents */
    converg[0]->data_class = CGNS_ENUMV(DataClassNull);
    converg[0]->NormDefinitions = 0;
    converg[0]->ndescr = 0;

    /* Descriptor_t and NormDefinitions */
    if (cgi_get_nodes(converg[0]->id, "Descriptor_t", &nnod, &id)) return CG_ERROR;

    if (nnod > 0) {
        for (n = 0; n < nnod; n++) {
            if (cgio_get_name(cg->cgio, id[n], name)) {
                cg_io_error("cgio_get_name");
                return CG_ERROR;
            }
            if (strcmp(name, "NormDefinitions")) {
                cgns_descr *grown = converg[0]->ndescr == 0 ? CGNS_NEW(cgns_descr, 1) :
                    CGNS_RENEW(cgns_descr, converg[0]->ndescr + 1, converg[0]->descr);
                if (grown == NULL) {
                    CGNS_FREE(id);
                    return CG_ERROR;
                }
                converg[0]->descr = grown;
                converg[0]->descr[converg[0]->ndescr].id = id[n];
                converg[0]->descr[converg[0]->ndescr].link = cgi_read_link(id[n]);
                converg[0]->descr[converg[0]->ndescr].in_link = linked;
                if (cgi_read_string(id[n], converg[0]->descr[converg[0]->ndescr].name,
                    &converg[0]->descr[converg[0]->ndescr].text)) return CG_ERROR;
                converg[0]->ndescr++;
            }
            else {
                if (nnorm) {
                    cgi_error("Convergence History may only hold one NormDefinitions Node");
                    return CG_ERROR;
                }
                converg[0]->NormDefinitions = CGNS_NEW(cgns_descr, 1);
                if (converg[0]->NormDefinitions == NULL) {
                    CGNS_FREE(id);
                    return CG_ERROR;
                }
                converg[0]->NormDefinitions->id = id[n];
                converg[0]->NormDefinitions->link = cgi_read_link(id[n]);
                converg[0]->NormDefinitions->in_link = linked;
                if (cgi_read_string(id[n], converg[0]->NormDefinitions->name,
                    &converg[0]->NormDefinitions->text)) return CG_ERROR;
                nnorm++;
            }
        }
        CGNS_FREE(id);
    }

    /* DataClass_t */
    if (cgi_get_nodes(converg[0]->id, "DataClass_t", &nnod, &id)) return CG_ERROR;
    if (nnod > 0) {
        if (cgi_read_string(id[0], name, &string_data)) return CG_ERROR;
        cgi_DataClass(string_data, &converg[0]->data_class);
        CGNS_FREE(string_data);
        CGNS_FREE(id);
    }

    /* DimensionalUnits_t */
    if (cgi_read_units(linked, converg[0]->id, &converg[0]->units)) return CG_ERROR;

    /* DataArray_t */
    if (cgi_get_nodes(converg[0]->id, "DataArray_t", &converg[0]->narrays, &id))
        return CG_ERROR;
    if (converg[0]->narrays > 0) {
        converg[0]->array = CGNS_NEW(cgns_array, converg[0]->narrays);
        if (converg[0]->array == NULL) {
            converg[0]->narrays = 0;
            CGNS_FREE(id);
            return CG_ERROR;
        }
        for (n = 0; n < converg[0]->narrays; n++) {
            converg[0]->array[n].id = id[n];
            converg[0]->array[n].link = cgi_read_link(id[n]);
            converg[0]->array[n].in_link = linked;
            if (cgi_read_array(&converg[0]->array[n], "ConvergenceHistory_t",
                converg[0]->id)) return CG_ERROR;

            /* verify data :  Temporiraly commented for Bob Bush
           if (converg[0]->array[n].data_dim!=1) {
               cgi_error("Wrong nr of dimension in Conversion History definition");
               return CG_ERROR;
           }
             */
        }
        CGNS_FREE(id);
    }

    /* UserDefinedData_t */
    if (cgi_read_user_data(linked, converg[0]->id, &converg[0]->nuser_data,
        &converg[0]->user_data)) return CG_ERROR;

    return CG_OK;
}

int cgi_read_converg(int in_link, double parent_id, cgns_converg **converg)
{
    char_33 data_type, name;
    int ndim, n, nnod;
    double *id;
    char *string_data;
    void *iterations;
    int nnorm=0, linked;
    cgsize_t dim_vals[12];

    if (cgi_get_nodes(parent_id, "ConvergenceHistory_t", &nnod, &id)) return CG_ERROR;
    if (nnod<=0) {
        converg[0]=0;
        return CG_OK;
    }
    converg[0] = CGNS_NEW(cgns_converg, 1);
    if (converg[0] == NULL) {
        CGNS_FREE(id);
        return CG_ERROR;
    }
    converg[0]->id = id[0];
    converg[0]->link = cgi_read_link(id[0]);
    converg[0]->in_link = in_link;
    linked = converg[0]->link ? 1 : in_link;
    CGNS_FREE(id);

    if (cgi_read_node(converg[0]->id, converg[0]->name, data_type, &ndim,
            dim_vals, &iterations, READ_DATA)) {
        cgi_error("Error reading Convergence History node");
        return CG_ERROR;
    }
     /* verify data:  Temporarily commented and replaced by 4 lines below
    if (strcmp(data_type,"I4") || ndim!=1 || dim_vals[0]!=1) {
        cgi_error("ConvergenceHistory_t node '%s' incorrect",converg[0]->name);
        return CG_ERROR;
    }
    converg[0]->iterations = *((int *)iterations);
    CGNS_FREE(iterations);
      */
     /* The check was removed because Bob was storing other type of data
    at the level.  This is a temporary changed */
    if (strcmp(data_type,"I4")==0 && dim_vals[0]>=1) {
        converg[0]->iterations = *((int *)iterations);
        CGNS_FREE(iterations);
    } else converg[0]->iterations=0;

     /* initialize dependents */
    converg[0]->data_class = CGNS_ENUMV( DataClassNull );
    converg[0]->NormDefinitions = 0;
    converg[0]->ndescr=0;

     /* Descriptor_t and NormDefinitions */
    if (cgi_get_nodes(converg[0]->id, "Descriptor_t", &nnod, &id)) return CG_ERROR;

    if (nnod>0) {
        for (n=0; n<nnod; n++) {
            if (cgio_get_name(cg->cgio, id[n], name)) {
                cg_io_error("cgio_get_name");
                return CG_ERROR;
            }
            if (strcmp(name,"NormDefinitions")) {
                cgns_descr *grown = converg[0]->ndescr == 0 ? CGNS_NEW(cgns_descr, 1) :
                    CGNS_RENEW(cgns_descr, converg[0]->ndescr + 1, converg[0]->descr);
                if (grown == NULL) {
                    CGNS_FREE(id);
                    return CG_ERROR;
                }
                converg[0]->descr = grown;
                converg[0]->descr[converg[0]->ndescr].id = id[n];
                converg[0]->descr[converg[0]->ndescr].link = cgi_read_link(id[n]);
                converg[0]->descr[converg[0]->ndescr].in_link = linked;
                if (cgi_read_string(id[n], converg[0]->descr[converg[0]->ndescr].name,
                    &converg[0]->descr[converg[0]->ndescr].text)) return CG_ERROR;
                converg[0]->ndescr++;
            } else {
                if (nnorm) {
                    cgi_error("Convergence History may only hold one NormDefinitions Node");
                    return CG_ERROR;
                }
                converg[0]->NormDefinitions = CGNS_NEW(cgns_descr, 1);
                if (converg[0]->NormDefinitions == NULL) {
                    CGNS_FREE(id);
                    return CG_ERROR;
                }
                converg[0]->NormDefinitions->id = id[n];
                converg[0]->NormDefinitions->link = cgi_read_link(id[n]);
                converg[0]->NormDefinitions->in_link = linked;
                if (cgi_read_string(id[n], converg[0]->NormDefinitions->name,
                    &converg[0]->NormDefinitions->text)) return CG_ERROR;
                nnorm ++;
            }
        }
        CGNS_FREE(id);
    }

     /* DataClass_t */
    if (cgi_get_nodes(converg[0]->id, "DataClass_t", &nnod, &id)) return CG_ERROR;
    if (nnod>0) {
        if (cgi_read_string(id[0], name, &string_data)) return CG_ERROR;
        cgi_DataClass(string_data, &converg[0]->data_class);
        CGNS_FREE(string_data);
        CGNS_FREE(id);
    }

     /* DimensionalUnits_t */
    if (cgi_read_units(linked, converg[0]->id, &converg[0]->units)) return CG_ERROR;

     /* DataArray_t */
    if (cgi_get_nodes(converg[0]->id, "DataArray_t", &converg[0]->narrays, &id))
        return CG_ERROR;
    if (converg[0]->narrays>0) {
        converg[0]->array = CGNS_NEW(cgns_array, converg[0]->narrays);
        if (converg[0]->array == NULL) {
            converg[0]->narrays = 0;
            CGNS_FREE(id);
            return CG_ERROR;
        }
        for (n=0; n<converg[0]->narrays; n++) {
            converg[0]->array[n].id = id[n];
            converg[0]->array[n].link = cgi_read_link(id[n]);
            converg[0]->array[n].in_link = linked;
            if (cgi_read_array(&converg[0]->array[n],"ConvergenceHistory_t",
                converg[0]->id)) return CG_ERROR;

             /* verify data :  Temporiraly commented for Bob Bush
            if (converg[0]->array[n].data_dim!=1) {
                cgi_error("Wrong nr of dimension in Conversion History definition");
                return CG_ERROR;
            }
              */
        }
        CGNS_FREE(id);
    }

     /* UserDefinedData_t */
    if (cgi_read_user_data(linked, converg[0]->id, &converg[0]->nuser_data,
        &converg[0]->user_data)) return CG_ERROR;

    return CG_OK;
}

int cgi_read_discrete(int in_link, double parent_id, int *ndiscrete,
                      cgns_discrete **discrete)
{
    double *id, *idi;
    int n, i, j, linked;
    cgsize_t DataSize[3], DataCount = 0;

    if (cgi_get_nodes(parent_id, "DiscreteData_t", ndiscrete, &id)) return CG_ERROR;
    if (*ndiscrete<=0) {
        discrete[0] = 0;
        return CG_OK;
    }

    discrete[0] = CGNS_NEW(cgns_discrete, (*ndiscrete));
    if (discrete[0] == NULL) {
        (*ndiscrete) = 0;
        CGNS_FREE(id);
        return CG_ERROR;
    }
    for (n=0; n<(*ndiscrete); n++) {
        discrete[0][n].id = id[n];
        discrete[0][n].link = cgi_read_link(id[n]);
        discrete[0][n].in_link = in_link;
        linked = discrete[0][n].link ? 1 : in_link;

     /* name of node */
        if (cgio_get_name(cg->cgio, id[n], discrete[0][n].name)) {
            cg_io_error("cgio_get_name");
            return CG_ERROR;
        }

     /* Descriptor_t, DataClass_t, DimensionalUnits_t */
        if (cgi_read_DDD(linked, id[n], &discrete[0][n].ndescr,
            &discrete[0][n].descr, &discrete[0][n].data_class,
            &discrete[0][n].units)) return CG_ERROR;

     /* GridLocation_t */
        if (cgi_read_location(discrete[0][n].id, discrete[0][n].name,
            &discrete[0][n].location)) return CG_ERROR;
        /* CPEX-0045: InterpolationPoints is valid only under FlowSolution_t.
         * Named here; cgi_datasize() below would otherwise reject it as an
         * internal error. */
        if (discrete[0][n].location == CGNS_ENUMV(InterpolationPoints)) {
            cgi_error("DiscreteData_t '%s': GridLocation InterpolationPoints "
                      "is valid only under FlowSolution_t", discrete[0][n].name);
            CGNS_FREE(id);
            return CG_ERROR;
        }

     /* Rind Planes */
        if (cgi_read_rind(discrete[0][n].id, &discrete[0][n].rind_planes))
            return CG_ERROR;

     /* Determine data size */
        if (cgi_datasize(Idim, CurrentDim, discrete[0][n].location,
            discrete[0][n].rind_planes, DataSize)) return CG_ERROR;

     /* check for PointList/PointRange */
        if (cgi_read_one_ptset(linked, discrete[0][n].id,
                &discrete[0][n].ptset)) return CG_ERROR;
        if (discrete[0][n].ptset != NULL) {
            if (discrete[0][n].ptset->type == CGNS_ENUMV(ElementList) ||
                discrete[0][n].ptset->type == CGNS_ENUMV(ElementRange)) {
                cgi_error("ElementList/Range not supported under DiscreteData");
                return CG_ERROR;
            }
            DataCount = discrete[0][n].ptset->size_of_patch;
        }

     /* DataArray_t */
        if (cgi_get_nodes(discrete[0][n].id, "DataArray_t",
            &discrete[0][n].narrays, &idi)) return CG_ERROR;
        if (discrete[0][n].narrays>0) {
            discrete[0][n].array = CGNS_NEW(cgns_array, discrete[0][n].narrays);
            if (discrete[0][n].array == NULL) {
                discrete[0][n].narrays = 0;
                CGNS_FREE(idi);
                return CG_ERROR;
            }
            for (i=0; i<discrete[0][n].narrays; i++) {
                discrete[0][n].array[i].id = idi[i];
                discrete[0][n].array[i].link = cgi_read_link(idi[i]);
                discrete[0][n].array[i].in_link = linked;
                if (cgi_read_array(&discrete[0][n].array[i],
                    "DiscreteData_t", discrete[0][n].id)) return CG_ERROR;

             /* verify data */
                if (discrete[0][n].ptset == NULL) {
                    if (discrete[0][n].array[i].data_dim!=Idim) {
                        cgi_error("Wrong data dimension in Discrete Data definition");
                        return CG_ERROR;
                    }
                    for (j=0; j<Idim; j++) {
                        if (discrete[0][n].array[i].dim_vals[j]!= DataSize[j]) {
                            cgi_error("Invalid array dimension for Discrete Data '%s'",
                                discrete[0][n].name);
                            return CG_ERROR;
                        }
                    }
                } else {
                    if (discrete[0][n].array[i].data_dim != 1 ||
                        discrete[0][n].array[i].dim_vals[0] != DataCount) {
                        cgi_error("Invalid array dimension for ptset solution");
                        return CG_ERROR;
                    }
                }
                if (strcmp(discrete[0][n].array[i].data_type,"I4") &&
                    strcmp(discrete[0][n].array[i].data_type,"I8") &&
                    strcmp(discrete[0][n].array[i].data_type,"R4") &&
                    strcmp(discrete[0][n].array[i].data_type,"R8")) {
                    cgi_error("Datatype %s not supported for Discrete Data",discrete[0][n].array[i].data_type);
                    return CG_ERROR;
                }
            }
            CGNS_FREE(idi);
        }

     /* UserDefinedData_t */
        if (cgi_read_user_data(linked, discrete[0][n].id,
            &discrete[0][n].nuser_data, &discrete[0][n].user_data)) return CG_ERROR;
    }
    CGNS_FREE(id);

    return CG_OK;
}

int cgi_read_integral_from_list(int in_link, _childnode_t* nodelist, int nnodes, int* nintegrals,
    cgns_integral** integral)
{
    double * idi;
    int n, i, linked;

    *nintegrals = nnodes;
    if (*nintegrals <= 0) {
        integral[0] = 0;
        return CG_OK;
    }

    integral[0] = CGNS_NEW(cgns_integral, (*nintegrals));
    if (integral[0] == NULL) {
        (*nintegrals) = 0;
        return CG_ERROR;
    }
    for (n = 0; n < (*nintegrals); n++) {
        integral[0][n].id = nodelist[n].id;
        integral[0][n].link = cgi_read_link(nodelist[n].id);
        integral[0][n].in_link = in_link;
        linked = integral[0][n].link ? 1 : in_link;

        /* IntegralData_t Name */
        if (cgio_get_name(cg->cgio, integral[0][n].id, integral[0][n].name)) {
            cg_io_error("cgio_get_name");
            return CG_ERROR;
        }

        /* Descriptor_t, DataClass_t, DimensionalUnits_t */
        if (cgi_read_DDD(linked, integral[0][n].id, &integral[0][n].ndescr,
            &integral[0][n].descr, &integral[0][n].data_class,
            &integral[0][n].units)) return CG_ERROR;

        /* DataArray_t */
        if (cgi_get_nodes(integral[0][n].id, "DataArray_t", &integral[0][n].narrays, &idi))
            return CG_ERROR;
        if (integral[0][n].narrays > 0) {
            integral[0][n].array = CGNS_NEW(cgns_array, integral[0][n].narrays);
            if (integral[0][n].array == NULL) {
                integral[0][n].narrays = 0;
                CGNS_FREE(idi);
                return CG_ERROR;
            }
            for (i = 0; i < integral[0][n].narrays; i++) {
                integral[0][n].array[i].id = idi[i];
                integral[0][n].array[i].link = cgi_read_link(idi[i]);
                integral[0][n].array[i].in_link = linked;
                if (cgi_read_array(&integral[0][n].array[i],
                    "IntegralData_t", integral[0][n].id)) return CG_ERROR;
            }
            CGNS_FREE(idi);
        }

        /* UserDefinedData_t */
        if (cgi_read_user_data(linked, integral[0][n].id,
            &integral[0][n].nuser_data, &integral[0][n].user_data)) return CG_ERROR;
    }

    return CG_OK;
}


int cgi_read_integral(int in_link, double parent_id, int *nintegrals,
                      cgns_integral **integral)
{
    double *id, *idi;
    int n, i, linked;

    if (cgi_get_nodes(parent_id, "IntegralData_t", nintegrals, &id)) return CG_ERROR;
    if (*nintegrals<=0) {
        integral[0] = 0;
        return CG_OK;
    }

    integral[0] = CGNS_NEW(cgns_integral, (*nintegrals));
    if (integral[0] == NULL) {
        (*nintegrals) = 0;
        CGNS_FREE(id);
        return CG_ERROR;
    }
    for (n=0; n<(*nintegrals); n++) {
        integral[0][n].id = id[n];
        integral[0][n].link = cgi_read_link(id[n]);
        integral[0][n].in_link = in_link;
        linked = integral[0][n].link ? 1 : in_link;

     /* IntegralData_t Name */
        if (cgio_get_name(cg->cgio, integral[0][n].id, integral[0][n].name)) {
            cg_io_error("cgio_get_name");
            return CG_ERROR;
        }

     /* Descriptor_t, DataClass_t, DimensionalUnits_t */
        if (cgi_read_DDD(linked, id[n], &integral[0][n].ndescr,
            &integral[0][n].descr, &integral[0][n].data_class,
            &integral[0][n].units)) return CG_ERROR;

     /* DataArray_t */
        if (cgi_get_nodes(id[n], "DataArray_t", &integral[0][n].narrays, &idi))
            return CG_ERROR;
        if (integral[0][n].narrays>0) {
            integral[0][n].array = CGNS_NEW(cgns_array, integral[0][n].narrays);
            if (integral[0][n].array == NULL) {
                integral[0][n].narrays = 0;
                CGNS_FREE(idi);
                return CG_ERROR;
            }
            for (i=0; i<integral[0][n].narrays; i++) {
                integral[0][n].array[i].id = idi[i];
                integral[0][n].array[i].link = cgi_read_link(idi[i]);
                integral[0][n].array[i].in_link = linked;
                if (cgi_read_array(&integral[0][n].array[i],
                    "IntegralData_t", integral[0][n].id)) return CG_ERROR;

             /* verify data :  Temporarily commented
                if (integral[0][n].array[i].data_dim!=1 ||
                    integral[0][n].array[i].dim_vals[0]!=1) {
                    cgi_error("Wrong data dimension in Integral Data definition");
                    return CG_ERROR;
                }
             */

            }
            CGNS_FREE(idi);
        }

     /* UserDefinedData_t */
        if (cgi_read_user_data(linked, integral[0][n].id,
            &integral[0][n].nuser_data, &integral[0][n].user_data)) return CG_ERROR;
    }
    CGNS_FREE(id);

    return CG_OK;
}

int cgi_read_rmotion(int in_link, double parent_id, int *nrmotions,
                     cgns_rmotion **rmotion)
{
    cgns_array *array;
    char *string_data;
    double *id, *idi;
    int n, i, linked;

    if (cgi_get_nodes(parent_id, "RigidGridMotion_t", nrmotions, &id))
        return CG_ERROR;
    if (*nrmotions <= 0) {
        rmotion[0] = 0;
        return CG_OK;
    }

    rmotion[0] = CGNS_NEW(cgns_rmotion, (*nrmotions));
    if (rmotion[0] == NULL) {
        (*nrmotions) = 0;
        CGNS_FREE(id);
        return CG_ERROR;
    }
    for (n=0; n<(*nrmotions); n++) {
        rmotion[0][n].id = id[n];
        rmotion[0][n].link = cgi_read_link(id[n]);
        rmotion[0][n].in_link = in_link;
        linked = rmotion[0][n].link ? 1 : in_link;

     /* Descriptor_t, DataClass_t, DimensionalUnits_t */
        if (cgi_read_DDD(linked, id[n], &rmotion[0][n].ndescr,
            &rmotion[0][n].descr, &rmotion[0][n].data_class,
            &rmotion[0][n].units)) return CG_ERROR;

     /* RigidGridMotion_t Name and RigidGridMotionType_t */
        if (cgi_read_string(id[n], rmotion[0][n].name, &string_data) ||
            cgi_RigidGridMotionType(string_data, &rmotion[0][n].type))
            return CG_ERROR;
        CGNS_FREE(string_data);

     /* DataArrays */
        if (cgi_get_nodes(id[n], "DataArray_t", &rmotion[0][n].narrays, &idi))
            return CG_ERROR;
        if (rmotion[0][n].narrays<=0) {
            cgi_error("RigidGridMotion_t '%s' defined incorrectly",rmotion[0][n].name);
            return CG_ERROR;
        }
        rmotion[0][n].array = CGNS_NEW(cgns_array, rmotion[0][n].narrays);
        if (rmotion[0][n].array == NULL) {
            rmotion[0][n].narrays = 0;
            CGNS_FREE(idi);
            return CG_ERROR;
        }
        for (i=0; i<rmotion[0][n].narrays; i++) {
            rmotion[0][n].array[i].id = idi[i];
            rmotion[0][n].array[i].link = cgi_read_link(idi[i]);
            rmotion[0][n].array[i].in_link = linked;
            if (cgi_read_array(&rmotion[0][n].array[i],
                "RigidGridMotion_t", rmotion[0][n].id)) return CG_ERROR;

             /* verify that data type is R4 or R8 and that data dimensions are correct */
            array = &rmotion[0][n].array[i];    /* 'array' used only to shorten the text */
            if (strcmp("OriginLocation",array->name)==0 ||
                strcmp("RigidRotationAngle",array->name)==0 ||
                strcmp("RigidVelocity" ,array->name)==0 ||
                strcmp("RigidRotationRate" ,array->name)==0) {
                if (strcmp(array->data_type,"R4") && strcmp(array->data_type,"R8")) {
                    cgi_error("Wrong data type for %s",array->name);
                    return CG_ERROR;
                }
                if ((strcmp("OriginLocation",array->name)==0 && array->data_dim!=2) ||
                    (strcmp("OriginLocation",array->name) && array->data_dim!=1) ||
                    array->dim_vals[0]!=Pdim ||
                    (strcmp("OriginLocation",array->name)==0 && array->dim_vals[1]!=2)) {
                    cgi_error("Wrong data dimension in '%s' definition",array->name);
                    return CG_ERROR;
                }
            }
        }           /* loop through DataArray_t */
        for (i=0; i<rmotion[0][n].narrays; i++) {
            if (strcmp("OriginLocation",rmotion[0][n].array[i].name)==0) break;
            if (i==(rmotion[0][n].narrays-1)) {
                cgi_error("OriginLocation undefined under RigidGridMotion_t '%s'",
                       rmotion[0][n].name);
                return CG_ERROR;
            }
        }
        CGNS_FREE(idi);

     /* UserDefinedData_t */
        if (cgi_read_user_data(linked, rmotion[0][n].id,
            &rmotion[0][n].nuser_data, &rmotion[0][n].user_data)) return CG_ERROR;

    }           /* loop through RigidGridMotion_t */
    CGNS_FREE(id);
    return CG_OK;
}

int cgi_read_amotion(int in_link, double parent_id, int *namotions,
                     cgns_amotion **amotion)
{
    double *id, *idi;
    char *string_data;
    cgsize_t DataSize[3];
    int n, i, j, linked;

    if (cgi_get_nodes(parent_id, "ArbitraryGridMotion_t", namotions, &id)) return CG_ERROR;
    if (*namotions <= 0) {
        amotion[0] = 0;
        return CG_OK;
    }

    amotion[0] = CGNS_NEW(cgns_amotion, (*namotions));
    if (amotion[0] == NULL) {
        (*namotions) = 0;
        CGNS_FREE(id);
        return CG_ERROR;
    }
    for (n=0; n<(*namotions); n++) {
        amotion[0][n].id = id[n];
        amotion[0][n].link = cgi_read_link(id[n]);
        amotion[0][n].in_link = in_link;
        linked = amotion[0][n].link ? 1 : in_link;

     /* Descriptor_t, DataClass_t, DimensionalUnits_t */
        if (cgi_read_DDD(linked, id[n], &amotion[0][n].ndescr,
            &amotion[0][n].descr, &amotion[0][n].data_class,
            &amotion[0][n].units)) return CG_ERROR;

     /* ArbitraryGridMotion_t Name and ArbitraryGridMotionType_t */
        if (cgi_read_string(id[n], amotion[0][n].name, &string_data) ||
            cgi_ArbitraryGridMotionType(string_data, &amotion[0][n].type))
            return CG_ERROR;
        CGNS_FREE(string_data);

     /* GridLocation */
        if (cgi_read_location(id[n], amotion[0][n].name,
            &amotion[0][n].location)) return CG_ERROR;

     /* Rind Planes */
        if (cgi_read_rind(id[n], &amotion[0][n].rind_planes)) return CG_ERROR;

     /* Determine data size */
        if (cgi_datasize(Idim, CurrentDim, amotion[0][n].location,
            amotion[0][n].rind_planes, DataSize)) return CG_ERROR;

     /* DataArray_t */
        if (cgi_get_nodes(id[n], "DataArray_t", &amotion[0][n].narrays, &idi))
            return CG_ERROR;

        if (amotion[0][n].narrays>0) {
            amotion[0][n].array = CGNS_NEW(cgns_array, amotion[0][n].narrays);
            if (amotion[0][n].array == NULL) {
                amotion[0][n].narrays = 0;
                CGNS_FREE(idi);
                return CG_ERROR;
            }
            for (i=0; i<amotion[0][n].narrays; i++) {
                amotion[0][n].array[i].id = idi[i];
                amotion[0][n].array[i].link = cgi_read_link(idi[i]);
                amotion[0][n].array[i].in_link = linked;
                if (cgi_read_array(&amotion[0][n].array[i],
                    "ArbitraryGridMotion_t", amotion[0][n].id)) return CG_ERROR;

             /* verify data */
                if (amotion[0][n].array[i].data_dim!=Idim) {
                    cgi_error("Wrong data dimension for ArbitraryGridMotion array '%s'",
                           amotion[0][n].array[i].name);
                    return CG_ERROR;
                }

             /* Check that the data size is consistent with the zone dimension, the grid
                location and rind data (not done for EdgeCenter and FaceCenter ... yet) */
                if (amotion[0][n].location == CGNS_ENUMV( Vertex ) ||
                    amotion[0][n].location == CGNS_ENUMV( CellCenter ) ||
                    amotion[0][n].location == CGNS_ENUMV( IFaceCenter ) ||
                    amotion[0][n].location == CGNS_ENUMV( JFaceCenter ) ||
                    amotion[0][n].location == CGNS_ENUMV( KFaceCenter )) {
                    for (j=0; j<Idim; j++) {
                        if (amotion[0][n].array[i].dim_vals[j]!= DataSize[j]) {
                            cgi_error("Invalid array dimension for ArbitraryGridMotion array '%s'",
                                   amotion[0][n].array[i].name);
                            return CG_ERROR;
                        }
                    }
                }
                if (strcmp(amotion[0][n].array[i].data_type,"R4") &&
                    strcmp(amotion[0][n].array[i].data_type,"R8") ) {
                    cgi_error("Datatype %s not supported for ArbitraryGridMotion array",amotion[0][n].array[i].data_type);
                    return CG_ERROR;
                }
            }
            CGNS_FREE(idi);
        }

     /* UserDefinedData_t */
        if (cgi_read_user_data(linked, amotion[0][n].id,
            &amotion[0][n].nuser_data, &amotion[0][n].user_data)) return CG_ERROR;
    }
    CGNS_FREE(id);
    return CG_OK;
}

/* end */

int cgi_read_array(cgns_array *array, char *parent_label, double parent_id)
{
    int data_flag=1;
    int linked = array->link ? 1 : array->in_link;
    char_33 data_type, temp_name;
    int nchild, ndim;
    double *idi;
    cgsize_t dim_vals[12];

     /* These data arrays are not loaded in memory, just their addresses */
    if (strcmp(parent_label,"GridCoordinates_t")==0 ||
        strcmp(parent_label,"FlowSolution_t")==0 ||
        strcmp(parent_label,"Elements_t")==0 ||
        strcmp(parent_label,"ZoneSubRegion_t")==0 ||
        strcmp(parent_label,"DiscreteData_t")==0 ||
        strcmp(parent_label,"ParticleCoordinates_t")==0 ||
        strcmp(parent_label,"ParticleSolution_t")==0 ||
        strcmp(parent_label,"UserDefinedData_t")==0) {
        data_flag=SKIP_DATA;
        array->data=0;
    }
    if (cgi_read_node(array->id, array->name, array->data_type,
        &array->data_dim, array->dim_vals, &array->data, data_flag)) {
        cgi_error("Error reading array under %s",parent_label);
        return CG_ERROR;
    }

     /* Descriptor_t, DataClass_t, DimensionalUnits_t */
    if (cgi_read_DDD(linked, array->id, &array->ndescr, &array->descr,
        &array->data_class, &array->units)) return CG_ERROR;

     /* DataConversion_t */
    if (cgi_read_conversion(linked, array->id, &array->convert)) return CG_ERROR;

     /* DimensionalExponents_t */
    if (cgi_read_exponents(linked, array->id, &array->exponents)) return CG_ERROR;

    /* IndexRange_t */
    if (cgi_get_nodes(array->id, "IndexRange_t", &nchild, &idi))
        return CG_ERROR;
    if (nchild==1) {
        void *vdata;
        if (cgi_read_node(idi[0], temp_name, data_type, &ndim, dim_vals,
                          &vdata, READ_DATA)) {
            cgi_error("Error reading array range");
            return CG_ERROR;
        }

        if (nchild) CGNS_FREE(idi);

     /* verify that the name matches the type intended */
        if (strcmp(temp_name,"ArrayDataRange")) {
            cgi_error("Invalid point set type: '%s'",temp_name);
            return CG_ERROR;
        }
        /* Accept only I4 and I8 */
        if (strcmp(data_type,"I4") && strcmp(data_type,"I8")) {
            cgi_error("Data type %s not supported for ArrayDataRange", data_type);
            return CG_ERROR;
        }
        /* verify dimension vector */
        if (ndim!=1 || dim_vals[0]!=2) {
            cgi_error("Invalid dimensions in definition of ArrayDataRange");
            return CG_ERROR;
        }

        /* nelements */
        if (0 == strcmp(data_type,"I8")) {
            cglong_t *data = (cglong_t *)vdata;
#if CG_SIZEOF_SIZE == 32
            if (cgio_check_dimensions(2, data)) {
                cg_io_error("cgio_check_dimensions");
                return CG_ERROR;
            }
#endif
            array->range[0] = (cgsize_t)data[0];
            array->range[1] = (cgsize_t)data[1];
        }
        else {
            int *data = (int *)vdata;
            array->range[0] = (cgsize_t)data[0];
            array->range[1] = (cgsize_t)data[1];
        }
        CGNS_FREE(vdata);
    }

    return CG_OK;
}

int cgi_read_conversion(int in_link, double parent_id, cgns_conversion **convert)
{
    int nnod, ndim;
    double *id;
    cgsize_t dim_vals[12];

    if (cgi_get_nodes(parent_id, "DataConversion_t", &nnod, &id)) return CG_ERROR;
    if (nnod<=0) {
        convert[0]=0;
        return CG_OK;
    }
    convert[0] = CGNS_NEW(cgns_conversion, 1);
    if (convert[0] == NULL) {
        CGNS_FREE(id);
        return CG_ERROR;
    }
    convert[0]->id = id[0];
    convert[0]->link = cgi_read_link(id[0]);
    convert[0]->in_link = in_link;
    CGNS_FREE(id);

    if (cgi_read_node(convert[0]->id, convert[0]->name, convert[0]->data_type,
        &ndim, dim_vals,  &convert[0]->data, READ_DATA)) {
        cgi_error("Error reading '%s'",convert[0]->name);
        return CG_ERROR;
    }
    if (strcmp(convert[0]->data_type,"R4") && strcmp(convert[0]->data_type,"R8")) {
        cgi_error("Wrong Data Type in '%s'",convert[0]->name);
        return CG_ERROR;
    }
    if (ndim!=1 || dim_vals[0]!=2) {
        cgi_error("Wrong dimensions in '%s'",convert[0]->name);
        return CG_ERROR;
    }
    return CG_OK;
}

int cgi_read_exponents(int in_link, double parent_id, cgns_exponent **exponents)
{
    int nnod, ndim;
    double *id;
    cgsize_t dim_vals[12];

    if (cgi_get_nodes(parent_id, "DimensionalExponents_t", &nnod, &id)) return CG_ERROR;
    if (nnod <= 0) {
        exponents[0]=0;
        return CG_OK;
    }
    exponents[0] = CGNS_NEW(cgns_exponent, 1);
    if (exponents[0] == NULL) {
        CGNS_FREE(id);
        return CG_ERROR;
    }

    exponents[0]->id = id[0];
    exponents[0]->link = cgi_read_link(id[0]);
    exponents[0]->in_link = in_link;
    CGNS_FREE(id);

    if (cgi_read_node(exponents[0]->id, exponents[0]->name,
        exponents[0]->data_type, &ndim, dim_vals, &exponents[0]->data, READ_DATA)) {
        cgi_error("Error reading '%s'",exponents[0]->name);
        return CG_ERROR;
    }
    if (strcmp(exponents[0]->data_type,"R4") &&
        strcmp(exponents[0]->data_type,"R8")) {
        cgi_error("Wrong Data Type in '%s'",exponents[0]->name);
        return CG_ERROR;
    }
    if (ndim != 1 || dim_vals[0] != 5) {
        cgi_error("Wrong dimensions in '%s'",exponents[0]->name);
        return CG_ERROR;
    }
    exponents[0]->nexps = 5;

    if (cgi_get_nodes(exponents[0]->id, "AdditionalExponents_t", &nnod, &id))
        return CG_ERROR;
    if (nnod > 0) {
        int ierr;
        char_33 data_type, name;
        void *data, *data_new;
        ierr = cgi_read_node(id[0], name, data_type, &ndim, dim_vals,
                             &data, READ_DATA);
        CGNS_FREE(id);
        if (ierr) {
            cgi_error("Error reading AdditionalExponents for '%s'",
                exponents[0]->name);
            return CG_ERROR;
        }
        if (strcmp(data_type, exponents[0]->data_type)) {
            CGNS_FREE(data);
            cgi_error("mismatch in data type for AdditionalExponents for '%s'",
                exponents[0]->name);
            return CG_ERROR;
        }
        if (ndim != 1 || dim_vals[0] != 3) {
            CGNS_FREE(data);
            cgi_error("Wrong dimensions in AdditionalExponents for '%s'",
                exponents[0]->name);
            return CG_ERROR;
        }
        data_new = cgi_realloc(exponents[0]->data,
            8 * size_of(exponents[0]->data_type));
        if (data_new == NULL) {
            CGNS_FREE(data);
            return CG_ERROR;
        }
        exponents[0]->data = data_new;

        if (0 == strcmp(exponents[0]->data_type,"R4")) {
            float *exps = (float *)exponents[0]->data;
            for (ndim = 0; ndim < 3; ndim++)
                exps[5+ndim] = *((float *)data + ndim);
        } else {
            double *exps = (double *)exponents[0]->data;
            for (ndim = 0; ndim < 3; ndim++)
                exps[5+ndim] = *((double *)data + ndim);
        }

        exponents[0]->nexps = 8;
        CGNS_FREE(data);
    }
    return CG_OK;
}

int cgi_read_units_node(int in_link, cgns_units** units)
{
    char_33 unit_name;
    char* string_data;
    double* id;
    int nnod;

    if (cgi_read_string(units[0]->id, units[0]->name, &string_data)) return CG_ERROR;
    if (strlen(string_data) != 32 * 5) {
        CGNS_FREE(string_data);
        cgi_error("Dimensional Units defined incorrectly.");
        return CG_ERROR;
    }
    units[0]->nunits = 5;

    /* change from Celcius to Celsius */
    if (0 == strncmp(&string_data[96], "Celcius", 7)) {
        string_data[99] = 's';
        if (cg->mode == CG_MODE_MODIFY && !in_link) {
            if (cgio_write_all_data(cg->cgio, units[0]->id, string_data)) {
                cg_io_error("cgio_write_all_data");
                return CG_ERROR;
            }
        }
    }

    strncpy(unit_name, string_data, 32);
    unit_name[32] = 0;
    cgi_MassUnits(unit_name, &units[0]->mass);

    strncpy(unit_name, &string_data[32], 32);
    unit_name[32] = 0;
    cgi_LengthUnits(unit_name, &units[0]->length);

    strncpy(unit_name, &string_data[64], 32);
    unit_name[32] = 0;
    cgi_TimeUnits(unit_name, &units[0]->time);

    strncpy(unit_name, &string_data[96], 32);
    unit_name[32] = 0;
    cgi_TemperatureUnits(unit_name, &units[0]->temperature);

    strncpy(unit_name, &string_data[128], 32);
    unit_name[32] = 0;
    cgi_AngleUnits(unit_name, &units[0]->angle);

    CGNS_FREE(string_data);

    units[0]->current = CGNS_ENUMV(ElectricCurrentUnitsNull);
    units[0]->amount = CGNS_ENUMV(SubstanceAmountUnitsNull);
    units[0]->intensity = CGNS_ENUMV(LuminousIntensityUnitsNull);

    if (cgi_get_nodes(units[0]->id, "AdditionalUnits_t", &nnod, &id))
        return CG_ERROR;
    if (nnod > 0) {
        int ierr = cgi_read_string(id[0], unit_name, &string_data);
        CGNS_FREE(id);
        if (ierr) return CG_ERROR;
        if (strlen(string_data) != 32 * 3) {
            CGNS_FREE(string_data);
            cgi_error("AdditionalUnits for '%s' defined incorrectly.",
                units[0]->name);
            return CG_ERROR;
        }
        units[0]->nunits = 8;

        strncpy(unit_name, string_data, 32);
        unit_name[32] = 0;
        cgi_ElectricCurrentUnits(unit_name, &units[0]->current);

        strncpy(unit_name, &string_data[32], 32);
        unit_name[32] = 0;
        cgi_SubstanceAmountUnits(unit_name, &units[0]->amount);

        strncpy(unit_name, &string_data[64], 32);
        unit_name[32] = 0;
        cgi_LuminousIntensityUnits(unit_name, &units[0]->intensity);

        CGNS_FREE(string_data);
    }

    return CG_OK;
}

int cgi_read_units(int in_link, double parent_id, cgns_units **units)
{
    double *id;
    int nnod;

    if (cgi_get_nodes(parent_id, "DimensionalUnits_t", &nnod, &id)) return CG_ERROR;
    if (nnod<=0) {
        units[0]=0;
        return CG_OK;
    }
    units[0] = CGNS_NEW(cgns_units, 1);
    if (units[0] == NULL) {
        CGNS_FREE(id);
        return CG_ERROR;
    }
    units[0]->id = id[0];
    units[0]->link = cgi_read_link(id[0]);
    units[0]->in_link = in_link;
    CGNS_FREE(id);

    if (cgi_read_units_node(in_link, units)) return CG_ERROR;

    return CG_OK;
}

int cgi_read_string(double id, char_33 name, char **string_data)
{
    int n, ndim;
    char_33 data_type;
    cgsize_t length[CGIO_MAX_DIMENSIONS], len=1;

    if (cgi_read_node(id, name, data_type, &ndim, length, (void **)string_data, READ_DATA)) {
        cgi_error("Error reading string");
        return CG_ERROR;
    }
     /* verify dimensions */
    if (strcmp(data_type,"C1")!=0) {
        cgi_error("Invalid datatype for character data: %s",data_type);
        return CG_ERROR;
    }
     /* add the string terminator */
    for (n=0; n<ndim; n++) len *= length[n];
    string_data[0][len]='\0';

    return CG_OK;
}

int cgi_read_DDD_from_list(int in_link, _childnode_t* nodebylabel[NofBaseLabel],
    int ndescr, int ndata_class, int ndimensional_units,
    cgns_descr** descr, CGNS_ENUMV(DataClass_t)* data_class,
    cgns_units** units)
{
    int n;
    char_33 name;
    char* string_data;
    _childnode_t *nodelist=NULL;

    /* Descriptor_t */
    descr[0] = 0;
    nodelist = nodebylabel[LabelDescriptor_t];
    if (ndescr > 0) {
        descr[0] = CGNS_NEW(cgns_descr, ndescr);
        if (descr[0] == NULL) return CG_ERROR;
        for (n = 0; n < (ndescr); n++) {
            descr[0][n].id = nodelist[n].id;
            descr[0][n].link = cgi_read_link(nodelist[n].id);
            descr[0][n].in_link = in_link;
            if (cgi_read_string(nodelist[n].id, descr[0][n].name,
                &descr[0][n].text)) return CG_ERROR;
        }
    }

    /* DataClass_t */
    *data_class = CGNS_ENUMV(DataClassNull);
    nodelist = nodebylabel[LabelDataClass_t];
    if (ndata_class > 0) {
        if (cgi_read_string(nodelist[0].id, name, &string_data)) return CG_ERROR;
        cgi_DataClass(string_data, data_class);
        CGNS_FREE(string_data);
    }


    /* DimensionalUnits_t */
    nodelist = nodebylabel[LabelDimensionalUnits_t];
    if (ndimensional_units > 0) {
        units[0] = CGNS_NEW(cgns_units, 1);
        if (units[0] == NULL) return CG_ERROR;
        units[0]->id = nodelist[0].id;
        units[0]->link = cgi_read_link(nodelist[0].id);
        units[0]->in_link = in_link;
        if (cgi_read_units_node(in_link, units)) return CG_ERROR;
    }
    else
    {
        units[0] = 0;
    }
    
    return CG_OK;
}

int cgi_read_DDD(int in_link, double parent_id, int *ndescr,
                 cgns_descr **descr, CGNS_ENUMV( DataClass_t ) *data_class,
                 cgns_units **units)
{
    double *id;
    int n, nnod;
    char_33 name;
    char *string_data;


     /* Descriptor_t */
    descr[0] = 0;
    if (cgi_get_nodes(parent_id, "Descriptor_t", ndescr, &id)) return CG_ERROR;
    if (*ndescr>0) {
        descr[0] = CGNS_NEW(cgns_descr, (*ndescr));
        if (descr[0] == NULL) {
            (*ndescr) = 0;
            CGNS_FREE(id);
            return CG_ERROR;
        }
        for (n=0; n<(*ndescr); n++) {
            descr[0][n].id = id[n];
            descr[0][n].link = cgi_read_link(id[n]);
            descr[0][n].in_link = in_link;
            if (cgi_read_string(id[n], descr[0][n].name,
                &descr[0][n].text)) return CG_ERROR;
        }
        CGNS_FREE(id);
    }

     /* DataClass_t */
    *data_class = CGNS_ENUMV( DataClassNull );
    if (cgi_get_nodes(parent_id, "DataClass_t", &nnod, &id)) return CG_ERROR;
    if (nnod>0) {
        if (cgi_read_string(id[0], name, &string_data)) return CG_ERROR;
        cgi_DataClass(string_data, data_class);
        CGNS_FREE(string_data);
        CGNS_FREE(id);
    }

     /* DimensionalUnits_t */
    if (cgi_read_units(in_link, parent_id, units)) return CG_ERROR;
    return CG_OK;
}

int cgi_read_ordinal(double parent_id, int *ordinal)
{
    int nnod;
    double *id;
    char_33 name, data_type;
    int ndim;
    void *ordinal_data;
    cgsize_t dim_vals[12];

    if (cgi_get_nodes(parent_id, "Ordinal_t", &nnod, &id)) return CG_ERROR;
    if (nnod<=0) {
        (*ordinal)=0;
        return CG_OK;
    }
    if (cgi_read_node(id[0], name, data_type, &ndim, dim_vals,
        &ordinal_data, READ_DATA)) {
        cgi_error("Error reading Ordinal node");
        return CG_ERROR;
    }
    if (ndim!=1 || dim_vals[0]!=1 || strcmp(data_type,"I4")) {
        cgi_error("Ordinal '%s' defined incorrectly",name);
        return CG_ERROR;
    }
    CGNS_FREE(id);
    (*ordinal)=*(int *)ordinal_data;
    CGNS_FREE(ordinal_data);
    return CG_OK;
}

int cgi_read_rind(double parent_id, int **rind_planes)
{
    int n, nnod;
    double *id;
    char_33 name, data_type;
    int ndim;
    cgsize_t dim_vals[12];

    if (cgi_get_nodes(parent_id, "Rind_t", &nnod, &id)) return CG_ERROR;
    if (nnod<=0) {
        rind_planes[0] = (int *) malloc (2*Idim*sizeof(int));
        if (!rind_planes[0]) {
            cgi_error("Error allocating rind_planes.");
            return CG_ERROR;
        }
        for (n=0; n<2*Idim; n++) rind_planes[0][n]=0;
        return CG_OK;
    }

    if (cgi_read_node(id[0], name, data_type, &ndim, dim_vals,
        (void **)rind_planes, READ_DATA)) {
        cgi_error("Error reading Rind Planes");
        return CG_ERROR;
    }
    if (ndim!=1 || dim_vals[0]!=2*Idim || strcmp(data_type,"I4")) {
        cgi_error("Rind Planes '%s' defined incorrectly",name);
        return CG_ERROR;
    }
    CGNS_FREE(id);
    return CG_OK;
}

int cgi_read_location(double parent_id, char_33 parent_name,
                      CGNS_ENUMT(GridLocation_t) *location)
{
    int nGL_t;
    double *id;
    char *location_name;    /* allocated in cgi_read_node */
    char_33 name;

     /* get number of GridLocation_t nodes and their ID */
    if (cgi_get_nodes(parent_id, "GridLocation_t", &nGL_t, &id)) return CG_ERROR;

    if (nGL_t==0) {
      *location = CGNS_ENUMV( Vertex );
    } else if (nGL_t<0 || nGL_t >1) {
        cgi_error("Invalid definition of GridLocation for %s",parent_name);
        return CG_ERROR;
    } else if (nGL_t==1) {

     /* Read the grid location value in the GridLocation_t node */
        if (cgi_read_string(id[0], name, &location_name)) return CG_ERROR;
        CGNS_FREE(id);

        if (cgi_GridLocation(location_name, location)) return CG_ERROR;
        CGNS_FREE(location_name);

    }
    return CG_OK;
}

int cgi_read_zonetype(double parent_id, char_33 parent_name,
                      CGNS_ENUMT(ZoneType_t) *type)
{
    int nchild;
    double *id;
    char *zonetype_name;    /* allocated in cgi_read_node */
    char_33 name;

     /* get number of ZoneType_t nodes and their ID */
    if (cgi_get_nodes(parent_id, "ZoneType_t", &nchild, &id)) return CG_ERROR;
    if (nchild==0) {
      /* set default */
      *type = CGNS_ENUMV( Structured );
        return CG_OK;
    }

    if (nchild >1) {
        cgi_error("Invalid definition of ZoneType for %s",parent_name);
        return CG_ERROR;
    }

    if (cgi_read_string(id[0], name, &zonetype_name)) return CG_ERROR;
    CGNS_FREE(id);

    if (cgi_ZoneType(zonetype_name, type)) return CG_ERROR;
    CGNS_FREE(zonetype_name);
    return CG_OK;
}

int cgi_read_simulation_from_list(_childnode_t* nodelist, int nnodes,
    CGNS_ENUMT(SimulationType_t)* type, double* type_id)
{
    int nchild;
    char* type_name;    /* allocated in cgi_read_node */
    char_33 name;

    /* initialize */
    *type = CGNS_ENUMV(SimulationTypeNull);
    *type_id = 0;

    /* get number of SimulationType_t nodes and their ID */
    nchild = nnodes;
    if (nchild == 0) return CG_OK;
    if (nchild > 1) {
        cgi_error("File incorrect: multiple definition of SimulationType");
        return CG_ERROR;
    }
    *type_id = nodelist[0].id;
    if (cgi_read_string(nodelist[0].id, name, &type_name)) return CG_ERROR;

    if (cgi_SimulationType(type_name, type)) return CG_ERROR;
    CGNS_FREE(type_name);
    return CG_OK;
}

int cgi_read_simulation(double parent_id, CGNS_ENUMT(SimulationType_t) *type,
                        double *type_id)
{
    int nchild;
    double *id;
    char *type_name;    /* allocated in cgi_read_node */
    char_33 name;

     /* initialize */
    *type = CGNS_ENUMV( SimulationTypeNull );
    *type_id = 0;

     /* get number of SimulationType_t nodes and their ID */
    if (cgi_get_nodes(parent_id, "SimulationType_t", &nchild, &id)) return CG_ERROR;
    if (nchild==0) return CG_OK;
    if (nchild >1) {
        cgi_error("File incorrect: multiple definition of SimulationType");
        return CG_ERROR;
    }
    *type_id = id[0];
    if (cgi_read_string(id[0], name, &type_name)) return CG_ERROR;
    CGNS_FREE(id);

    if (cgi_SimulationType(type_name, type)) return CG_ERROR;
    CGNS_FREE(type_name);
    return CG_OK;
}

int cgi_read_biter_from_list(int in_link, _childnode_t* nodelist, int nnodes, cgns_biter** biter)
{
    double* id;
    char_33 datatype;
    cgns_array* array;
    int ndim, * data, nnod;
    int i, linked;
    int nzones_max = 0, nfamilies_max = 0;
    void* vdata;
    cgsize_t dim_vals[12];

    /* get number of BaseIterativeData_t node */
    nnod = nnodes;
    if (nnod <= 0) {
        biter[0] = 0;
        return CG_OK;
    }
    else if (nnod > 1) {
        cgi_error("Error: Multiple BaseIterativeData_t found...");
        return CG_ERROR;
    }

    biter[0] = CGNS_NEW(cgns_biter, 1);
    if (biter[0] == NULL) return CG_ERROR;

    biter[0]->id = nodelist[0].id;
    biter[0]->link = cgi_read_link(nodelist[0].id);
    biter[0]->in_link = in_link;
    linked = biter[0]->link ? 1 : in_link;

    /* Descriptor_t, DataClass_t, DimensionalUnits_t */
    if (cgi_read_DDD(linked, biter[0]->id, &biter[0]->ndescr, &biter[0]->descr,
        &biter[0]->data_class, &biter[0]->units)) return CG_ERROR;

    /* Name and NumberOfSteps */
    NumberOfSteps = biter[0]->nsteps = 0;
    if (cgi_read_node(biter[0]->id, biter[0]->name, datatype, &ndim,
        dim_vals, &vdata, READ_DATA)) {
        cgi_error("Error reading BaseIterativeData_t");
        return CG_ERROR;
    }
    if (ndim != 1 || dim_vals[0] != 1 || strcmp(datatype, "I4")) {
        cgi_error("Error in data dimension or type for NumberOfSteps");
        return CG_ERROR;
    }
    data = (int*)vdata;
    if (data[0] < 0) {
        cgi_error("Error in data:  NumberOfSteps<0!");
        return CG_ERROR;
    }
    NumberOfSteps = biter[0]->nsteps = data[0];
    if (biter[0]->nsteps == 0) return CG_OK;
    CGNS_FREE(vdata);

    /* UserDefinedData_t */
    if (cgi_read_user_data(linked, biter[0]->id, &biter[0]->nuser_data,
        &biter[0]->user_data)) return CG_ERROR;

    /* DataArray_t */
    if (cgi_get_nodes(biter[0]->id, "DataArray_t", &biter[0]->narrays, &id))
        return CG_ERROR;
    if (biter[0]->narrays == 0) return CG_OK; /* If no arrays we're done. */
    biter[0]->array = CGNS_NEW(cgns_array, biter[0]->narrays);
    if (biter[0]->array == NULL) {
        biter[0]->narrays = 0;
        CGNS_FREE(id);
        return CG_ERROR;
    }

    for (i = 0; i < (biter[0]->narrays); i++) {
        biter[0]->array[i].id = id[i];
        biter[0]->array[i].link = cgi_read_link(id[i]);
        biter[0]->array[i].in_link = linked;
        if (cgi_read_array(&biter[0]->array[i], "BaseIterativeData_t",
            biter[0]->id)) return CG_ERROR;
        array = &biter[0]->array[i];

        /* check data */
        if (strcmp("TimeValues", array->name) == 0 ||
            strcmp("IterationValues", array->name) == 0 ||
            strcmp("NumberOfZones", array->name) == 0 ||
            strcmp("NumberOfFamilies", array->name) == 0) {
            if (array->data_dim != 1 || array->dim_vals[0] != biter[0]->nsteps) {
                cgi_error("Error: Array '%s' incorrectly sized", array->name);
                return CG_ERROR;
            }
            if ((strcmp("TimeValues", array->name) == 0 && strcmp(array->data_type, "R4") &&
                strcmp(array->data_type, "R8")) ||
                (strcmp("IterationValues", array->name) == 0 && strcmp(array->data_type, "I4"))) {
                cgi_error("Incorrect data type for %s under %s", array->name, biter[0]->name);
                return CG_ERROR;
            }
        }
    }       /* loop through arrays */

    CGNS_FREE(id);

    /* check data: verify that at least one of {TimeValues or IterationValues} is defined */
    for (i = 0; i < (biter[0]->narrays); i++) {
        array = &biter[0]->array[i];
        if (strcmp("TimeValues", array->name) == 0 || strcmp("IterationValues", array->name) == 0) break;
        if (i == ((biter[0]->narrays) - 1)) {
            cgi_error("Error:  TimeValues or IterationValues must be defined for '%s'", biter[0]->name);
            return CG_ERROR;
        }
    }

    /* check data: Compute nzones_max and nfamilies_max */
    for (i = 0; i < (biter[0]->narrays); i++) {
        int step;
        array = &biter[0]->array[i];
        if (strcmp("NumberOfZones", array->name) == 0) {
            for (step = 0; step < biter[0]->nsteps; step++) {
                int nzones = *((int*)(array->data) + step);
                nzones_max = MAX(nzones_max, nzones);
            }
        }
        else if (strcmp("NumberOfFamilies", array->name) == 0) {
            for (step = 0; step < biter[0]->nsteps; step++) {
                int nfamilies = *((int*)(array->data) + step);
                nfamilies_max = MAX(nfamilies_max, nfamilies);
            }
        }
    }

    /* check data:  ZonePointers can't be defined without NumberOfZones and
            FamilyPointers can't be defined without NumberOfFamilies */
    for (i = 0; i < (biter[0]->narrays); i++) {
        array = &biter[0]->array[i];
        if (strcmp("ZonePointers", array->name) == 0) {
            if (nzones_max == 0) {
                cgi_error("NumberofZones (DataArray_t) missing under %s", biter[0]->name);
                return CG_ERROR;
            }
            else {        /* check dimensions and data type */
                if (array->data_dim != 3 || array->dim_vals[0] != 32 || array->dim_vals[1] != nzones_max ||
                    array->dim_vals[2] != biter[0]->nsteps || strcmp(array->data_type, "C1")) {
                    cgi_error("Incorrect definition of ZonePointers under %s", biter[0]->name);
                    return CG_ERROR;
                }
            }
        }
        else if (strcmp("FamilyPointers", array->name) == 0) {
            if (nfamilies_max == 0) {
                cgi_error("NumberOfFamilies (DataArray_t) missing under %s", biter[0]->name);
                return CG_ERROR;
            }
            else {           /* check dimensions and data type */
                if (array->data_dim != 3 || array->dim_vals[0] != 32 || array->dim_vals[1] != nfamilies_max ||
                    array->dim_vals[2] != biter[0]->nsteps || strcmp(array->data_type, "C1")) {
                    cgi_error("Incorrect definition of FamilyPointers under %s", biter[0]->name);
                    return CG_ERROR;
                }
            }
        }
    }
    return CG_OK;
}

int cgi_read_biter(int in_link, double parent_id, cgns_biter **biter)
{
    double *id;
    char_33 datatype;
    cgns_array *array;
    int ndim, *data, nnod;
    int i, linked;
    int nzones_max = 0, nfamilies_max = 0;
    void *vdata;
    cgsize_t dim_vals[12];

     /* get number of BaseIterativeData_t node */
    if (cgi_get_nodes(parent_id, "BaseIterativeData_t", &nnod, &id)) return CG_ERROR;
    if (nnod<=0) {
        biter[0]=0;
        return CG_OK;
    } else if (nnod>1) {
        cgi_error("Error: Multiple BaseIterativeData_t found...");
        return CG_ERROR;
    }

    biter[0] = CGNS_NEW(cgns_biter, 1);
    if (biter[0] == NULL) {
        CGNS_FREE(id);
        return CG_ERROR;
    }

    biter[0]->id = id[0];
    biter[0]->link = cgi_read_link(id[0]);
    biter[0]->in_link = in_link;
    linked = biter[0]->link ? 1 : in_link;
    CGNS_FREE(id);

     /* Descriptor_t, DataClass_t, DimensionalUnits_t */
    if (cgi_read_DDD(linked, biter[0]->id, &biter[0]->ndescr, &biter[0]->descr,
        &biter[0]->data_class, &biter[0]->units)) return CG_ERROR;

     /* Name and NumberOfSteps */
    NumberOfSteps = biter[0]->nsteps = 0;
    if (cgi_read_node(biter[0]->id, biter[0]->name, datatype, &ndim,
            dim_vals, &vdata, READ_DATA)) {
        cgi_error("Error reading BaseIterativeData_t");
        return CG_ERROR;
    }
    if (ndim!=1 || dim_vals[0]!=1 || strcmp(datatype,"I4")) {
        cgi_error("Error in data dimension or type for NumberOfSteps");
        return CG_ERROR;
    }
    data = (int *)vdata;
    if (data[0]<0) {
        cgi_error("Error in data:  NumberOfSteps<0!");
        return CG_ERROR;
    }
    NumberOfSteps = biter[0]->nsteps = data[0];
    if (biter[0]->nsteps == 0) return CG_OK;
    CGNS_FREE(vdata);

     /* UserDefinedData_t */
    if (cgi_read_user_data(linked, biter[0]->id, &biter[0]->nuser_data,
        &biter[0]->user_data)) return CG_ERROR;

     /* DataArray_t */
    if (cgi_get_nodes(biter[0]->id, "DataArray_t", &biter[0]->narrays, &id))
        return CG_ERROR;
    if (biter[0]->narrays == 0) return CG_OK; /* If no arrays we're done. */
    biter[0]->array = CGNS_NEW(cgns_array, biter[0]->narrays);
    if (biter[0]->array == NULL) {
        biter[0]->narrays = 0;
        CGNS_FREE(id);
        return CG_ERROR;
    }

    for (i=0; i<(biter[0]->narrays); i++) {
        biter[0]->array[i].id = id[i];
        biter[0]->array[i].link = cgi_read_link(id[i]);
        biter[0]->array[i].in_link = linked;
        if (cgi_read_array(&biter[0]->array[i], "BaseIterativeData_t",
            biter[0]->id)) return CG_ERROR;
        array = &biter[0]->array[i];

     /* check data */
        if (strcmp("TimeValues",array->name)==0 ||
            strcmp("IterationValues",array->name)==0 ||
            strcmp("NumberOfZones",array->name)==0 ||
            strcmp("NumberOfFamilies",array->name)==0) {
            if (array->data_dim!=1 || array->dim_vals[0]!=biter[0]->nsteps) {
                cgi_error("Error: Array '%s' incorrectly sized",array->name);
                return CG_ERROR;
            }
            if ((strcmp("TimeValues",array->name)==0 && strcmp(array->data_type,"R4") &&
                 strcmp(array->data_type,"R8")) ||
                (strcmp("IterationValues",array->name)==0 && strcmp(array->data_type,"I4"))) {
                cgi_error("Incorrect data type for %s under %s",array->name,biter[0]->name);
                return CG_ERROR;
            }
        }
    }       /* loop through arrays */

    CGNS_FREE(id);

     /* check data: verify that at least one of {TimeValues or IterationValues} is defined */
    for (i=0; i<(biter[0]->narrays); i++) {
        array = &biter[0]->array[i];
        if (strcmp("TimeValues",array->name)==0 || strcmp("IterationValues",array->name)==0) break;
        if (i == ((biter[0]->narrays)-1)) {
            cgi_error("Error:  TimeValues or IterationValues must be defined for '%s'",biter[0]->name);
            return CG_ERROR;
        }
    }

     /* check data: Compute nzones_max and nfamilies_max */
    for (i=0; i<(biter[0]->narrays); i++) {
        int step;
        array = &biter[0]->array[i];
        if (strcmp("NumberOfZones",array->name)==0) {
            for (step=0; step<biter[0]->nsteps; step++) {
                int nzones = *((int *)(array->data)+step);
                nzones_max = MAX(nzones_max, nzones);
            }
        } else if (strcmp("NumberOfFamilies",array->name)==0) {
            for (step=0; step<biter[0]->nsteps; step++) {
                int nfamilies = *((int *)(array->data)+step);
                nfamilies_max = MAX(nfamilies_max, nfamilies);
            }
        }
    }

     /* check data:  ZonePointers can't be defined without NumberOfZones and
             FamilyPointers can't be defined without NumberOfFamilies */
    for (i=0; i<(biter[0]->narrays); i++) {
        array = &biter[0]->array[i];
        if (strcmp("ZonePointers",array->name)==0) {
            if (nzones_max==0) {
                cgi_error("NumberofZones (DataArray_t) missing under %s",biter[0]->name);
                return CG_ERROR;
            } else {        /* check dimensions and data type */
                if (array->data_dim!=3 || array->dim_vals[0]!=32 || array->dim_vals[1]!=nzones_max ||
                    array->dim_vals[2]!=biter[0]->nsteps || strcmp(array->data_type,"C1")) {
                    cgi_error("Incorrect definition of ZonePointers under %s",biter[0]->name);
                    return CG_ERROR;
                }
            }
        } else if (strcmp("FamilyPointers",array->name)==0) {
            if (nfamilies_max==0) {
                cgi_error("NumberOfFamilies (DataArray_t) missing under %s",biter[0]->name);
                return CG_ERROR;
            } else {           /* check dimensions and data type */
                if (array->data_dim!=3 || array->dim_vals[0]!=32 || array->dim_vals[1]!=nfamilies_max ||
                    array->dim_vals[2]!=biter[0]->nsteps || strcmp(array->data_type,"C1")) {
                    cgi_error("Incorrect definition of FamilyPointers under %s",biter[0]->name);
                    return CG_ERROR;
                }
            }
        }
    }
    return CG_OK;
}

int cgi_read_ziter(int in_link, double parent_id, cgns_ziter **ziter)
{
    double *id = NULL;
    cgns_array *array = NULL;
    char_33 datatype;
    int ndim, nnod;
    void *data = NULL;
    int i, linked;
    cgsize_t dim_vals[12];

     /* get number of ZoneIterativeData_t node */
    if (cgi_get_nodes(parent_id, "ZoneIterativeData_t", &nnod, &id)) return CG_ERROR;
    if (nnod<=0) {
        ziter[0]=0;
        return CG_OK;
    } else if (nnod>1) {
        cgi_error("Error: Multiple ZoneIterativeData_t found...");
	goto cleanup;
    }

    ziter[0] = CGNS_NEW(cgns_ziter, 1);
    if (ziter[0] == NULL) goto cleanup;
    ziter[0]->id = id[0];
    ziter[0]->link = cgi_read_link(id[0]);
    ziter[0]->in_link = in_link;
    linked = ziter[0]->link ? 1 : in_link;

     /* Name */
    if (cgi_read_node(ziter[0]->id, ziter[0]->name, datatype, &ndim,
        dim_vals, &data, READ_DATA)) {
        cgi_error("Error reading ZoneIterativeData_t");
        goto cleanup;
    }
    if (strcmp(datatype,"MT")) {
        cgi_error("Error in ZoneIterativeData_t node");
        goto cleanup;
    }

     /* Descriptor_t, DataClass_t, DimensionalUnits_t */
    if (cgi_read_DDD(linked, ziter[0]->id, &ziter[0]->ndescr, &ziter[0]->descr,
        &ziter[0]->data_class, &ziter[0]->units)) goto cleanup;

     /* UserDefinedData_t */
    if (cgi_read_user_data(linked, ziter[0]->id, &ziter[0]->nuser_data,
        &ziter[0]->user_data)) goto cleanup;

     /* DataArray_t */
    CGNS_FREE(id);
    id = NULL;
    if (cgi_get_nodes(ziter[0]->id, "DataArray_t", &ziter[0]->narrays, &id))
        goto cleanup;
    if (ziter[0]->narrays==0) return CG_OK; /* If no arrays we're done. */
    ziter[0]->array = CGNS_NEW(cgns_array,ziter[0]->narrays);
    if (ziter[0]->array == NULL) {
        ziter[0]->narrays = 0;
        goto cleanup;
    }

    for (i=0; i<(ziter[0]->narrays); i++) {
        ziter[0]->array[i].id = id[i];
        ziter[0]->array[i].link = cgi_read_link(id[i]);
        ziter[0]->array[i].in_link = linked;
        if (cgi_read_array(&ziter[0]->array[i], "ZoneIterativeData_t",
            ziter[0]->id)) goto cleanup;
        array = &ziter[0]->array[i];

     /* check data */
        if (strcmp("RigidGridMotionPointers",array->name)==0 ||
            strcmp("ArbitraryGridMotionPointers",array->name)==0 ||
            strcmp("GridCoordinatesPointers",array->name)==0 ||
            strcmp("FlowSolutionPointers",array->name)==0) {
            if (array->data_dim!=2 || array->dim_vals[0]!=32 ||
                array->dim_vals[1]!=NumberOfSteps) {
                cgi_error("Error: Array '%s/%s' incorrectly sized", ziter[0]->name, array->name);
                goto cleanup;
            }
            if (strcmp(array->data_type,"C1")) {
                cgi_error("Incorrect data type for %s under %s",array->name,ziter[0]->name);
                goto cleanup;
            }
        }
    }       /* loop through arrays */
    CGNS_FREE(id);
    return CG_OK;

 cleanup:
    CGNS_FREE(id);
    return CG_ERROR;

}

int cgi_read_user_data_from_list(int in_link, _childnode_t* nodelist, int nnodes, int* nuser_data,
    cgns_user_data** user_data) {
    double* idi;
    int n, i, linked;
    double* IA_id, * IR_id;
    int nIA_t, nIR_t, nn;
    char_33 name;

    *nuser_data = nnodes;
    if (*nuser_data <= 0) {
        user_data[0] = 0;
        return CG_OK;
    }

    user_data[0] = CGNS_NEW(cgns_user_data, (*nuser_data));
    if (user_data[0] == NULL) {
        (*nuser_data) = 0;
        return CG_ERROR;
    }
    for (n = 0; n < (*nuser_data); n++) {
        user_data[0][n].id = nodelist[n].id;
        user_data[0][n].link = cgi_read_link(nodelist[n].id);
        user_data[0][n].in_link = in_link;
        linked = user_data[0][n].link ? 1 : in_link;

        /* UserDefinedData_t Name */
        if (cgio_get_name(cg->cgio, user_data[0][n].id, user_data[0][n].name)) {
            cg_io_error("cgio_get_name");
            return CG_ERROR;
        }

        /* Descriptor_t, DataClass_t, DimensionalUnits_t */
        if (cgi_read_DDD(linked, user_data[0][n].id, &user_data[0][n].ndescr,
            &user_data[0][n].descr, &user_data[0][n].data_class,
            &user_data[0][n].units)) return CG_ERROR;

        /* DataArray_t */
        if (cgi_get_nodes(user_data[0][n].id, "DataArray_t", &user_data[0][n].narrays,
            &idi)) return CG_ERROR;
        if (user_data[0][n].narrays > 0) {
            user_data[0][n].array = CGNS_NEW(cgns_array, user_data[0][n].narrays);
            if (user_data[0][n].array == NULL) {
                user_data[0][n].narrays = 0;
                CGNS_FREE(idi);
                return CG_ERROR;
            }
            for (i = 0; i < user_data[0][n].narrays; i++) {
                user_data[0][n].array[i].id = idi[i];
                user_data[0][n].array[i].link = cgi_read_link(idi[i]);
                user_data[0][n].array[i].in_link = linked;
                if (cgi_read_array(&user_data[0][n].array[i],
                    "UserDefinedData_t", user_data[0][n].id)) return CG_ERROR;
            }
            CGNS_FREE(idi);
        }

        /* GridLocation_t */
        if (cgi_read_location(user_data[0][n].id, user_data[0][n].name,
            &user_data[0][n].location)) return CG_ERROR;

        /* FamilyName_t */ /* -- FAMILY TREE -- */
        if (cgi_read_family_name(linked, user_data[0][n].id,
            user_data[0][n].name,
            user_data[0][n].family_name))
            return CG_ERROR;

        /* CPEX 0034 - AdditionalFamilyNames */
        if (cgi_get_nodes(user_data[0][n].id, "AdditionalFamilyName_t",
            &user_data[0][n].nfamname, &idi)) return CG_ERROR;
        if (user_data[0][n].nfamname > 0) {
            char* fam;
            user_data[0][n].famname = CGNS_NEW(cgns_famname,
                user_data[0][n].nfamname);
            if (user_data[0][n].famname == NULL) {
                user_data[0][n].nfamname = 0;
                CGNS_FREE(idi);
                return CG_ERROR;
            }
            for (i = 0; i < user_data[0][n].nfamname; i++) {
                user_data[0][n].famname[i].id = idi[i];
                if (cgi_read_string(idi[i], user_data[0][n].famname[i].name,
                    &fam)) return CG_ERROR;
                strncpy(user_data[0][n].famname[i].family, fam, (CG_MAX_GOTO_DEPTH * CG_MAX_NAME_LENGTH));
                CGNS_FREE(fam);
            }
            CGNS_FREE(idi);
        }

        /* Ordinal_t */
        if (cgi_read_ordinal(user_data[0][n].id, &user_data[0][n].ordinal))
            return CG_ERROR;

        /* PointSet */
        /* get number of IndexArray_t and IndexRange_t nodes and their
         * ID
         */
        if (cgi_get_nodes(user_data[0][n].id, "IndexArray_t", &nIA_t,
            &IA_id)) return CG_ERROR;
        if (cgi_get_nodes(user_data[0][n].id, "IndexRange_t", &nIR_t,
            &IR_id)) return CG_ERROR;

        /* initialized */
        user_data[0][n].ptset = 0;

        for (nn = 0; nn < nIR_t; nn++)
        {
            if (cgio_get_name(cg->cgio, IR_id[nn], name)) {
                cg_io_error("cgio_get_name");
                return CG_ERROR;
            }
            if (strcmp(name, "PointRange") && strcmp(name, "ElementRange")) {
                cgi_error("Invalid name for IndexRange_t");
                return CG_ERROR;
            }
            if (user_data[0][n].ptset != 0) {
                cgi_error("Multiple definition of boundary patch found");
                return CG_ERROR;
            }
            user_data[0][n].ptset = CGNS_NEW(cgns_ptset, 1);
            if (user_data[0][n].ptset == NULL) return CG_ERROR;
            if (strcmp(name, "ElementRange") == 0)
                user_data[0][n].ptset->type = CGNS_ENUMV(ElementRange);
            else
                user_data[0][n].ptset->type = CGNS_ENUMV(PointRange);
            user_data[0][n].ptset->id = IR_id[nn];
            user_data[0][n].ptset->link = cgi_read_link(IR_id[nn]);
            user_data[0][n].ptset->in_link = linked;
            if (cgi_read_ptset(user_data[0][n].id, user_data[0][n].ptset))
                return CG_ERROR;
        }
        if (nIR_t) CGNS_FREE(IR_id);

        for (nn = 0; nn < nIA_t; nn++)
        {
            if (cgio_get_name(cg->cgio, IA_id[nn], name)) {
                cg_io_error("cgio_get_name");
                return CG_ERROR;
            }
            if (strcmp(name, "PointList") && strcmp(name, "ElementList"))
                continue;

            if (user_data[0][n].ptset != 0) {
                cgi_error("Multiple definition of boundary patch found");
                return CG_ERROR;
            }
            user_data[0][n].ptset = CGNS_NEW(cgns_ptset, 1);
            if (user_data[0][n].ptset == NULL) return CG_ERROR;
            if (strcmp(name, "ElementList") == 0)
                user_data[0][n].ptset->type = CGNS_ENUMV(ElementList);
            else
                user_data[0][n].ptset->type = CGNS_ENUMV(PointList);
            user_data[0][n].ptset->id = IA_id[nn];
            user_data[0][n].ptset->link = cgi_read_link(IA_id[nn]);
            user_data[0][n].ptset->in_link = linked;
            if (cgi_read_ptset(user_data[0][n].id, user_data[0][n].ptset))
                return CG_ERROR;
        }

        if (nIA_t) CGNS_FREE(IA_id);

        /* UserDefinedData_t */
        if (cgi_read_user_data(linked, user_data[0][n].id,
            &user_data[0][n].nuser_data, &user_data[0][n].user_data)) return CG_ERROR;
    }

    return CG_OK;
}

int cgi_read_user_data(int in_link, double parent_id, int *nuser_data,
                       cgns_user_data **user_data)
{
    double *id, *idi;
    int n, i, linked;
    double *IA_id, *IR_id;
    int nIA_t, nIR_t, nn;
    char_33 name;

    if (cgi_get_nodes(parent_id, "UserDefinedData_t", nuser_data, &id))
        return CG_ERROR;
    if (*nuser_data<=0) {
        user_data[0] = 0;
        return CG_OK;
    }

    user_data[0] = CGNS_NEW(cgns_user_data, (*nuser_data));
    if (user_data[0] == NULL) {
        (*nuser_data) = 0;
        CGNS_FREE(id);
        return CG_ERROR;
    }
    for (n=0; n<(*nuser_data); n++) {
        user_data[0][n].id = id[n];
        user_data[0][n].link = cgi_read_link(id[n]);
        user_data[0][n].in_link = in_link;
        linked = user_data[0][n].link ? 1 : in_link;

     /* UserDefinedData_t Name */
        if (cgio_get_name(cg->cgio, user_data[0][n].id, user_data[0][n].name)) {
            cg_io_error("cgio_get_name");
            return CG_ERROR;
        }

     /* Descriptor_t, DataClass_t, DimensionalUnits_t */
        if (cgi_read_DDD(linked, id[n], &user_data[0][n].ndescr,
            &user_data[0][n].descr, &user_data[0][n].data_class,
            &user_data[0][n].units)) return CG_ERROR;

     /* DataArray_t */
        if (cgi_get_nodes(id[n], "DataArray_t", &user_data[0][n].narrays,
            &idi)) return CG_ERROR;
        if (user_data[0][n].narrays>0) {
            user_data[0][n].array = CGNS_NEW(cgns_array, user_data[0][n].narrays);
            if (user_data[0][n].array == NULL) {
                user_data[0][n].narrays = 0;
                CGNS_FREE(idi);
                return CG_ERROR;
            }
            for (i=0; i<user_data[0][n].narrays; i++) {
                user_data[0][n].array[i].id = idi[i];
                user_data[0][n].array[i].link = cgi_read_link(idi[i]);
                user_data[0][n].array[i].in_link = linked;
                if (cgi_read_array(&user_data[0][n].array[i],
                    "UserDefinedData_t", user_data[0][n].id)) return CG_ERROR;
            }
            CGNS_FREE(idi);
        }

     /* GridLocation_t */
        if (cgi_read_location(user_data[0][n].id, user_data[0][n].name,
            &user_data[0][n].location)) return CG_ERROR;

     /* FamilyName_t */ /* -- FAMILY TREE -- */
        if (cgi_read_family_name(linked, user_data[0][n].id,
                                 user_data[0][n].name,
                                 user_data[0][n].family_name))
            return CG_ERROR;

     /* CPEX 0034 - AdditionalFamilyNames */
        if (cgi_get_nodes(user_data[0][n].id, "AdditionalFamilyName_t",
            &user_data[0][n].nfamname, &idi)) return CG_ERROR;
        if (user_data[0][n].nfamname > 0) {
            char *fam;
            user_data[0][n].famname = CGNS_NEW(cgns_famname,
                                               user_data[0][n].nfamname);
            if (user_data[0][n].famname == NULL) {
                user_data[0][n].nfamname = 0;
                CGNS_FREE(idi);
                return CG_ERROR;
            }
            for (i = 0; i < user_data[0][n].nfamname; i++) {
                user_data[0][n].famname[i].id = idi[i];
                if (cgi_read_string(idi[i], user_data[0][n].famname[i].name,
                        &fam)) return CG_ERROR;
                strncpy(user_data[0][n].famname[i].family, fam, (CG_MAX_GOTO_DEPTH*CG_MAX_NAME_LENGTH));
                CGNS_FREE(fam);
            }
            CGNS_FREE(idi);
        }

     /* Ordinal_t */
        if (cgi_read_ordinal(user_data[0][n].id, &user_data[0][n].ordinal))
            return CG_ERROR;

     /* PointSet */
        /* get number of IndexArray_t and IndexRange_t nodes and their
         * ID
         */
        if (cgi_get_nodes(user_data[0][n].id, "IndexArray_t", &nIA_t,
                          &IA_id)) return CG_ERROR;
        if (cgi_get_nodes(user_data[0][n].id, "IndexRange_t", &nIR_t,
                          &IR_id)) return CG_ERROR;

        /* initialized */
        user_data[0][n].ptset = 0;

        for (nn=0; nn<nIR_t; nn++)
        {
            if (cgio_get_name(cg->cgio, IR_id[nn], name)) {
                cg_io_error("cgio_get_name");
                return CG_ERROR;
            }
            if (strcmp(name,"PointRange") && strcmp(name,"ElementRange")) {
                cgi_error("Invalid name for IndexRange_t");
                return CG_ERROR;
            }
            if (user_data[0][n].ptset!=0) {
                cgi_error("Multiple definition of boundary patch found");
                return CG_ERROR;
            }
            user_data[0][n].ptset = CGNS_NEW(cgns_ptset, 1);
            if (user_data[0][n].ptset == NULL) return CG_ERROR;
            if (strcmp(name,"ElementRange")==0)
              user_data[0][n].ptset->type = CGNS_ENUMV( ElementRange );
            else
              user_data[0][n].ptset->type = CGNS_ENUMV( PointRange );
            user_data[0][n].ptset->id=IR_id[nn];
            user_data[0][n].ptset->link=cgi_read_link(IR_id[nn]);
            user_data[0][n].ptset->in_link=linked;
            if (cgi_read_ptset(user_data[0][n].id, user_data[0][n].ptset))
                return CG_ERROR;
        }
        if (nIR_t) CGNS_FREE(IR_id);

        for (nn=0; nn<nIA_t; nn++)
        {
            if (cgio_get_name(cg->cgio, IA_id[nn], name)) {
                cg_io_error("cgio_get_name");
                return CG_ERROR;
            }
            if (strcmp(name, "PointList") && strcmp(name,"ElementList"))
                continue;

            if (user_data[0][n].ptset!=0) {
                cgi_error("Multiple definition of boundary patch found");
                return CG_ERROR;
            }
            user_data[0][n].ptset = CGNS_NEW(cgns_ptset, 1);
            if (user_data[0][n].ptset == NULL) return CG_ERROR;
            if (strcmp(name,"ElementList")==0)
              user_data[0][n].ptset->type = CGNS_ENUMV( ElementList );
            else
              user_data[0][n].ptset->type = CGNS_ENUMV( PointList );
            user_data[0][n].ptset->id = IA_id[nn];
            user_data[0][n].ptset->link = cgi_read_link(IA_id[nn]);
            user_data[0][n].ptset->in_link = linked;
            if (cgi_read_ptset(user_data[0][n].id, user_data[0][n].ptset))
                return CG_ERROR;
        }

        if (nIA_t) CGNS_FREE(IA_id);

        /* UserDefinedData_t */
        if (cgi_read_user_data(linked, user_data[0][n].id,
            &user_data[0][n].nuser_data, &user_data[0][n].user_data)) return CG_ERROR;
    }
    CGNS_FREE(id);

    return CG_OK;
}

int cgi_read_subregion(int in_link, double parent_id, int *nsubreg,
                       cgns_subreg **subreg)
{
    double *id, *idi;
    int n, i, linked;
    double *IA_id, *IR_id;
    int nIA_t, nIR_t, nn;
    char_33 data_type, name;
    cgns_subreg *reg;
    int ndim, ndescr;
    char *text;
    void *data;
    cgsize_t dim_vals[12];

    if (cgi_get_nodes(parent_id, "ZoneSubRegion_t", nsubreg, &id))
        return CG_ERROR;
    if (*nsubreg <= 0) {
        *subreg = 0;
        return CG_OK;
    }

    reg = CGNS_NEW(cgns_subreg, (*nsubreg));
    if (reg == NULL) {
        *nsubreg = 0;
        CGNS_FREE(id);
        return CG_ERROR;
    }
    *subreg = reg;

    for (n = 0; n < (*nsubreg); n++) {
        reg[n].id = id[n];
        reg[n].link = cgi_read_link(id[n]);
        reg[n].in_link = in_link;
        linked = reg[n].link ? 1 : in_link;

        if (cgi_read_node(reg[n].id, reg[n].name, data_type, &ndim,
                dim_vals, &data, READ_DATA)) {
            cgi_error("Error reading ZoneSubRegion node");
            return CG_ERROR;
        }
        if (ndim != 1 || dim_vals[0] != 1 || strcmp(data_type, "I4")) {
            cgi_error("Bad dimension value for ZoneSubRegion node");
            return CG_ERROR;
        }
        reg[n].reg_dim = *((int *)data);
        CGNS_FREE(data);

        /* Descriptor_t */
        if (cgi_get_nodes(id[n], "Descriptor_t", &nn, &idi)) return CG_ERROR;
        ndescr = 0;
        if (nn > 0) {
            for (i = 0; i < nn; i++) {
                if (cgi_read_string(idi[i], name, &text)) return CG_ERROR;
                if (0 == strcmp(name, "BCRegionName")) {
                    reg[n].bcname = CGNS_NEW(cgns_descr, 1);
                    if (reg[n].bcname == NULL) {
                        CGNS_FREE(text);
                        CGNS_FREE(idi);
                        return CG_ERROR;
                    }
                    reg[n].bcname->id = idi[i];
                    reg[n].bcname->link = cgi_read_link(idi[i]);
                    reg[n].bcname->in_link = in_link;
                    snprintf(reg[n].bcname->name, sizeof(reg[n].bcname->name), "%s", name);
                    reg[n].bcname->text = text;
                }
                else if (0 == strcmp(name, "GridConnectivityRegionName")) {
                    reg[n].gcname = CGNS_NEW(cgns_descr, 1);
                    if (reg[n].gcname == NULL) {
                        CGNS_FREE(text);
                        CGNS_FREE(idi);
                        return CG_ERROR;
                    }
                    reg[n].gcname->id = idi[i];
                    reg[n].gcname->link = cgi_read_link(idi[i]);
                    reg[n].gcname->in_link = in_link;
                    snprintf(reg[n].gcname->name, sizeof(reg[n].gcname->name), "%s", name);
                    reg[n].gcname->text = text;
                }
                else {
                    CGNS_FREE(text);
                    ndescr++;
                }
            }
        }
        if (ndescr > 0) {
            int j = 0;
            reg[n].ndescr = ndescr;
            reg[n].descr = CGNS_NEW(cgns_descr, ndescr);
            if (reg[n].descr == NULL) {
                reg[n].ndescr = 0;
                CGNS_FREE(idi);
                return CG_ERROR;
            }

            for (i = 0; i < nn; i++) {
                if (cgi_read_string(idi[i], name, &text)) return CG_ERROR;
                if (strcmp(name, "BCRegionName") &&
                    strcmp(name, "GridConnectivityRegionName")) {
                    if (j >= ndescr) {
                        cgi_error("Descriptor count mismatch in ZoneSubRegion");
                        CGNS_FREE(text);
                        return CG_ERROR;
                    }
                    reg[n].descr[j].id = idi[i];
                    reg[n].descr[j].link = cgi_read_link(idi[i]);
                    reg[n].descr[j].in_link = in_link;
                    snprintf(reg[n].descr[j].name, sizeof(reg[n].descr[j].name), "%s", name);
                    reg[n].descr[j].text = text;
                    j++;
                }
                else {
                    CGNS_FREE(text);
                }
            }
        }
        if (nn) CGNS_FREE(idi);

        /* DataClass_t */
        if (cgi_get_nodes(id[n], "DataClass_t", &nn, &idi)) return CG_ERROR;
        if (nn > 0) {
            if (cgi_read_string(idi[0], name, &text)) return CG_ERROR;
            cgi_DataClass(text, &reg[n].data_class);
            CGNS_FREE(text);
            CGNS_FREE(idi);
        }

        /* DimensionalUnits_t */
        if (cgi_read_units(in_link, id[n], &reg[n].units)) return CG_ERROR;

        /* DataArray_t */
        if (cgi_get_nodes(id[n], "DataArray_t", &reg[n].narrays,
              &idi)) return CG_ERROR;
        if (reg[n].narrays > 0) {
            reg[n].array = CGNS_NEW(cgns_array, reg[n].narrays);
            if (reg[n].array == NULL) {
                reg[n].narrays = 0;
                CGNS_FREE(idi);
                return CG_ERROR;
            }
            for (i = 0; i < reg[n].narrays; i++) {
                reg[n].array[i].id = idi[i];
                reg[n].array[i].link = cgi_read_link(idi[i]);
                reg[n].array[i].in_link = linked;
                if (cgi_read_array(&reg[n].array[i],
                        "ZoneSubRegion_t", reg[n].id)) return CG_ERROR;
            }
            CGNS_FREE(idi);
        }

        /* GridLocation_t */
        if (cgi_read_location(reg[n].id, reg[n].name,
            &reg[n].location)) return CG_ERROR;
        /* CPEX-0045: InterpolationPoints is valid only under FlowSolution_t;
         * rejected as for DiscreteData_t (cgi_read_discrete). */
        if (reg[n].location == CGNS_ENUMV(InterpolationPoints)) {
            cgi_error("ZoneSubRegion_t '%s': GridLocation InterpolationPoints "
                      "is valid only under FlowSolution_t", reg[n].name);
            CGNS_FREE(id);
            return CG_ERROR;
        }

        /* FamilyName_t */ /* -- FAMILY TREE -- */
        if (cgi_read_family_name(linked, reg[n].id,
                reg[n].name, reg[n].family_name))
            return CG_ERROR;

        /* CPEX 0034 */
        if (cgi_get_nodes(reg[n].id, "AdditionalFamilyName_t", &reg[n].nfamname, &idi))
            return CG_ERROR;
        if (reg[n].nfamname > 0) {
            char *fam;
            reg[n].famname = CGNS_NEW(cgns_famname, reg[n].nfamname);
            if (reg[n].famname == NULL) {
                reg[n].nfamname = 0;
                CGNS_FREE(idi);
                return CG_ERROR;
            }
            for (i = 0; i < reg[n].nfamname; i++) {
                reg[n].famname[i].id = idi[i];
                if (cgi_read_string(idi[i], reg[n].famname[i].name, &fam)) return CG_ERROR;
                strncpy(reg[n].famname[i].family, fam, (20*33)-1);
                CGNS_FREE(fam);
            }
            CGNS_FREE(idi);
        }

        /* PointSet */
        /* get number of IndexArray_t and IndexRange_t nodes and their ID */
        if (cgi_get_nodes(reg[n].id, "IndexArray_t", &nIA_t,
                          &IA_id)) return CG_ERROR;
        if (cgi_get_nodes(reg[n].id, "IndexRange_t", &nIR_t,
                          &IR_id)) return CG_ERROR;

        /* initialized */
        reg[n].ptset = 0;

        for (nn = 0; nn < nIR_t; nn++) {
            if (cgio_get_name(cg->cgio, IR_id[nn], name)) {
                cg_io_error("cgio_get_name");
                return CG_ERROR;
            }
            if (strcmp(name,"PointRange")) {
                cgi_error("Invalid name for IndexRange_t");
                return CG_ERROR;
            }
            if (reg[n].ptset != NULL) {
                cgi_error("Multiple definition of boundary patch found");
                return CG_ERROR;
            }
            reg[n].ptset = CGNS_NEW(cgns_ptset, 1);
            if (reg[n].ptset == NULL) return CG_ERROR;
            reg[n].ptset->type = CGNS_ENUMV(PointRange);
            reg[n].ptset->id=IR_id[nn];
            reg[n].ptset->link=cgi_read_link(IR_id[nn]);
            reg[n].ptset->in_link=linked;
            if (cgi_read_ptset(reg[n].id, reg[n].ptset))
                return CG_ERROR;
        }
        if (nIR_t) CGNS_FREE(IR_id);

        for (nn = 0; nn < nIA_t; nn++) {
            if (cgio_get_name(cg->cgio, IA_id[nn], name)) {
                cg_io_error("cgio_get_name");
                return CG_ERROR;
            }
            if (strcmp(name, "PointList"))
                continue;

            if (reg[n].ptset != NULL) {
                cgi_error("Multiple definition of boundary patch found");
                return CG_ERROR;
            }
            reg[n].ptset = CGNS_NEW(cgns_ptset, 1);
            if (reg[n].ptset == NULL) return CG_ERROR;
            reg[n].ptset->type = CGNS_ENUMV(PointList);
            reg[n].ptset->id = IA_id[nn];
            reg[n].ptset->link = cgi_read_link(IA_id[nn]);
            reg[n].ptset->in_link = linked;
            if (cgi_read_ptset(reg[n].id, reg[n].ptset))
                return CG_ERROR;
        }

        if (nIA_t) CGNS_FREE(IA_id);

         /* Rind Planes */
        if (cgi_read_rind(reg[n].id, &reg[n].rind_planes)) return CG_ERROR;

        /* UserDefinedData_t */
        if (cgi_read_user_data(linked, reg[n].id,
            &reg[n].nuser_data, &reg[n].user_data)) return CG_ERROR;
    }
    CGNS_FREE(id);

    return CG_OK;
}

/* Allocate the in-memory buffer for size values of a node's data_type,
   with room for a terminator after C1 data. Returns 1, with *data set to
   NULL, if data_type is not one the library reads or the allocation
   fails; the caller sets the error message for an unsupported type. */
static int cgi_alloc_node_data(const char_33 data_type, cgsize_t size,
                               void **data)
{
    size_t elem;

    *data = NULL;
    if (strcmp(data_type, "I4") && strcmp(data_type, "I8") &&
        strcmp(data_type, "R4") && strcmp(data_type, "R8") &&
        strcmp(data_type, "C1") && strcmp(data_type, "X4") &&
        strcmp(data_type, "X8"))
        return 1;
    elem = size_of(data_type);
    *data = cgi_malloc((size_t)size + (strcmp(data_type, "C1") ? 0 : 1), elem);
    return *data == NULL ? CG_ERROR : CG_OK;
}

int cgi_read_node_data(double node_id, char_33 data_type,
    int* ndim, cgsize_t* dim_vals, void** data)
{
    cgsize_t size = 1;

    data[0] = NULL;

    /* read node data type */
    if (cgio_get_data_type(cg->cgio, node_id, data_type)) {
        cg_io_error("cgio_get_data_type");
        return CG_ERROR;
    }

    if (strcmp(data_type, "MT") == 0) {
        *ndim = 0;
        return CG_OK;
    }

    if (cgio_get_dimensions(cg->cgio, node_id, ndim, dim_vals)) {
        cg_io_error("cgio_get_dimensions");
        return CG_ERROR;
    }

    /* allocate data, sized from dimensions the file supplies */
    if (cgi_dims_count(*ndim, dim_vals, &size)) return CG_ERROR;
    /* The type comes from the file. Reject types the library has no
       in-memory form for, rather than reading into an unset pointer. */
    if (size_of(data_type) == 0) {
        cgi_error("Error reading node data: unsupported data type '%s'",
                  data_type);
        return CG_ERROR;
    }
    if (cgi_check_node_data_size(node_id, data_type, size) ||
        cgi_alloc_node_data(data_type, size, data))
        return CG_ERROR;

    /* read data */
    if (cgio_read_all_data_type(cg->cgio, node_id, data_type, data[0])) {
        cg_io_error("cgio_read_all_data_type");
        CGNS_FREE(data[0]);
        data[0] = NULL;
        return CG_ERROR;
    }
    return CG_OK;
}


int cgi_read_node(double node_id, char_33 name, char_33 data_type,
                  int *ndim, cgsize_t *dim_vals, void **data, int data_flag)
{
    cgsize_t size=1;

    if (data_flag && data) data[0] = NULL;

     /* name of node */
    if (cgio_get_name(cg->cgio, node_id, name)) {
        cg_io_error("cgio_get_name");
        return CG_ERROR;
    }

     /* read node data type */
    if (cgio_get_data_type(cg->cgio, node_id, data_type)) {
        cg_io_error("cgio_get_data_type");
        return CG_ERROR;
    }

    if (strcmp(data_type,"MT")==0) {
        *ndim = 0;
        return CG_OK;
    }

    if (cgio_get_dimensions(cg->cgio, node_id, ndim, dim_vals)) {
        cg_io_error("cgio_get_dimensions");
        return CG_ERROR;
    }

     /* Skipping data */
    if (!data_flag) return CG_OK;

     /* allocate data, sized from dimensions the file supplies */
    if (cgi_dims_count(*ndim, dim_vals, &size)) {
        cgi_error("Error reading node %s", name);
        return CG_ERROR;
    }
    /* The type comes from the file. Reject types the library has no
       in-memory form for, rather than reading into an unset pointer. */
    if (size_of(data_type) == 0) {
        cgi_error("Error reading node %s: unsupported data type '%s'",
                  name, data_type);
        return CG_ERROR;
    }
    if (cgi_check_node_data_size(node_id, data_type, size) ||
        cgi_alloc_node_data(data_type, size, data))
        return CG_ERROR;

     /* read data */
    if (cgio_read_all_data_type(cg->cgio, node_id, data_type, data[0])) {
        cg_io_error("cgio_read_all_data_type");
        CGNS_FREE(data[0]);
        data[0] = NULL;
        return CG_ERROR;
    }
    return CG_OK;
}

cgns_link *cgi_read_link (double node_id)
{
    int len;
    cgns_link *link;

    if (cgio_is_link(cg->cgio, node_id, &len)) {
        cg_io_error ("cgio_is_link");
        return CG_OK;
    }
    if (len > 0) {
        int file_len, name_len;
        if (cgio_link_size (cg->cgio, node_id, &file_len, &name_len)) {
            cg_io_error ("cgio_link_size");
            return CG_OK;
        }
        len = name_len + file_len + 2;
        link = (cgns_link *) cgi_malloc (1, len + sizeof(cgns_link));
        if (link == NULL) return CG_OK;
        link->filename = (char *)(link + 1);
        link->name_in_file = link->filename + file_len + 1;
        if (cgio_get_link(cg->cgio, node_id, link->filename,
                link->name_in_file)) {
            free (link);
            cg_io_error ("cgio_get_link");
            return CG_OK;
        }
        link->filename[file_len] = 0;
        link->name_in_file[name_len] = 0;
        return link;
    }
    return CG_OK;
}

int cgi_read_particle(cgns_pzone *pzone)
{
   int n, ndim;
   int in_link = pzone->link ? 1 : pzone->in_link;
   char_33 data_type;
   void *vdata;
   double *id;
   cgsize_t dim_vals[12];

    /* ParticleZone_t, assume pzone->name is already read */
   if (cgi_read_node_data(pzone->id, data_type, &ndim, dim_vals, &vdata)) {
       cgi_error("Error reading node ParticleZone_t");
       return CG_ERROR;
   }

    /* verify data read */
   if (ndim!=1) {
       cgi_error("Wrong number of dimension for a ParticleZone_t node");
       return CG_ERROR;
   }
   
   /* Reset Idim so that cgi_* routines work properly with particles */ 
   Idim = 1;

   if (0 == strcmp(data_type, "I8")) {
       cglong_t *particle_dim = (cglong_t *)vdata;
#if CG_SIZEOF_SIZE == 32
       if (particle_dim[0] > CG_MAX_INT32) {
          cgi_error("array size exceeds that for a 32-bit integer");
          return 1;
       }
#endif
       pzone->nparticles = (cgsize_t)particle_dim[0];
   }
   else if (0 == strcmp(data_type, "I4")) {
       int *particle_dim = (int *)vdata;
       pzone->nparticles = (cgsize_t)particle_dim[0];
   }
   else {
       cgi_error("Unsupported data type for ParticleZone_t node %s= %s",
              pzone->name, data_type);
       return CG_ERROR;
   }
   CGNS_FREE(vdata);

   CurrentParticleSize = pzone->nparticles;

   /* ParticleCoordinates_t - particle zone coords */
   if (cgi_read_particle_pcoor(in_link, pzone->id, &pzone->npcoor, &pzone->pcoor))
       return CG_ERROR;

   /* FamilyName_t */ /* -- FAMILY TREE -- */
   if (cgi_read_family_name(in_link, pzone->id, pzone->name, pzone->family_name))
       return CG_ERROR;

   /* CPEX 0034 */ /* -- FAMILY TREE -- */
   if (cgi_get_nodes(pzone->id, "AdditionalFamilyName_t", &pzone->nfamname, &id))
       return CG_ERROR;
   if (pzone->nfamname > 0) {
       char *fam;
       pzone->famname = CGNS_NEW(cgns_famname, pzone->nfamname);
       if (pzone->famname == NULL) {
           pzone->nfamname = 0;
           CGNS_FREE(id);
           return CG_ERROR;
       }
       for (n = 0; n < pzone->nfamname; n++) {
           pzone->famname[n].id = id[n];
           if (cgi_read_string(id[n], pzone->famname[n].name, &fam)) return CG_ERROR;
           snprintf(pzone->famname[n].family, CG_FULL_PATH_BUFFER_SIZE, "%s", fam);
           CGNS_FREE(fam);
       }
       CGNS_FREE(id);
   }

    /* ParticleSolution_t */
   if (cgi_read_particle_sol(in_link, pzone->id, &pzone->nsols, &pzone->sol))
       return CG_ERROR;

    /* Descriptor_t, DataClass_t, DimensionalUnits_t */
   if (cgi_read_DDD(in_link, pzone->id, &pzone->ndescr, &pzone->descr,
       &pzone->data_class, &pzone->units)) return CG_ERROR;

    /* ParticleEquationSet_t */
   if (cgi_read_particle_equations(in_link, pzone->id, &pzone->equations)) return CG_ERROR;

    /* IntegralData_t */
   if (cgi_read_integral(in_link, pzone->id, &pzone->nintegrals,
       &pzone->integral)) return CG_ERROR;

    /* ReferenceState_t */
    if (cgi_read_state(in_link, pzone->id, &pzone->state)) return CG_ERROR;

    /* ParticleIterativeData_t can only exist if BaseIterativeData_t exist because
       it depends on it */
   if (NumberOfSteps) {
       if (cgi_read_piter(in_link, pzone->id, &pzone->piter)) return CG_ERROR;
   } else pzone->piter = 0;

    /* UserDefinedData_t */
   if (cgi_read_user_data(in_link, pzone->id, &pzone->nuser_data,
       &pzone->user_data)) return CG_ERROR;

   return CG_OK;
}

int cgi_read_particle_sol(int in_link, double parent_id, int *nsols, cgns_psol **sol)
{
    double *id, *idf;
    int s, z, linked;
    cgsize_t DataCount = 0;

    if (cgi_get_nodes(parent_id, "ParticleSolution_t", nsols, &id))
        return CG_ERROR;
    if (*nsols<=0) {
        sol[0] = 0;
        return CG_OK;
    }

    sol[0] = CGNS_NEW(cgns_psol, (*nsols));
    if (sol[0] == NULL) {
        (*nsols) = 0;
        CGNS_FREE(id);
        return CG_ERROR;
    }
    for (s=0; s<(*nsols); s++) {
        sol[0][s].id = id[s];
        sol[0][s].link = cgi_read_link(id[s]);
        sol[0][s].in_link = in_link;
        linked = sol[0][s].link ? 1 : in_link;

     /* ParticleSolution_t Name */
        if (cgio_get_name(cg->cgio, sol[0][s].id, sol[0][s].name)) {
            cg_io_error("cgio_get_name");
            return CG_ERROR;
        }

     /* check for PointList/PointRange */
        if (cgi_read_one_ptset(linked, sol[0][s].id,
                &sol[0][s].ptset)) return CG_ERROR;
        if (sol[0][s].ptset != NULL) {
            if (sol[0][s].ptset->type == CGNS_ENUMV(ElementList) ||
                sol[0][s].ptset->type == CGNS_ENUMV(ElementRange)) {
                cgi_error("ElementList/Range not supported under ParticleSolution");
                return CG_ERROR;
            }
            DataCount = sol[0][s].ptset->size_of_patch;
        }

     /* DataArray_t */
        if (cgi_get_nodes(sol[0][s].id, "DataArray_t", &sol[0][s].nfields,
            &idf)) return CG_ERROR;
        if (sol[0][s].nfields > 0) {
            sol[0][s].field = CGNS_NEW(cgns_array, sol[0][s].nfields);
            if (sol[0][s].field == NULL) {
                sol[0][s].nfields = 0;
                CGNS_FREE(idf);
                return CG_ERROR;
            }
            for (z=0; z<sol[0][s].nfields; z++) {
                sol[0][s].field[z].id = idf[z];
                sol[0][s].field[z].link = cgi_read_link(idf[z]);
                sol[0][s].field[z].in_link = linked;

                if (cgi_read_array(&sol[0][s].field[z],"ParticleSolution_t",
                    sol[0][s].id)) return CG_ERROR;

                /* check data */
                if (sol[0][s].ptset == NULL) {
                   if (sol[0][s].field[z].data_dim != 1) {
                      cgi_error("Wrong number of dimension in DataArray %s",
                                sol[0][s].field[z].name);
                      return CG_ERROR;
                   }
                   if (sol[0][s].field[z].dim_vals[0] != CurrentParticleSize) {
                      cgi_error("Invalid field array dimension");
                      return CG_ERROR;
                   }

                } else {
                    if (sol[0][s].field[z].data_dim != 1 ||
                        sol[0][s].field[z].dim_vals[0] != DataCount) {
                        cgi_error("Invalid field array dimension for ptset solution");
                        return CG_ERROR;
                    }
                }
                if (strcmp(sol[0][s].field[z].data_type,"I4") &&
                    strcmp(sol[0][s].field[z].data_type,"I8") &&
                    strcmp(sol[0][s].field[z].data_type,"R4") &&
                    strcmp(sol[0][s].field[z].data_type,"R8") &&
                    strcmp(sol[0][s].field[z].data_type,"X4") &&
                    strcmp(sol[0][s].field[z].data_type,"X8")) {
                    cgi_error("Datatype %s not supported for particle solutions",sol[0][s].field[z].data_type);
                    return CG_ERROR;
                }
            }
            CGNS_FREE(idf);
        }

     /* Descriptor_t, DataClass_t, DimensionalUnits_t */
        if (cgi_read_DDD(linked, sol[0][s].id, &sol[0][s].ndescr,
            &sol[0][s].descr, &sol[0][s].data_class, &sol[0][s].units))
            return CG_ERROR;

     /* UserDefinedData_t */
        if (cgi_read_user_data(linked, sol[0][s].id, &sol[0][s].nuser_data,
            &sol[0][s].user_data)) return CG_ERROR;
    }

    CGNS_FREE(id);

    return CG_OK;
}

int cgi_read_particle_pcoor(int in_link, double parent_id, int *npcoor, cgns_pcoor **pcoor)
{
    double *idg, *id;
    int g, p, linked;

    if (cgi_get_nodes(parent_id, "ParticleCoordinates_t", npcoor, &idg)) return CG_ERROR;
    if ((*npcoor)<=0) return CG_OK;

    pcoor[0] = CGNS_NEW(cgns_pcoor, (*npcoor));
    if (pcoor[0] == NULL) {
        (*npcoor) = 0;
        CGNS_FREE(idg);
        return CG_ERROR;
    }

    for (g=0; g<(*npcoor); g++) {
        pcoor[0][g].id = idg[g];
        pcoor[0][g].link = cgi_read_link(idg[g]);
        pcoor[0][g].in_link = in_link;
        linked = pcoor[0][g].link ? 1 : in_link;

         /* Name */
        if (cgio_get_name(cg->cgio, pcoor[0][g].id, pcoor[0][g].name)) {
            cg_io_error("cgio_get_name");
            return CG_ERROR;
        }

        /* DataArray_t */
        if (cgi_get_nodes(pcoor[0][g].id, "DataArray_t", &pcoor[0][g].ncoords,
            &id)) return CG_ERROR;
        if (pcoor[0][g].ncoords > 0) {
            pcoor[0][g].coord = CGNS_NEW(cgns_array, pcoor[0][g].ncoords);
            if (pcoor[0][g].coord == NULL) {
                pcoor[0][g].ncoords = 0;
                CGNS_FREE(id);
                return CG_ERROR;
            }
            for (p=0; p<pcoor[0][g].ncoords; p++) {
                pcoor[0][g].coord[p].id = id[p];
                pcoor[0][g].coord[p].link = cgi_read_link(id[p]);
                pcoor[0][g].coord[p].in_link = linked;
                if (cgi_read_array(&pcoor[0][g].coord[p],"ParticleCoordinates_t",
                    pcoor[0][g].id)) return CG_ERROR;

                /* check data */
                if (pcoor[0][g].coord[p].data_dim != 1) {
                   cgi_error("Wrong number of dimension in DataArray %s",pcoor[0][g].coord[p].name);
                   return CG_ERROR;
                }
                if (pcoor[0][g].coord[p].dim_vals[0] != CurrentParticleSize) {
                   cgi_error("Invalid coordinates array dimension");
                   return CG_ERROR;
                }

                if (strcmp(pcoor[0][g].coord[p].data_type,"R4") &&
                    strcmp(pcoor[0][g].coord[p].data_type,"R8")) {
                    cgi_error("Datatype %s not supported for particle zone coordinates",pcoor[0][g].coord[p].data_type);
                    return CG_ERROR;
                }
            }
            CGNS_FREE(id);
        }

         /* Descriptor_t, DataClass_t, DimensionalUnits_t */
        if (cgi_read_DDD(linked, pcoor[0][g].id, &pcoor[0][g].ndescr,
            &pcoor[0][g].descr, &pcoor[0][g].data_class, &pcoor[0][g].units))
            return CG_ERROR;

         /* UserDefinedData_t */
        if (cgi_read_user_data(linked, pcoor[0][g].id, &pcoor[0][g].nuser_data,
            &pcoor[0][g].user_data)) return CG_ERROR;

    }
    CGNS_FREE(idg);

    return CG_OK;
}

int cgi_read_piter(int in_link, double parent_id, cgns_ziter **piter)
{
    double *id = NULL;
    cgns_array *array = NULL;
    char_33 datatype;
    int ndim, nnod;
    void *data = NULL;
    int i, linked;
    cgsize_t dim_vals[12];

    /* get number of ParticleIterativeData_t node */
    if (cgi_get_nodes(parent_id, "ParticleIterativeData_t", &nnod, &id)) return CG_ERROR;
    if (nnod<=0) {
       piter[0]=0;
       return CG_OK;
    } else if (nnod>1) {
       cgi_error("Error: Multiple ParticleIterativeData_t found...");
       goto cleanup;
    }

    piter[0] = CGNS_NEW(cgns_ziter, 1);
    if (piter[0] == NULL) goto cleanup;
    piter[0]->id = id[0];
    piter[0]->link = cgi_read_link(id[0]);
    piter[0]->in_link = in_link;
    linked = piter[0]->link ? 1 : in_link;

     /* Name */
    if (cgi_read_node(piter[0]->id, piter[0]->name, datatype, &ndim,
        dim_vals, &data, READ_DATA)) {
        cgi_error("Error reading ParticleIterativeData_t");
        goto cleanup;
    }
    if (strcmp(datatype,"MT")) {
        cgi_error("Error in ParticleIterativeData_t node");
        goto cleanup;
    }

     /* Descriptor_t, DataClass_t, DimensionalUnits_t */
    if (cgi_read_DDD(linked, piter[0]->id, &piter[0]->ndescr, &piter[0]->descr,
        &piter[0]->data_class, &piter[0]->units)) goto cleanup;

     /* UserDefinedData_t */
    if (cgi_read_user_data(linked, piter[0]->id, &piter[0]->nuser_data,
        &piter[0]->user_data)) goto cleanup;

    /* DataArray_t */
    CGNS_FREE(id);
    id = NULL;
    if (cgi_get_nodes(piter[0]->id, "DataArray_t", &piter[0]->narrays, &id))
       goto cleanup;
    if (piter[0]->narrays==0) return CG_OK; /* If no arrays we're done. */
    piter[0]->array = CGNS_NEW(cgns_array, piter[0]->narrays);
    if (piter[0]->array == NULL) {
        piter[0]->narrays = 0;
        goto cleanup;
    }

    for (i=0; i<(piter[0]->narrays); i++) {
       piter[0]->array[i].id = id[i];
       piter[0]->array[i].link = cgi_read_link(id[i]);
       piter[0]->array[i].in_link = linked;
       if (cgi_read_array(&piter[0]->array[i], "ParticleIterativeData_t",
                          piter[0]->id)) goto cleanup;
       array = &piter[0]->array[i];

       /* check data */
       if (strcmp("ParticleSolutionPointers",array->name)==0){
          if (array->data_dim!=2 || array->dim_vals[0]!=32 ||
              array->dim_vals[1]!=NumberOfSteps) {
             cgi_error("Error: Array '%s/%s' incorrectly sized", piter[0]->name, array->name);
             goto cleanup;
          }
          if (strcmp(array->data_type,"C1")) {
             cgi_error("Incorrect data type for %s under %s", array->name, piter[0]->name);
             goto cleanup;
          }
       }
    }       /* loop through arrays */
    CGNS_FREE(id);
    return CG_OK;

 cleanup:
    CGNS_FREE(id);
    return CG_ERROR;

}

int cgi_read_particle_model(int in_link, double parent_id, char *label,
                            cgns_pmodel **model)
{
    int n, nnod, linked;
    double *id;
    char *string_data;

    if (cgi_get_nodes(parent_id, label, &nnod, &id)) return CG_ERROR;

    if (nnod<=0) {
        model[0]=0;
        return CG_OK;
    }
    model[0] = CGNS_NEW(cgns_pmodel,1);
    if (model[0] == NULL) {
        CGNS_FREE(id);
        return CG_ERROR;
    }
    model[0]->id = id[0];
    model[0]->link = cgi_read_link(id[0]);
    model[0]->in_link = in_link;
    linked = model[0]->link ? 1 : in_link;
    CGNS_FREE(id);

     /* Particle Model Type */
    if (cgi_read_string(model[0]->id, model[0]->name, &string_data)) return CG_ERROR;
    if (cgi_ParticleModelType(string_data, &model[0]->type)) return CG_ERROR;
    CGNS_FREE(string_data);

     /* Descriptor_t, DataClass_t, DimensionalUnits_t */
    if (cgi_read_DDD(linked, model[0]->id, &model[0]->ndescr,
        &model[0]->descr, &model[0]->data_class, &model[0]->units)) return CG_ERROR;

     /* DataArray_t */
    if (cgi_get_nodes(model[0]->id, "DataArray_t", &model[0]->narrays, &id))
        return CG_ERROR;

    if (model[0]->narrays>0) {
        model[0]->array = CGNS_NEW(cgns_array, model[0]->narrays);
        if (model[0]->array == NULL) {
            model[0]->narrays = 0;
            CGNS_FREE(id);
            return CG_ERROR;
        }
        for (n=0; n<model[0]->narrays; n++) {
            model[0]->array[n].id = id[n];
            model[0]->array[n].link = cgi_read_link(id[n]);
            model[0]->array[n].in_link = linked;
            if (cgi_read_array(&model[0]->array[n],"ParticleModel_t",
                model[0]->id)) return CG_ERROR;

             /* verify data */
            if (model[0]->array[n].data_dim!=1 ||
                model[0]->array[n].dim_vals[0]!=1) {
                cgi_error("Wrong data dimension in %s definition",model[0]->name);
                return CG_ERROR;
            }
        }
        CGNS_FREE(id);
    }

     /* UserDefinedData_t */
    if (cgi_read_user_data(linked, model[0]->id, &model[0]->nuser_data,
        &model[0]->user_data)) return CG_ERROR;

    return CG_OK;
}

int cgi_read_particle_equations_node(int linked, cgns_pequations** equations)
{
   double* id;
   int n, nnod, ndim;
   char* string_data;
   char_33 name, data_type;
   cgsize_t dim_vals[12];
   void* vdata;

    /* ParticleGoverningEquations_t */
    equations[0]->governing = 0;
    if (cgi_get_nodes(equations[0]->id, "ParticleGoverningEquations_t", &nnod, &id))
        return CG_ERROR;
    if (nnod > 0) {
        equations[0]->governing = CGNS_NEW(cgns_pgoverning, 1);
        if (equations[0]->governing == NULL) {
            CGNS_FREE(id);
            return CG_ERROR;
        }
        equations[0]->governing->id = id[0];
        equations[0]->governing->link = cgi_read_link(id[0]);
        equations[0]->governing->in_link = linked;
        if (cgi_read_string(id[0], equations[0]->governing->name, &string_data) ||
            cgi_ParticleGoverningEquationsType(string_data, &equations[0]->governing->type))
            return CG_ERROR;
        CGNS_FREE(string_data);
        CGNS_FREE(id);

        /* Descriptor_t */
        if (cgi_get_nodes(equations[0]->governing->id, "Descriptor_t",
            &equations[0]->governing->ndescr, &id)) return CG_ERROR;
        if (equations[0]->governing->ndescr > 0) {
            equations[0]->governing->descr = CGNS_NEW(cgns_descr, equations[0]->governing->ndescr);
            if (equations[0]->governing->descr == NULL) {
                equations[0]->governing->ndescr = 0;
                CGNS_FREE(id);
                return CG_ERROR;
            }
            for (n = 0; n < equations[0]->governing->ndescr; n++) {
                equations[0]->governing->descr[n].id = id[n];
                equations[0]->governing->descr[n].link = cgi_read_link(id[n]);
                equations[0]->governing->descr[n].in_link = linked;
                if (cgi_read_string(id[n], equations[0]->governing->descr[n].name,
                    &equations[0]->governing->descr[n].text)) return CG_ERROR;
            }
            CGNS_FREE(id);
        }

        /* UserDefinedData_t */
        if (cgi_read_user_data(linked, equations[0]->governing->id,
            &equations[0]->governing->nuser_data,
            &equations[0]->governing->user_data)) return CG_ERROR;
    }

    /* ParticleCollisionModel_t */
    if (cgi_read_particle_model(linked, equations[0]->id, "ParticleCollisionModel_t",
        &equations[0]->collision)) return CG_ERROR;

    /* ParticleBreakupModel_t */
    if (cgi_read_particle_model(linked, equations[0]->id, "ParticleBreakupModel_t",
        &equations[0]->breakup)) return CG_ERROR;

    /* ParticleForceModel_t */
    if (cgi_read_particle_model(linked, equations[0]->id, "ParticleForceModel_t",
        &equations[0]->force)) return CG_ERROR;

    /* ParticleWallInteractionModel_t */
    if (cgi_read_particle_model(linked, equations[0]->id, "ParticleWallInteractionModel_t",
        &equations[0]->wallinteract)) return CG_ERROR;

    /* ParticlePhaseChangeModel_t */
    if (cgi_read_particle_model(linked, equations[0]->id, "ParticlePhaseChangeModel_t",
        &equations[0]->phasechange)) return CG_ERROR;

    /* EquationDimension */
    equations[0]->equation_dim = 0;
    if (cgi_get_nodes(equations[0]->id, "\"int\"", &nnod, &id)) return CG_ERROR;
    if (nnod > 0) {
        if (cgi_read_node(id[0], name, data_type, &ndim, dim_vals,
            &vdata, READ_DATA)) {
            cgi_error("Error reading base");
            return CG_ERROR;
        }
        /* verify data */
        if (strcmp(name, "EquationDimension") || strcmp(data_type, "I4") ||
            ndim != 1 || dim_vals[0] != 1) {
            cgi_error("Error reading equation dimension for Particle Equation Set");
            return CG_ERROR;
        }
        equations[0]->equation_dim = *((int*)vdata);
        CGNS_FREE(vdata);
        CGNS_FREE(id);
    }

    /* Descriptor_t, DataClass_t, DimensionalUnits_t */
    if (cgi_read_DDD(linked, equations[0]->id, &equations[0]->ndescr,
        &equations[0]->descr, &equations[0]->data_class, &equations[0]->units))
        return CG_ERROR;

    /* UserDefinedData_t */
    if (cgi_read_user_data(linked, equations[0]->id, &equations[0]->nuser_data,
        &equations[0]->user_data)) return CG_ERROR;

    return CG_OK;
}

int cgi_read_particle_equations_from_list(int in_link, _childnode_t* nodelist, int nnodes,
                                          cgns_pequations** equations)
{
    int nnod, start, linked;

    nnod = nnodes;
    start = 0;
    if (nnod <= 0) {
        equations[0] = 0;
        return CG_OK;
    }
    equations[0] = CGNS_NEW(cgns_pequations, 1);
    if (equations[0] == NULL) return CG_ERROR;
    equations[0]->id = nodelist[start].id;
    equations[0]->link = cgi_read_link(nodelist[start].id);
    equations[0]->in_link = in_link;
    linked = equations[0]->link ? 1 : in_link;
    strcpy(equations[0]->name, "ParticleEquationSet");

    if (cgi_read_particle_equations_node(linked, equations)) return CG_ERROR;
    return  CG_OK;
}

int cgi_read_particle_equations(int in_link, double parent_id,
                                cgns_pequations **equations)
{
    double *id;
    int nnod, linked;

    if (cgi_get_nodes(parent_id, "ParticleEquationSet_t", &nnod, &id)) return CG_ERROR;
    if (nnod<=0) {
        equations[0]=0;
        return CG_OK;
    }
    equations[0] = CGNS_NEW(cgns_pequations, 1);
    if (equations[0] == NULL) {
        CGNS_FREE(id);
        return CG_ERROR;
    }
    equations[0]->id = id[0];

    equations[0]->link = cgi_read_link(id[0]);
    equations[0]->in_link = in_link;
    linked = equations[0]->link ? 1 : in_link;
    CGNS_FREE(id);
    strcpy(equations[0]->name, "ParticleEquationSet");

    if (cgi_read_particle_equations_node(linked, equations)) return CG_ERROR;

    return CG_OK;
}

int cgi_datasize(int ndim, cgsize_t *dims,
                 CGNS_ENUMV(GridLocation_t) location,
                 int *rind_planes, cgsize_t *DataSize)
{
    int j;

    if (location==CGNS_ENUMV( Vertex )) {
        for (j=0; j<ndim; j++)
            DataSize[j] = dims[j] + rind_planes[2*j] + rind_planes[2*j+1];

    } else if (location==CGNS_ENUMV(CellCenter) ||
              (location==CGNS_ENUMV(FaceCenter) && Cdim==2) ||
              (location==CGNS_ENUMV(EdgeCenter) && Cdim==1)) {
        for (j=0; j<ndim; j++)
            DataSize[j] = dims[j+ndim] + rind_planes[2*j] + rind_planes[2*j+1];

    } else if (location == CGNS_ENUMV( IFaceCenter ) ||
               location == CGNS_ENUMV( JFaceCenter ) ||
               location == CGNS_ENUMV( KFaceCenter )) {
        for (j=0; j<ndim; j++) {
            DataSize[j] = dims[j] + rind_planes[2*j] + rind_planes[2*j+1];
            if ((location == CGNS_ENUMV( IFaceCenter ) && j!=0) ||
                (location == CGNS_ENUMV( JFaceCenter ) && j!=1) ||
                (location == CGNS_ENUMV( KFaceCenter ) && j!=2)) DataSize[j]--;
        }
    } else if (location==CGNS_ENUMV(InterpolationPoints)) {
        cgi_error("Internal error --> should never call cgi_datasize with InterpolationPoints solution");
        return CG_ERROR;
    }
    else {
        cgi_error("Location not yet supported");
        return CG_ERROR;
    }
    return CG_OK;
}

/**
 * \brief Resolve a zone's FamilyName_t to the Family_t node it names.
 *
 * Handles the CPEX-0033 family-tree form, in which the recorded name may be a
 * '/'-separated path into nested Family_t nodes.
 *
 * \param[in] base         Base owning the family list
 * \param[in] family_name  Name recorded by the zone's FamilyName_t
 * \return Pointer to the family, or NULL when the name is empty or unmatched
 */
const cgns_family *cgi_ho_find_family(const cgns_base *base,
                                      const char *family_name)
{
    const cgns_family *list;
    int nlist, n;
    const char *sep;
    size_t len;

    if (base == NULL || family_name == NULL || family_name[0] == '\0')
        return NULL;

    list = base->family;
    nlist = base->nfamilies;

    for (;;) {
        sep = strchr(family_name, '/');
        len = sep ? (size_t)(sep - family_name) : strlen(family_name);
        if (len == 0) return NULL;

        for (n = 0; n < nlist; n++) {
            if (strlen(list[n].name) == len &&
                strncmp(list[n].name, family_name, len) == 0) break;
        }
        if (n == nlist) return NULL;

        if (sep == NULL) return &list[n];

        /* Descend into the matched node's own child list */
        family_name = sep + 1;
        nlist = list[n].nfamilies;
        list = list[n].family;
        if (list == NULL || nlist <= 0) return NULL;
    }
}

/**
 * \brief Per-element degree-of-freedom count for a high-order solution.
 *
 * CPEX-0045 defines the high-order FlowSolution_t field length as
 * sum_e N_DOFs(e), where N_DOFs(e) comes from the SolutionInterpolation_t
 * matching element e.  The count therefore depends on the *interpolation
 * type* and cannot be derived from the element type and degree alone:
 *
 *   - ParametricLagrange: the NumberOfPoints actually stored in
 *     LagrangeControlPoints.  Using the complete-space cardinality instead
 *     would be wrong for serendipity bases, which deliberately omit nodes.
 *   - ParametricMonomialsPascal / CartesianMonomialsPascal: the Pascal-space
 *     cardinality C(p+d,d), which is smaller than the nodal count (a QUAD at
 *     p=2 has 6 modal coefficients, not 9).
 *   - IsoParametric: the mesh basis, i.e. the referenced ElementInterpolation_t
 *     control-point count, or the element tag's own node count when that node
 *     is itself IsoParametric.
 *
 * The final DOF count reflects a (TemporalDegree+1) factor in every case,
 * though it is applied here only for the IsoParametric path -- the
 * ParametricLagrange stored count already has it baked in (see the inline
 * comment where it is returned, below), and the monomial branches delegate
 * it to cg_solution_monomial_size().
 *
 * \param[in]  family        Family resolved from the zone's FamilyName_t
 * \param[in]  el_type       Element type of the element being counted
 * \param[in]  spatialDegree Spatial interpolation degree
 * \param[in]  temporalDegree Temporal interpolation degree
 * \param[out] ndofs         Degrees of freedom for one element of el_type
 * \return CG_OK; CG_NODE_NOT_FOUND when no matching SolutionInterpolation_t
 *         exists or the match has an InterpolationType outside the standard
 *         (the caller must not guess a cardinality); CG_ERROR on a malformed
 *         element type.
 */
static int cgi_ho_ndofs(const cgns_family *family,
                        CGNS_ENUMT(ElementType_t) el_type,
                        int spatialDegree, int temporalDegree, int *ndofs)
{
    CGNS_ENUMT(ElementType_t) basic;
    const cgns_solutionInterpolation *si = NULL;
    int n, npe;

    *ndofs = 0;
    if (family == NULL) return CG_NODE_NOT_FOUND;
    if (cg_element_basic_element_type(el_type, &basic)) return CG_ERROR;

    /* Stored tags are basic: the writer and the reader both normalise. */
    for (n = 0; n < family->nsolutioninterpolation; n++) {
        const cgns_solutionInterpolation *c = &family->solutioninterpolations[n];
        if (c->spatialDegree == spatialDegree &&
            c->temporalDegree == temporalDegree && c->type == basic) {
            si = c;
            break;
        }
    }
    if (si == NULL) return CG_NODE_NOT_FOUND;

    switch (si->interpolationName) {
    case CGNS_ENUMV(ParametricLagrange):
        if (si->lagrangePts != NULL && si->lagrangePts->data_dim == 2) {
            /* [Dim, NumberOfPoints]; NumberOfPoints already includes the
             * (q+1) space-time replication, so return it unscaled. */
            *ndofs = (int)si->lagrangePts->dim_vals[1];
            return CG_OK;
        }
        /* CPEX-0045: LagrangeControlPoints is required on every
         * ParametricLagrange node, and the count it carries is what
         * identifies the space (complete or one of the admitted incomplete
         * ones), so there is no default to fall back to.  cg_open rejects
         * the node without it; this is reached only in a writing session
         * between cg_solution_interpolation_write and the points write.
         * cgi_ho_report_unsizable names the cause. */
        return CG_NODE_NOT_FOUND;

    case CGNS_ENUMV(ParametricMonomialsPascal):
    case CGNS_ENUMV(CartesianMonomialsPascal):
        /* Route through the guarded implementation instead of reimplementing
         * C(p+d,d) inline: cg_solution_monomial_size() bounds spatialDegree/
         * temporalDegree to [0, CG_MAX_ORDER] and range-checks the product
         * before narrowing to int, where this branch previously computed
         * num*(spatialDegree+k) in a plain int with no bound at all. */
        {
            int total;
            if (cg_solution_monomial_size(basic, spatialDegree, temporalDegree,
                    &total)) return CG_ERROR;
            *ndofs = total;
            return CG_OK;
        }

    case CGNS_ENUMV(IsoParametric):
        {
            const cgns_elementInterpolation *ei = NULL;
            /* The element's own tag is the basis.  An incomplete tag with no
             * defined interpolation space (TRI_9, TETRA_16, ...) provides
             * none, so the element has no basis: the missing-basis path
             * (writers refuse, readers warn and stop validating lengths),
             * which cgi_ho_report_unsizable names. */
            if (cgi_iso_tag_undefined(el_type)) return CG_NODE_NOT_FOUND;
            for (n = 0; n < family->nelementinterpolation; n++) {
                if (family->elementinterpolations[n].type == el_type) {
                    ei = &family->elementinterpolations[n];
                    break;
                }
            }
            if (ei != NULL && ei->lagrangePts != NULL &&
                ei->lagrangePts->data_dim == 2) {
                /* The mesh node's extent is purely spatial -- unlike a
                 * SolutionInterpolation_t's, it carries no (q+1) replication
                 * (cg_element_interpolation_points_write stores cg_npe(type)).
                 * Fall through to the scaling below rather than returning it
                 * directly, or a temporal degree > 0 loses the (q+1) factor. */
                npe = (int)ei->lagrangePts->dim_vals[1];
            }
            /* Mesh node is itself IsoParametric: the standard layout of the
             * element's own tag applies. */
            else if (cg_npe(el_type, &npe)) return CG_ERROR;
        }
        break;

    default:
        /* UserDefined/Null: N_DOFs is defined only for the four named types.
         * Like an unresolved triplet, this leaves the length underivable --
         * readers disable validation, writers reject -- rather than making
         * the file unreadable.  cgi_ho_report_unsizable names the node. */
        return CG_NODE_NOT_FOUND;
    }

    /* npe and temporalDegree are each bounded, their product is not, and the
     * result sizes a field array.  cg_solution_monomial_size() guards the same
     * multiplication for the same reason -- and, like that guard, this must
     * be done in "long long" (guaranteed >= 64 bits), not cgsize_t: in a
     * 32-bit-cgsize_t build (--enable-legacy, or CGNS_ENABLE_64BIT=OFF)
     * CGSIZE_MAX == INT_MAX, so a cgsize_t-typed check can never fire and the
     * multiplication has already overflowed as signed 32-bit UB by the time
     * it would run. */
    {
        long long total = (long long)npe * (long long)(temporalDegree + 1);
        if (total > (long long)INT_MAX) {
            cgi_error("Degree-of-freedom count %lld for element type %s at "
                      "(spatial=%d, temporal=%d) exceeds INT_MAX",
                      total, cg_ElementTypeName(el_type),
                      spatialDegree, temporalDegree);
            return CG_ERROR;
        }
        *ndofs = (int)total;
    }
    return CG_OK;
}

/* Connectivity of a MIXED section, cached if the section already carries it and
 * read from file otherwise.  Two call sites loaded it with the same fifteen
 * lines; sharing them keeps the ownership rule (*needs_free) in one place. */
static int cgi_ho_mixed_connect(cgns_section *section, const cgsize_t **connect,
                                cgsize_t *conn_size, int *needs_free)
{
    cgsize_t *buf;

    *connect = NULL;
    *conn_size = 0;
    *needs_free = 0;

    if (!section->connect) {
        cgi_error("MIXED section '%s' has no connectivity data", section->name);
        return CG_ERROR;
    }
    *conn_size = section->connect->dim_vals[0];

    if (section->connect->data) {
        *connect = (const cgsize_t *)section->connect->data;
        return CG_OK;
    }

    if (cgi_check_node_data_size(section->connect->id, CG_SIZE_DATATYPE,
                                 *conn_size))
        return CG_ERROR;
    buf = CGNS_NEW(cgsize_t, *conn_size);
    if (!buf) return CG_ERROR;

    if (cgi_read_int_data(section->connect->id, section->connect->data_type,
                          *conn_size, buf) != CG_OK) {
        CGNS_FREE(buf);
        cgi_error("Failed to read connectivity for MIXED section '%s'", section->name);
        return CG_ERROR;
    }
    *connect = buf;
    *needs_free = 1;
    return CG_OK;
}

int cgi_ho_zone_ncells(const cgns_zone *zone, int cell_dim, cgsize_t *ncells)
{
    int i, edim;

    *ncells = 0;
    if (zone == NULL) return CG_ERROR;

    for (i = 0; i < zone->nsections; i++) {
        cgns_section *section = &((cgns_zone *)zone)->section[i];

        if (section->el_type != CGNS_ENUMV(MIXED)) {
            if (cg_element_dimension(section->el_type, &edim) == CG_OK &&
                edim < cell_dim)
                continue;
            *ncells += section->range[1] - section->range[0] + 1;
            continue;
        }

        /* The test is per element, not per section: a MIXED section may hold
         * boundary faces alongside cells, and only the cells belong to the
         * location domain a FlowSolution_t is defined over. */
        {
            const cgsize_t *connect;
            cgsize_t conn_size, pos = 0, e;
            cgsize_t nelems = section->range[1] - section->range[0] + 1;
            int needs_free = 0, base_npe;

            if (cgi_ho_mixed_connect(section, &connect, &conn_size, &needs_free))
                return CG_ERROR;

            for (e = 0; e < nelems; e++) {
                CGNS_ENUMT(ElementType_t) et;

                if (pos >= conn_size) {
                    if (needs_free) CGNS_FREE((void *)connect);
                    cgi_error("MIXED section '%s' connectivity truncated at "
                              "element %"PRIdCGSIZE, section->name, e);
                    return CG_ERROR;
                }
                et = (CGNS_ENUMT(ElementType_t))connect[pos++];

                if (cg_element_dimension(et, &edim) == CG_OK && edim >= cell_dim)
                    (*ncells)++;

                if (cg_npe(et, &base_npe) != CG_OK || base_npe <= 0) {
                    if (needs_free) CGNS_FREE((void *)connect);
                    cgi_error("Failed to get base npe for element type %s in "
                              "MIXED section '%s'", cg_ElementTypeName(et),
                              section->name);
                    return CG_ERROR;
                }
                pos += base_npe;
                if (pos > conn_size) {
                    if (needs_free) CGNS_FREE((void *)connect);
                    cgi_error("MIXED section '%s' connectivity overrun after "
                              "element %"PRIdCGSIZE, section->name, e);
                    return CG_ERROR;
                }
            }
            if (needs_free) CGNS_FREE((void *)connect);
        }
    }
    return CG_OK;
}

/**
 * \brief Compute high-order data size for a range within a MIXED element section
 *
 * For MIXED sections, iterate only through elements in the specified range.
 *
 * \param[in]  section      Pointer to MIXED element section
 * \param[in]  cell_dim     Base CellDimension; boundary faces inside a MIXED
 *                          section carry no DOFs
 * \param[in]  spatialDegree Spatial interpolation degree
 * \param[in]  rmin         First element in range (global indexing)
 * \param[in]  rmax         Last element in range (global indexing)
 * \param[out] DataSize     Computed data size for this range
 * \return CG_OK on success, CG_ERROR on failure
 */
static int cgi_ho_datasize_mixed_range(cgns_section *section, int cell_dim,
                                       const cgns_family *family,
                                       int spatialDegree, int temporalDegree,
                                       cgsize_t rmin, cgsize_t rmax, cgsize_t *DataSize)
{
    cgsize_t pos = 0, elem_idx;
    cgsize_t nelems_section = section->range[1] - section->range[0] + 1;
    cgsize_t first_elem_offset = rmin - section->range[0];  /* 0-based offset */
    cgsize_t last_elem_offset = rmax - section->range[0];   /* 0-based offset */
    const cgsize_t *connect;
    cgsize_t conn_size;
    int needs_free = 0;
    int npe, base_npe, edim;
    int ndofs_ret;
    CGNS_ENUMT(ElementType_t) elem_type;

    *DataSize = 0;

    if (cgi_ho_mixed_connect(section, &connect, &conn_size, &needs_free)) return CG_ERROR;

    /* Iterate through ALL elements, but only accumulate size for those in range */
    for (elem_idx = 0; elem_idx < nelems_section; elem_idx++) {
        if (pos >= conn_size) {
            if (needs_free) CGNS_FREE((void*)connect);
            cgi_error("MIXED section '%s' connectivity truncated at element %"PRIdCGSIZE,
                      section->name, elem_idx);
            return CG_ERROR;
        }
        elem_type = (CGNS_ENUMT(ElementType_t))connect[pos++];

        /* Check if this element is within the requested range.  Boundary faces
         * inside a MIXED section carry no DOFs (see cgi_ho_datasize_mixed). */
        if (elem_idx >= first_elem_offset && elem_idx <= last_elem_offset &&
            cg_element_dimension(elem_type, &edim) == CG_OK && edim >= cell_dim) {
            ndofs_ret = cgi_ho_ndofs(family, elem_type, spatialDegree,
                                     temporalDegree, &npe);
            if (ndofs_ret != CG_OK) {
                if (needs_free) CGNS_FREE((void*)connect);
                if (ndofs_ret == CG_NODE_NOT_FOUND) return CG_NODE_NOT_FOUND;
                cgi_error("Failed to resolve DOF count for element type %s (degree %d) in MIXED section '%s'",
                          cg_ElementTypeName(elem_type), spatialDegree, section->name);
                return CG_ERROR;
            }
            *DataSize += npe;
        }

        /* Skip past connectivity nodes */
        if (cg_npe(elem_type, &base_npe) != CG_OK || base_npe <= 0) {
            if (needs_free) CGNS_FREE((void*)connect);
            cgi_error("Failed to get base npe for element type %s in MIXED section '%s'",
                      cg_ElementTypeName(elem_type), section->name);
            return CG_ERROR;
        }
        pos += base_npe;
        if (pos > conn_size) {
            if (needs_free) CGNS_FREE((void*)connect);
            cgi_error("MIXED section '%s' connectivity overrun after element %"PRIdCGSIZE,
                      section->name, elem_idx);
            return CG_ERROR;
        }

        /* The last requested element has now been accumulated and stepped
         * over, so stop here rather than parsing one element past the range. */
        if (elem_idx >= last_elem_offset) break;
    }

    if (needs_free) CGNS_FREE((void*)connect);
    return CG_OK;
}

int cgi_ho_datasize(const int id_dim, const int cell_dim, const cgns_zone *zone,
                    const cgns_family *family,
                    int spatialDegree, int temporalDegree, cgsize_t *DataSize)
{
    int i,j;
    /* cgsize_t: section->range is cgsize_t, and ne*npe is a total DOF count
     * that can exceed INT_MAX on a large mesh (e.g. 1e8 HEXA_8 at 27 DOFs). */
    cgsize_t ne;
    int npe, edim, ret;

    if (!zone) return CG_ERROR;
    
    if (!zone->nsections)
    {
      cgi_error("Zone requires Element_t nodes for high-order DataSize calculation.");
      return CG_NODE_NOT_FOUND;
    }
    
    /* Check ZoneType */
    if ( zone->type != CGNS_ENUMV( Unstructured) ) 
    {
      cgi_error("Zone needs to be Unstructured !\n");
      return CG_ERROR;
    }
    
    for (i = 0 ; i < id_dim ; i++) DataSize[i] = 0;
    
    // Loop over Sections
    for (i = 0 ; i < zone->nsections ; i++)
    {
        cgns_section *section = &(zone->section[i]);
        // Get ElementType_t
        CGNS_ENUMT(ElementType_t) type = section->el_type;

        if (type == CGNS_ENUMV(MIXED)) {
            // MIXED section: must iterate through connectivity to get individual element types
            cgsize_t mixed_size = 0;
            /* The whole section is just the range [range[0], range[1]]; the
             * two used to be separate near-identical functions. */
            ret = cgi_ho_datasize_mixed_range(section, cell_dim, family, spatialDegree,
                                              temporalDegree, section->range[0],
                                              section->range[1], &mixed_size);
            if (ret != CG_OK) return ret;
            for (j = 0 ; j < id_dim ; j++) DataSize[j] += mixed_size;
        } else {
            /* A FlowSolution_t covers the zone's *cells*.  Sections holding
             * lower-dimensional elements (boundary faces or edges) are not
             * part of the location domain, so they contribute no DOFs
             * (CPEX-0045 v4 item 1: the element set is the elements whose
             * dimension equals CellDimension). */
            if (cg_element_dimension(type, &edim) == CG_OK && edim < cell_dim)
                continue;

            // Uniform section: simple calculation
            // Get element count
            ne = section->range[1] - section->range[0] + 1;
            /* Per-element DOF count from the family's SolutionInterpolation_t:
             * this depends on the interpolation type, not just on the element
             * type and degree (CPEX-0045's field-array length rule). */
            ret = cgi_ho_ndofs(family, type, spatialDegree, temporalDegree, &npe);
            if (ret == CG_NODE_NOT_FOUND) return CG_NODE_NOT_FOUND;
            if (ret != CG_OK) {
                cgi_error("Failed to resolve the DOF count for element type %s at degree %d",
                          cg_ElementTypeName(type), spatialDegree);
                return CG_ERROR;
            }

            for (j = 0 ; j < id_dim ; j++) DataSize[j] = DataSize[j] + ne*npe;
        }
    }
    /* The temporal replication is already folded into the per-element DOF
     * count returned by cgi_ho_ndofs(). */
    return CG_OK;
}


int cgi_ho_datasize_range(const int id_dim, const int cell_dim, const cgns_zone *zone,
                          const cgns_family *family, const int spatialDegree,
                          const int temporalDegree, const cgsize_t imin, const cgsize_t imax,
                          cgsize_t *DataSize)
{
    (void)id_dim;   /* the result is one value: the caller set data_dim = 1 */
    int i;
    /* see cgi_ho_datasize: ne*npe is a DOF total, not an element count */
    cgsize_t ne;
    int npe, edim, ret;

    if (!zone) return CG_ERROR;

    if (!zone->nsections)
    {
      cgi_error("Zone '%s' has no Element_t nodes; cannot size a high-order "
                "solution over an element range without them.", zone->name);
      return CG_NODE_NOT_FOUND;
    }

    /* Check ZoneType */
    if ( zone->type != CGNS_ENUMV( Unstructured) )
    {
      cgi_error("Zone needs to be Unstructured !\n");
      return CG_ERROR;
    }

    /* DataSize is a pointer to a single value, so id_dim is unused here -- and
     * that is a property of the caller, not of the zone type.  Both point-set
     * entry points in cgi_sol_size() set *data_dim = 1 before calling this, so
     * only DataSize[0] is ever meaningful, whatever index_dim the zone has.
     * Reading it as "Unstructured zones are 1D" invites the conclusion that a
     * Structured zone reaching here would leave DataSize[1..] uninitialised;
     * it would not, because the caller has already declared one dimension.
     * cgi_ho_datasize() is the one that genuinely fills id_dim entries, because
     * its caller does not flatten data_dim first. */
    *DataSize = 0;

    // Loop over Sections
    for (i = 0 ; i < zone->nsections ; i++)
    {
        cgns_section *section = &(zone->section[i]);
        // Get ElementType_t
        CGNS_ENUMT(ElementType_t) type = section->el_type;

        // Get element range belonging to this section
        cgsize_t rmin = MAX(section->range[0], imin);
        cgsize_t rmax = MIN(section->range[1], imax);
        if (rmin > rmax) continue;

        /* Boundary/edge sections hold no solution DOFs (see cgi_ho_datasize) */
        if (type != CGNS_ENUMV(MIXED) &&
            cg_element_dimension(type, &edim) == CG_OK && edim < cell_dim)
            continue;

        if (type == CGNS_ENUMV(MIXED)) {
            // MIXED section: iterate through connectivity for range
            cgsize_t mixed_size = 0;
            ret = cgi_ho_datasize_mixed_range(section, cell_dim, family, spatialDegree,
                                              temporalDegree, rmin, rmax, &mixed_size);
            if (ret != CG_OK) return ret;
            *DataSize += mixed_size;
        } else {
            // Uniform section: simple calculation
            // Get element count
            ne = rmax - rmin + 1;
            /* Per-element DOF count from the family's SolutionInterpolation_t */
            ret = cgi_ho_ndofs(family, type, spatialDegree, temporalDegree, &npe);
            if (ret == CG_NODE_NOT_FOUND) return CG_NODE_NOT_FOUND;
            if (ret != CG_OK) {
                cgi_error("Failed to resolve the DOF count for element type %s at degree %d",
                          cg_ElementTypeName(type), spatialDegree);
                return CG_ERROR;
            }

            *DataSize += ne * npe;
        }
    }
    /* Temporal replication already folded into the per-element DOF count. */
    return CG_OK;
}

/* First index of a sorted array whose value is >= key (npts when none is).
 * Lets a uniform section count its listed elements in O(log M) rather than
 * rescanning the whole list, which is the point of sorting it. */
static cgsize_t cgi_ho_lower_bound(const cgsize_t *a, cgsize_t n, cgsize_t key)
{
    cgsize_t lo = 0, hi = n;

    while (lo < hi) {
        cgsize_t mid = lo + (hi - lo) / 2;
        if (a[mid] < key) lo = mid + 1;
        else              hi = mid;
    }
    return lo;
}

/* Helper comparator for qsort - used to optimize MIXED section PointList queries */
static int compare_cgsize(const void *a, const void *b) {
    cgsize_t arg1 = *(const cgsize_t *)a;
    cgsize_t arg2 = *(const cgsize_t *)b;
    if (arg1 < arg2) return -1;
    if (arg1 > arg2) return 1;
    return 0;
}

int cgi_ho_datasize_list(const int id_dim, const int cell_dim, const cgns_zone *zone,
                         const cgns_family *family, const int spatialDegree,
                         const int temporalDegree, const cgsize_t *list, const cgsize_t npts,
                         cgsize_t *DataSize)
{
    (void)id_dim;   /* the result is one value: the caller set data_dim = 1 */
    int i, ret;
    cgsize_t *sorted_list = NULL;

    if (!zone) return CG_ERROR;

    if (!zone->nsections)
    {
      cgi_error("Zone requires Element_t nodes for cgi_ho_datasize_list.");
      return CG_NODE_NOT_FOUND;
    }

    /* Check ZoneType */
    if ( zone->type != CGNS_ENUMV( Unstructured) )
    {
      cgi_error("Zone needs to be Unstructured !\n");
      return CG_ERROR;
    }

    /* DataSize is a pointer to a single value, so id_dim is unused here -- and
     * that is a property of the caller, not of the zone type.  Both point-set
     * entry points in cgi_sol_size() set *data_dim = 1 before calling this, so
     * only DataSize[0] is ever meaningful, whatever index_dim the zone has.
     * Reading it as "Unstructured zones are 1D" invites the conclusion that a
     * Structured zone reaching here would leave DataSize[1..] uninitialised;
     * it would not, because the caller has already declared one dimension.
     * cgi_ho_datasize() is the one that genuinely fills id_dim entries, because
     * its caller does not flatten data_dim first. */
    *DataSize = 0;

    /* OPTIMIZATION:
     * 1. Copy and sort the requested list to allow sequential processing.
     * 2. This avoids O(M*N) scanning of mixed connectivity and repeated file I/O.
     * 3. Complexity: O(M log M + N) instead of O(M * N_avg_offset)
     */
    sorted_list = CGNS_NEW(cgsize_t, npts);
    if (!sorted_list) {
        cgi_error("Memory allocation failed for point list sorting");
        return CG_ERROR;
    }
    memcpy(sorted_list, list, npts * sizeof(cgsize_t));
    qsort(sorted_list, npts, sizeof(cgsize_t), compare_cgsize);

    /* Loop over Sections */
    for (i = 0; i < zone->nsections; i++)
    {
        cgns_section *section = &(zone->section[i]);
        CGNS_ENUMT(ElementType_t) type = section->el_type;
        cgsize_t sect_start = section->range[0];
        cgsize_t sect_end = section->range[1];

        if (type == CGNS_ENUMV(MIXED)) {
            const cgsize_t *connect;
            cgsize_t *connect_buf = NULL;
            cgsize_t pos = 0;
            cgsize_t current_elem_id;
            cgsize_t list_idx = 0;

            /* 1. LOAD CONNECTIVITY ONCE */
            cgsize_t conn_size_list;
            int owns_connect = 0;
            if (cgi_ho_mixed_connect(section, &connect, &conn_size_list,
                                     &owns_connect)) {
                CGNS_FREE(sorted_list);
                return CG_ERROR;
            }
            if (owns_connect) connect_buf = (cgsize_t *)connect;

            /* 2. ZIPPER TRAVERSAL: Walk connectivity and sorted list simultaneously */
            /* Fast forward list_idx to the first point >= sect_start */
            while(list_idx < npts && sorted_list[list_idx] < sect_start) list_idx++;

            for (current_elem_id = sect_start; current_elem_id <= sect_end; current_elem_id++) {

                /* If we've exhausted the list or passed the section range, stop processing this section */
                if (list_idx >= npts || sorted_list[list_idx] > sect_end) break;

                /* Bounds check before reading element type tag */
                if (pos >= conn_size_list) {
                    if (connect_buf) CGNS_FREE(connect_buf);
                    CGNS_FREE(sorted_list);
                    cgi_error("MIXED section '%s' connectivity truncated at element %"PRIdCGSIZE,
                              section->name, current_elem_id - sect_start);
                    return CG_ERROR;
                }
                /* Get element info from stream */
                CGNS_ENUMT(ElementType_t) elem_type = (CGNS_ENUMT(ElementType_t))connect[pos++];
                int base_npe, mix_edim;
                /* Boundary faces inside a MIXED section carry no DOFs
                 * (see cgi_ho_datasize_mixed). */
                int mix_is_cell = (cg_element_dimension(elem_type, &mix_edim) == CG_OK &&
                                   mix_edim >= cell_dim);

                /* Check if this element is in our requested list */
                /* Handle duplicates in sorted_list if PointList has them */
                while (list_idx < npts && sorted_list[list_idx] == current_elem_id) {
                    /* Element Match! Accumulate Size.  A listed face contributes
                     * nothing but must still consume its list entry, or the
                     * zipper below loses sync with the connectivity stream. */
                    if (mix_is_cell) {
                        int ho_npe;
                        ret = cgi_ho_ndofs(family, elem_type, spatialDegree,
                                           temporalDegree, &ho_npe);
                        if (ret != CG_OK) {
                            if (connect_buf) CGNS_FREE(connect_buf);
                            CGNS_FREE(sorted_list);
                            if (ret == CG_NODE_NOT_FOUND) return CG_NODE_NOT_FOUND;
                            cgi_error("Failed to resolve the DOF count for element type %s at degree %d",
                                      cg_ElementTypeName(elem_type), spatialDegree);
                            return CG_ERROR;
                        }
                        *DataSize += ho_npe;
                    }

                    list_idx++; /* Move to next request */
                }

                /* Advance connectivity pointer */
                if (cg_npe(elem_type, &base_npe) != CG_OK || base_npe <= 0) {
                    if (connect_buf) CGNS_FREE(connect_buf);
                    CGNS_FREE(sorted_list);
                    cgi_error("Failed to get base npe for element type %s",
                              cg_ElementTypeName(elem_type));
                    return CG_ERROR;
                }
                pos += base_npe;
                if (pos > conn_size_list) {
                    if (connect_buf) CGNS_FREE(connect_buf);
                    CGNS_FREE(sorted_list);
                    cgi_error("MIXED section '%s' connectivity overrun after element %"PRIdCGSIZE,
                              section->name, current_elem_id - sect_start);
                    return CG_ERROR;
                }
            }

            if (connect_buf) CGNS_FREE(connect_buf);
        }
        else {
            /* UNIFORM SECTION: O(log M) to bracket the listed elements */
            int ho_npe, edim;
            cgsize_t first, last;

            /* Boundary/edge sections hold no solution DOFs (see cgi_ho_datasize) */
            if (cg_element_dimension(type, &edim) == CG_OK && edim < cell_dim)
                continue;

            /* The list is sorted, so the entries falling in this section are
             * one contiguous run; bracket it instead of rescanning. */
            first = cgi_ho_lower_bound(sorted_list, npts, sect_start);
            last  = cgi_ho_lower_bound(sorted_list, npts, sect_end + 1);

            /* A section the block does not cover needs no basis: under
             * variable-degree p-adaptation the zone's other element types
             * typically have no SolutionInterpolation_t at this degree, and
             * resolving one would fail a conforming block.  The PointRange
             * sizer already skips sections outside its range. */
            if (last == first) continue;

            ret = cgi_ho_ndofs(family, type, spatialDegree, temporalDegree, &ho_npe);
            if (ret != CG_OK) {
                CGNS_FREE(sorted_list);
                if (ret == CG_NODE_NOT_FOUND) return CG_NODE_NOT_FOUND;
                cgi_error("Failed to resolve the DOF count for element type %s at degree %d",
                          cg_ElementTypeName(type), spatialDegree);
                return CG_ERROR;
            }
            *DataSize += (last - first) * (cgsize_t)ho_npe;
        }
    }

    CGNS_FREE(sorted_list);

    /* Temporal replication already folded into the per-element DOF count. */
    return CG_OK;
}

int cgi_check_dimensions(int ndim, cglong_t *dims)
{
    int n;
    cglong_t sum = 1;

    if (cgio_check_dimensions(ndim, dims)) {
        cg_io_error("cgio_check_dimensions");
        return CG_ERROR;
    }
    for (n = 0; n < ndim; n++) {
        sum *= dims[n];
    }
    if (sum > CG_MAX_INT32) {
        cgi_error("array size exceeds that for a 32-bit integer");
        return CG_ERROR;
    }
    return CG_OK;
}

int cgi_check_location(int dim, CGNS_ENUMT(ZoneType_t) type,
	CGNS_ENUMT(GridLocation_t) loc)
{
    if (loc == CGNS_ENUMV(InterpolationPoints)) {
        /* CPEX-0045: the field-array length is a sum over an element list, which
         * a Structured zone does not have, so the location is invalid there. */
        if (type == CGNS_ENUMV(Structured)) {
            cgi_error("GridLocation InterpolationPoints is not valid for a Structured zone");
            return CG_ERROR;
        }
        return CG_OK;
    }
    if (loc == CGNS_ENUMV(Vertex) || loc == CGNS_ENUMV(CellCenter))
        return CG_OK;
    if (loc == CGNS_ENUMV(EdgeCenter)) {
        if (dim >= 2) return CG_OK;
    } else if (loc == CGNS_ENUMV(FaceCenter)) {
        if (dim >= 3) return CG_OK;
    } else if (loc == CGNS_ENUMV(IFaceCenter) ||
               loc == CGNS_ENUMV(JFaceCenter) ||
               loc == CGNS_ENUMV(KFaceCenter)) {
        if (type != CGNS_ENUMV(Structured)) {
            cgi_error("GridLocation [IJK]FaceCenter only valid for Structured Grid");
            return CG_ERROR;
        }
        if (dim >= 3) return CG_OK;
    }
    cgi_error("GridLocation %s not valid for CellDimension %d",
        cg_GridLocationName(loc), dim);
    return CG_ERROR;
}

int cgi_read_int_data(double id, char_33 data_type, cgsize_t cnt, cgsize_t *data)
{
    cgsize_t n, dims[CGIO_MAX_DIMENSIONS];
    cglong_t nvals = 1;
    int ndim;

    /* The node is read whole into a buffer of cnt values, so it must
       not hold more than that. Callers compute cnt from the expected
       shape, which a malformed file need not match. */
    if (cgio_get_dimensions(cg->cgio, id, &ndim, dims)) {
        cg_io_error("cgio_get_dimensions");
        return CG_ERROR;
    }
    for (n = 0; n < ndim; n++) {
        if (dims[n] < 0 || (dims[n] > 0 && nvals > cnt / dims[n])) {
            cgi_error("node holds more data than expected (%" PRIdCGSIZE
                      " values)", cnt);
            return CG_ERROR;
        }
        nvals *= dims[n];
    }

#if CG_SIZEOF_SIZE == 64
    if (0 == strcmp(data_type, "I4")) {
        /* nvals <= cnt was checked above */
        int *pnts = CGNS_NEW(int, nvals);
        if (NULL == pnts) return CG_ERROR;
        if (cgio_read_all_data_type(cg->cgio, id, data_type,(void *)pnts)) {
            cg_io_error("cgio_read_all_data_type");
            CGNS_FREE(pnts);
            return CG_ERROR;
        }
        for (n = 0; n < nvals; n++)
            data[n] = (cgsize_t)pnts[n];
        CGNS_FREE(pnts);
    }
#else
    if (0 == strcmp(data_type, "I8")) {
        /* nvals <= cnt was checked above */
        cglong_t *pnts = CGNS_NEW(cglong_t, nvals);
        if (NULL == pnts) return CG_ERROR;
        if (cgio_read_all_data_type(cg->cgio, id, data_type, (void *)pnts)) {
            cg_io_error("cgio_read_all_data_type");
            CGNS_FREE(pnts);
            return CG_ERROR;
        }
        for (n = 0; n < nvals; n++)
            data[n] = (cgsize_t)pnts[n];
        CGNS_FREE(pnts);
    }
#endif
    else {
        if (cgio_read_all_data_type(cg->cgio, id, data_type, (void *)data)) {
            cg_io_error("cgio_read_all_data_type");
            return CG_ERROR;
        }
    }
    return CG_OK;
}

int cgi_read_offset_data_type(double id, char const *data_type, cgsize_t start, cgsize_t end, char const *m_type, void* data)
{
    cgsize_t cnt = end - start + 1;
    cgsize_t s_start[1], s_end[1], s_stride[1];
    cgsize_t m_start[1], m_end[1], m_stride[1], m_dim[1];
    int ier = CG_OK;
    s_start[0] = start;
    s_end[0] = end;
    s_stride[0] = 1;
    m_start[0] = 1;
    m_end[0] = cnt;
    m_stride[0] = 1;
    m_dim[0] = cnt;

    if (0 == strcmp(data_type, "I4") && 0 == strcmp(m_type, "I4")) {
        if (cgio_read_data_type(cg->cgio, id,
            s_start, s_end, s_stride, "I4", 1, m_dim,
            m_start, m_end, m_stride, data)) {
            cg_io_error("cgio_read_data");
            return CG_ERROR;
        }
    }
    else if (0 == strcmp(data_type, "I8") && 0 == strcmp(m_type, "I8")) {
        if (cgio_read_data_type(cg->cgio, id,
            s_start, s_end, s_stride, "I8", 1, m_dim,
            m_start, m_end, m_stride, data)) {
            cg_io_error("cgio_read_data");
            return CG_ERROR;
        }
    }
    else {
        if (cg->filetype == CGIO_FILE_ADF || cg->filetype == CGIO_FILE_ADF2) {
            void* conv_data = NULL;
            if (cnt < 1) {
                cgi_error("Invalid range %" PRIdCGSIZE " to %" PRIdCGSIZE,
                          start, end);
                return CG_ERROR;
            }
            conv_data = cgi_malloc((size_t)cnt, size_of(data_type));
            if (conv_data == NULL) return CG_ERROR;

            if (cgio_read_data_type(cg->cgio, id,
                s_start, s_end, s_stride,
                data_type,
                1, m_dim, m_start, m_end, m_stride, conv_data)) {
                free(conv_data);
                cg_io_error("cgio_read_data_type");
                return CG_ERROR;
            }

            ier = cgi_convert_data(cnt, cgi_datatype(data_type),
                conv_data, cgi_datatype(m_type), data);
            free(conv_data);
            if (ier) return CG_ERROR;
        }
        else {
            /* in situ conversion */
            if (cgio_read_data_type(cg->cgio, id,
                s_start, s_end, s_stride, m_type, 1, m_dim,
                m_start, m_end, m_stride, data)) {
                cg_io_error("cgio_read_data_type");
                return CG_ERROR;
            }
        }
    }
    return CG_OK;
}

int cgi_convert_data(cgsize_t cnt,
                     CGNS_ENUMT(DataType_t) from_type, const void *from_data,
                     CGNS_ENUMT(DataType_t) to_type, void *to_data)
{
    int ierr = 0;
    cgsize_t n;

    if (from_type == CGNS_ENUMV(Character)) {
        const char *src = (const char *)from_data;
        /* C1 -> C1 */
        if (to_type == CGNS_ENUMV(Character)) {
            char *dest = (char *)to_data;
            for (n = 0; n < cnt; n++)
                dest[n] = (char)src[n];
        }
        /* C1 -> I4 */
        else if (to_type == CGNS_ENUMV(Integer)) {
            int *dest = (int *)to_data;
            for (n = 0; n < cnt; n++)
                dest[n] = (int)src[n];
        }
        /* C1 -> I8 */
        else if (to_type == CGNS_ENUMV(LongInteger)) {
            cglong_t *dest = (cglong_t *)to_data;
            for (n = 0; n < cnt; n++)
                dest[n] = (cglong_t)src[n];
        }
        /* C1 -> R4 */
        else if (to_type == CGNS_ENUMV(RealSingle)) {
            float *dest = (float *)to_data;
            for (n = 0; n < cnt; n++)
                dest[n] = (float)src[n];
        }
        /* C1 -> R8 */
        else if (to_type == CGNS_ENUMV(RealDouble)) {
            double *dest = (double *)to_data;
            for (n = 0; n < cnt; n++)
                dest[n] = (double)src[n];
        }
        else {
            ierr = 1;
        }
    }

    else if (from_type == CGNS_ENUMV(Integer)) {
        const int *src = (const int *)from_data;
        /* I4 -> C1 */
        if (to_type == CGNS_ENUMV(Character)) {
            char *dest = (char *)to_data;
            for (n = 0; n < cnt; n++)
                dest[n] = (char)src[n];
        }
        /* I4 -> I4 */
        else if (to_type == CGNS_ENUMV(Integer)) {
            int *dest = (int *)to_data;
            for (n = 0; n < cnt; n++)
                dest[n] = (int)src[n];
        }
        /* I4 -> I8 */
        else if (to_type == CGNS_ENUMV(LongInteger)) {
            cglong_t *dest = (cglong_t *)to_data;
            for (n = 0; n < cnt; n++)
                dest[n] = (cglong_t)src[n];
        }
        /* I4 -> R4 */
        else if (to_type == CGNS_ENUMV(RealSingle)) {
            float *dest = (float *)to_data;
            for (n = 0; n < cnt; n++)
                dest[n] = (float)src[n];
        }
        /* I4 -> R8 */
        else if (to_type == CGNS_ENUMV(RealDouble)) {
            double *dest = (double *)to_data;
            for (n = 0; n < cnt; n++)
                dest[n] = (double)src[n];
        }
        else {
            ierr = 1;
        }
    }

    else if (from_type == CGNS_ENUMV(LongInteger)) {
        const cglong_t *src = (const cglong_t *)from_data;
        /* I8 -> C1 */
        if (to_type == CGNS_ENUMV(Character)) {
            char *dest = (char *)to_data;
            for (n = 0; n < cnt; n++)
                dest[n] = (char)src[n];
        }
        /* I8 -> I4 */
        else if (to_type == CGNS_ENUMV(Integer)) {
            int *dest = (int *)to_data;
            for (n = 0; n < cnt; n++)
                dest[n] = (int)src[n];
        }
        /* I8 -> I8 */
        else if (to_type == CGNS_ENUMV(LongInteger)) {
            cglong_t *dest = (cglong_t *)to_data;
            for (n = 0; n < cnt; n++)
                dest[n] = (cglong_t)src[n];
        }
        /* I8 -> R4 */
        else if (to_type == CGNS_ENUMV(RealSingle)) {
            float *dest = (float *)to_data;
            for (n = 0; n < cnt; n++)
                dest[n] = (float)src[n];
        }
        /* I8 -> R8 */
        else if (to_type == CGNS_ENUMV(RealDouble)) {
            double *dest = (double *)to_data;
            for (n = 0; n < cnt; n++)
                dest[n] = (double)src[n];
        }
        else {
            ierr = 1;
        }
    }

    else if (from_type == CGNS_ENUMV(RealSingle)) {
        const float *src = (const float *)from_data;
        /* R4 -> C1 */
        if (to_type == CGNS_ENUMV(Character)) {
            char *dest = (char *)to_data;
            for (n = 0; n < cnt; n++)
                dest[n] = (char)src[n];
        }
        /* R4 -> I4 */
        else if (to_type == CGNS_ENUMV(Integer)) {
            int *dest = (int *)to_data;
            for (n = 0; n < cnt; n++)
                dest[n] = (int)src[n];
        }
        /* R4 -> I8 */
        else if (to_type == CGNS_ENUMV(LongInteger)) {
            cglong_t *dest = (cglong_t *)to_data;
            for (n = 0; n < cnt; n++)
                dest[n] = (cglong_t)src[n];
        }
        /* R4 -> R4 */
        else if (to_type == CGNS_ENUMV(RealSingle)) {
            float *dest = (float *)to_data;
            for (n = 0; n < cnt; n++)
                dest[n] = (float)src[n];
        }
        /* R4 -> R8 */
        else if (to_type == CGNS_ENUMV(RealDouble)) {
            double *dest = (double *)to_data;
            for (n = 0; n < cnt; n++)
                dest[n] = (double)src[n];
        }
        else {
            ierr = 1;
        }
    }

    else if (from_type == CGNS_ENUMV(RealDouble)) {
        const double *src = (const double *)from_data;
        /* R8 -> C1 */
        if (to_type == CGNS_ENUMV(Character)) {
            char *dest = (char *)to_data;
            for (n = 0; n < cnt; n++)
                dest[n] = (char)src[n];
        }
        /* R8 -> I4 */
        else if (to_type == CGNS_ENUMV(Integer)) {
            int *dest = (int *)to_data;
            for (n = 0; n < cnt; n++)
                dest[n] = (int)src[n];
        }
        /* R8 -> I8 */
        else if (to_type == CGNS_ENUMV(LongInteger)) {
            cglong_t *dest = (cglong_t *)to_data;
            for (n = 0; n < cnt; n++)
                dest[n] = (cglong_t)src[n];
        }
        /* R8 -> R4 */
        else if (to_type == CGNS_ENUMV(RealSingle)) {
            float *dest = (float *)to_data;
            for (n = 0; n < cnt; n++)
                dest[n] = (float)src[n];
        }
        /* R8 -> R8 */
        else if (to_type == CGNS_ENUMV(RealDouble)) {
            double *dest = (double *)to_data;
            for (n = 0; n < cnt; n++)
                dest[n] = (double)src[n];
        }
        else {
            ierr = 1;
        }
    }
#if CG_BUILD_COMPLEX_C99_EXT
    else if (from_type == CGNS_ENUMV(ComplexSingle)) {
      const cg_complex_float *src = (const cg_complex_float *)from_data;
      /* X4 -> X4 */
      if (to_type == CGNS_ENUMV(ComplexSingle)) {
        cg_complex_float *dest = (cg_complex_float *)to_data;
        for (n = 0; n < cnt; n++)
          dest[n] = src[n];
      }
      /* X4 -> X8 */
      else if (to_type == CGNS_ENUMV(ComplexDouble)) {
        cg_complex_double *dest = (cg_complex_double *)to_data;
        for (n = 0; n < cnt; n++) {
          __real__(dest[n]) = (double)crealf(src[n]);
          __imag__(dest[n]) = (double)cimagf(src[n]);
        }
      }
      else {
        ierr = 1;
      }
    }
    else if (from_type == CGNS_ENUMV(ComplexDouble)) {
      const cg_complex_double *src = (const cg_complex_double *)from_data;
      /* X8 -> X8 */
      if (to_type == CGNS_ENUMV(ComplexDouble)) {
        cg_complex_double *dest = (cg_complex_double *)to_data;
        for (n = 0; n < cnt; n++)
          dest[n] = src[n];
      }
      /* X8 -> X4 */
      else if (to_type == CGNS_ENUMV(ComplexSingle)) {
        cg_complex_float *dest = (cg_complex_float *)to_data;
        for (n = 0; n < cnt; n++) {
          __real__(dest[n]) = (float)creal(src[n]);
          __imag__(dest[n]) = (float)cimag(src[n]);
        }
      }
      else {
        ierr = 1;
      }
    }
#endif
    else {
        ierr = 1;
    }

    if (ierr)
        cgi_error("invalid data type conversion %d->%d",
            from_type, to_type);
    return ierr;
}

/***********************************************************************\
 *       Write a CGNS file from in-memory data             *
\***********************************************************************/

int cgi_write(int file_number)
{
    cgns_base *base;
    int n, b;
    cgsize_t dim_vals;
    double dummy_id;
    float FileVersion;

    cg = cgi_get_file(file_number);
    if (cg == 0) return CG_ERROR;

     /* write version number */
    dim_vals = 1;
     /* Changed due to round off error on CRAY:
    FileVersion = (float)CGNSLibVersion/1000; */
/* The FileVersion will always be the latest
    if (cg->version == 1050) FileVersion = (float) 1.05;
    else if (cg->version == 1100) FileVersion = (float) 1.10;
    else if (cg->version == 1200) FileVersion = (float) 1.2;
    else if (cg->version == 1270) FileVersion = (float) 1.27;
    else if (cg->version == 2000) FileVersion = (float) 2.00;
    else if (cg->version == 2100) FileVersion = (float) 2.10;
    else {
        cgi_error("FileVersion can't be set in cgi_write!");
        return CG_ERROR;
    }
*/
    FileVersion = (float) CGNS_DOTVERS;
    if (cgi_new_node(cg->rootid, "CGNSLibraryVersion",
        "CGNSLibraryVersion_t", &dummy_id, "R4", 1, &dim_vals,
        (void *)&FileVersion)) return CG_ERROR;

     /* write all CGNSBase_t nodes in ADF file */
    for (b=0; b<cg->nbases; b++) {
        int *data;
        data = CGNS_NEW(int, 2);
        if (data == NULL) return CG_ERROR;
        base = &(cg->base[b]);

        data[0]=base->cell_dim;
        data[1]=base->phys_dim;

     /* Create the CGNSBase_t nodes */
        dim_vals=2;
        if (cgi_new_node(cg->rootid, base->name, "CGNSBase_t", &base->id,
            "I4", 1, &dim_vals, (void *)data)) return CG_ERROR;
        CGNS_FREE(data);

     /* set Global variable */
        Cdim = base->cell_dim;
        Pdim = base->phys_dim;

     /* Descriptor_t */
        for (n=0; n<base->ndescr; n++)
            if (cgi_write_descr(base->id, &base->descr[n])) return CG_ERROR;

     /* ReferenceState_t */
        if (base->state && cgi_write_state(base->id, base->state)) return CG_ERROR;

     /* Gravity_t */
        if (base->gravity && cgi_write_gravity(base->id, base->gravity)) return CG_ERROR;

     /* Axisymmetry_t */
        if (base->axisym && cgi_write_axisym(base->id, base->axisym)) return CG_ERROR;

     /* RotatingCoordinates_t */
        if (base->rotating && cgi_write_rotating(base->id, base->rotating)) return CG_ERROR;

     /* Zone_t */
        for (n=0; n<base->nzones; n++) {
            if (cgi_write_zone(base->id, &base->zone[n])) return CG_ERROR;
        }

     /* Family_t */
        for (n=0; n<base->nfamilies; n++)
            if (cgi_write_family(base->id, &base->family[n])) return CG_ERROR;

     /* DataClass_t */
        if (base->data_class && cgi_write_dataclass(base->id, base->data_class))
            return CG_ERROR;

     /* DimensionalUnits_t */
        if (base->units && cgi_write_units(base->id, base->units))
            return CG_ERROR;

     /* ConvergenceHistory_t */
        if (base->converg && cgi_write_converg(base->id, base->converg))
            return CG_ERROR;

     /* FlowEquationSet_t */
        if (base->equations && cgi_write_equations(base->id, base->equations))
            return CG_ERROR;

     /* ParticleEquationSet_t */
        if (base->pequations && cgi_write_particle_equations(base->id, base->pequations))
           return CG_ERROR;

     /* IntegralData_t */
        for (n=0; n<base->nintegrals; n++)
            if (cgi_write_integral(base->id, &base->integral[n])) return CG_ERROR;

     /* SimulationType_t */
        if (base->type) {
            dim_vals = (cgsize_t)strlen(SimulationTypeName[base->type]);
            if (cgi_new_node(base->id, "SimulationType", "SimulationType_t", &base->type_id,
                "C1", 1, &dim_vals, (void *)SimulationTypeName[base->type])) return CG_ERROR;
        }

     /* BaseIterativeData_t */
        if (base->biter && cgi_write_biter(base->id, base->biter)) return CG_ERROR;

     /* UserDefinedData_t */
        for (n=0; n<base->nuser_data; n++)
            if (cgi_write_user_data(base->id, &base->user_data[n])) return CG_ERROR;

     /* ParticleZone_t */
        for (n=0; n<base->npzones; n++)
             if (cgi_write_particle(base->id, &base->pzone[n])) return CG_ERROR;

    }
    return CG_OK;
}

int cgi_write_zone(double parent_id, cgns_zone *zone)
{
    int n;
    cgsize_t dim_vals[2];
    double dummy_id;

    Idim = zone->index_dim;
    if (zone->link) {
        return cgi_write_link(parent_id, zone->name, zone->link, &zone->id);
    }

     /* Create the Zone_t nodes */
    dim_vals[0]= Idim;
    dim_vals[1]= 3;
    if (cgi_new_node(parent_id, zone->name, "Zone_t", &zone->id,
        CG_SIZE_DATATYPE, 2, dim_vals, (void *)zone->nijk)) return CG_ERROR;

     /* write ZoneType */
    dim_vals[0] = (cgsize_t)strlen(ZoneTypeName[zone->type]);
    if (cgi_new_node(zone->id, "ZoneType", "ZoneType_t", &dummy_id,
        "C1", 1, dim_vals, (void *)ZoneTypeName[zone->type])) return CG_ERROR;

     /* set Global variable
    for (n=0; n<Idim*3; n++) CurrentDim[n]=zone->nijk[n];
      */

     /* GridCoordinates_t */
    for (n=0; n<zone->nzcoor; n++)
        if (cgi_write_zcoor(zone->id, &zone->zcoor[n])) return CG_ERROR;

     /* FamilyName_t */
    if (zone->family_name[0]!='\0') {
        dim_vals[0] = (cgsize_t)strlen(zone->family_name);
        if (cgi_new_node(zone->id, "FamilyName", "FamilyName_t", &dummy_id, "C1",
            1, dim_vals, (void *)zone->family_name)) return CG_ERROR;
    }

    /* CPEX 0034 */
    for (n = 0; n < zone->nfamname; n++) {
        dim_vals[0] = (cgsize_t)strlen(zone->famname[n].family);
        if (cgi_new_node(zone->id, zone->famname[n].name, "AdditionalFamilyName_t",
            &dummy_id, "C1", 1, dim_vals, (void *)zone->famname[n].family)) return CG_ERROR;
    }

     /* Elements_t */
    for (n=0; n<zone->nsections; n++)
        if (cgi_write_section(zone->id, &zone->section[n])) return CG_ERROR;

     /* FlowSolution_t */
    for (n=0; n<zone->nsols; n++)
        if (cgi_write_sol(zone->id, &zone->sol[n])) return CG_ERROR;

     /* ZoneGridConnectivity_t */
    for (n=0; n<zone->nzconn; n++)
        if (cgi_write_zconn(zone->id, &zone->zconn[n])) return CG_ERROR;

     /* ZoneBC_t */
    if (zone->zboco && cgi_write_zboco(zone->id, zone->zboco)) return CG_ERROR;

     /* DescreteData_t */
    for (n=0; n<zone->ndiscrete; n++)
        if (cgi_write_discrete(zone->id, &zone->discrete[n])) return CG_ERROR;

     /* Descriptor_t */
    for (n=0; n<zone->ndescr; n++)
        if (cgi_write_descr(zone->id, &zone->descr[n])) return CG_ERROR;

     /* ReferenceState_t */
    if (zone->state && cgi_write_state(zone->id, zone->state)) return CG_ERROR;

     /* DataClass_t */
    if (zone->data_class && cgi_write_dataclass(zone->id, zone->data_class))
        return CG_ERROR;

     /* DimensionalUnits_t */
    if (zone->units && cgi_write_units(zone->id, zone->units))
        return CG_ERROR;

     /* ConvergenceHistory_t */
    if (zone->converg && cgi_write_converg(zone->id, zone->converg))
        return CG_ERROR;

     /* FlowEquationSet_t */
    if (zone->equations && cgi_write_equations(zone->id, zone->equations))
        return CG_ERROR;

     /* IntegralData_t */
    for (n=0; n<zone->nintegrals; n++)
        if (cgi_write_integral(zone->id, &zone->integral[n])) return CG_ERROR;

     /* Ordinal_t */
    if (zone->ordinal && cgi_write_ordinal(zone->id, zone->ordinal)) return CG_ERROR;

     /* RigidGridMotion_t */
    for (n=0; n<zone->nrmotions; n++)
        if (cgi_write_rmotion(zone->id, &zone->rmotion[n])) return CG_ERROR;

     /* ArbitraryGridMotion_t */
    for (n=0; n<zone->namotions; n++)
        if (cgi_write_amotion(zone->id, &zone->amotion[n])) return CG_ERROR;

     /* ZoneIterativeData_t */
    if (zone->ziter && cgi_write_ziter(zone->id, zone->ziter)) return CG_ERROR;

     /* UserDefinedData_t */
    for (n=0; n<zone->nuser_data; n++)
        if (cgi_write_user_data(zone->id, &zone->user_data[n])) return CG_ERROR;

     /* RotatingCoordinates_t */
    if (zone->rotating && cgi_write_rotating(zone->id, zone->rotating)) return CG_ERROR;

    return CG_OK;
}

int cgi_write_family(double parent_id, cgns_family *family) /* ** FAMILY TREE ** */
{
    int n;
    cgsize_t dim_vals;

    if (family->link) {
        return cgi_write_link(parent_id, family->name,
            family->link, &family->id);
    }

     /* Family_t */
    if (cgi_new_node(parent_id, family->name, "Family_t",
        &family->id, "MT", 0, 0, 0)) return CG_ERROR;

    /* CPEX 0033 */
    for (n = 0; n < family->nfamname; n++) {
        dim_vals = (cgsize_t)strlen(family->famname[n].family);
        if (cgi_new_node(family->id, family->famname[n].name, "FamilyName_t",
            &family->famname[n].id, "C1", 1, &dim_vals,
            (void *)family->famname[n].family)) return CG_ERROR;
    }

     /* Descriptor_t */
    for (n=0; n<family->ndescr; n++)
        if (cgi_write_descr(family->id, &family->descr[n])) return CG_ERROR;

     /* FamilyBC_t */
    for (n=0; n<family->nfambc; n++) {
        cgns_fambc *fambc = &family->fambc[n];
        if (fambc->link) {
            if (cgi_write_link(family->id, fambc->name,
                fambc->link, &fambc->id)) return CG_ERROR;
        }
        else {
	    int i;
            dim_vals = (cgsize_t)strlen(BCTypeName[fambc->type]);
            if (cgi_new_node(family->id, fambc->name, "FamilyBC_t",
                &fambc->id, "C1", 1, &dim_vals, BCTypeName[fambc->type]))
                return CG_ERROR;
             /* FamilyBCDataSet_t */
            for (i=0; i < fambc->ndataset; i++)
                if (cgi_write_dataset(fambc->id, "FamilyBCDataSet_t",
                    &fambc->dataset[i])) return CG_ERROR;
        }
    }

     /* GeometryReference_t */
    for (n=0; n<family->ngeos; n++) {
        int i;
        double dummy_id;
        cgns_geo *geo = &family->geo[n];

        if (geo->link) {
            if (cgi_write_link(family->id, geo->name, geo->link, &geo->id))
                return CG_ERROR;
        }
        else {
            if (cgi_new_node(family->id, geo->name, "GeometryReference_t",
                &geo->id, "MT", 0, 0, 0)) return CG_ERROR;
         /* Descriptor */
            for (i=0; i<geo->ndescr; i++)
                if (cgi_write_descr(geo->id, &geo->descr[i])) return CG_ERROR;

         /* GeometryFile */
            dim_vals = (cgsize_t)strlen(geo->file);
            if (cgi_new_node(geo->id, "GeometryFile", "GeometryFile_t",
                &dummy_id, "C1", 1, &dim_vals, geo->file)) return CG_ERROR;

         /* GeometryFormat */
            dim_vals = (cgsize_t)strlen(geo->format);
            if (cgi_new_node(geo->id, "GeometryFormat", "GeometryFormat_t",
                &dummy_id, "C1", 1, &dim_vals, geo->format)) return CG_ERROR;

         /* GeometryEntities */
            for (i=0; i<geo->npart; i++) {
                if (cgi_new_node(geo->id, geo->part[i].name, "GeometryEntity_t",
                    &dummy_id, "MT", 0, 0, 0)) return CG_ERROR;
            }

         /* UserDefinedData_t */
            for (i=0; i<geo->nuser_data; i++) {
                if (cgi_write_user_data(geo->id, &geo->user_data[i])) return CG_ERROR;
            }
        }
    }

     /* Ordinal_t */
    if (family->ordinal &&
        cgi_write_ordinal(family->id, family->ordinal)) return CG_ERROR;

     /* UserDefinedData_t */
    for (n=0; n<family->nuser_data; n++)
        if (cgi_write_user_data(family->id, &family->user_data[n])) return CG_ERROR;

     /* RotatingCoordinates_t */
    if (family->rotating && cgi_write_rotating(family->id, family->rotating))
        return CG_ERROR;

    /* ** FAMILY TREE ** */
    for( n = 0; n < family->nfamilies; n++ ) {
        if (cgi_write_family(family->id, &family->family[n])) return CG_ERROR;
    }

    return CG_OK;
}

int cgi_write_section(double parent_id, cgns_section *section)
{
    int n, data[2];
    cgsize_t dim_vals;
    double dummy_id;

    HDF5storage_type = CG_CONTIGUOUS;

    if (section->link) {
        return cgi_write_link(parent_id, section->name,
            section->link, &section->id);
    }

     /* Elements_t */
    dim_vals = 2;
    data[0]=section->el_type;
    data[1]=section->el_bound;
    if (cgi_new_node(parent_id, section->name, "Elements_t",
        &section->id, "I4", 1, &dim_vals, data)) return CG_ERROR;

     /* ElementRange */
    if (cgi_new_node(section->id, "ElementRange", "IndexRange_t", &dummy_id,
        CG_SIZE_DATATYPE, 1, &dim_vals, section->range)) return CG_ERROR;

     /* ElementConnectivity */
    if (section->connect &&
        cgi_write_array(section->id, section->connect)) return CG_ERROR;

     /* ElementStartOffset */
    if (section->connect_offset &&
        cgi_write_array(section->id, section->connect_offset)) return CG_ERROR;

     /* ParentData */
    if (section->parelem &&
        cgi_write_array(section->id, section->parelem)) return CG_ERROR;
    if (section->parface &&
        cgi_write_array(section->id, section->parface)) return CG_ERROR;

     /* Descriptor_t */
    for (n=0; n<section->ndescr; n++)
        if (cgi_write_descr(section->id, &section->descr[n])) return CG_ERROR;

     /* UserDefinedData_t */
    for (n=0; n<section->nuser_data; n++)
        if (cgi_write_user_data(section->id, &section->user_data[n])) return CG_ERROR;

    HDF5storage_type = CG_COMPACT;
    return CG_OK;
}

int cgi_write_zcoor(double parent_id, cgns_zcoor *zcoor)
{
    int n;

    if (zcoor->link) {
        return cgi_write_link(parent_id, zcoor->name,
            zcoor->link, &zcoor->id);
    }

     /* GridCoordinates_t */
    if (cgi_new_node(parent_id, zcoor->name, "GridCoordinates_t",
        &zcoor->id, "MT", 0, 0, 0)) return CG_ERROR;

     /* Rind_t */
    if (cgi_write_rind(zcoor->id, zcoor->rind_planes, Idim)) return CG_ERROR;

     /* Descriptor_t */
    for (n=0; n<zcoor->ndescr; n++)
        if (cgi_write_descr(zcoor->id, &zcoor->descr[n])) return CG_ERROR;

     /* DataClass_t */
    if (zcoor->data_class &&
        cgi_write_dataclass(zcoor->id, zcoor->data_class)) return CG_ERROR;

     /* DimensionalUnits_t */
    if (zcoor->units && cgi_write_units(zcoor->id, zcoor->units)) return CG_ERROR;

     /* DataArray_t */
    for (n=0; n<zcoor->ncoords; n++)
        if (cgi_write_array(zcoor->id, &zcoor->coord[n])) return CG_ERROR;

     /* UserDefinedData_t */
    for (n=0; n<zcoor->nuser_data; n++)
        if (cgi_write_user_data(zcoor->id, &zcoor->user_data[n])) return CG_ERROR;

    return CG_OK;
}

int cgi_write_sol(double parent_id, cgns_sol *sol)
{
    int n;
    cgsize_t dim_vals;
    double dummy_id;

    if (sol->link) {
        return cgi_write_link(parent_id, sol->name, sol->link, &sol->id);
    }

     /* FlowSolution_t */
    if (cgi_new_node(parent_id, sol->name, "FlowSolution_t",
        &sol->id, "MT", 0, 0, 0)) return CG_ERROR;

     /* GridLocation_t */
    if (sol->location!=CGNS_ENUMV( Vertex )) {
        dim_vals = (cgsize_t)strlen(GridLocationName[sol->location]);
        if (cgi_new_node(sol->id, "GridLocation", "GridLocation_t",
            &dummy_id, "C1", 1, &dim_vals,
            (void *)GridLocationName[sol->location])) return CG_ERROR;
    }

     /* Rind_t */
    if (cgi_write_rind(sol->id, sol->rind_planes, Idim)) return CG_ERROR;

     /* Descriptor_t */
    for (n=0; n<sol->ndescr; n++)
        if (cgi_write_descr(sol->id, &sol->descr[n])) return CG_ERROR;

     /* DataClass_t */
    if (sol->data_class &&
        cgi_write_dataclass(sol->id, sol->data_class)) return CG_ERROR;

     /* DimensionalUnits_t */
    if (sol->units && cgi_write_units(sol->id, sol->units)) return CG_ERROR;

     /* DataArray_t */
    for (n=0; n<sol->nfields; n++)
        if (cgi_write_array(sol->id, &sol->field[n])) return CG_ERROR;

     /* UserDefinedData_t */
    for (n=0; n<sol->nuser_data; n++)
        if (cgi_write_user_data(sol->id, &sol->user_data[n])) return CG_ERROR;

    return CG_OK;
}

int cgi_write_zconn(double parent_id, cgns_zconn *zconn)
{
    int n;

    if (zconn->link) {
        return cgi_write_link(parent_id, zconn->name,
            zconn->link, &zconn->id);
    }

     /* ZoneGridConnectivity_t */
    if (cgi_new_node(parent_id, zconn->name, "ZoneGridConnectivity_t",
        &zconn->id, "MT", 0, 0, 0)) return CG_ERROR;

     /* GridConnectivity1to1_t */
    for (n=0; n<zconn->n1to1; n++)
        if (cgi_write_1to1(zconn->id, &zconn->one21[n])) return CG_ERROR;

     /* GridConnectivity_t */
    for (n=0; n<zconn->nconns; n++)
        if (cgi_write_conns(zconn->id, &zconn->conn[n])) return CG_ERROR;

     /* OversetHoles_t */
    for (n=0; n<zconn->nholes; n++)
        if (cgi_write_holes(zconn->id, &zconn->hole[n])) return CG_ERROR;

     /* Descriptor_t */
    for (n=0; n<zconn->ndescr; n++)
        if (cgi_write_descr(zconn->id, &zconn->descr[n])) return CG_ERROR;

     /* UserDefinedData_t */
    for (n=0; n<zconn->nuser_data; n++)
        if (cgi_write_user_data(zconn->id, &zconn->user_data[n])) return CG_ERROR;

    return CG_OK;
}

int cgi_write_1to1(double parent_id, cgns_1to1 *one21)
{
    int n;
    cgsize_t dim_vals;
    double dummy_id;
    cgns_ptset *ptset;

    if (one21->link) {
        return cgi_write_link(parent_id, one21->name,
            one21->link, &one21->id);
    }

    dim_vals = (cgsize_t)strlen(one21->donor);
    if (cgi_new_node(parent_id, one21->name, "GridConnectivity1to1_t",
        &one21->id, "C1", 1, &dim_vals, one21->donor)) return CG_ERROR;

     /* Transform */
    dim_vals = Idim;
    if (cgi_new_node(one21->id, "Transform", "\"int[IndexDimension]\"", &dummy_id,
        "I4", 1, &dim_vals, (void *)one21->transform)) return CG_ERROR;

     /* PointRange & PointRangeDonor: Move nodes to their final positions */
    ptset = &(one21->ptset);
    if (cgi_move_node(cg->rootid, ptset->id, one21->id,
        PointSetTypeName[ptset->type])) return CG_ERROR;

    ptset = &(one21->dptset);
    if (cgi_move_node(cg->rootid, ptset->id, one21->id,
        PointSetTypeName[ptset->type])) return CG_ERROR;

     /* Descriptor_t */
    for (n=0; n<one21->ndescr; n++)
        if (cgi_write_descr(one21->id, &one21->descr[n])) return CG_ERROR;

     /* Ordinal_t */
    if (one21->ordinal &&
        cgi_write_ordinal(one21->id, one21->ordinal)) return CG_ERROR;

     /* UserDefinedData_t */
    for (n=0; n<one21->nuser_data; n++)
        if (cgi_write_user_data(one21->id, &one21->user_data[n])) return CG_ERROR;

    /* GridConnectivityProperty_t */
    if (one21->cprop &&
        cgi_write_cprop(one21->id, one21->cprop)) return CG_ERROR;

    return CG_OK;
}

int cgi_write_conns(double parent_id, cgns_conn *conn)
{
    int n;
    cgsize_t dim_vals;
    double dummy_id;
    cgns_ptset *ptset;

    HDF5storage_type = CG_CONTIGUOUS;

    if (conn->link) {
        return cgi_write_link(parent_id, conn->name,
            conn->link, &conn->id);
    }

    dim_vals = (cgsize_t)strlen(conn->donor);
    if (cgi_new_node(parent_id, conn->name, "GridConnectivity_t",
        &conn->id, "C1", 1, &dim_vals, conn->donor)) return CG_ERROR;

     /* GridConnectivityType_t */
    dim_vals = (cgsize_t)strlen(GridConnectivityTypeName[conn->type]);
    if (cgi_new_node(conn->id, "GridConnectivityType",
        "GridConnectivityType_t", &dummy_id, "C1", 1, &dim_vals,
        (void *)GridConnectivityTypeName[conn->type])) return CG_ERROR;

     /* write GridLocation */
    if (conn->location!=CGNS_ENUMV( Vertex )) {
        dim_vals = (cgsize_t)strlen(GridLocationName[conn->location]);
        if (cgi_new_node(conn->id, "GridLocation", "GridLocation_t",
            &dummy_id, "C1", 1, &dim_vals,
            (void *)GridLocationName[conn->location])) return CG_ERROR;
    }

     /* PointRange or PointList: Move node to its final position */
    ptset = &(conn->ptset);
    if (cgi_move_node(cg->rootid, ptset->id, conn->id,
        PointSetTypeName[ptset->type])) return CG_ERROR;

     /* Cell or Point ListDonor: Move node to its final position */
    ptset = &(conn->dptset);
    if (ptset->id) {
        if (cgi_move_node(cg->rootid, ptset->id, conn->id,
            PointSetTypeName[ptset->type])) return CG_ERROR;
    }

     /* InterpolantsDonor */
    if (conn->interpolants) {
        if (cgi_write_array(conn->id, conn->interpolants)) return CG_ERROR;
    }

     /* Descriptor_t */
    for (n=0; n<conn->ndescr; n++)
        if (cgi_write_descr(conn->id, &conn->descr[n])) return CG_ERROR;

     /* Ordinal_t */
    if (conn->ordinal &&
        cgi_write_ordinal(conn->id, conn->ordinal)) return CG_ERROR;

     /* GridConnectivityProperty_t */
    if (conn->cprop &&
        cgi_write_cprop(conn->id, conn->cprop)) return CG_ERROR;

     /* UserDefinedData_t */
    for (n=0; n<conn->nuser_data; n++)
        if (cgi_write_user_data(conn->id, &conn->user_data[n])) return CG_ERROR;

    HDF5storage_type = CG_COMPACT;

    return CG_OK;
}

int cgi_write_cprop(double parent_id, cgns_cprop *cprop)
{
    cgsize_t dim_vals;
    int n;
    double dummy_id;

    if (cprop->link) {
        return cgi_write_link(parent_id, "GridConnectivityProperty",
            cprop->link, &cprop->id);
    }

     /* GridConnectivityProperty_t */
    if (cgi_new_node(parent_id, "GridConnectivityProperty",
        "GridConnectivityProperty_t", &cprop->id, "MT", 0, 0, 0)) return CG_ERROR;

     /* Descriptor_t */
    for (n=0; n<cprop->ndescr; n++)
        if (cgi_write_descr(cprop->id, &cprop->descr[n])) return CG_ERROR;

     /* AverageInterface_t */
    if (cprop->caverage) {
        cgns_caverage *caverage = cprop->caverage;
        if (caverage->link) {
            if (cgi_write_link(cprop->id, "AverageInterface",
                caverage->link, &caverage->id)) return CG_ERROR;
        }
        else {
            if (cgi_new_node(cprop->id, "AverageInterface", "AverageInterface_t",
                &caverage->id, "MT", 0, 0, 0)) return CG_ERROR;

         /* AverageInterface_t/Descriptor_t */
            for (n=0; n<caverage->ndescr; n++)
                if (cgi_write_descr(caverage->id, &caverage->descr[n])) return CG_ERROR;

         /* AverageInterface_t/AverageInterfaceType_t */
            dim_vals = (cgsize_t)strlen(AverageInterfaceTypeName[caverage->type]);
            if (cgi_new_node(caverage->id, "AverageInterfaceType",
                "AverageInterfaceType_t", &dummy_id, "C1", 1, &dim_vals,
                (void *)AverageInterfaceTypeName[caverage->type])) return CG_ERROR;

         /* AverageInterface_t/UserDefinedData_t */
            for (n=0; n<caverage->nuser_data; n++)
                if (cgi_write_user_data(caverage->id, &caverage->user_data[n]))
                    return CG_ERROR;
        }
    }

     /* Periodic_t */
    if (cprop->cperio) {
        cgns_cperio *cperio = cprop->cperio;
        if (cperio->link) {
            if (cgi_write_link(cprop->id, "Periodic",
                cperio->link, &cperio->id)) return CG_ERROR;
        }
        else {
            if (cgi_new_node(cprop->id, "Periodic", "Periodic_t", &cperio->id,
                "MT", 0, 0, 0)) return CG_ERROR;

         /* Periodic_t/Descriptor_t */
            for (n=0; n<cperio->ndescr; n++)
                if (cgi_write_descr(cperio->id, &cperio->descr[n])) return CG_ERROR;

         /* Periodic_t/DataArray_t */
            for (n=0; n<cperio->narrays; n++)
                if (cgi_write_array(cperio->id, &cperio->array[n])) return CG_ERROR;

         /* Periodic_t/DataClass_t */
            if (cperio->data_class &&
                cgi_write_dataclass(cperio->id, cperio->data_class)) return CG_ERROR;

         /* Periodic_t/DimensionalUnits_t */
            if (cperio->units &&
                cgi_write_units(cperio->id, cperio->units)) return CG_ERROR;

         /* Periodic_t/UserDefinedData_t */
            for (n=0; n<cperio->nuser_data; n++)
                if (cgi_write_user_data(cperio->id, &cperio->user_data[n])) return CG_ERROR;
        }
    }

     /* UserDefinedData_t */
    for (n=0; n<cprop->nuser_data; n++)
        if (cgi_write_user_data(cprop->id, &cprop->user_data[n])) return CG_ERROR;

    return CG_OK;
}

int cgi_write_holes(double parent_id, cgns_hole *hole)
{
    int n;
    cgsize_t dim_vals;
    double dummy_id;
    char PointSetName[33];
    cgns_ptset *ptset;

    if (hole->link) {
        return cgi_write_link(parent_id, hole->name,
            hole->link, &hole->id);
    }

     /* OversetHoles_t */
    if (cgi_new_node(parent_id, hole->name, "OversetHoles_t",
        &hole->id, "MT", 0, 0, 0)) return CG_ERROR;

     /* GridLocation_t */
    if (hole->location!=CGNS_ENUMV( Vertex )) {
        dim_vals = (cgsize_t)strlen(GridLocationName[hole->location]);
        if (cgi_new_node(hole->id, "GridLocation", "GridLocation_t",
            &dummy_id, "C1", 1, &dim_vals,
            (void *)GridLocationName[hole->location])) return CG_ERROR;
    }

     /* PointRange(s) and PointList */
    for (n=0; n<hole->nptsets; n++) {
        ptset = &(hole->ptset[n]);

        if (ptset->type == CGNS_ENUMV( PointRange )) sprintf(PointSetName,"PointRange%d",n+1);
        else sprintf(PointSetName,"PointSetTypeName[ptset->type]");

     /* Move node to its final position */
        if (cgi_move_node(cg->rootid, ptset->id, hole->id,
            PointSetName)) return CG_ERROR;
    }
     /* Descriptor_t */
    for (n=0; n<hole->ndescr; n++)
        if (cgi_write_descr(hole->id, &hole->descr[n])) return CG_ERROR;

     /* UserDefinedData_t */
    for (n=0; n<hole->nuser_data; n++)
        if (cgi_write_user_data(hole->id, &hole->user_data[n])) return CG_ERROR;

    return CG_OK;
}

int cgi_write_zboco(double parent_id, cgns_zboco *zboco)
{
    int n;

    if (zboco->link) {
        return cgi_write_link(parent_id, "ZoneBC",
            zboco->link, &zboco->id);
    }

     /* ZoneBC_t */
    if (cgi_new_node(parent_id, "ZoneBC", "ZoneBC_t", &zboco->id,
        "MT", 0, 0, 0)) return CG_ERROR;

     /* BC_t */
    for (n=0; n<zboco->nbocos; n++)
        if (cgi_write_boco(zboco->id, &zboco->boco[n])) return CG_ERROR;

     /* Descriptor_t */
    for (n=0; n<zboco->ndescr; n++)
        if (cgi_write_descr(zboco->id, &zboco->descr[n])) return CG_ERROR;

     /* ReferenceState_t */
    if (zboco->state && cgi_write_state(zboco->id, zboco->state))
        return CG_ERROR;

     /* DataClass_t */
    if (zboco->data_class &&
        cgi_write_dataclass(zboco->id, zboco->data_class)) return CG_ERROR;

     /* DimensionalUnits_t */
    if (zboco->units && cgi_write_units(zboco->id, zboco->units))
        return CG_ERROR;

     /* UserDefinedData_t */
    for (n=0; n<zboco->nuser_data; n++)
        if (cgi_write_user_data(zboco->id, &zboco->user_data[n])) return CG_ERROR;

    return CG_OK;
}

int cgi_write_boco(double parent_id, cgns_boco *boco)
{
    cgsize_t dim_vals;
    int n;
    double dummy_id;

    if (boco->link) {
        return cgi_write_link(parent_id, boco->name,
            boco->link, &boco->id);
    }

     /* BC_t */
    dim_vals = (cgsize_t)strlen(BCTypeName[boco->type]);
    if (cgi_new_node(parent_id, boco->name, "BC_t", &boco->id, "C1",
        1, &dim_vals, BCTypeName[boco->type])) return CG_ERROR;

     /* PointRange, PointList:  Move node to its final position */
    if (boco->ptset) {
     /* Move node to its final position */
        if (cgi_move_node(cg->rootid, boco->ptset->id, boco->id,
            PointSetTypeName[boco->ptset->type])) return CG_ERROR;
    }

     /* GridLocation_t */
    if (boco->location != CGNS_ENUMV( Vertex )) {
        dim_vals = (cgsize_t)strlen(GridLocationName[boco->location]);
        if (cgi_new_node(boco->id, "GridLocation", "GridLocation_t", &dummy_id,
            "C1", 1, &dim_vals, (void *)GridLocationName[boco->location])) return CG_ERROR;
    }

     /* FamilyName_t */
    if (boco->family_name[0]!='\0') {
        dim_vals = (cgsize_t)strlen(boco->family_name);
        if (cgi_new_node(boco->id, "FamilyName", "FamilyName_t", &dummy_id, "C1",
            1, &dim_vals, (void *)boco->family_name)) return CG_ERROR;
    }

    /* CPEX 0034 */
    for (n = 0; n < boco->nfamname; n++) {
        dim_vals = (cgsize_t)strlen(boco->famname[n].family);
        if (cgi_new_node(boco->id, boco->famname[n].name, "AdditionalFamilyName_t",
            &dummy_id, "C1", 1, &dim_vals, (void *)boco->famname[n].family)) return CG_ERROR;
    }

     /* BCDataSet_t */
    for (n=0; n<boco->ndataset; n++)
        if (cgi_write_dataset(boco->id, "BCDataSet_t", &boco->dataset[n])) return CG_ERROR;

     /* InwardNormalIndex */
    if (boco->Nindex) {
        dim_vals = Idim;
        if (cgi_new_node(boco->id, "InwardNormalIndex",
            "\"int[IndexDimension]\"", &boco->index_id, "I4", 1,
            &dim_vals, (void *)boco->Nindex)) return CG_ERROR;
    }

     /* InwardNormalList */
    if (boco->normal) {
        if (boco->normal->link) {
            if (cgi_write_link(boco->id, boco->normal->name,
                boco->normal->link, &boco->normal->id)) return CG_ERROR;
        }
        else {
            if (cgi_new_node(boco->id, boco->normal->name, "IndexArray_t", &boco->normal->id,
                boco->normal->data_type, boco->normal->data_dim, boco->normal->dim_vals,
                boco->normal->data)) return CG_ERROR;
        }
    }

     /* Descriptor_t */
    for (n=0; n<boco->ndescr; n++)
        if (cgi_write_descr(boco->id, &boco->descr[n])) return CG_ERROR;

     /* ReferenceState_t */
    if (boco->state &&
        cgi_write_state(boco->id, boco->state)) return CG_ERROR;

     /* DataClass_t */
    if (boco->data_class &&
        cgi_write_dataclass(boco->id, boco->data_class)) return CG_ERROR;

     /* DimensionalUnits_t */
    if (boco->units && cgi_write_units(boco->id, boco->units))
        return CG_ERROR;

     /* Ordinal_t */
    if (boco->ordinal &&
        cgi_write_ordinal(boco->id, boco->ordinal)) return CG_ERROR;

     /* BCProperty_t */
    if (boco->bprop &&
        cgi_write_bprop(boco->id, boco->bprop)) return CG_ERROR;

     /* UserDefinedData_t */
    for (n=0; n<boco->nuser_data; n++)
        if (cgi_write_user_data(boco->id, &boco->user_data[n])) return CG_ERROR;

    return CG_OK;
}

int cgi_write_bprop(double parent_id, cgns_bprop *bprop)
{
    cgsize_t dim_vals;
    int n;
    double dummy_id;

    if (bprop->link) {
        return cgi_write_link(parent_id, "BCProperty",
            bprop->link, &bprop->id);
    }

     /* BCProperty_t */
    if (cgi_new_node(parent_id, "BCProperty", "BCProperty_t", &bprop->id,
        "MT", 0, 0, 0)) return CG_ERROR;

     /* Descriptor_t */
    for (n=0; n<bprop->ndescr; n++)
        if (cgi_write_descr(bprop->id, &bprop->descr[n])) return CG_ERROR;

     /* WallFunction_t */
    if (bprop->bcwall) {
        cgns_bcwall *bcwall = bprop->bcwall;
        if (bcwall->link) {
            if (cgi_write_link(bprop->id, "WallFunction",
                bcwall->link, &bcwall->id)) return CG_ERROR;
        }
        else {
            if (cgi_new_node(bprop->id, "WallFunction", "WallFunction_t",
                &bcwall->id, "MT", 0, 0, 0)) return CG_ERROR;

         /* WallFunction_t/Descriptor_t */
            for (n=0; n<bcwall->ndescr; n++)
                if (cgi_write_descr(bcwall->id, &bcwall->descr[n])) return CG_ERROR;

         /* WallFunction_t/WallFunctionType_t */
            dim_vals = (cgsize_t)strlen(WallFunctionTypeName[bcwall->type]);
            if (cgi_new_node(bcwall->id, "WallFunctionType", "WallFunctionType_t",
                &dummy_id, "C1", 1, &dim_vals, (void *)WallFunctionTypeName[bcwall->type])) return CG_ERROR;
         /* WallFunction_t/UserDefinedData_t */
            for (n=0; n<bcwall->nuser_data; n++)
                if (cgi_write_user_data(bcwall->id, &bcwall->user_data[n])) return CG_ERROR;
        }
    }

     /* Area_t */
    if (bprop->bcarea) {
        cgns_bcarea *bcarea = bprop->bcarea;
        if (bcarea->link) {
            if (cgi_write_link(bprop->id, "Area",
                bcarea->link, &bcarea->id)) return CG_ERROR;
        }
        else {
            if (cgi_new_node(bprop->id, "Area", "Area_t", &bcarea->id,
                "MT", 0, 0, 0)) return CG_ERROR;

         /* Area_t/Descriptor_t */
            for (n=0; n<bcarea->ndescr; n++)
                if (cgi_write_descr(bcarea->id, &bcarea->descr[n])) return CG_ERROR;

         /* Area_t/AreaType_t */
            dim_vals = (cgsize_t)strlen(AreaTypeName[bcarea->type]);
            if (cgi_new_node(bcarea->id, "AreaType", "AreaType_t", &dummy_id,
                "C1", 1, &dim_vals, (void *)AreaTypeName[bcarea->type])) return CG_ERROR;

         /* Area_t/DataArray_t */
            for (n=0; n<bcarea->narrays; n++)
                if (cgi_write_array(bcarea->id, &bcarea->array[n])) return CG_ERROR;

         /* Area_t/UserDefinedData_t */
            for (n=0; n<bcarea->nuser_data; n++)
                if (cgi_write_user_data(bcarea->id, &bcarea->user_data[n])) return CG_ERROR;
        }
    }

     /* UserDefinedData_t */
    for (n=0; n<bprop->nuser_data; n++)
        if (cgi_write_user_data(bprop->id, &bprop->user_data[n])) return CG_ERROR;

    return CG_OK;
}

int cgi_write_dataset(double parent_id, const char *label, cgns_dataset *dataset)
{
    cgsize_t dim_vals;
    int n;
    double dummy_id;

    if (dataset->link) {
        return cgi_write_link(parent_id, dataset->name,
            dataset->link, &dataset->id);
    }

     /* BCDataSet_t */
    dim_vals= (cgsize_t)strlen(BCTypeName[dataset->type]);
    if (cgi_new_node(parent_id, dataset->name, label, &dataset->id,
        "C1", 1, &dim_vals, (void *)BCTypeName[dataset->type])) return CG_ERROR;

     /* DirichletData */
    if (dataset->dirichlet) {
        if (dataset->dirichlet->link) {
            if (cgi_write_link(dataset->id, "DirichletData",
                dataset->dirichlet->link, &dataset->dirichlet->id))
                return CG_ERROR;
        }
        else {
            if (cgi_new_node(dataset->id, "DirichletData", "BCData_t",
                &dataset->dirichlet->id, "MT", 0, 0, 0)) return CG_ERROR;
            if (cgi_write_bcdata(dataset->dirichlet->id, dataset->dirichlet))
                return CG_ERROR;
        }
    }

     /* NeumannData */
    if (dataset->neumann) {
        if (dataset->neumann->link) {
            if (cgi_write_link(dataset->id, "NeumannData",
                dataset->neumann->link, &dataset->neumann->id))
                return CG_ERROR;
        }
        else {
            if (cgi_new_node(dataset->id, "NeumannData", "BCData_t",
                &dataset->neumann->id, "MT", 0, 0, 0)) return CG_ERROR;
            if (cgi_write_bcdata(dataset->neumann->id, dataset->neumann))
                return CG_ERROR;
        }
    }

     /* Descriptor_t */
    for (n=0; n<dataset->ndescr; n++)
        if (cgi_write_descr(dataset->id, &dataset->descr[n])) return CG_ERROR;

     /* ReferenceState_t */
    if (dataset->state &&
        cgi_write_state(dataset->id, dataset->state)) return CG_ERROR;

     /* DataClass_t */
    if (dataset->data_class &&
        cgi_write_dataclass(dataset->id, dataset->data_class)) return CG_ERROR;

     /* DimensionalUnits_t */
    if (dataset->units &&
        cgi_write_units(dataset->id, dataset->units)) return CG_ERROR;

     /* UserDefinedData_t */
    for (n=0; n<dataset->nuser_data; n++)
        if (cgi_write_user_data(dataset->id, &dataset->user_data[n])) return CG_ERROR;

    /* GridLocation_t */
    if (dataset->location != CGNS_ENUMV( Vertex )) {
        dim_vals = (cgsize_t)strlen(GridLocationName[dataset->location]);
        if (cgi_new_node(dataset->id, "GridLocation", "GridLocation_t",
                         &dummy_id, "C1", 1, &dim_vals,
                         (void *)GridLocationName[dataset->location]))
            return CG_ERROR;
    }

    /* PointRange, PointList:  Move node to its final position */
    if (dataset->ptset) {
     /* Move node to its final position */
        if (cgi_move_node(cg->rootid, dataset->ptset->id, dataset->id,
            PointSetTypeName[dataset->ptset->type])) return CG_ERROR;
    }

    return CG_OK;
}

int cgi_write_bcdata(double bcdata_id, cgns_bcdata *bcdata)
{
    int n;

     /* DataArray_t */
    for (n=0; n<bcdata->narrays; n++)
        if (cgi_write_array(bcdata_id, &bcdata->array[n])) return CG_ERROR;

     /* Descriptor_t */
    for (n=0; n<bcdata->ndescr; n++)
        if (cgi_write_descr(bcdata_id, &bcdata->descr[n])) return CG_ERROR;

     /* DataClass_t */
    if (bcdata->data_class &&
        cgi_write_dataclass(bcdata->id, bcdata->data_class)) return CG_ERROR;

     /* DimensionalUnits_t */
    if (bcdata->units &&
        cgi_write_units(bcdata->id, bcdata->units)) return CG_ERROR;

     /* UserDefinedData_t */
    for (n=0; n<bcdata->nuser_data; n++)
        if (cgi_write_user_data(bcdata->id, &bcdata->user_data[n])) return CG_ERROR;

    return CG_OK;
}

int cgi_write_ptset(double parent_id, char *name, cgns_ptset *ptset,
                    int ndim, void *ptset_ptr)
{
    cgsize_t dim_vals[12];
    int num_dim;
    char_33 label;
    int HDF5storage_type_original = HDF5storage_type;

    if (ptset->link) {
        return cgi_write_link(parent_id, name, ptset->link, &ptset->id);
    }

     /* Set label */
    if (ptset->type == CGNS_ENUMV(PointRange) ||
        ptset->type == CGNS_ENUMV(ElementRange) ||
        ptset->type == CGNS_ENUMV(PointRangeDonor))
         strcpy(label,"IndexRange_t");
    else strcpy(label,"IndexArray_t");

     /* Dimension vector */
    dim_vals[0]=ndim;
    dim_vals[1]=ptset->npts;
    num_dim = 2;

    // PointLists should be contiguous for parallel reading/writing
    if (ptset->type == CGNS_ENUMV(PointList) ||
        ptset->type == CGNS_ENUMV(PointListDonor) ||
        ptset->type == CGNS_ENUMV(ElementList) ||
        ptset->type == CGNS_ENUMV(CellListDonor)) {
        HDF5storage_type = CG_CONTIGUOUS;
    }

     /* Create the node */
    if (cgi_new_node(parent_id, name, label, &ptset->id,
        ptset->data_type, num_dim, dim_vals, ptset_ptr)) return CG_ERROR;

    HDF5storage_type = HDF5storage_type_original;
    return CG_OK;
}

int cgi_write_equations(double parent_id, cgns_equations *equations)
{
    int n;
    cgsize_t dim_vals;
    double dummy_id;
    cgns_governing *governing;

    if (equations->link) {
        return cgi_write_link(parent_id, "FlowEquationSet",
            equations->link, &equations->id);
    }

     /* FlowEquationSet_t */
    if (cgi_new_node(parent_id, "FlowEquationSet", "FlowEquationSet_t",
        &equations->id, "MT", 0, 0, 0)) return CG_ERROR;

     /* EquationDimension */
    if (equations->equation_dim) {
        dim_vals=1;
        if (cgi_new_node(equations->id, "EquationDimension", "\"int\"",
            &dummy_id, "I4", 1, &dim_vals, (void *)&equations->equation_dim))
            return CG_ERROR;
    }

     /* GoverningEquations_t */
    if (equations->governing) {
        governing = equations->governing;
        if (governing->link) {
            if (cgi_write_link(equations->id, "GoverningEquations",
                governing->link, &governing->id)) return CG_ERROR;
        }
        else {
            dim_vals = (cgsize_t)strlen(GoverningEquationsTypeName[governing->type]);
            if (cgi_new_node(equations->id, "GoverningEquations",
                "GoverningEquations_t", &governing->id, "C1", 1, &dim_vals,
                GoverningEquationsTypeName[governing->type])) return CG_ERROR;

         /* Descriptor_t */
            for (n=0; n<governing->ndescr; n++)
                if (cgi_write_descr(governing->id, &governing->descr[n])) return CG_ERROR;

         /* DiffusionModel */
            if (governing->diffusion_model) {
                dim_vals=governing->dim_vals;
                if (cgi_new_node(governing->id, "DiffusionModel",
                    "\"int[1+...+IndexDimension]\"", &dummy_id, "I4", 1,
                    &dim_vals, (void *)governing->diffusion_model)) return CG_ERROR;
            }

         /* UserDefinedData_t */
            for (n=0; n<governing->nuser_data; n++)
                if (cgi_write_user_data(governing->id, &governing->user_data[n])) return CG_ERROR;
        }
    }

     /* GasModel_t */
    if (equations->gas &&
        cgi_write_model(equations->id, equations->gas)) return CG_ERROR;

     /* ViscosityModel_t */
    if (equations->visc &&
        cgi_write_model(equations->id, equations->visc)) return CG_ERROR;

     /* ThermalConductivityModel_t */
    if (equations->conduct &&
        cgi_write_model(equations->id, equations->conduct)) return CG_ERROR;

     /* TurbulenceClosure_t */
    if (equations->closure &&
        cgi_write_model(equations->id, equations->closure)) return CG_ERROR;

     /* TurbulenceModel_t */
    if (equations->turbulence) {
        if (cgi_write_model(equations->id, equations->turbulence)) return CG_ERROR;

     /* DiffusionModel */
        if (equations->turbulence->diffusion_model) {
            dim_vals=equations->turbulence->dim_vals;
            if (cgi_new_node(equations->turbulence->id, "DiffusionModel",
                "\"int[1+...+IndexDimension]\"", &dummy_id, "I4", 1, &dim_vals,
                (void *) equations->turbulence->diffusion_model)) return CG_ERROR;
        }
    }

      /* ThermalRelaxationModel_t */
    if (equations->relaxation &&
        cgi_write_model(equations->id, equations->relaxation)) return CG_ERROR;

      /* ChemicalKineticsModel_t */
    if (equations->chemkin &&
        cgi_write_model(equations->id, equations->chemkin)) return CG_ERROR;

     /* Descriptor_t */
    for (n=0; n<equations->ndescr; n++)
        if (cgi_write_descr(equations->id, &equations->descr[n])) return CG_ERROR;

     /* DataClass_t */
    if (equations->data_class &&
        cgi_write_dataclass(equations->id, equations->data_class)) return CG_ERROR;

     /* DimensionalUnits_t */
    if (equations->units &&
        cgi_write_units(equations->id, equations->units)) return CG_ERROR;

     /* UserDefinedData_t */
    for (n=0; n<equations->nuser_data; n++)
        if (cgi_write_user_data(equations->id, &equations->user_data[n])) return CG_ERROR;

      /* EMElectricFieldModel_t */
    if (equations->elecfield &&
        cgi_write_model(equations->id, equations->elecfield)) return CG_ERROR;

      /* EMMagneticFieldModel_t */
    if (equations->magnfield &&
        cgi_write_model(equations->id, equations->magnfield)) return CG_ERROR;

      /* EMConductivityModel_t */
    if (equations->emconduct &&
        cgi_write_model(equations->id, equations->emconduct)) return CG_ERROR;

    return CG_OK;
}

int cgi_write_model(double parent_id, cgns_model *model)
{
    int n;
    cgsize_t dim_vals;
    char_33 label;

    if (model->link) {
        return cgi_write_link(parent_id, model->name,
            model->link, &model->id);
    }

     /* xModel_t */
    sprintf(label,"%.30s_t",model->name);
    dim_vals = (cgsize_t)strlen(ModelTypeName[model->type]);

    if (cgi_new_node(parent_id, model->name, label, &model->id,
        "C1", 1, &dim_vals, ModelTypeName[model->type])) return CG_ERROR;

     /* Descriptor_t */
    for (n=0; n<model->ndescr; n++)
        if (cgi_write_descr(model->id, &model->descr[n])) return CG_ERROR;

     /* DataClass_t */
    if (model->data_class &&
        cgi_write_dataclass(model->id, model->data_class)) return CG_ERROR;

     /* DimensionalUnits_t */
    if (model->units &&
        cgi_write_units(model->id, model->units)) return CG_ERROR;

     /* DataArray */
    for (n=0; n<model->narrays; n++)
        if (cgi_write_array(model->id, &model->array[n])) return CG_ERROR;

     /* UserDefinedData_t */
    for (n=0; n<model->nuser_data; n++)
        if (cgi_write_user_data(model->id, &model->user_data[n])) return CG_ERROR;

    return CG_OK;
}

int cgi_write_state(double parent_id, cgns_state *state)
{
    int n;

    if (state->link) {
        return cgi_write_link(parent_id, "ReferenceState",
            state->link, &state->id);
    }

     /* ReferenceState_t */
    if (cgi_new_node(parent_id, "ReferenceState", "ReferenceState_t",
        &state->id, "MT", 0, 0, 0)) return CG_ERROR;

     /* Descriptor_t */
    for (n=0; n<state->ndescr; n++)
        if (cgi_write_descr(state->id, &state->descr[n])) return CG_ERROR;

     /* ReferenceStateDescription */
    if (state->StateDescription &&
        cgi_write_descr(state->id, state->StateDescription)) return CG_ERROR;

     /* DataClass_t */
    if (state->data_class &&
        cgi_write_dataclass(state->id, state->data_class)) return CG_ERROR;

     /* DimensionalUnits_t */
    if (state->units &&
        cgi_write_units(state->id, state->units)) return CG_ERROR;

     /* DataArray */
    for (n=0; n<state->narrays; n++)
        if (cgi_write_array(state->id, &state->array[n])) return CG_ERROR;

     /* UserDefinedData_t */
    for (n=0; n<state->nuser_data; n++)
        if (cgi_write_user_data(state->id, &state->user_data[n])) return CG_ERROR;

    return CG_OK;
}

int cgi_write_gravity(double parent_id, cgns_gravity *gravity)
{
    int n;

    if (gravity->link) {
        return cgi_write_link(parent_id, "Gravity",
            gravity->link, &gravity->id);
    }

     /* Gravity_t */
    if (cgi_new_node(parent_id, "Gravity", "Gravity_t",
        &gravity->id, "MT", 0, 0, 0)) return CG_ERROR;

     /* Descriptor_t */
    for (n=0; n<gravity->ndescr; n++)
        if (cgi_write_descr(gravity->id, &gravity->descr[n])) return CG_ERROR;

     /* DataClass_t */
    if (gravity->data_class &&
        cgi_write_dataclass(gravity->id, gravity->data_class)) return CG_ERROR;

     /* DimensionalUnits_t */
    if (gravity->units &&
        cgi_write_units(gravity->id, gravity->units)) return CG_ERROR;

     /* DataArray */
    if (gravity->vector && cgi_write_array(gravity->id, gravity->vector)) return CG_ERROR;

     /* UserDefinedData_t */
    for (n=0; n<gravity->nuser_data; n++)
        if (cgi_write_user_data(gravity->id, &gravity->user_data[n])) return CG_ERROR;

    return CG_OK;
}

int cgi_write_axisym(double parent_id, cgns_axisym *axisym)
{
    int n;

    if (axisym->link) {
        return cgi_write_link(parent_id, "Axisymmetry",
            axisym->link, &axisym->id);
    }

     /* Axisymmetry_t */
    if (cgi_new_node(parent_id, "Axisymmetry", "Axisymmetry_t",
        &axisym->id, "MT", 0, 0, 0)) return CG_ERROR;

     /* Descriptor_t */
    for (n=0; n<axisym->ndescr; n++)
        if (cgi_write_descr(axisym->id, &axisym->descr[n])) return CG_ERROR;

     /* DataClass_t */
    if (axisym->data_class &&
        cgi_write_dataclass(axisym->id, axisym->data_class)) return CG_ERROR;

     /* DimensionalUnits_t */
    if (axisym->units &&
        cgi_write_units(axisym->id, axisym->units)) return CG_ERROR;

     /* DataArray */
    for (n=0; n<axisym->narrays; n++)
        if (cgi_write_array(axisym->id, &axisym->array[n])) return CG_ERROR;

     /* UserDefinedData_t */
    for (n=0; n<axisym->nuser_data; n++)
        if (cgi_write_user_data(axisym->id, &axisym->user_data[n])) return CG_ERROR;

    return CG_OK;
}

int cgi_write_rotating(double parent_id, cgns_rotating *rotating)
{
    int n;

    if (rotating->link) {
        return cgi_write_link(parent_id, "RotatingCoordinates",
            rotating->link, &rotating->id);
    }

     /* RotatingCoordinates_t */
    if (cgi_new_node(parent_id, "RotatingCoordinates", "RotatingCoordinates_t",
        &rotating->id, "MT", 0, 0, 0)) return CG_ERROR;

     /* Descriptor_t */
    for (n=0; n<rotating->ndescr; n++)
        if (cgi_write_descr(rotating->id, &rotating->descr[n])) return CG_ERROR;

     /* DataClass_t */
    if (rotating->data_class &&
        cgi_write_dataclass(rotating->id, rotating->data_class)) return CG_ERROR;

     /* DimensionalUnits_t */
    if (rotating->units &&
        cgi_write_units(rotating->id, rotating->units)) return CG_ERROR;

     /* DataArray */
    for (n=0; n<rotating->narrays; n++)
        if (cgi_write_array(rotating->id, &rotating->array[n])) return CG_ERROR;

     /* UserDefinedData_t */
    for (n=0; n<rotating->nuser_data; n++)
        if (cgi_write_user_data(rotating->id, &rotating->user_data[n])) return CG_ERROR;

    return CG_OK;
}

int cgi_write_converg(double parent_id, cgns_converg *converg)
{
    int n;
    cgsize_t dim_vals;

    if (converg->link) {
        return cgi_write_link(parent_id, converg->name,
            converg->link, &converg->id);
    }

     /* ConvergenceHistory_t */
    dim_vals = 1;
    if (cgi_new_node(parent_id, converg->name, "ConvergenceHistory_t",
        &converg->id, "I4", 1, &dim_vals, (void *)&converg->iterations)) return CG_ERROR;

     /* Descriptor_t */
    for (n=0; n<converg->ndescr; n++)
        if (cgi_write_descr(converg->id, &converg->descr[n])) return CG_ERROR;

     /* NormDefinitions */
    if (converg->NormDefinitions &&
        cgi_write_descr(converg->id, converg->NormDefinitions)) return CG_ERROR;

     /* DataClass_t */
    if (converg->data_class &&
        cgi_write_dataclass(converg->id, converg->data_class)) return CG_ERROR;

     /* DimensionalUnits_t */
    if (converg->units &&
        cgi_write_units(converg->id, converg->units)) return CG_ERROR;

     /* DataArray */
    for (n=0; n<converg->narrays; n++)
        if (cgi_write_array(converg->id, &converg->array[n])) return CG_ERROR;

     /* UserDefinedData_t */
    for (n=0; n<converg->nuser_data; n++)
        if (cgi_write_user_data(converg->id, &converg->user_data[n])) return CG_ERROR;

    return CG_OK;
}

int cgi_write_discrete(double parent_id, cgns_discrete *discrete)
{
    int n;
    cgsize_t dim_vals;
    double dummy_id;

    if (discrete->link) {
        return cgi_write_link(parent_id, discrete->name,
            discrete->link, &discrete->id);
    }

     /* DiscreteData_t */
    if (cgi_new_node(parent_id, discrete->name, "DiscreteData_t",
        &discrete->id, "MT", 0, 0, 0)) return CG_ERROR;

     /* GridLocation_t */
    if (discrete->location != CGNS_ENUMV( Vertex )) {
        dim_vals = (cgsize_t)strlen(GridLocationName[discrete->location]);
        if (cgi_new_node(discrete->id, "GridLocation", "GridLocation_t", &dummy_id,
            "C1", 1, &dim_vals, (void *)GridLocationName[discrete->location])) return CG_ERROR;
    }

     /* Rind_t */
    if (cgi_write_rind(discrete->id, discrete->rind_planes, Idim)) return CG_ERROR;

     /* Descriptor_t */
    for (n=0; n<discrete->ndescr; n++)
        if (cgi_write_descr(discrete->id, &discrete->descr[n])) return CG_ERROR;

     /* DataClass_t */
    if (discrete->data_class &&
        cgi_write_dataclass(discrete->id, discrete->data_class)) return CG_ERROR;

     /* DimensionalUnits_t */
    if (discrete->units &&
        cgi_write_units(discrete->id, discrete->units)) return CG_ERROR;

     /* DataArray_t */
    for (n=0; n<discrete->narrays; n++)
        if (cgi_write_array(discrete->id, &discrete->array[n])) return CG_ERROR;

     /* UserDefinedData_t */
    for (n=0; n<discrete->nuser_data; n++)
        if (cgi_write_user_data(discrete->id, &discrete->user_data[n])) return CG_ERROR;

    return CG_OK;
}

int cgi_write_integral(double parent_id, cgns_integral *integral)
{
    int n;

    if (integral->link) {
        return cgi_write_link(parent_id, integral->name,
            integral->link, &integral->id);
    }

     /* IntegralData_t */
    if (cgi_new_node(parent_id, integral->name, "IntegralData_t",
        &integral->id, "MT", 0, 0, 0)) return CG_ERROR;

     /* Descriptor_t */
    for (n=0; n<integral->ndescr; n++)
        if (cgi_write_descr(integral->id, &integral->descr[n])) return CG_ERROR;

     /* DataClass_t */
    if (integral->data_class &&
        cgi_write_dataclass(integral->id, integral->data_class)) return CG_ERROR;

     /* DimensionalUnits_t */
    if (integral->units &&
        cgi_write_units(integral->id, integral->units)) return CG_ERROR;

     /* DataArray_t */
    for (n=0; n<integral->narrays; n++)
        if (cgi_write_array(integral->id, &integral->array[n])) return CG_ERROR;

     /* UserDefinedData_t */
    for (n=0; n<integral->nuser_data; n++)
        if (cgi_write_user_data(integral->id, &integral->user_data[n])) return CG_ERROR;

    return CG_OK;
}

int cgi_write_rmotion(double parent_id, cgns_rmotion *rmotion)
{
    int n;
    cgsize_t dim_vals;

    if (rmotion->link) {
        return cgi_write_link(parent_id, rmotion->name,
            rmotion->link, &rmotion->id);
    }

     /* RigidGridMotion_t Name and RigidGridMotionType_t */
    dim_vals=(cgsize_t)strlen(RigidGridMotionTypeName[rmotion->type]);
    if (cgi_new_node(parent_id, rmotion->name, "RigidGridMotion_t", &rmotion->id,
        "C1", 1, &dim_vals, (void *)RigidGridMotionTypeName[rmotion->type])) return CG_ERROR;

     /* Descriptor_t */

    for (n=0; n<rmotion->ndescr; n++)
        if (cgi_write_descr(rmotion->id, &rmotion->descr[n])) return CG_ERROR;

     /* DataClass_t */
    if (rmotion->data_class &&
        cgi_write_dataclass(rmotion->id, rmotion->data_class)) return CG_ERROR;

     /* DimensionalUnits_t */
    if (rmotion->units &&
        cgi_write_units(rmotion->id, rmotion->units)) return CG_ERROR;

     /* DataArray_t */
    for (n=0; n<rmotion->narrays; n++)
        if (cgi_write_array(rmotion->id, &rmotion->array[n])) return CG_ERROR;

     /* UserDefinedData_t */
    for (n=0; n<rmotion->nuser_data; n++)
        if (cgi_write_user_data(rmotion->id, &rmotion->user_data[n])) return CG_ERROR;

    return CG_OK;
}

int cgi_write_amotion(double parent_id, cgns_amotion *amotion)
{
    int n;
    cgsize_t dim_vals;
    double dummy_id;

    if (amotion->link) {
        return cgi_write_link(parent_id, amotion->name,
            amotion->link, &amotion->id);
    }

     /* ArbitraryGridMotion_t Name and ArbitraryGridMotionType_t */
    dim_vals=(cgsize_t)strlen(ArbitraryGridMotionTypeName[amotion->type]);
    if (cgi_new_node(parent_id, amotion->name, "ArbitraryGridMotion_t", &amotion->id,
        "C1", 1, &dim_vals, (void *)ArbitraryGridMotionTypeName[amotion->type])) return CG_ERROR;

     /* Descriptor_t */
    for (n=0; n<amotion->ndescr; n++)
        if (cgi_write_descr(amotion->id, &amotion->descr[n])) return CG_ERROR;

     /* GridLocation_t */
    if (amotion->location != CGNS_ENUMV( Vertex )) {
        dim_vals = (cgsize_t)strlen(GridLocationName[amotion->location]);
        if (cgi_new_node(amotion->id, "GridLocation", "GridLocation_t", &dummy_id,
            "C1", 1, &dim_vals, (void *)GridLocationName[amotion->location])) return CG_ERROR;
    }

     /* Rind_t */
    if (cgi_write_rind(amotion->id, amotion->rind_planes, Idim)) return CG_ERROR;

     /* DataClass_t */
    if (amotion->data_class &&
        cgi_write_dataclass(amotion->id, amotion->data_class)) return CG_ERROR;

     /* DimensionalUnits_t */
    if (amotion->units &&
        cgi_write_units(amotion->id, amotion->units)) return CG_ERROR;

     /* DataArray_t */
    for (n=0; n<amotion->narrays; n++)
        if (cgi_write_array(amotion->id, &amotion->array[n])) return CG_ERROR;

     /* UserDefinedData_t */
    for (n=0; n<amotion->nuser_data; n++)
        if (cgi_write_user_data(amotion->id, &amotion->user_data[n])) return CG_ERROR;

    return CG_OK;
}

int cgi_write_biter(double parent_id, cgns_biter *biter)
{
    int n;
    cgsize_t dim_vals;

    if (biter->link) {
        return cgi_write_link(parent_id, biter->name,
            biter->link, &biter->id);
    }

     /* BaseIterativeData_t name and NumberOfSteps */
    dim_vals=1;
    if (cgi_new_node(parent_id, biter->name, "BaseIterativeData_t",
        &biter->id, "I4", 1,  &dim_vals, (void *)&biter->nsteps)) return CG_ERROR;

     /* Descriptor_t */
    for (n=0; n<biter->ndescr; n++)
        if (cgi_write_descr(biter->id, &biter->descr[n])) return CG_ERROR;

     /* DataClass_t */
    if (biter->data_class &&
        cgi_write_dataclass(biter->id, biter->data_class)) return CG_ERROR;

     /* DimensionalUnits_t */
    if (biter->units &&
        cgi_write_units(biter->id, biter->units)) return CG_ERROR;

     /* DataArray_t */
    for (n=0; n<biter->narrays; n++)
        if (cgi_write_array(biter->id, &biter->array[n])) return CG_ERROR;

     /* UserDefinedData_t */
    for (n=0; n<biter->nuser_data; n++)
        if (cgi_write_user_data(biter->id, &biter->user_data[n])) return CG_ERROR;

    return CG_OK;
}

int cgi_write_ziter(double parent_id, cgns_ziter *ziter)
{
    int n;

    if (ziter->link) {
        return cgi_write_link(parent_id, ziter->name,
            ziter->link, &ziter->id);
    }

     /* ZoneIterativeData_t name */
    if (cgi_new_node(parent_id, ziter->name, "ZoneIterativeData_t",
        &ziter->id, "MT", 0, 0, 0)) return CG_ERROR;

     /* Descriptor_t */
    for (n=0; n<ziter->ndescr; n++)
        if (cgi_write_descr(ziter->id, &ziter->descr[n])) return CG_ERROR;

     /* DataClass_t */
    if (ziter->data_class &&
        cgi_write_dataclass(ziter->id, ziter->data_class)) return CG_ERROR;

     /* DimensionalUnits_t */
    if (ziter->units &&
        cgi_write_units(ziter->id, ziter->units)) return CG_ERROR;

     /* DataArray_t */
    for (n=0; n<ziter->narrays; n++)
        if (cgi_write_array(ziter->id, &ziter->array[n])) return CG_ERROR;

     /* UserDefinedData_t */
    for (n=0; n<ziter->nuser_data; n++)
        if (cgi_write_user_data(ziter->id, &ziter->user_data[n])) return CG_ERROR;

    return CG_OK;
}

int cgi_write_array(double parent_id, cgns_array *array)
{
    int n;
    cgsize_t dim_vals;
    double dummy_id;

    HDF5storage_type = CG_CONTIGUOUS;

    if (array->link) {
        return cgi_write_link(parent_id, array->name,
            array->link, &array->id);
    }

    if (cgi_new_node(parent_id, array->name, "DataArray_t", &array->id,
        array->data_type, array->data_dim, array->dim_vals, array->data))
        return CG_ERROR;

     /* DimensionalExponents_t */
    if (array->exponents &&
        cgi_write_exponents(array->id, array->exponents)) return CG_ERROR;

     /* DataConversion_t */
    if (array->convert) {
        dim_vals=2;
        if (cgi_new_node(array->id, "DataConversion", "DataConversion_t",
            &array->convert->id, array->convert->data_type, 1, &dim_vals,
            array->convert->data)) return CG_ERROR;
    }

     /* DataClass_t */
    if (array->data_class &&
        cgi_write_dataclass(array->id, array->data_class)) return CG_ERROR;

     /* Descriptor_t */
    for (n=0; n<array->ndescr; n++)
        if (cgi_write_descr(array->id, &array->descr[n])) return CG_ERROR;

     /* DimensionalUnits_t */
    if (array->units &&
        cgi_write_units(array->id, array->units)) return CG_ERROR;

    /* ElementRange */
    dim_vals = 2;
    if(array->range[0] != 0 && array->range[1] != 0)
        if (cgi_new_node(array->id, "ArrayDataRange", "IndexRange_t",
                         &dummy_id, "I4", 1, &dim_vals, array->range))
            return CG_ERROR;

    HDF5storage_type = CG_COMPACT;

    return CG_OK;
}

int cgi_write_rind(double parent_id, int *rind_planes, int index_dim)
{
    int n;
    cgsize_t dim_vals;
    double dummy_id;

     /* write Rind only if different from the default (6*0) */
    if (rind_planes==0) return CG_OK;
    for (n=0; n<2*index_dim; n++) {
        if (rind_planes[n]!=0) {
            dim_vals=2*index_dim;
            if (cgi_new_node(parent_id, "Rind", "Rind_t", &dummy_id,
                "I4", 1, &dim_vals, (void *)rind_planes)) return CG_ERROR;
            return CG_OK;
        }
    }
    return CG_OK;
}

int cgi_write_units(double parent_id, cgns_units *units)
{
    char *string_data;
    cgsize_t dim_vals[2];

    if (units->link) {
        return cgi_write_link(parent_id, "DimensionalUnits",
            units->link, &units->id);
    }

    string_data = (char *) malloc ((32*5+1)*sizeof(char));
    if (string_data == NULL) {
        cgi_error("Error allocating memory in cgi_write_units.");
        return CG_ERROR;
    }
    sprintf(string_data,"%-32s%-32s%-32s%-32s%-32s",MassUnitsName[units->mass],
        LengthUnitsName[units->length], TimeUnitsName[units->time],
        TemperatureUnitsName[units->temperature], AngleUnitsName[units->angle]);

    dim_vals[0]=32;
    dim_vals[1]=5;

    if (cgi_new_node(parent_id, "DimensionalUnits", "DimensionalUnits_t",
        &units->id, "C1", 2, dim_vals, (void *)string_data)) return CG_ERROR;

    if (units->nunits == 8) {
        double dummy_id;
        sprintf(string_data, "%-32s%-32s%-32s",
            ElectricCurrentUnitsName[units->current],
            SubstanceAmountUnitsName[units->amount],
            LuminousIntensityUnitsName[units->intensity]);
        dim_vals[1]=3;
        if (cgi_new_node(units->id, "AdditionalUnits", "AdditionalUnits_t",
            &dummy_id, "C1", 2, dim_vals, (void *)string_data)) return CG_ERROR;
    }

    CGNS_FREE(string_data);

    return CG_OK;
}

int cgi_write_exponents(double parent_id, cgns_exponent *exponent)
{
    cgsize_t dim_vals = 5;

    if (cgi_new_node(parent_id, "DimensionalExponents",
        "DimensionalExponents_t", &exponent->id,
        exponent->data_type, 1, &dim_vals, exponent->data)) return CG_ERROR;
    if (exponent->nexps == 8) {
        double dummy_id;
        void *data;
        if (0 == strcmp(exponent->data_type,"R4"))
            data = (void *)((float *)exponent->data + 5);
        else
            data = (void *)((double *)exponent->data + 5);
        dim_vals = 3;
        if (cgi_new_node(exponent->id, "AdditionalExponents",
            "AdditionalExponents_t", &dummy_id,
            exponent->data_type, 1, &dim_vals, data)) return CG_ERROR;
    }
    return CG_OK;
}

int cgi_write_dataclass(double parent_id, CGNS_ENUMV(DataClass_t) data_class)
{
    cgsize_t dim_vals;
    double dummy_id;

    dim_vals=(cgsize_t)strlen(DataClassName[data_class]);
    if (cgi_new_node(parent_id, "DataClass", "DataClass_t", &dummy_id,
        "C1", 1, &dim_vals, (void *)DataClassName[data_class])) return CG_ERROR;

    return CG_OK;
}

int cgi_write_descr(double parent_id, cgns_descr *descr)
{
    cgsize_t dim_vals;

    if (descr->link) {
        return cgi_write_link(parent_id, descr->name,
            descr->link, &descr->id);
    }

    dim_vals=(cgsize_t)strlen(descr->text);
    if (cgi_new_node(parent_id, descr->name, "Descriptor_t",
        &descr->id, "C1", 1, &dim_vals, (void *)descr->text)) return CG_ERROR;

    return CG_OK;
}

int cgi_write_ordinal(double parent_id, int ordinal)
{
    cgsize_t dim_vals;
    double dummy_id;

    dim_vals=1;
    if (cgi_new_node(parent_id, "Ordinal", "Ordinal_t", &dummy_id,
        "I4", 1, &dim_vals, (void *)&ordinal)) return CG_ERROR;

    return CG_OK;
}

int cgi_write_user_data(double parent_id, cgns_user_data *user_data)
{
    int n;
    cgsize_t dim_vals;
    double dummy_id;

    if (user_data->link) {
        return cgi_write_link(parent_id, user_data->name,
            user_data->link, &user_data->id);
    }

     /* UserDefinedData_t */
    if (cgi_new_node(parent_id, user_data->name, "UserDefinedData_t",
        &user_data->id, "MT", 0, 0, 0)) return CG_ERROR;

     /* Descriptor_t */
    for (n=0; n<user_data->ndescr; n++)
        if (cgi_write_descr(user_data->id, &user_data->descr[n])) return CG_ERROR;

     /* DataClass_t */
    if (user_data->data_class &&
        cgi_write_dataclass(user_data->id, user_data->data_class)) return CG_ERROR;

     /* DimensionalUnits_t */
    if (user_data->units &&
        cgi_write_units(user_data->id, user_data->units)) return CG_ERROR;

     /* DataArray_t */
    for (n=0; n<user_data->narrays; n++)
        if (cgi_write_array(user_data->id, &user_data->array[n])) return CG_ERROR;

    /* GridLocation_t */
    if (user_data->location != CGNS_ENUMV( Vertex )) {
        dim_vals = (cgsize_t)strlen(GridLocationName[user_data->location]);
        if (cgi_new_node(user_data->id, "GridLocation", "GridLocation_t",
                         &dummy_id, "C1", 1, &dim_vals,
                         (void *)GridLocationName[user_data->location]))
            return CG_ERROR;
    }

    /* FamilyName_t */
    if (user_data->family_name[0]!='\0') {
        dim_vals = (cgsize_t)strlen(user_data->family_name);
        if (cgi_new_node(user_data->id, "FamilyName", "FamilyName_t",
                         &dummy_id, "C1", 1, &dim_vals,
                         (void *)user_data->family_name))
            return CG_ERROR;
    }

    /* CPEX 0034 */
    for (n = 0; n < user_data->nfamname; n++) {
        dim_vals = (cgsize_t)strlen(user_data->famname[n].family);
        if (cgi_new_node(user_data->id, user_data->famname[n].name,
            "AdditionalFamilyName_t", &dummy_id, "C1", 1, &dim_vals,
            (void *)user_data->famname[n].family)) return CG_ERROR;
    }

    /* Ordinal_t */
    if (user_data->ordinal &&
        cgi_write_ordinal(user_data->id, user_data->ordinal)) return CG_ERROR;

    /* PointRange, PointList:  Move node to its final position */
    if (user_data->ptset) {
     /* Move node to its final position */
        if (cgi_move_node(cg->rootid, user_data->ptset->id, user_data->id,
            PointSetTypeName[user_data->ptset->type])) return CG_ERROR;
    }

    /* UserDefinedData_t */
    for (n=0; n < user_data->nuser_data; n++)
        if (cgi_write_user_data(user_data->id, &user_data->user_data[n]))
            return CG_ERROR;

    return CG_OK;
}

int cgi_write_link(double parent_id, char *name, cgns_link *link, double *id)
{
    if (cgio_create_link(cg->cgio, parent_id, name,
            link->filename, link->name_in_file, id)) {
        cg_io_error("cgio_create_link");
        return CG_ERROR;
    }
    (cg->added)++;
    return CG_OK;
}

int cgi_write_particle(double parent_id, cgns_pzone *pzone)
{
    int n;
    cgsize_t dim_vals[1];
    double dummy_id;

    if (pzone->link) {
        return cgi_write_link(parent_id, pzone->name, pzone->link, &pzone->id);
    }

     /* Create the ParticleZone_t nodes */
    dim_vals[0]= 1;
    if (cgi_new_node(parent_id, pzone->name, "ParticleZone_t", &pzone->id,
        CG_SIZE_DATATYPE, 1, dim_vals, &pzone->nparticles)) return CG_ERROR;

     /* ParticleCoordinates_t */
    for (n=0; n<pzone->npcoor; n++)
        if (cgi_write_pcoor(pzone->id, &pzone->pcoor[n])) return CG_ERROR;

     /* FamilyName_t */
    if (pzone->family_name[0]!='\0') {
        dim_vals[0] = (cgsize_t)strlen(pzone->family_name);
        if (cgi_new_node(pzone->id, "FamilyName", "FamilyName_t", &dummy_id, "C1",
            1, dim_vals, (void *)pzone->family_name)) return CG_ERROR;
    }

    /* CPEX 0034 */
    for (n = 0; n < pzone->nfamname; n++) {
        dim_vals[0] = (cgsize_t)strlen(pzone->famname[n].family);
        if (cgi_new_node(pzone->id, pzone->famname[n].name, "AdditionalFamilyName_t",
            &dummy_id, "C1", 1, dim_vals, (void *)pzone->famname[n].family)) return CG_ERROR;
    }

     /* Descriptor_t */
    for (n=0; n<pzone->ndescr; n++)
        if (cgi_write_descr(pzone->id, &pzone->descr[n])) return CG_ERROR;

     /* DataClass_t */
    if (pzone->data_class && cgi_write_dataclass(pzone->id, pzone->data_class))
        return CG_ERROR;

     /* DimensionalUnits_t */
    if (pzone->units && cgi_write_units(pzone->id, pzone->units))
        return CG_ERROR;

     /* IntegralData_t */
    for (n=0; n<pzone->nintegrals; n++)
        if (cgi_write_integral(pzone->id, &pzone->integral[n])) return CG_ERROR;

     /* ParticleIterativeData_t */
    if (pzone->piter && cgi_write_ziter(pzone->id, pzone->piter)) return CG_ERROR;

     /* UserDefinedData_t */
    for (n=0; n<pzone->nuser_data; n++)
        if (cgi_write_user_data(pzone->id, &pzone->user_data[n])) return CG_ERROR;

     /* ParticleSolution_t */
    for (n=0; n<pzone->nsols; n++)
        if (cgi_write_particle_sol(pzone->id, &pzone->sol[n])) return CG_ERROR;

     /* ParticleEquationSet_t */
    if (pzone->equations && cgi_write_particle_equations(pzone->id, pzone->equations))
           return CG_ERROR;


    return CG_OK;
}

int cgi_write_pcoor(double parent_id, cgns_pcoor *pcoor)
{
    int n;

    if (pcoor->link) {
        return cgi_write_link(parent_id, pcoor->name,
            pcoor->link, &pcoor->id);
    }

     /* ParticleCoordinates_t */
    if (cgi_new_node(parent_id, pcoor->name, "ParticleCoordinates_t",
        &pcoor->id, "MT", 0, 0, 0)) return CG_ERROR;

     /* Descriptor_t */
    for (n=0; n<pcoor->ndescr; n++)
        if (cgi_write_descr(pcoor->id, &pcoor->descr[n])) return CG_ERROR;

     /* DataClass_t */
    if (pcoor->data_class &&
        cgi_write_dataclass(pcoor->id, pcoor->data_class)) return CG_ERROR;

     /* DimensionalUnits_t */
    if (pcoor->units && cgi_write_units(pcoor->id, pcoor->units)) return CG_ERROR;

     /* DataArray_t */
    for (n=0; n<pcoor->ncoords; n++)
        if (cgi_write_array(pcoor->id, &pcoor->coord[n])) return CG_ERROR;

     /* UserDefinedData_t */
    for (n=0; n<pcoor->nuser_data; n++)
        if (cgi_write_user_data(pcoor->id, &pcoor->user_data[n])) return CG_ERROR;

    return CG_OK;
}

int cgi_write_particle_sol(double parent_id, cgns_psol *sol)
{
    int n;

    if (sol->link) {
        return cgi_write_link(parent_id, sol->name, sol->link, &sol->id);
    }

     /* ParticleSolution_t */
    if (cgi_new_node(parent_id, sol->name, "ParticleSolution_t",
        &sol->id, "MT", 0, 0, 0)) return CG_ERROR;

     /* Descriptor_t */
    for (n=0; n<sol->ndescr; n++)
        if (cgi_write_descr(sol->id, &sol->descr[n])) return CG_ERROR;

     /* DataClass_t */
    if (sol->data_class &&
        cgi_write_dataclass(sol->id, sol->data_class)) return CG_ERROR;

     /* DimensionalUnits_t */
    if (sol->units && cgi_write_units(sol->id, sol->units)) return CG_ERROR;

     /* DataArray_t */
    for (n=0; n<sol->nfields; n++)
        if (cgi_write_array(sol->id, &sol->field[n])) return CG_ERROR;

     /* UserDefinedData_t */
    for (n=0; n<sol->nuser_data; n++)
        if (cgi_write_user_data(sol->id, &sol->user_data[n])) return CG_ERROR;

    return CG_OK;
}

int cgi_write_piter(double parent_id, cgns_ziter *piter)
{
    int n;

    if (piter->link) {
        return cgi_write_link(parent_id, piter->name,
            piter->link, &piter->id);
    }

     /* ParticleIterativeData_t name */
    if (cgi_new_node(parent_id, piter->name, "ParticleIterativeData_t",
        &piter->id, "MT", 0, 0, 0)) return CG_ERROR;

     /* Descriptor_t */
    for (n=0; n<piter->ndescr; n++)
        if (cgi_write_descr(piter->id, &piter->descr[n])) return CG_ERROR;

     /* DataClass_t */
    if (piter->data_class &&
        cgi_write_dataclass(piter->id, piter->data_class)) return CG_ERROR;

     /* DimensionalUnits_t */
    if (piter->units &&
        cgi_write_units(piter->id, piter->units)) return CG_ERROR;

     /* DataArray_t */
    for (n=0; n<piter->narrays; n++)
        if (cgi_write_array(piter->id, &piter->array[n])) return CG_ERROR;

     /* UserDefinedData_t */
    for (n=0; n<piter->nuser_data; n++)
        if (cgi_write_user_data(piter->id, &piter->user_data[n])) return CG_ERROR;

    return CG_OK;
}

int cgi_write_particle_equations(double parent_id, cgns_pequations *equations)
{
    int n;
    cgsize_t dim_vals;
    double dummy_id;
    cgns_pgoverning *governing;

    if (equations->link) {
        return cgi_write_link(parent_id, "ParticleEquationSet",
            equations->link, &equations->id);
    }

     /* ParticleEquationSet_t */
    if (cgi_new_node(parent_id, "ParticleEquationSet", "ParticleEquationSet_t",
        &equations->id, "MT", 0, 0, 0)) return CG_ERROR;

     /* EquationDimension */
    if (equations->equation_dim) {
        dim_vals=1;
        if (cgi_new_node(equations->id, "EquationDimension", "\"int\"",
            &dummy_id, "I4", 1, &dim_vals, (void *)&equations->equation_dim))
            return CG_ERROR;
    }

     /* ParticleGoverningEquations_t */
    if (equations->governing) {
        governing = equations->governing;
        if (governing->link) {
            if (cgi_write_link(equations->id, "ParticleGoverningEquations",
                governing->link, &governing->id)) return CG_ERROR;
        }
        else {
            dim_vals = (cgsize_t)strlen(ParticleGoverningEquationsTypeName[governing->type]);
            if (cgi_new_node(equations->id, "ParticleGoverningEquations",
                "ParticleGoverningEquations_t", &governing->id, "C1", 1, &dim_vals,
                ParticleGoverningEquationsTypeName[governing->type])) return CG_ERROR;

         /* Descriptor_t */
            for (n=0; n<governing->ndescr; n++)
                if (cgi_write_descr(governing->id, &governing->descr[n])) return CG_ERROR;

         /* UserDefinedData_t */
            for (n=0; n<governing->nuser_data; n++)
                if (cgi_write_user_data(governing->id, &governing->user_data[n])) return CG_ERROR;
        }
    }

     /* ParticleCollisionModel_t */
    if (equations->collision &&
        cgi_write_particle_model(equations->id, equations->collision)) return CG_ERROR;

     /* ParticleBreakupModel_t */
    if (equations->breakup &&
        cgi_write_particle_model(equations->id, equations->breakup)) return CG_ERROR;

     /* ParticleForceModel_t */
    if (equations->force &&
        cgi_write_particle_model(equations->id, equations->force)) return CG_ERROR;

     /* ParticleWallInteractionModel_t */
    if (equations->wallinteract &&
        cgi_write_particle_model(equations->id, equations->wallinteract)) return CG_ERROR;

     /* ParticlePhaseChangeModel_t */
    if (equations->phasechange &&
        cgi_write_particle_model(equations->id, equations->phasechange)) return CG_ERROR;

     /* Descriptor_t */
    for (n=0; n<equations->ndescr; n++)
        if (cgi_write_descr(equations->id, &equations->descr[n])) return CG_ERROR;

     /* DataClass_t */
    if (equations->data_class &&
        cgi_write_dataclass(equations->id, equations->data_class)) return CG_ERROR;

     /* DimensionalUnits_t */
    if (equations->units &&
        cgi_write_units(equations->id, equations->units)) return CG_ERROR;

     /* UserDefinedData_t */
    for (n=0; n<equations->nuser_data; n++)
        if (cgi_write_user_data(equations->id, &equations->user_data[n])) return CG_ERROR;

    return CG_OK;
}

int cgi_write_particle_model(double parent_id, cgns_pmodel *model)
{
    int n;
    cgsize_t dim_vals;
    char_33 label;

    if (model->link) {
        return cgi_write_link(parent_id, model->name,
            model->link, &model->id);
    }

     /* xParticleModel_t */
    sprintf(label,"%.30s_t",model->name);
    dim_vals = (cgsize_t)strlen(ParticleModelTypeName[model->type]);

    if (cgi_new_node(parent_id, model->name, label, &model->id,
        "C1", 1, &dim_vals, ParticleModelTypeName[model->type])) return CG_ERROR;

     /* Descriptor_t */
    for (n=0; n<model->ndescr; n++)
        if (cgi_write_descr(model->id, &model->descr[n])) return CG_ERROR;

     /* DataClass_t */
    if (model->data_class &&
        cgi_write_dataclass(model->id, model->data_class)) return CG_ERROR;

     /* DimensionalUnits_t */
    if (model->units &&
        cgi_write_units(model->id, model->units)) return CG_ERROR;

     /* DataArray */
    for (n=0; n<model->narrays; n++)
        if (cgi_write_array(model->id, &model->array[n])) return CG_ERROR;

     /* UserDefinedData_t */
    for (n=0; n<model->nuser_data; n++)
        if (cgi_write_user_data(model->id, &model->user_data[n])) return CG_ERROR;

    return CG_OK;
}

/* cgi_new_node creates an ADF node under parent_id and returns node_id */
int cgi_new_node(double parent_id, char const *name, char const *label,
                 double *node_id, char const *data_type,
                 int ndim, cgsize_t const *dim_vals, void const *data)
{
     /* verify input */
    if (cgi_check_strlen(name) || cgi_check_strlen(label) ||
        cgi_check_strlen(data_type)) return CG_ERROR;

    if (cgio_create_node(cg->cgio, parent_id, name, node_id)) {
        cg_io_error("cgio_create_node");
        return CG_ERROR;
    }
    (cg->added)++;
    if (cgio_set_label(cg->cgio, *node_id, label)) {
        cg_io_error("cgio_set_label");
        return CG_ERROR;
    }
     /* return if empty */
    if (strcmp(data_type, "MT")==0) return CG_OK;

    if (cgio_set_dimensions(cg->cgio, *node_id, data_type, ndim, dim_vals)) {
         cg_io_error("cgio_set_dimensions");
         return CG_ERROR;
    }

    if (data == NULL) return CG_OK;

#if 0
     /* verify that data doesn't contain NaN */
    if (strcmp(data_type,"I4")==0 || strcmp(data_type,"I8")==0 ||
        strcmp(data_type,"R4")==0 || strcmp(data_type,"R8")==0) {
        cgsize_t i, ndata=1, nbad=0;

        for (i=0; i<ndim; i++) ndata *= dim_vals[i];

        if (strcmp(data_type,"I4")==0) {
            for (i=0; i<ndata; i++) if (CGNS_NAN(*((int *)data+i))) nbad++;
	} else if (strcmp(data_type,"I8")==0) {
            for (i=0; i<ndata; i++) if (CGNS_NAN(*((cglong_t *)data+i))) nbad++;
        } else if (strcmp(data_type,"R4")==0) {
            for (i=0; i<ndata; i++) if (CGNS_NAN(*((float *)data+i))) nbad++;
        } else if (strcmp(data_type,"R8")==0) {
            for (i=0; i<ndata; i++) if (CGNS_NAN(*((double *)data+i))) nbad++;
        }
        if (nbad) {
            cgi_error("**** NaN encountered **** ");
            return CG_ERROR;
        }
    }
#endif

     /* Write the data to disk */
    if (cgio_write_all_data(cg->cgio, *node_id, data)) {
        cg_io_error("cgio_write_all_data");
        return CG_ERROR;
    }
    return CG_OK;
}

/* cgi_new_node_partial creates an ADF node under parent_id and returns
 * node_id
 * It will write data for a subset of dim_vals based on rmin and rmax
 * using ADF_Write_Data(..).
*/
int cgi_new_node_partial(double parent_id, char const *name, char const *label,
                         double *node_id, char const *data_type,
                         int numdim, cgsize_t const *dims,
                         cgsize_t const *s_start, cgsize_t const *s_end,
                         int m_numdim, cgsize_t const *m_dims,
                         cgsize_t const *m_start, cgsize_t const *m_end,
                         void const *data)
{
    cgsize_t i;
     /* stride used for both file and memory */
    cgsize_t stride[CGIO_MAX_DIMENSIONS];

     /* verify input */
    if (cgi_check_strlen(name) || cgi_check_strlen(label) ||
        cgi_check_strlen(data_type)) return CG_ERROR;

    if (cgio_create_node(cg->cgio, parent_id, name, node_id)) {
        cg_io_error("cgio_create_node");
        return CG_ERROR;
    }
    (cg->added)++;
    if (cgio_set_label(cg->cgio, *node_id, label)) {
        cg_io_error("cgio_set_label");
        return CG_ERROR;
    }
     /* return if empty */
    if (strcmp(data_type, "MT")==0) return CG_OK;

    if (cgio_set_dimensions(cg->cgio, *node_id, data_type, numdim, dims)) {
         cg_io_error("cgio_set_dimensions");
         return CG_ERROR;
    }

    if (data == NULL) return CG_OK;

#if 0
     /* verify that data doesn't contain NaN */
    if (strcmp(data_type,"I4")==0 || strcmp(data_type,"I8")==0 ||
        strcmp(data_type,"R4")==0 || strcmp(data_type,"R8")==0) {
        cgsize_t ndata = 1, nbad=0;

        for (i=0; i<numdim; i++)
            ndata *= s_end[i] - s_start[i] + 1;

        if (strcmp(data_type,"I4")==0) {
            for (i=0; i<ndata; i++) if (CGNS_NAN(*((int *)data+i))) nbad++;
	} else if (strcmp(data_type,"I9")==0) {
            for (i=0; i<ndata; i++) if (CGNS_NAN(*((cglong_t *)data+i))) nbad++;
        } else if (strcmp(data_type,"R4")==0) {
            for (i=0; i<ndata; i++) if (CGNS_NAN(*((float *)data+i))) nbad++;
        } else if (strcmp(data_type,"R8")==0) {
            for (i=0; i<ndata; i++) if (CGNS_NAN(*((double *)data+i))) nbad++;
        }
        if (nbad) {
            cgi_error("**** NaN encountered **** ");
            return CG_ERROR;
        }
    }
#endif

    for (i = 0; i < CGIO_MAX_DIMENSIONS; ++i) {
        stride[i] = 1;
    }

     /* Write the data to disk */
    if (cgio_write_data(cg->cgio, *node_id, s_start, s_end, stride,
            m_numdim, m_dims, m_start, m_end, stride, data)) {
        cg_io_error("cgio_write_data");
        return CG_ERROR;
    }

    return CG_OK;
}

int cgi_move_node(double current_parent_id, double node_id,
          double new_parent_id, cchar_33 node_name)
{

    if (cgio_move_node(cg->cgio, current_parent_id, node_id,
            new_parent_id)) {
        cg_io_error("cgio_move_node");
        return CG_ERROR;
    }
    if (cgio_set_name(cg->cgio, new_parent_id, node_id, node_name)) {
        cg_io_error("cgio_set_name");
        return CG_ERROR;
    }
    return CG_OK;
}

int cgi_delete_node (double parent_id, double node_id)
{
    (cg->deleted)++;
    if (cgio_delete_node(cg->cgio, parent_id, node_id)) {
        cg_io_error ("cgio_delete_node");
        return CG_ERROR;
    }
    return CG_OK;
}

/***********************************************************************\
 *              General array reading and writing                      *
\***********************************************************************/

int cgi_array_general_verify_range(
    const cgi_rw op_rw,                 /* [I] CGI_Read or CGI_Write */
    const void* rind_index,             /* [I] how to index rind planes */
    const int* rind_planes,             /* [I] sizes of rind planes */
    const int s_numdim,                 /* [I] rank in file */
    const cgsize_t *s_dimvals,          /* [I] dimensions of array in memory */
    const cgsize_t *rmin,               /* [I] range min in file */
    const cgsize_t *rmax,               /* [I] range max in file */
    const int m_numdim,                 /* [I] rank in memory */
    const cgsize_t *m_dimvals,          /* [I] dimensions of array in memory */
    const cgsize_t *m_rmin,             /* [I] range min in memory */
    const cgsize_t *m_rmax,             /* [I] range max in memory */
    cgsize_t *s_rmin,                   /* [O] internal range min in file */
    cgsize_t *s_rmax,                   /* [O] internal range max in file */
    cgsize_t *stride,                   /* [O] stride (always 1) */
    int *s_access_full_range,           /* [O] T: access all of file array */
    int *m_access_full_range,           /* [O] T: access all of memory array */
    cgsize_t *numpt)                    /* [O] number of points accessed */
{
    cgsize_t s_numpt = 1, m_numpt = 1;
    cgsize_t npt;
    int n;

    int s_reset_range = 1;
    *s_access_full_range = 1;
    *m_access_full_range = 1;

     /*** verification for dataset in file */
     /* verify that range requested is not NULL */
    if (rmin == NULL || rmax == NULL) {
        cgi_error("NULL range value");
        return CG_ERROR;
    }

     /* check if requested to return full range */
    for (n=0; n<s_numdim; n++) {
        npt = rmax[n] - rmin[n] + 1;
        s_numpt *= npt;
        if (npt != s_dimvals[n]) {
            *s_access_full_range = 0;
            s_reset_range = 0;
        }
    }

     /* s_reset_range allows the user to specify any range if it fully
        spans the dimension of the file-space range (i.e., they can ignore the
        indexing of rind and core cells).  But this is disabled for writing. */
    if (op_rw == CGI_Write) {
        s_reset_range = 0;
    }

     /* verify that range requested does not exceed range stored (if not
      * reading full range). */
    if (!(s_reset_range)) {
        for (n=0; n<s_numdim; n++) {
            if (rind_index == CG_CONFIG_RIND_ZERO || rind_planes == NULL) {
                /* old obsolete behavior (versions < 3.4) */
                if (rmin[n] > rmax[n] ||
                    rmax[n] > s_dimvals[n] ||
                    rmin[n] < 1) {
                    cgi_error("Invalid range of data requested");
                    return CG_ERROR;
                }
            }
            else {
                /* new behavior consistent with SIDS */
                if (rmin[n] > rmax[n] ||
                    rmax[n] > (s_dimvals[n] - rind_planes[2*n]) ||
                    rmin[n] < (1 - rind_planes[2*n])) {
                    cgi_error("Invalid range of data requested");
                    return CG_ERROR;
                }
            }
        }
    }

     /*** verification for dataset in memory */
     /* verify the rank and dimensions of the memory array */
    if (m_numdim <= 0 || m_numdim > CGIO_MAX_DIMENSIONS) {
        cgi_error("Invalid number of dimensions in memory array");
        return CG_ERROR;
    }

    if (m_dimvals == NULL) {
        cgi_error("NULL dimension value");
        return CG_ERROR;
    }

    for (n=0; n<m_numdim; n++) {
        if (m_dimvals[n] < 1) {
            cgi_error("Invalid size of dimension in memory array");
            return CG_ERROR;
        }
    }

     /* verify that range requested is not NULL */
    if (m_rmin == NULL || m_rmax == NULL) {
        cgi_error("NULL range value");
        return CG_ERROR;
    }

     /* verify that range requested does not exceed range available */
    for (n=0; n<m_numdim; n++) {
        if (m_rmin[n] > m_rmax[n] ||
            m_rmax[n] > m_dimvals[n] ||
            m_rmin[n] < 1) {
            cgi_error("Invalid range of memory array provided");
            return CG_ERROR;
        }
    }

     /* check if requested to return full range */
    for (n=0; n<m_numdim; n++) {
        npt = m_rmax[n] - m_rmin[n] + 1;
        m_numpt *= npt;
        if (npt != m_dimvals[n]) {
            *m_access_full_range = 0;
        }
    }

     /* both the file hyperslab and memory hyperslab must have same number of
      * points */
    if (s_numpt != m_numpt) {
        cgi_error("Number of locations in range of memory array (%" PRIdCGSIZE ") do not "
                  "match number of locations requested in range of file (%" PRIdCGSIZE ")",
                  m_numpt, s_numpt);
        return CG_ERROR;
    }
    *numpt = s_numpt;

     /* set s_rmin and s_rmax to file-space ranges used internally (the lower
        bound of the arrays is 1 whereas from the user perspective, the lower
        core cells have index 1) */
     /* note: s_rmin and s_rmax are not used if reading full range in serial */
    if (s_reset_range) {
         /* reset range and discard provided values */
        for (n = 0; n<s_numdim; n++) {
            s_rmin[n] = 1;
            s_rmax[n] = s_dimvals[n];
        }
    }
    else {
        for (n = 0; n<s_numdim; n++) {
            if (rind_index == CG_CONFIG_RIND_ZERO || rind_planes == NULL) {
                 /* old obsolete behavior (versions < 3.4) */
                s_rmin[n] = rmin[n];
                s_rmax[n] = rmax[n];
            }
            else {
                 /* new behavior consistent with SIDS */
                 /* convert to have first rind at index 1 */
                s_rmin[n] = rmin[n] + rind_planes[2*n];
                s_rmax[n] = rmax[n] + rind_planes[2*n];
            }
        }
    }

     /* strides are all unit */
    for (n = 0; n<CGIO_MAX_DIMENSIONS; n++) {
        stride[n] = 1;
    }

    return CG_OK;
}

/* s_ prefix is file space, m_ prefix is memory space */
int cgi_array_general_read(
    const cgns_array *array,            /* [I] array to read */
    const void* rind_index,             /* [I] how to index rind planes */
    const int* rind_planes,             /* [I] sizes of rind planes */
    const int s_numdim,                 /* [I] rank in file */
    const cgsize_t *rmin,               /* [I] range min in file */
    const cgsize_t *rmax,               /* [I] range max in file */
    CGNS_ENUMT(DataType_t) m_type,      /* [I] data type in memory */
    const int m_numdim,                 /* [I] rank in memory */
    const cgsize_t *m_dimvals,          /* [I] dimensions of array in memory */
    const cgsize_t *m_rmin,             /* [I] range min in memory */
    const cgsize_t *m_rmax,             /* [I] range max in memory */
    void* data)                         /* [O] data to load */
{
    int s_access_full_range, m_access_full_range, ier;
    cgsize_t numpt;

    CGNS_ENUMT(DataType_t) s_type = cgi_datatype(array->data_type);
    const cgsize_t *s_dimvals = array->dim_vals;

     /* verify the ranges provided and set s_rmin and s_rmax giving internal
        file-space ranges */
    cgsize_t s_rmin[CGIO_MAX_DIMENSIONS], s_rmax[CGIO_MAX_DIMENSIONS];
    cgsize_t stride[CGIO_MAX_DIMENSIONS];
    ier = cgi_array_general_verify_range(
        CGI_Read, rind_index, rind_planes,
        s_numdim, s_dimvals,   rmin,   rmax,
        m_numdim, m_dimvals, m_rmin, m_rmax,
        s_rmin, s_rmax, stride, &s_access_full_range, &m_access_full_range,
        &numpt);
    if (ier != CG_OK) return ier;
    const int access_full_range =
        (s_access_full_range == 1) && (m_access_full_range == 1);
    if (s_type == m_type) {
         /* quick transfer of data if same data types */
        if (access_full_range) {
            if (cgio_read_all_data_type(cg->cgio, array->id, cgi_adf_datatype(m_type), data)) {
                cg_io_error("cgio_read_all_data_type");
                return CG_ERROR;
            }
        }
        else {
            if (cgio_read_data_type(cg->cgio, array->id,
                               s_rmin, s_rmax, stride, cgi_adf_datatype(m_type), m_numdim, m_dimvals,
                               m_rmin, m_rmax, stride, data)) {
                cg_io_error("cgio_read_data_type");
                return CG_ERROR;
            }
        }
    }
    else if (cg->filetype == CGIO_FILE_ADF2 || cg->filetype == CGIO_FILE_ADF) {
         /* need to read into temp array to convert data */
         /* only able to convert for full range in memory */
        if (!m_access_full_range) {
            cgi_error("Reading to partial range in memory with data conversion "
                      "is not supported in ADF file format");
            return CG_ERROR;
        }
        void *conv_data;
        conv_data = cgi_malloc((size_t)numpt, size_of(array->data_type));
        if (conv_data == NULL) return CG_ERROR;
        if (access_full_range) {
            if (cgio_read_all_data_type(cg->cgio, array->id, array->data_type, conv_data)) {
                free(conv_data);
                cg_io_error("cgio_read_all_data_type");
                return CG_ERROR;
            }
        }
        else {
            if (cgio_read_data_type(cg->cgio, array->id, s_rmin, s_rmax, stride,
                                    array->data_type,
                                    m_numdim, m_dimvals, m_rmin, m_rmax, stride, conv_data)) {
                free(conv_data);
                cg_io_error("cgio_read_data_type");
               return CG_ERROR;
            }
        }
        ier = cgi_convert_data(numpt, s_type, conv_data, m_type, data);
        free(conv_data);
        if (ier) return CG_ERROR;
    }
    else {
         /* in-situ conversion */
        if (access_full_range) {
            if (cgio_read_all_data_type(cg->cgio, array->id,
                                        cgi_adf_datatype(m_type), data)) {
                cg_io_error("cgio_read_all_data_type");
                return CG_ERROR;
            }
        }
        else {
            if (cgio_read_data_type(cg->cgio, array->id,
                                    s_rmin, s_rmax, stride,
                                    cgi_adf_datatype(m_type),
                                    m_numdim, m_dimvals, m_rmin, m_rmax, stride,
                                    data)) {
                cg_io_error("cgio_read_data_type");
                return CG_ERROR;
            }
        }
    }
    return CG_OK;
}

/* s_ prefix is file space, m_ prefix is memory space, p_ is parent node data */
int cgi_array_general_write(
    double p_id,                        /* [I] id of parent node */
    int *p_narraylist,                  /* [I/O] number of arrays in parent */
    cgns_array **p_arraylist,           /* [I/O] arrays in parent */
    const char *const arrayname,        /* [I] name of array to write to */
    const void* rind_index,             /* [I] how to index rind planes */
    const int* rind_planes,             /* [I] sizes of rind planes */
    CGNS_ENUMT(DataType_t) s_type,      /* [I] data type in file */
    const int s_numdim,                 /* [I] rank in file */
    const cgsize_t *s_dimvals,          /* [I] dimensions of array in file */
    const cgsize_t *rmin,               /* [I] range min in file */
    const cgsize_t *rmax,               /* [I] range max in file */
    CGNS_ENUMT(DataType_t) m_type,      /* [I] data type in memory */
    const int m_numdim,                 /* [I] rank in memory */
    const cgsize_t *m_dimvals,          /* [I] dimensions of array in memory */
    const cgsize_t *m_rmin,             /* [I] range min in memory */
    const cgsize_t *m_rmax,             /* [I] range max in memory */
    const void* data,                   /* [I] data to store */
    int *A)                             /* [O] array index for new array */
{
    int s_access_full_range, m_access_full_range, n, idx, ier;
    cgsize_t numpt;

     /* verify the ranges provided and set s_rmin and s_rmax giving internal
        file-space ranges */
    cgsize_t s_rmin[CGIO_MAX_DIMENSIONS], s_rmax[CGIO_MAX_DIMENSIONS];
    cgsize_t stride[CGIO_MAX_DIMENSIONS];
    ier = cgi_array_general_verify_range(
        CGI_Write, rind_index, rind_planes,
        s_numdim, s_dimvals,   rmin,   rmax,
        m_numdim, m_dimvals, m_rmin, m_rmax,
        s_rmin, s_rmax, stride, &s_access_full_range, &m_access_full_range,
        &numpt);
    if (ier != CG_OK) return ier;
    const int access_full_range =
        (s_access_full_range == 1) && (m_access_full_range == 1);

    cgns_array *array = NULL;

     /* check for existing array */
    int have_dup = 0;
    if (p_narraylist == NULL) {  /* data array */
        int ier = 0;
         /* note: this will allocate a DataArray_t node if existing not found */
        array = cgi_array_address(CG_MODE_WRITE, 1, 0, arrayname, &have_dup,
                                  &ier);
        if (array == 0) return ier;
        if (cgi_posit_id(&p_id)) return CG_ERROR;
    }
    else {
        for (idx=0; idx<(*p_narraylist); idx++) {
            if (strcmp(arrayname, (*p_arraylist)[idx].name) == 0) {
                have_dup = 1;
                array = &((*p_arraylist)[idx]);
                break;
            }
        }
    }

    if (have_dup) {
         /* overwrite a DataArray_t node of same name, size and data-type: */
         /* array rank in file must agree */
        if (array->data_dim != s_numdim) {
            cgi_error("Mismatch in array rank");
            return CG_ERROR;
        }
         /* array dimensions in file must agree */
        for (n = 0; n<s_numdim; n++) {
            if (array->dim_vals[n] != s_dimvals[n]) {
                cgi_error("Mismatch in array dimension %d", n);
                return CG_ERROR;
            }
        }
         /* data type in file must agree */
        if (strcmp(array->data_type, cgi_adf_datatype(s_type))) {
            cgi_error("Mismatch in data types");
            return CG_ERROR;
        }
    }
    else {
         /* add a DataArray_t node if not already done */
        if (p_narraylist) {
            cgns_array *grown = *p_narraylist == 0 ?
                CGNS_NEW(cgns_array, (*p_narraylist)+1) :
                CGNS_RENEW(cgns_array, (*p_narraylist)+1, *p_arraylist);
            if (grown == NULL) return CG_ERROR;
            *p_arraylist = grown;
            array = &((*p_arraylist)[*p_narraylist]);
            ++(*p_narraylist);
            (*A) = *p_narraylist;
        }

         /* save array information in memory */
        memset(array, 0, sizeof(cgns_array));
        strcpy(array->data_type, cgi_adf_datatype(m_type));
        strcpy(array->name, arrayname);
        array->data_dim = s_numdim;
        for (n = 0; n<s_numdim; n++) {
            array->dim_vals[n] = s_dimvals[n];
        }

         /* save DataArray_t node on disk: */
        if (cgi_new_node_partial(p_id, array->name, "DataArray_t", &array->id,
                                 array->data_type,
                                 s_numdim, s_dimvals, s_rmin, s_rmax,
                                 m_numdim, m_dimvals, m_rmin, m_rmax, NULL)) {
            return CG_ERROR;
        }
    }

    /* Do not write the data if NULL pointer.  This is often used in parallel
     * cgns where only the metadata is being written in serial */
    if (data == NULL) return CG_OK;

    if (s_type == m_type) {
         /* quick transfer of data if same data types */
        if (access_full_range) {
            if (cgio_write_all_data(cg->cgio, array->id, data)) {
                cg_io_error("cgio_write_all_data");
                return CG_ERROR;
            }
        }
        else {
            if (cgio_write_data(cg->cgio, array->id, s_rmin, s_rmax, stride,
                                m_numdim, m_dimvals, m_rmin, m_rmax, stride,
                                data)) {
                cg_io_error("cgio_write_data");
                return CG_ERROR;
            }
        }
    }
    else if (cg->filetype == CGIO_FILE_ADF2 || cg->filetype == CGIO_FILE_ADF) {
         /* need to write into temp array to convert data */
         /* only able to convert for full range in memory */
        if (!m_access_full_range) {
            cgi_error("Writing from partial range in memory with data "
                      "conversion is not supported in ADF file format");
            return CG_ERROR;
        }
        void *conv_data;
        conv_data = cgi_malloc((size_t)numpt, size_of(array->data_type));
        if (conv_data == NULL) return CG_ERROR;
        if (cgi_convert_data(numpt, m_type, data, s_type, conv_data))
          {
              free(conv_data);
              return CG_ERROR;
          }
        if (access_full_range) {
            if (cgio_write_all_data(cg->cgio, array->id, conv_data)) {
                free(conv_data);
                cg_io_error("cgio_write_all_data");
                return CG_ERROR;
            }
        }
        else {
            if (cgio_write_data(cg->cgio, array->id, s_rmin, s_rmax, stride,
                                m_numdim, m_dimvals, m_rmin, m_rmax, stride,
                                conv_data)) {
                free(conv_data);
                cg_io_error("cgio_write_data");
                return CG_ERROR;
            }
        }
        free(conv_data);
    }
    else {
         /* in-situ conversion */
        if (access_full_range) {
            if (cgio_write_all_data_type(cg->cgio, array->id,
                                        cgi_adf_datatype(m_type), data)) {
                cg_io_error("cgio_write_all_data_type");
                return CG_ERROR;
            }
        }
        else {
            if (cgio_write_data_type(cg->cgio, array->id,
                                     s_rmin, s_rmax, stride,
                                     cgi_adf_datatype(m_type),
                                     m_numdim, m_dimvals, m_rmin, m_rmax,
                                     stride, data)) {
                cg_io_error("cgio_write_data_type");
                return CG_ERROR;
            }
        }
    }

    return CG_OK;
}

/***********************************************************************\
 *            Alphanumerical sorting routine                           *
 * Warning: This is an insert sort that leads to performance issues    *
\***********************************************************************/

int cgi_sort_names(int nnam, double *ids)
{
    int i,j;
    char_33 temp;
    double temp_id;
    char_33 *names;

    names = CGNS_NEW(char_33, nnam);
    if (names == NULL) return CG_ERROR;
    for (i=0; i<nnam; i++) {
        if (cgio_get_name(cg->cgio, ids[i], names[i])) {
            cg_io_error("cgio_get_name");
	    CGNS_FREE(names);
            return CG_ERROR;
        }
    }

    for (i=1; i<nnam; i++) {
        memcpy(temp, names[i], 33);
        temp_id = ids[i];
        j = i - 1;

        while (j >= 0 && strcmp(names[j], temp) > 0)
        {
            memcpy(names[j+1], names[j], 33);
            ids[j+1] = ids[j];
            j = j - 1;
        }
        if (j + 1 == i) continue;
        memcpy(names[j + 1], temp, 33);
        ids[j + 1] = temp_id;
    }

    CGNS_FREE(names);

    return CG_OK;
}

/***********************************************************************\
 * ADF parser:  returns the children id with "label" under "parent_id" *
\***********************************************************************/

int cgi_get_nodes(double parent_id, char *label, int *nnodes, double **id)
{
    int nid, n, nchildren, len;
    char nodelabel[CGIO_MAX_NAME_LENGTH+1];
    double *idlist;

    *nnodes = 0;
    if (cgio_number_children(cg->cgio, parent_id, &nchildren)) {
        cg_io_error ("cgio_number_children");
        return CG_ERROR;
    }
    if (nchildren < 1) return CG_OK;
    idlist = CGNS_NEW (double, nchildren);
    if (idlist == NULL) return CG_ERROR;
    if (cgio_children_ids(cg->cgio, parent_id, 1, nchildren,
            &len, idlist)) {
        cg_io_error ("cgio_children_ids");
        CGNS_FREE (idlist);
        return CG_ERROR;
    }
    if (len != nchildren) {
        CGNS_FREE (idlist);
        cgi_error ("mismatch in number of children and child IDs read");
        return CG_ERROR;
    }
    nid = 0;
    for (nid = 0, n = 0; n < nchildren; n++) {
        if (cgio_get_label(cg->cgio, idlist[n], nodelabel)) {
            cg_io_error ("cgio_get_label");
            CGNS_FREE (idlist);
            return CG_ERROR;
        }
        if (0 == strcmp (nodelabel, label)) {
            if (nid < n) idlist[nid] = idlist[n];
            nid++;
        }
        else
            cgio_release_id (cg->cgio, idlist[n]);
    }
    if (nid > 0) {
        *id = idlist;
        *nnodes = nid;
    }
    else
        CGNS_FREE (idlist);
    return CG_OK;
}

/***********************************************************************\
 *        Data Types functions                     *
\***********************************************************************/

char *type_of(char_33 data_type)
{
    if (strcmp(data_type, "I4")==0) return "int";
    else if (strcmp(data_type, "R4")==0) return "float";
    else if (strcmp(data_type, "R8")==0) return "double";
    else if (strcmp(data_type, "C1")==0) return "char";

    else {
        cgi_error("data_type '%s' not supported by function 'type_of'",data_type);
        return CG_OK;
    }
}

size_t size_of(const char_33 data_type)
{
    if (strcmp(data_type, "I4") == 0) return sizeof(int);
    if (strcmp(data_type, "I8") == 0) return sizeof(cglong_t);
    if (strcmp(data_type, "R4") == 0) return sizeof(float);
    if (strcmp(data_type, "R8") == 0) return sizeof(double);
    if (strcmp(data_type, "C1") == 0) return sizeof(char);
    if (strcmp(data_type, "X4") == 0) return 2*sizeof(float);
    if (strcmp(data_type, "X8") == 0) return 2*sizeof(double);

    cgi_error("data_type '%s' not supported by function 'size_of'",data_type);
    return CG_OK;
}

const char *cgi_adf_datatype(CGNS_ENUMV(DataType_t) type)
{

    if (type == CGNS_ENUMV(Integer)) return "I4";
    if (type == CGNS_ENUMV(LongInteger)) return "I8";
    if (type == CGNS_ENUMV(RealSingle)) return "R4";
    if (type == CGNS_ENUMV(RealDouble)) return "R8";
    if (type == CGNS_ENUMV(Character))  return "C1";
    if (type == CGNS_ENUMV(ComplexSingle)) return "X4";
    if (type == CGNS_ENUMV(ComplexDouble)) return "X8";
    return "NULL";
}

CGNS_ENUMT(DataType_t) cgi_datatype(char const *adf_type)
{
    if (strncmp(adf_type, "I4", 33) == 0) return CGNS_ENUMV(Integer);
    if (strncmp(adf_type, "I8", 33) == 0) return CGNS_ENUMV(LongInteger);
    if (strncmp(adf_type, "R4", 33) == 0) return CGNS_ENUMV(RealSingle);
    if (strncmp(adf_type, "R8", 33) == 0) return CGNS_ENUMV(RealDouble);
    if (strncmp(adf_type, "C1", 33) == 0) return CGNS_ENUMV(Character);
    if (strncmp(adf_type, "X4", 33) == 0) return CGNS_ENUMV(ComplexSingle);
    if (strncmp(adf_type, "X8", 33) == 0) return CGNS_ENUMV(ComplexDouble);
    return CGNS_ENUMV(DataTypeNull);
}

/***********************************************************************\
 *        Check input functions                    *
\***********************************************************************/

int cgi_zone_no(cgns_base *base, char *zonename, int *zone_no)
{
    int i;

    for (i=0; i<base->nzones; i++) {
        if (strcmp(base->zone[i].name,zonename)==0) {
            *zone_no = i+1;
            return CG_OK;
        }
    }
    cgi_error("Zone %s not found",zonename);
    return CG_ERROR;
}

int cgi_check_strlen(char const *string)
{
    if (strlen(string) > 32) {
        cgi_error("Name exceeds 32 characters limit: %s",string);
        return CG_ERROR;
    }
    return CG_OK;
}

int cgi_check_strlen_x2(char const *string)
{
    int n1,n2;
    size_t p;

    if (strlen(string) > 65) {
        cgi_error("Name exceeds 65 characters limit: %s",string);
        return CG_ERROR;
    }
    p=0;
    n1=0;
    n2=0;
    while (string[p])
    {
      if (string[p]=='/')
      {
	if (n2!=0){
	  cgi_error("Zone or Family with base scope should have only one / : %s",string);
	  return CG_ERROR;
	}
	if (n1==0){
	  cgi_error("Base part of the name is empty in %s",string);
	  return CG_ERROR;
	}
	if (p==strlen(string)-1){
	  cgi_error("Zone or Family part of the name is empty in %s",string);
	  return CG_ERROR;
	}
	n2++;
      }
      if (!n2) n1++;
      else     n2++;
      if (n1>32){
        cgi_error("Base part of the name exceed 32 chars limit: %s",string);
        return CG_ERROR;
      }
      if (n2>34){
        cgi_error("Zone or Family part of the name exceed 32 chars limit: %s",string);
        return CG_ERROR;
      }
      p++;
    }
    return CG_OK;
}

int cgi_check_mode(char const *filename, int file_mode, int mode_wanted)
{
    if (mode_wanted==CG_MODE_READ && file_mode==CG_MODE_WRITE) {
        cgi_error("File %s not open for reading", filename);
        return CG_ERROR;
    }
    if (mode_wanted==CG_MODE_WRITE && file_mode==CG_MODE_READ) {
        cgi_error("File %s not open for writing", filename);
        return CG_ERROR;
    }
    return CG_OK;
}

/***********************************************************************\
 *        Miscellaneous                        *
\***********************************************************************/

/* Returns 1 if the interface was added, 0 if it was already recorded,
   and -1 (error message set) if memory could not be allocated. */
int cgi_add_czone(char_33 zonename, cgsize6_t range, cgsize6_t donor_range,
                  int index_dim, int *ndouble, char_33 **Dzonename,
                  cgsize6_t **Drange, cgsize6_t **Ddonor_range)
{
    int differ=1, k, j;

     /* check if this interface was already found */
    for (k=0; k<(*ndouble); k++) {
        if (strcmp(Dzonename[0][k],zonename)) {
            continue;
        }
        differ=0;
        for (j=0; j<index_dim; j++) {
            if (Drange[0][k][j]==Drange[0][k][j+index_dim]) continue;
            if (Drange[0][k][j]!=MIN(donor_range[j],donor_range[j+index_dim]) ||
                Drange[0][k][j+index_dim]!=MAX(donor_range[j],donor_range[j+index_dim])) {
                differ=1;
                break;
            }
        }
        if (differ) continue;
        for (j=0; j<index_dim; j++) {
            if (Ddonor_range[0][k][j]==Ddonor_range[0][k][j+index_dim]) continue;
            if (Ddonor_range[0][k][j]!=MIN(range[j],range[j+index_dim]) ||
                Ddonor_range[0][k][j+index_dim]!=MAX(range[j],range[j+index_dim])) {
                differ=1;
                break;
            }
        }
        if (differ==0) break;
    }
     /* return CG_OK:  interface already recorded.  */
    if (k!=(*ndouble)) return CG_OK;

     /* save new interface */
     /* allocate memory */
    {
        /* each array keeps its old block until it is grown, so a failure
           leaves all three valid for the caller to free */
        char_33 *names = (*ndouble) == 0 ?
            CGNS_NEW(char_33, (*ndouble)+1) :
            CGNS_RENEW(char_33, (*ndouble)+1, Dzonename[0]);
        cgsize6_t *ranges;
        if (names == NULL) return -1;
        Dzonename[0] = names;
        ranges = (*ndouble) == 0 ? CGNS_NEW(cgsize6_t, (*ndouble)+1) :
            CGNS_RENEW(cgsize6_t, (*ndouble)+1, Drange[0]);
        if (ranges == NULL) return -1;
        Drange[0] = ranges;
        ranges = (*ndouble) == 0 ? CGNS_NEW(cgsize6_t, (*ndouble)+1) :
            CGNS_RENEW(cgsize6_t, (*ndouble)+1, Ddonor_range[0]);
        if (ranges == NULL) return -1;
        Ddonor_range[0] = ranges;
    }

     /* store interface info temporarily */
    strcpy(Dzonename[0][(*ndouble)],zonename);
    for (j=0; j<index_dim; j++) {
        Drange[0][(*ndouble)][j] = MIN(range[j],range[j+index_dim]);
        Drange[0][(*ndouble)][j+index_dim]= MAX(range[j],range[j+index_dim]);
        Ddonor_range[0][(*ndouble)][j]= MIN(donor_range[j],donor_range[j+index_dim]);
        Ddonor_range[0][(*ndouble)][j+index_dim]= MAX(donor_range[j],donor_range[j+index_dim]);
    }
    (*ndouble)++;
    return CG_ERROR;
}

/* this function takes the element type, count and connectivity list
   and returns the total size required for the connectivity */

cgsize_t cgi_element_data_size(CGNS_ENUMT(ElementType_t) type,
                               cgsize_t nelems, const cgsize_t *connect,
                               const cgsize_t *connect_offset)
{
    int npe;
    cgsize_t ne, size = 0;

    if (type == CGNS_ENUMV(MIXED)) {
        if (connect == 0) return CG_OK;
        for (ne = 0; ne < nelems; ne++) {
            type = (CGNS_ENUMT(ElementType_t))connect[size++];
            if (cg->version < 3200 && type >= CGNS_ENUMV(NGON_n))
                npe = (int)(type - CGNS_ENUMV(NGON_n));
            else
                cg_npe(type, &npe);
            if (npe <= 0) {
                cgi_error("unhandled element type in MIXED list - %d\n", type);
                return -1;
            }
            size += npe;
        }
    }
    else if (type == CGNS_ENUMV(NGON_n) || type == CGNS_ENUMV(NFACE_n)) {
        if (connect == 0) return CG_OK;
        /* Need to handle old version when opening old files */
        if (connect_offset == 0) {
            if (cg->version < 4000) {
                for (ne = 0; ne < nelems; ne++) {
                    npe = (int)connect[size++];
                    size += npe;
                }
            } else {
               cgi_error("missing ElementStartOffset for NGON_n or NFACE_n\n");
               return -1;
            }
        } else {
            size = (connect_offset[nelems] - connect_offset[0]);
        }
    }
    else {
        if (cg_npe(type, &npe) || npe <= 0) {
            cgi_error("unhandled element type - %d\n", type);
            return -1;
        }
        size = nelems * npe;
    }
    return size;
}

/* Get the range for the given point set */
int cgi_ptset_range(cgns_ptset *ptset, cgsize_t *range_min, cgsize_t *range_max)
{
  int i, ret, ndim;
  cgsize_t dim_vals[CGIO_MAX_DIMENSIONS];
  cgsize_t *pnts;

  if (!ptset || !range_min || !range_max) return CG_ERROR;

  if (ptset->type != CGNS_ENUMV(PointRange) && ptset->type != CGNS_ENUMV(ElementRange)) return CG_ERROR;

  if (!ptset->npts) return CG_ERROR;

  /* cgi_read_int_data() reads the node's entire declared payload
   * regardless of the count passed to it, so the buffer must be sized
   * from the node's own dimensions -- not assumed to be npts * Idim --
   * and that shape must hold [Idim, 2] before the min/max unpacking
   * below indexes up to pnts[2*Idim-1]. */
  if (cgio_get_dimensions(cg->cgio, ptset->id, &ndim, dim_vals)) {
    cg_io_error("cgio_get_dimensions");
    return CG_ERROR;
  }
  if (ndim != 2 || dim_vals[0] != Idim || dim_vals[1] != 2) {
    cgi_error("Invalid dimensions for point set '%s': expected [%d, 2]",
        ptset->name, Idim);
    return CG_ERROR;
  }

  pnts = CGNS_NEW(cgsize_t, dim_vals[0] * dim_vals[1]);
  if (pnts == NULL) return CG_ERROR;

  ret = cgi_read_int_data(ptset->id, ptset->data_type,
                          dim_vals[0] * dim_vals[1], pnts);

  if (ret == CG_ERROR) {
    CGNS_FREE(pnts);
    return CG_ERROR;
  }

  for (i=0; i<Idim; i++) {
    range_min[i] = pnts[i];
    range_max[i] = pnts[i+Idim];
  }

  CGNS_FREE(pnts);

  return CG_OK;
}


/***********************************************************************\
 *       Get the memory address of a data structure        *
\***********************************************************************/

cgns_file *cgi_get_file(int file_number)
{
    int filenum = file_number - file_number_offset;
    if (filenum <= 0 || filenum > n_cgns_files) {
        cgi_error("CGNS file %d is not open",file_number);
        return CG_OK;
    }
    cg = &(cgns_files[filenum-1]);
    if (cg->mode == CG_MODE_CLOSED) {
        cgi_error("CGNS %d is closed",file_number);
        return CG_OK;
    }
    return cg;
}

cgns_base *cgi_get_base(cgns_file *cg, int B)
{
    if (B>cg->nbases || B<=0) {
        cgi_error("Base number %d invalid",B);
        return CG_OK;
    }
    return &(cg->base[B-1]);
}

cgns_zone *cgi_get_zone(cgns_file *cg, int B, int Z)
{
    cgns_base *base;

    base = cgi_get_base(cg, B);
    if (base==0) return CG_OK;

    if (Z>base->nzones || Z<=0) {
        cgi_error("Zone number %d invalid",Z);
        return CG_OK;
    }
    return &(base->zone[Z-1]);
}

cgns_family *cgi_get_family(cgns_file *cg, int B, int F)
{
    cgns_base *base;

    base = cgi_get_base(cg, B);
    if (base==0) return CG_OK;

    if (F>base->nfamilies || F<=0) {
        cgi_error("Family number %d invalid",F);
        return CG_OK;
    }
    return &base->family[F-1];
}

cgns_biter *cgi_get_biter(cgns_file *cg, int B)
{
    cgns_base *base;

    base = cgi_get_base(cg, B);
    if (base==0) return CG_OK;

    if (base->biter == 0) {
        cgi_error("BaseIterativeData_t node doesn't exist under CGNSBase %d",B);
        return CG_OK;
    } else return base->biter;
}

cgns_gravity *cgi_get_gravity(cgns_file *cg, int B)
{
    cgns_base *base;

    base = cgi_get_base(cg, B);
    if (base==0) return CG_OK;

    if (base->gravity==0) {
        cgi_error("Gravity_t node doesn't exist under CGNSBase %d",B);
        return CG_OK;
    } else return base->gravity;
}

cgns_axisym *cgi_get_axisym(cgns_file *cg, int B)
{
    cgns_base *base;

    base = cgi_get_base(cg, B);
    if (base==0) return CG_OK;

    if (base->axisym==0) {
        cgi_error("Axisymmetry_t node doesn't exist under CGNSBase %d",B);
        return CG_OK;
    } else return base->axisym;
}

cgns_rotating *cgi_get_rotating(cgns_file *cg, int B, int Z)
{
    cgns_base *base;
    cgns_zone *zone;

     /* RotatingCoordinates_t under a base */
    if (Z==0) {
        base = cgi_get_base(cg, B);
        if (base==0) return CG_OK;

        if (base->rotating==0) {
            cgi_error("RotatingCoordinates_t node doesn't exist under CGNSBase %d",B);
            return CG_OK;
        } else return base->rotating;
    } else {
        zone = cgi_get_zone(cg, B, Z);
        if (zone==0) return CG_OK;

        if (zone->rotating==0) {
            cgi_error("RotatingCoordinates_t node doesn't exist under zone %d",Z);
            return CG_OK;
        } else return zone->rotating;
    }
}

cgns_ziter *cgi_get_ziter(cgns_file *cg, int B, int Z)
{
    cgns_zone *zone;

    zone = cgi_get_zone(cg, B, Z);
    if (zone==0) return CG_OK;

    if (zone->ziter == 0) {
        cgi_error("ZoneIterativeData_t node doesn't exist under zone %d",Z);
        return CG_OK;
    } else return zone->ziter;
}

cgns_zcoor *cgi_get_zcoorGC(cgns_file *cg, int B, int Z)
{
    cgns_zone *zone;
    int i, index_dim;

    zone = cgi_get_zone(cg, B, Z);
    if (zone==0) return CG_OK;

    index_dim = zone->index_dim;

    if (zone->nzcoor == 0 && (cg->mode == CG_MODE_WRITE || cg->mode == CG_MODE_MODIFY)) {
        zone->zcoor = CGNS_NEW(cgns_zcoor, 1);
        if (zone->zcoor == NULL) return CG_OK;
        strcpy(zone->zcoor->name, "GridCoordinates");
        zone->zcoor->id = 0;
        zone->zcoor->link = 0;
        zone->zcoor->ndescr = 0;
        zone->zcoor->rind_planes = CGNS_NEW(int, 2*index_dim);
        if (zone->zcoor->rind_planes == NULL) {
            CGNS_FREE(zone->zcoor);
            zone->zcoor = NULL;
            return CG_OK;
        }
        for (i=0; i<2*index_dim; i++) zone->zcoor->rind_planes[i]=0;
        zone->zcoor->ncoords = 0;
        zone->zcoor->data_class = CGNS_ENUMV( DataClassNull );
        zone->zcoor->units = 0;
        zone->zcoor->nuser_data= 0;

        if (cg->mode == CG_MODE_MODIFY) {
         /* Create node GridCoordinates_t node in file */
            if (cgi_new_node(zone->id, "GridCoordinates", "GridCoordinates_t",
                 &zone->zcoor->id, "MT", 0, 0, 0)) return CG_OK;
        }
        zone->nzcoor=1;
        return zone->zcoor;
    } else {
        for (i=0; i<zone->nzcoor; i++) {
            if (strcmp(zone->zcoor[i].name,"GridCoordinates")==0) {
                return &zone->zcoor[i];
            }
        }
    }
    cgi_error("Node 'GridCoordinates' not found for zone '%s'",zone->name);
    return CG_OK;
}

cgns_zcoor *cgi_get_zcoor(cgns_file *cg, int B, int Z, int C)
{
    cgns_zone *zone;

    zone = cgi_get_zone(cg, B, Z);
    if (zone==0) return CG_OK;

    if (C>zone->nzcoor || C<=0) {
        cgi_error("GridCoordinates node number %d invalid",C);
        return CG_OK;
    }
    return &(zone->zcoor[C-1]);
}

cgns_sol *cgi_get_sol(cgns_file *cg, int B, int Z, int S)
{
    cgns_zone *zone;

    zone = cgi_get_zone(cg, B, Z);
    if (zone==0) return CG_OK;

    if (S>zone->nsols || S<=0) {
        cgi_error("FlowSolution node number %d invalid",S);
        return CG_OK;
    }
    return &(zone->sol[S-1]);
}

cgns_section *cgi_get_section(cgns_file *cg, int B, int Z, int S)
{
    cgns_zone *zone;

    zone = cgi_get_zone(cg, B, Z);
    if (zone==0) return CG_OK;

    if (S>zone->nsections || S<=0) {
        cgi_error("Elements_t node number %d invalid",S);
        return CG_OK;
    }
    return &zone->section[S-1];
}

cgns_array *cgi_get_field(cgns_file *cg, int B, int Z, int S, int F)
{
    cgns_sol *sol;

    sol = cgi_get_sol(cg, B, Z, S);
    if (sol==0) return CG_OK;

    if (F>sol->nfields || F<=0) {
        cgi_error("Solution array number  %d invalid",F);
        return CG_OK;
    }
    return &(sol->field[F-1]);
}

cgns_zconn *cgi_get_zconnZC(cgns_file *cg, int B, int Z, int C)
{
    cgns_zone *zone;

    zone = cgi_get_zone(cg, B, Z);
    if (zone==0) return CG_OK;

    if (C > 0 && C <= zone->nzconn) {
        zone->active_zconn = C;
        return &zone->zconn[C-1];
    }
    cgi_error("ZoneGridConnectivity_t node number %d invalid",C);
    return CG_OK;
}

cgns_zconn *cgi_get_zconn(cgns_file *cg, int B, int Z)
{
    cgns_zone *zone;

    zone = cgi_get_zone(cg, B, Z);
    if (zone==0) return CG_OK;

    /* return active zconn if set */
    if (zone->nzconn > 0 && zone->active_zconn > 0 &&
        zone->active_zconn <= zone->nzconn) {
        return &zone->zconn[zone->active_zconn-1];
    }

/* Allocate automatically only in MODE_WRITE.  In MODE_MODIFY, can't do it
   because a cg_goto would create the node even if not wanted */
    if (zone->zconn == 0) {
        if (cg->mode == CG_MODE_WRITE) {
            zone->zconn = CGNS_NEW(cgns_zconn, 1);
            if (zone->zconn == NULL) return CG_OK;
            strcpy(zone->zconn->name, "ZoneGridConnectivity");
            zone->zconn->id=0;
            zone->zconn->link=0;
            zone->zconn->ndescr=0;
            zone->zconn->n1to1=0;
            zone->zconn->nconns=0;
            zone->zconn->nholes=0;
            zone->zconn->nuser_data=0;

        } else {
            cgi_error("No grid connectivity information for zone %d", Z);
            return CG_OK;
        }
    }
    zone->active_zconn = 1;
    return zone->zconn;
}

cgns_cprop *cgi_get_cprop(cgns_file *cg, int B, int Z, int J)
{
    cgns_conn *conn;

    conn = cgi_get_conn(cg, B, Z, J);
    if (conn==0) return CG_OK;

    if (conn->cprop == 0)
        cgi_error("GridConnectivityProperty_t node doesn't exist under GridConnectivity_t %d",J);

    return conn->cprop;
}

cgns_hole *cgi_get_hole(cgns_file *cg, int B, int Z, int J)
{
    cgns_zconn *zconn;

    zconn = cgi_get_zconn(cg, B, Z);
    if (zconn==0) return CG_OK;

    if (J>zconn->nholes || J<=0) {
        cgi_error("OversetHoles node number %d invalid",J);
        return CG_OK;
    }
    return &(zconn->hole[J-1]);
}

cgns_conn *cgi_get_conn(cgns_file *cg, int B, int Z, int J)
{
    cgns_zconn *zconn;

    zconn = cgi_get_zconn(cg, B, Z);
    if (zconn==0) return CG_OK;

    if (J>zconn->nconns || J<=0) {
        cgi_error("GridConnectivity_t node number %d invalid",J);
        return CG_OK;
    }
    return &(zconn->conn[J-1]);
}

cgns_1to1 *cgi_get_1to1(cgns_file *cg, int B, int Z, int J)
{
    cgns_zconn *zconn;

    zconn = cgi_get_zconn(cg, B, Z);
    if (zconn==0) return CG_OK;

    if (J>zconn->n1to1 || J<=0) {
        cgi_error("GridConnectivity1to1_t node number %d invalid",J);
        return CG_OK;
    }
    return &(zconn->one21[J-1]);
}

cgns_zboco *cgi_get_zboco(cgns_file *cg, int B, int Z)
{
    cgns_zone *zone;

    zone = cgi_get_zone(cg, B, Z);
    if (zone==0) return CG_OK;

/* Allocate automatically only in MODE_WRITE.  In MODE_MODIFY, can't do it
   because a cg_goto would create the node even if not wanted */
    if (zone->zboco == 0) {
        if (cg->mode == CG_MODE_WRITE) {
            zone->zboco = CGNS_NEW(cgns_zboco, 1);
            if (zone->zboco == NULL) return CG_OK;
            strcpy(zone->zboco->name,"ZoneBC");
            zone->zboco->id=0;
            zone->zboco->link=0;
            zone->zboco->ndescr=0;
            zone->zboco->nbocos=0;
            zone->zboco->state=0;
            zone->zboco->data_class=CGNS_ENUMV( DataClassNull );
            zone->zboco->units=0;
            zone->zboco->nuser_data=0;

        } else {
            cgi_error("No boundary condition data in zone %d",Z);
            return CG_OK;
        }
    }
    return zone->zboco;
}

cgns_bprop *cgi_get_bprop(cgns_file *cg, int B, int Z, int BC)
{
    cgns_boco *boco;

    boco = cgi_get_boco(cg, B, Z, BC);
    if (boco==0) return CG_OK;

    if (boco->bprop == 0)
        cgi_error("BCProperty_t node doesn't exist under BC_t %d",BC);
    return boco->bprop;
}

cgns_boco *cgi_get_boco(cgns_file *cg, int B, int Z, int BC)
{
    cgns_zboco *zboco;

    zboco = cgi_get_zboco(cg, B, Z);
    if (zboco==0) return CG_OK;

    if (BC>zboco->nbocos || BC<=0) {
        cgi_error("BC_t node number %d invalid",BC);
        return CG_OK;
    }
    return &(zboco->boco[BC-1]);
}

cgns_dataset *cgi_get_dataset(cgns_file *cg, int B, int Z, int BC, int DSet)
{
    cgns_boco *boco = cgi_get_boco(cg, B, Z, BC);
    if (boco==0) return CG_OK;

    if (DSet>boco->ndataset || DSet<=0) {
        cgi_error("BCDataSet_t node number %d invalid",DSet);
        return CG_OK;
    }
    return &boco->dataset[DSet-1];
}

cgns_bcdata *cgi_get_bcdata(cgns_file *cg, int B, int Z, int BC, int Dset,
                            CGNS_ENUMV( BCDataType_t ) type)
{
    cgns_dataset *dataset = cgi_get_dataset(cg, B, Z, BC, Dset);
    if (dataset==0) return CG_OK;

    if (type==CGNS_ENUMV( Dirichlet )) {
        if (dataset->dirichlet==0) {
            cgi_error("BCData_t type Dirichlet doesn't exist for Zone %d, BC=%d, BCDataSet=%d",
                Z, BC, Dset);
            return CG_OK;
        } else return dataset->dirichlet;
    } else if (type==CGNS_ENUMV( Neumann )) {
        if (dataset->neumann==0) {
            cgi_error("BCData_t type Neumann doesn't exist for Zone %d, BC=%d, BCDataSet=%d",
                Z, BC, Dset);
            return CG_OK;
        } else return dataset->neumann;
    } else {
        cgi_error("BCData must be of type Dirichlet or Neumann");
        return CG_OK;
    }
}

cgns_converg *cgi_get_converg(cgns_file *cg, int B, int Z)
{
    if (Z==0) {
        cgns_base *base=cgi_get_base(cg, B);
        if (base==0) return CG_OK;

        if (base->converg== 0) {
            cgi_error("ConvergenceHistory_t node doesn't exist under CGNSBase %d",B);
            return CG_OK;
        } else return base->converg;
    } else {
        cgns_zone *zone=cgi_get_zone(cg, B, Z);
        if (zone==0) return CG_OK;

        if (zone->converg== 0) {
            cgi_error("ConvergenceHistory_t node doesn't exist under CGNSBase %d, Zone %d",B,Z);
            return CG_OK;
        } else return zone->converg;
    }
}

cgns_equations *cgi_get_equations(cgns_file *cg, int B, int Z)
{
    if (Z==0) {
        cgns_base *base=cgi_get_base(cg, B);
        if (base==0) return CG_OK;

/* todo: error checking if node doesn't exist in all these cgi_get_functions */
/*   also make sure that they are all initialized correctly */
        if (base->equations == 0) {
            cgi_error("FlowEquationSet_t Node doesn't exist under CGNSBase %d",B);
            return CG_OK;
        } else return base->equations;
    } else {
        cgns_zone *zone=cgi_get_zone(cg, B, Z);
        if (zone==0) return CG_OK;

        if (zone->equations == 0) {
            cgi_error("FlowEquationSet_t Node doesn't exist under CGNSBase %d, Zone %d",B,Z);
            return CG_OK;
        } else return zone->equations;
    }
}

cgns_governing *cgi_get_governing(cgns_file *cg, int B, int Z)
{
    cgns_equations *eq=cgi_get_equations(cg, B, Z);
    if (eq==0) return CG_OK;

    if (eq->governing==0) {
        if (Z==0) cgi_error("GoverningEquations_t undefined for CGNSBase %d",B);
        else cgi_error("GoverningEquations_t undefined for CGNSBase %d, Zone %d", B, Z);
        return CG_OK;
    } else return eq->governing;
}

cgns_model *cgi_get_model(cgns_file *cg, int B, int Z, char *model)
{
    cgns_equations *eq=cgi_get_equations(cg, B, Z);
    if (eq==0) return CG_OK;

    if (strcmp(model, "GasModel_t")==0 && eq->gas)
        return eq->gas;
    else if (strcmp(model, "ViscosityModel_t")==0 && eq->visc)
        return eq->visc;
    else if (strcmp(model, "ThermalConductivityModel_t")==0 && eq->conduct)
        return eq->conduct;
    else if (strcmp(model, "TurbulenceModel_t")==0 && eq->turbulence)
        return eq->turbulence;
    else if (strcmp(model, "TurbulenceClosure_t")==0 && eq->closure)
        return eq->closure;
    else if (strcmp(model, "ThermalRelaxationModel_t")==0 && eq->relaxation)
        return eq->relaxation;
    else if (strcmp(model, "ChemicalKineticsModel_t")==0 && eq->chemkin)
        return eq->chemkin;
    else if (strcmp(model, "EMElectricFieldModel_t")==0 && eq->elecfield)
        return eq->elecfield;
    else if (strcmp(model, "EMMagneticFieldModel_t")==0 && eq->magnfield)
        return eq->magnfield;
    else if (strcmp(model, "EMConductivityModel_t")==0 && eq->emconduct)
        return eq->emconduct;
    else {
        if (Z==0) cgi_error("%s undefined for CGNSBase %d",model, B);
        else cgi_error("%s undefined for CGNSBase %d, Zone %d",model, B, Z);
        return CG_OK;
    }
}

cgns_integral *cgi_get_integral(cgns_file *cg, int B, int Z, int N)
{
    if (Z==0) {
        cgns_base *base=cgi_get_base(cg, B);
        if (base==0) return CG_OK;

        if (N>base->nintegrals || N<=0) {
            cgi_error("IntegralData_t node number %d invalid under CGNSBase %d",N, B);
            return CG_OK;
        } else return &base->integral[N-1];
    } else {
        cgns_zone *zone=cgi_get_zone(cg, B, Z);
        if (zone==0) return CG_OK;

        if (N>zone->nintegrals || N<=0) {
            cgi_error("IntegralData_t node number %d invalid under CGNSBase %d, Zone %d",N,B,Z);
            return CG_OK;
        } else return &zone->integral[N-1];
    }
}

cgns_discrete *cgi_get_discrete(cgns_file *cg, int B, int Z, int D)
{
    cgns_zone *zone;

    zone = cgi_get_zone(cg, B, Z);
    if (zone==0) return CG_OK;

    if (D>zone->ndiscrete || D<=0) {
        cgi_error("DiscreteData node number %d invalid",D);
        return CG_OK;
    }
    return &zone->discrete[D-1];
}

cgns_rmotion *cgi_get_rmotion(cgns_file *cg, int B, int Z, int R)
{
    cgns_zone *zone;

    zone = cgi_get_zone(cg, B, Z);
    if (zone==0) return CG_OK;

    if (R>zone->nrmotions || R<=0) {
        cgi_error("RigidGridMotion node number %d invalid",R);
        return CG_OK;
    }
    return &zone->rmotion[R-1];
}

cgns_amotion *cgi_get_amotion(cgns_file *cg, int B, int Z, int R)
{
    cgns_zone *zone;

    zone = cgi_get_zone(cg, B, Z);
    if (zone==0) return CG_OK;

    if (R>zone->namotions || R<=0) {
        cgi_error("ArbitraryGridMotion node number %d invalid",R);
        return CG_OK;
    }
    return &zone->amotion[R-1];
}

cgns_state *cgi_get_state(cgns_file *cg, int B, int Z, int P, int ZBC, int BC, int Dset)
{
     /* defined under CGNSBase_t */
    if (Z==0 && P == 0 && ZBC==0 && BC==0 && Dset==0) {
        cgns_base *base = cgi_get_base(cg, B);
        if (base==0) return CG_OK;
        if (base->state==0) {
            cgi_error("ReferenceState_t undefined under CGNSBase %d",B);
            return CG_OK;
        } else return base->state;
     /* defined under Zone_t */
    } else if (P== 0 && ZBC==0 && BC==0 && Dset==0) {
        cgns_zone *zone = cgi_get_zone(cg, B, Z);
        if (zone==0) return CG_OK;
        if (zone->state==0) {
            cgi_error("ReferenceState_t undefined under CGNSBase %d, Zone %d",B,Z);
            return CG_OK;
        } else return zone->state;
     /* defined under ParticleZone_t */
    } else if (ZBC==0 && BC==0 && Dset==0) {
       cgns_pzone *pzone = cgi_get_particle(cg, B, P);
       if (pzone==0) return CG_OK;
       if (pzone->state==0) {
           cgi_error("ReferenceState_t undefined under CGNSBase %d, ParticleZone %d",B,P);
           return CG_OK;
       } else return pzone->state;
    /* defined under ZoneBC_t */
    } else if (BC==0 && Dset==0) {
        cgns_zboco *zboco = cgi_get_zboco(cg, B, Z);
        if (zboco==0) return CG_OK;
        if (zboco->state==0) {
            cgi_error("ReferenceState_t undefined under CGNSBase %d, Zone %d, ZoneBC_t",B,Z);
            return CG_OK;
        } else return zboco->state;
     /* defined under BC_t */
    } else if (Dset==0) {
        cgns_boco *boco = cgi_get_boco(cg, B, Z, BC);
        if (boco==0) return CG_OK;
        if (boco->state==0) {
            cgi_error("ReferenceState_t undefined under CGNSBase %d, Zone %d, BC_t %d",B,Z,BC);
            return CG_OK;
        } else return boco->state;
     /* defined under BCDataSet_t */
    } else {
        cgns_dataset *dataset = cgi_get_dataset(cg, B, Z, BC, Dset);
        if (dataset==0) return CG_OK;
        if (dataset->state==0) {
            cgi_error("ReferenceState_t undefined under CGNSBase %d, Zone %d, BC_t %d, BCDataSet %d", B,Z,BC,Dset);
            return CG_OK;
        } else return dataset->state;
    }
}

cgns_subreg *cgi_get_subreg(cgns_file *cg, int B, int Z, int S)
{
    cgns_zone *zone;

    zone = cgi_get_zone(cg, B, Z);
    if (zone==0) return CG_OK;

    if (S > 0 && S <= zone->nsubreg) return &(zone->subreg[S-1]);

    cgi_error("ZoneSubRegion node number %d invalid", S);
    return NULL;
}

cgns_pzone *cgi_get_particle(cgns_file *cg, int B, int P)
{
    cgns_base *base;

    base = cgi_get_base(cg, B);
    if (base==0) return CG_OK;

    if (P>base->npzones || P<=0) {
        cgi_error("ParticleZone number %d invalid", P);
        return CG_OK;
    }
    return &(base->pzone[P-1]);
}

cgns_pcoor *cgi_get_particle_pcoor(cgns_file *cg, int B, int P, int C)
{
    cgns_pzone *pzone;

    pzone = cgi_get_particle(cg, B, P);
    if (pzone==0) return CG_OK;

    if (C>pzone->npcoor || C<=0) {
        cgi_error("ParticleCoordinates node number %d invalid", C);
        return CG_OK;
    }
    return &(pzone->pcoor[C-1]);
}

cgns_pcoor *cgi_get_particle_pcoorPC(cgns_file *cg, int B, int P)
{
    cgns_pzone *pzone;
    int i;

    pzone = cgi_get_particle(cg, B, P);
    if (pzone==0) return CG_OK;


    if (pzone->npcoor == 0 && (cg->mode == CG_MODE_WRITE || cg->mode == CG_MODE_MODIFY)) {
        pzone->pcoor = CGNS_NEW(cgns_pcoor, 1);
        if (pzone->pcoor == NULL) return CG_OK;
        strcpy(pzone->pcoor->name, "ParticleCoordinates");
        pzone->pcoor->id = 0;
        pzone->pcoor->link = 0;
        pzone->pcoor->ndescr = 0;
        pzone->pcoor->ncoords = 0;
        pzone->pcoor->data_class = CGNS_ENUMV( DataClassNull );
        pzone->pcoor->units = 0;
        pzone->pcoor->nuser_data = 0;

        if (cg->mode == CG_MODE_MODIFY) {
         /* Create node ParticleCoordinates_t node in file */
            if (cgi_new_node(pzone->id, "ParticleCoordinates", "ParticleCoordinates_t",
                 &pzone->pcoor->id, "MT", 0, 0, 0)) return CG_OK;
        }
        pzone->npcoor=1;
        return pzone->pcoor;
    } else {
        for (i=0; i<pzone->npcoor; i++) {
            if (strcmp(pzone->pcoor[i].name,"ParticleCoordinates")==0) {
                return &pzone->pcoor[i];
            }
        }
    }

    return CG_OK;
}

cgns_psol *cgi_get_particle_sol(cgns_file *cg, int B, int P, int S)
{
   cgns_pzone *pzone;

   pzone = cgi_get_particle(cg, B, P);
   if (pzone == 0) return CG_OK;

   if (S>pzone->nsols || S<=0) {
       cgi_error("Particle solution number %d invalid", S);
       return CG_OK;
   }

   return &(pzone->sol[S-1]);
}

cgns_array *cgi_get_particle_field(cgns_file *cg, int B, int P, int S, int F)
{
    cgns_psol *sol;

    sol = cgi_get_particle_sol(cg, B, P, S);
    if (sol==0) return CG_OK;

    if (F>sol->nfields || F<=0) {
        cgi_error("Particle solution array number  %d invalid", F);
        return CG_OK;
    }
    return &(sol->field[F-1]);
}

cgns_ziter *cgi_get_piter(cgns_file *cg, int B, int P)
{
   cgns_pzone *pzone;

   pzone = cgi_get_particle(cg, B, P);
   if (pzone==0) return CG_OK;

   if (pzone->piter == 0) {
       cgi_error("ParticleIterativeData_t node doesn't exist under ParticleZone %d", P);
       return CG_OK;
   } else return pzone->piter;
}

cgns_pequations *cgi_get_particle_equations(cgns_file *cg, int B, int P)
{
    if (P==0) {
        cgns_base *base=cgi_get_base(cg, B);
        if (base==0) return CG_OK;

        if (base->pequations == 0) {
            cgi_error("ParticleEquationSet_t Node doesn't exist under CGNSBase %d",B);
            return CG_OK;
        } else return base->pequations;
    } else {
        cgns_pzone *pzone=cgi_get_particle(cg, B, P);
        if (pzone==0) return CG_OK;

        if (pzone->equations == 0) {
            cgi_error("ParticleEquationSet_t Node doesn't exist under CGNSBase %d, ParticleZone %d",B,P);
            return CG_OK;
        } else return pzone->equations;
    }
}

cgns_pgoverning *cgi_get_particle_governing(cgns_file *cg, int B, int P)
{
    cgns_pequations *eq=cgi_get_particle_equations(cg, B, P);
    if (eq==0) return CG_OK;

    if (eq->governing==0) {
        if (P==0) cgi_error("ParticleGoverningEquations_t undefined for CGNSBase %d",B);
        else cgi_error("ParticleGoverningEquations_t undefined for CGNSBase %d, Particle %d", B, P);
        return CG_OK;
    } else return eq->governing;
}

/******************* Functions related to cg_goto **********************************/

static int cgi_add_posit(void *pos, char *label, int index, double id)
{
    if (posit_depth == CG_MAX_GOTO_DEPTH) {
        cgi_error("max goto depth exceeded");
        return CG_ERROR;
    }
    posit_stack[posit_depth].posit = pos;
    snprintf(posit_stack[posit_depth].label, sizeof(posit_stack[posit_depth].label), "%s", label);
    posit_stack[posit_depth].index = index;
    posit_stack[posit_depth].id = id;
    posit = &posit_stack[posit_depth++];
    return CG_OK;
}

static int cgi_next_posit(char *label, int index, char *name)
{
    int n;

    /* CGNSBase_t */

    if (0 == strcmp (posit->label, "CGNSBase_t")) {
        cgns_base *b = (cgns_base *)posit->posit;
        if (0 == strcmp (label, "Zone_t")) {
            if (--index < 0) {
                for (n = 0; n < b->nzones; n++) {
                    if (0 == strcmp (b->zone[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < b->nzones) {
                posit_zone = index + 1;
                return cgi_add_posit((void *)&b->zone[index],
                           label, index + 1, b->zone[index].id);
            }
        }
        else if (0 == strcmp (label, "ParticleZone_t")) {
           if (--index < 0) {
               for (n = 0; n < b->npzones; n++) {
                   if (0 == strcmp (b->pzone[n].name, name)) {
                       index = n;
                       break;
                   }
               }
           }
           if (index >= 0 && index < b->npzones) {
               return cgi_add_posit((void *)&b->pzone[index],
                          label, index + 1, b->pzone[index].id);
           }
       }
        else if (0 == strcmp (label, "ReferenceState_t")) {
            if (b->state &&
                (index == 1 || 0 == strcmp (b->state->name, name))) {
                return cgi_add_posit((void *)b->state,
                           label, 1, b->state->id);
            }
        }
        else if (0 == strcmp (label, "Family_t")) {
            if (--index < 0) {
                for (n = 0; n < b->nfamilies; n++) {
                    if (0 == strcmp (b->family[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < b->nfamilies) {
                return cgi_add_posit((void *)&b->family[index],
                           label, index + 1, b->family[index].id);
            }
        }
        else if (0 == strcmp (label, "BaseIterativeData_t")) {
            if (b->biter &&
                (index == 1 || 0 == strcmp (b->biter->name, name))) {
                return cgi_add_posit((void *)b->biter,
                           label, 1, b->biter->id);
            }
        }
        else if (0 == strcmp (label, "ConvergenceHistory_t")) {
            if (b->converg &&
                (index == 1 || 0 == strcmp (b->converg->name, name))) {
                return cgi_add_posit((void *)b->converg,
                           label, 1, b->converg->id);
            }
        }
        else if (0 == strcmp (label, "FlowEquationSet_t")) {
            if (b->equations &&
                (index == 1 || 0 == strcmp (b->equations->name, name))) {
                return cgi_add_posit((void *)b->equations,
                           label, 1, b->equations->id);
            }
        }
        else if (0 == strcmp (label, "ParticleEquationSet_t")) {
            if (b->pequations &&
                (index == 1 || 0 == strcmp (b->pequations->name, name))) {
                return cgi_add_posit((void *)b->pequations,
                           label, 1, b->pequations->id);
            }
        }
        else if (0 == strcmp (label, "IntegralData_t")) {
            if (--index < 0) {
                for (n = 0; n < b->nintegrals; n++) {
                    if (0 == strcmp (b->integral[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < b->nintegrals) {
                return cgi_add_posit((void *)&b->integral[index],
                           label, index + 1, b->integral[index].id);
            }
        }
        else if (0 == strcmp (label, "UserDefinedData_t")) {
            if (--index < 0) {
                for (n = 0; n < b->nuser_data; n++) {
                    if (0 == strcmp (b->user_data[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < b->nuser_data) {
                return cgi_add_posit((void *)&b->user_data[index],
                           label, index + 1, b->user_data[index].id);
            }
        }
        else if (0 == strcmp (label, "Gravity_t")) {
            if (b->gravity &&
                (index == 1 || 0 == strcmp (b->gravity->name, name))) {
                return cgi_add_posit((void *)b->gravity,
                           label, 1, b->gravity->id);
            }
        }
        else if (0 == strcmp (label, "Axisymmetry_t")) {
            if (b->axisym &&
                (index == 1 || 0 == strcmp (b->axisym->name, name))) {
                return cgi_add_posit((void *)b->axisym,
                           label, 1, b->axisym->id);
            }
        }
        else if (0 == strcmp (label, "RotatingCoordinates_t")) {
            if (b->rotating &&
                (index == 1 || 0 == strcmp (b->rotating->name, name))) {
                return cgi_add_posit((void *)b->rotating,
                           label, 1, b->rotating->id);
            }
        }
        else
            return CG_INCORRECT_PATH;
    }

    /* Zone_t */

    else if (0 == strcmp (posit->label, "Zone_t")) {
        cgns_zone *z = (cgns_zone *)posit->posit;
        if (0 == strcmp (label, "GridCoordinates_t")) {
            if (--index < 0) {
                for (n = 0; n < z->nzcoor; n++) {
                    if (0 == strcmp (z->zcoor[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index <  z->nzcoor) {
                return cgi_add_posit((void *)&z->zcoor[index],
                           label, index + 1, z->zcoor[index].id);
            }
        }
        else if (0 == strcmp (label, "ZoneIterativeData_t")) {
            if (z->ziter &&
                (index == 1 || 0 == strcmp (z->ziter->name, name))) {
                return cgi_add_posit((void *)z->ziter,
                           label, 1, z->ziter->id);
            }
        }
        else if (0 == strcmp (label, "Elements_t")) {
            if (--index < 0) {
                for (n = 0; n < z->nsections; n++) {
                    if (0 == strcmp (z->section[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < z->nsections) {
                return cgi_add_posit((void *)&z->section[index],
                           label, index + 1, z->section[index].id);
            }
        }
        else if (0 == strcmp (label, "FlowSolution_t")) {
            if (--index < 0) {
                for (n = 0; n < z->nsols; n++) {
                    if (0 == strcmp (z->sol[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < z->nsols) {
                return cgi_add_posit((void *)&z->sol[index],
                           label, index + 1, z->sol[index].id);
            }
        }
        else if (0 == strcmp (label, "RigidGridMotion_t")) {
            if (--index < 0) {
                for (n = 0; n < z->nrmotions; n++) {
                    if (0 == strcmp (z->rmotion[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < z->nrmotions) {
                return cgi_add_posit((void *)&z->rmotion[index],
                           label, index + 1, z->rmotion[index].id);
            }
        }
        else if (0 == strcmp (label, "ArbitraryGridMotion_t")) {
            if (--index < 0) {
                for (n = 0; n < z->namotions; n++) {
                    if (0 == strcmp (z->amotion[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < z->namotions) {
                return cgi_add_posit((void *)&z->amotion[index],
                           label, index + 1, z->amotion[index].id);
            }
        }
        else if (0 == strcmp (label, "ZoneGridConnectivity_t")) {
            if (--index < 0) {
                for (n = 0; n < z->nzconn; n++) {
                    if (0 == strcmp (z->zconn[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < z->nzconn) {
                return cgi_add_posit((void *)&z->zconn[index],
                           label, index + 1, z->zconn[index].id);
            }
        }
        else if (0 == strcmp (label, "ZoneBC_t")) {
            if (z->zboco &&
                (index == 1 || 0 == strcmp (z->zboco->name, name))) {
                return cgi_add_posit((void *)z->zboco,
                           label, 1, z->zboco->id);
            }
        }
        else if (0 == strcmp (label, "DiscreteData_t")) {
            if (--index < 0) {
                for (n = 0; n < z->ndiscrete; n++) {
                    if (0 == strcmp (z->discrete[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < z->ndiscrete) {
                return cgi_add_posit((void *)&z->discrete[index],
                           label, index + 1, z->discrete[index].id);
            }
        }
        else if (0 == strcmp (label, "FlowEquationSet_t")) {
            if (z->equations &&
                (index == 1 || 0 == strcmp (z->equations->name, name))) {
                return cgi_add_posit((void *)z->equations,
                           label, 1, z->equations->id);
            }
        }
        else if (0 == strcmp (label, "ConvergenceHistory_t")) {
            if (z->converg &&
                (index == 1 || 0 == strcmp (z->converg->name, name))) {
                return cgi_add_posit((void *)z->converg,
                           label, 1, z->converg->id);
            }
        }
        else if (0 == strcmp (label, "IntegralData_t")) {
            if (--index < 0) {
                for (n = 0; n < z->nintegrals; n++) {
                    if (0 == strcmp (z->integral[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < z->nintegrals) {
                return cgi_add_posit((void *)&z->integral[index],
                           label, index + 1, z->integral[index].id);
            }
        }
        else if (0 == strcmp (label, "ReferenceState_t")) {
            if (z->state &&
                (index == 1 || 0 == strcmp (z->state->name, name))) {
                return cgi_add_posit((void *)z->state,
                           label, 1, z->state->id);
            }
        }
        else if (0 == strcmp (label, "UserDefinedData_t")) {
            if (--index < 0) {
                for (n = 0; n < z->nuser_data; n++) {
                    if (0 == strcmp (z->user_data[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < z->nuser_data) {
                return cgi_add_posit((void *)&z->user_data[index],
                           label, index + 1, z->user_data[index].id);
            }
        }
        else if (0 == strcmp (label, "RotatingCoordinates_t")) {
            if (z->rotating &&
                (index == 1 || 0 == strcmp (z->rotating->name, name))) {
                return cgi_add_posit((void *)z->rotating,
                           label, 1, z->rotating->id);
            }
        }
        else if (0 == strcmp (label, "ZoneSubRegion_t")) {
            if (--index < 0) {
                for (n = 0; n < z->nsubreg; n++) {
                    if (0 == strcmp (z->subreg[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < z->nsubreg) {
                return cgi_add_posit((void *)&z->subreg[index],
                           label, index + 1, z->subreg[index].id);
            }
        }
        else
            return CG_INCORRECT_PATH;
    }

    /* ParticleZone_t*/

    else if (0 == strcmp (posit->label, "ParticleZone_t")) {
        cgns_pzone *p = (cgns_pzone *)posit->posit;
        if (0 == strcmp (label, "ParticleCoordinates_t")) {
            if (--index < 0) {
                for (n = 0; n < p->npcoor; n++) {
                    if (0 == strcmp (p->pcoor[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index <  p->npcoor) {
                return cgi_add_posit((void *)&p->pcoor[index],
                           label, index + 1, p->pcoor[index].id);
            }
        }
        else if (0 == strcmp (label, "ParticleIterativeData_t")) {
            if (p->piter &&
                (index == 1 || 0 == strcmp (p->piter->name, name))) {
                return cgi_add_posit((void *)p->piter,
                           label, 1, p->piter->id);
            }
        }
        else if (0 == strcmp (label, "ParticleSolution_t")) {
            if (--index < 0) {
                for (n = 0; n < p->nsols; n++) {
                    if (0 == strcmp (p->sol[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < p->nsols) {
                return cgi_add_posit((void *)&p->sol[index],
                           label, index + 1, p->sol[index].id);
            }
        }
        else if (0 == strcmp (label, "ParticleEquationSet_t")) {
            if (p->equations &&
                (index == 1 || 0 == strcmp (p->equations->name, name))) {
                return cgi_add_posit((void *)p->equations,
                           label, 1, p->equations->id);
            }
        }
        else if (0 == strcmp (label, "IntegralData_t")) {
            if (--index < 0) {
                for (n = 0; n < p->nintegrals; n++) {
                    if (0 == strcmp (p->integral[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < p->nintegrals) {
                return cgi_add_posit((void *)&p->integral[index],
                           label, index + 1, p->integral[index].id);
            }
        }
        else if (0 == strcmp (label, "ReferenceState_t")) {
            if (p->state &&
                (index == 1 || 0 == strcmp (p->state->name, name))) {
                return cgi_add_posit((void *)p->state,
                           label, 1, p->state->id);
            }
        }
        else if (0 == strcmp (label, "UserDefinedData_t")) {
            if (--index < 0) {
                for (n = 0; n < p->nuser_data; n++) {
                    if (0 == strcmp (p->user_data[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < p->nuser_data) {
                return cgi_add_posit((void *)&p->user_data[index],
                           label, index + 1, p->user_data[index].id);
            }
        }
        else
            return CG_INCORRECT_PATH;
    }

    /* GridCoordinates_t */

    else if (0 == strcmp (posit->label, "GridCoordinates_t")) {
        cgns_zcoor *z = (cgns_zcoor *)posit->posit;
        if (0 == strcmp (label, "DataArray_t")) {
            if (--index < 0) {
                for (n = 0; n < z->ncoords; n++) {
                    if (0 == strcmp (z->coord[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < z->ncoords) {
                return cgi_add_posit((void *)&z->coord[index],
                           label, index + 1, z->coord[index].id);
            }
        }
        else if (0 == strcmp (label, "UserDefinedData_t")) {
            if (--index < 0) {
                for (n = 0; n < z->nuser_data; n++) {
                    if (0 == strcmp (z->user_data[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < z->nuser_data) {
                return cgi_add_posit((void *)&z->user_data[index],
                           label, index + 1, z->user_data[index].id);
            }
        }
        else
            return CG_INCORRECT_PATH;
    }

    /* ParticleCoordinates_t */

    else if (0 == strcmp (posit->label, "ParticleCoordinates_t")) {
        cgns_pcoor *p = (cgns_pcoor *)posit->posit;
        if (0 == strcmp (label, "DataArray_t")) {
            if (--index < 0) {
                for (n = 0; n < p->ncoords; n++) {
                    if (0 == strcmp (p->coord[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < p->ncoords) {
                return cgi_add_posit((void *)&p->coord[index],
                           label, index + 1, p->coord[index].id);
            }
        }
        else if (0 == strcmp (label, "UserDefinedData_t")) {
            if (--index < 0) {
                for (n = 0; n < p->nuser_data; n++) {
                    if (0 == strcmp (p->user_data[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < p->nuser_data) {
                return cgi_add_posit((void *)&p->user_data[index],
                           label, index + 1, p->user_data[index].id);
            }
        }
        else
            return CG_INCORRECT_PATH;
    }

    /* FlowSolution_t */

    else if (0 == strcmp (posit->label, "FlowSolution_t")) {
        cgns_sol *s = (cgns_sol *)posit->posit;
        if (0 == strcmp (label, "DataArray_t")) {
            if (--index < 0) {
                for (n = 0; n < s->nfields; n++) {
                    if (0 == strcmp (s->field[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < s->nfields) {
                return cgi_add_posit((void *)&s->field[index],
                           label, index + 1, s->field[index].id);
            }
        }
        else if (0 == strcmp (label, "UserDefinedData_t")) {
            if (--index < 0) {
                for (n = 0; n < s->nuser_data; n++) {
                    if (0 == strcmp (s->user_data[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < s->nuser_data) {
                return cgi_add_posit((void *)&s->user_data[index],
                           label, index + 1, s->user_data[index].id);
            }
        }
        else
            return CG_INCORRECT_PATH;
    }

    /* ParticleSolution_t */

    else if (0 == strcmp (posit->label, "ParticleSolution_t")) {
        cgns_psol *s = (cgns_psol *)posit->posit;
        if (0 == strcmp (label, "DataArray_t")) {
            if (--index < 0) {
                for (n = 0; n < s->nfields; n++) {
                    if (0 == strcmp (s->field[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < s->nfields) {
                return cgi_add_posit((void *)&s->field[index],
                           label, index + 1, s->field[index].id);
            }
        }
        else if (0 == strcmp (label, "UserDefinedData_t")) {
            if (--index < 0) {
                for (n = 0; n < s->nuser_data; n++) {
                    if (0 == strcmp (s->user_data[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < s->nuser_data) {
                return cgi_add_posit((void *)&s->user_data[index],
                           label, index + 1, s->user_data[index].id);
            }
        }
        else
            return CG_INCORRECT_PATH;
    }

    /* ZoneGridConnectivity_t */

    else if (0 == strcmp (posit->label, "ZoneGridConnectivity_t")) {
        cgns_zconn *z = (cgns_zconn *)posit->posit;
        if (0 == strcmp (label, "OversetHoles_t")) {
            if (--index < 0) {
                for (n = 0; n < z->nholes; n++) {
                    if (0 == strcmp (z->hole[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < z->nholes) {
                return cgi_add_posit((void *)&z->hole[index],
                           label, index + 1, z->hole[index].id);
            }
        }
        else if (0 == strcmp (label, "GridConnectivity_t")) {
            if (--index < 0) {
                for (n = 0; n < z->nconns; n++) {
                    if (0 == strcmp (z->conn[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < z->nconns) {
                return cgi_add_posit((void *)&z->conn[index],
                           label, index + 1, z->conn[index].id);
            }
        }
        else if (0 == strcmp (label, "GridConnectivity1to1_t")) {
            if (--index < 0) {
                for (n = 0; n < z->n1to1; n++) {
                    if (0 == strcmp (z->one21[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < z->n1to1) {
                return cgi_add_posit((void *)&z->one21[index],
                           label, index + 1, z->one21[index].id);
            }
        }
        else if (0 == strcmp (label, "UserDefinedData_t")) {
            if (--index < 0) {
                for (n = 0; n < z->nuser_data; n++) {
                    if (0 == strcmp (z->user_data[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < z->nuser_data) {
                return cgi_add_posit((void *)&z->user_data[index],
                           label, index + 1, z->user_data[index].id);
            }
        }
        else
            return CG_INCORRECT_PATH;
    }

    /* OversetHoles_t */

    else if (0 == strcmp (posit->label, "OversetHoles_t")) {
        cgns_hole *h = (cgns_hole *)posit->posit;
        if (0 == strcmp (label, "UserDefinedData_t")) {
            if (--index < 0) {
                for (n = 0; n < h->nuser_data; n++) {
                    if (0 == strcmp (h->user_data[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < h->nuser_data) {
                return cgi_add_posit((void *)&h->user_data[index],
                           label, index + 1, h->user_data[index].id);
            }
        }
        else
            return CG_INCORRECT_PATH;
    }

    /* GridConnectivity_t */

    else if (0 == strcmp (posit->label, "GridConnectivity_t")) {
        cgns_conn *c = (cgns_conn *)posit->posit;
        if (0 == strcmp (label, "GridConnectivityProperty_t")) {
            if (c->cprop &&
                (index == 1 || 0 == strcmp (c->cprop->name, name))) {
                return cgi_add_posit((void *)c->cprop,
                           label, 1, c->cprop->id);
            }
        }
        else if (0 == strcmp (label, "UserDefinedData_t")) {
            if (--index < 0) {
                for (n = 0; n < c->nuser_data; n++) {
                    if (0 == strcmp (c->user_data[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < c->nuser_data) {
                return cgi_add_posit((void *)&c->user_data[index],
                           label, index + 1, c->user_data[index].id);
            }
        }
        else
            return CG_INCORRECT_PATH;
    }

    /* GridConnectivity1to1_t */

    else if (0 == strcmp (posit->label, "GridConnectivity1to1_t")) {
        cgns_1to1 *c = (cgns_1to1 *)posit->posit;
        if (0 == strcmp (label, "GridConnectivityProperty_t")) {
            if (c->cprop &&
                (index == 1 || 0 == strcmp (c->cprop->name, name))) {
                return cgi_add_posit((void *)c->cprop,
                           label, 1, c->cprop->id);
            }
        }
        else if (0 == strcmp (label, "UserDefinedData_t")) {
            if (--index < 0) {
                for (n = 0; n < c->nuser_data; n++) {
                    if (0 == strcmp (c->user_data[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < c->nuser_data) {
                return cgi_add_posit((void *)&c->user_data[index],
                           label, index + 1, c->user_data[index].id);
            }
        }
        else
            return CG_INCORRECT_PATH;
    }

    /* ZoneBC_t */

    else if (0 == strcmp (posit->label, "ZoneBC_t")) {
        cgns_zboco *z = (cgns_zboco *)posit->posit;
        if (0 == strcmp (label, "BC_t")) {
            if (--index < 0) {
                for (n = 0; n < z->nbocos; n++) {
                    if (0 == strcmp (z->boco[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < z->nbocos) {
                return cgi_add_posit((void *)&z->boco[index],
                           label, index + 1, z->boco[index].id);
            }
        }
        else if (0 == strcmp (label, "ReferenceState_t")) {
            if (z->state &&
                (index == 1 || 0 == strcmp (z->state->name, name))) {
                return cgi_add_posit((void *)z->state,
                           label, 1, z->state->id);
            }
        }
        else if (0 == strcmp (label, "UserDefinedData_t")) {
            if (--index < 0) {
                for (n = 0; n < z->nuser_data; n++) {
                    if (0 == strcmp (z->user_data[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < z->nuser_data) {
                return cgi_add_posit((void *)&z->user_data[index],
                           label, index + 1, z->user_data[index].id);
            }
        }
        else
            return CG_INCORRECT_PATH;
    }

    /* BC_t */

    else if (0 == strcmp (posit->label, "BC_t")) {
        cgns_boco *b = (cgns_boco *)posit->posit;
        if (0 == strcmp (label, "BCDataSet_t")) {
            if (--index < 0) {
                for (n = 0; n < b->ndataset; n++) {
                    if (0 == strcmp (b->dataset[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < b->ndataset) {
                return cgi_add_posit((void *)&b->dataset[index],
                           label, index + 1, b->dataset[index].id);
            }
        }
        else if (0 == strcmp (label, "BCProperty_t")) {
            if (b->bprop &&
                (index == 1 || 0 == strcmp (b->bprop->name, name))) {
                return cgi_add_posit((void *)b->bprop,
                           label, 1, b->bprop->id);
            }
        }
        else if (0 == strcmp (label, "ReferenceState_t")) {
            if (b->state &&
                (index == 1 || 0 == strcmp (b->state->name, name))) {
                return cgi_add_posit((void *)b->state,
                           label, 1, b->state->id);
            }
        }
        else if (0 == strcmp (label, "UserDefinedData_t")) {
            if (--index < 0) {
                for (n = 0; n < b->nuser_data; n++) {
                    if (0 == strcmp (b->user_data[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < b->nuser_data) {
                return cgi_add_posit((void *)&b->user_data[index],
                           label, index + 1, b->user_data[index].id);
            }
        }
        else if (0 == strcmp (label, "IndexArray_t")) {
            if (b->ptset &&
                (index == 1 || 0 == strcmp (b->ptset->name, name))) {
                return cgi_add_posit((void *)b->ptset,
                           label, 1, b->ptset->id);
            }
        }
        else
            return CG_INCORRECT_PATH;
    }

    /* BCDataSet_t and FamilyBCDataSet_t */

    else if (0 == strcmp (posit->label, "BCDataSet_t") ||
             0 == strcmp (posit->label, "FamilyBCDataSet_t")) {
        cgns_dataset *d = (cgns_dataset *)posit->posit;
        if (0 == strcmp (label, "BCData_t")) {
            if (d->dirichlet && (index == CGNS_ENUMV(Dirichlet) ||
                0 == strcmp (d->dirichlet->name, name))) {
                return cgi_add_posit((void *)d->dirichlet,
                           label, 1, d->dirichlet->id);
            }
            if (d->neumann && (index == CGNS_ENUMV(Neumann) ||
                0 == strcmp (d->neumann->name, name))) {
                return cgi_add_posit((void *)d->neumann,
                           label, 1, d->neumann->id);
            }
        }
        else if (0 == strcmp (label, "ReferenceState_t")) {
            if (d->state &&
                (index == 1 || 0 == strcmp (d->state->name, name))) {
                return cgi_add_posit((void *)d->state,
                           label, 1, d->state->id);
            }
        }
        else if (0 == strcmp (label, "UserDefinedData_t")) {
            if (--index < 0) {
                for (n = 0; n < d->nuser_data; n++) {
                    if (0 == strcmp (d->user_data[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < d->nuser_data) {
                return cgi_add_posit((void *)&d->user_data[index],
                           label, index + 1, d->user_data[index].id);
            }
        }
        else
            return CG_INCORRECT_PATH;
    }

    /* BCData_t */

    else if (0 == strcmp (posit->label, "BCData_t")) {
        cgns_bcdata *b = (cgns_bcdata *)posit->posit;
        if (0 == strcmp (label, "DataArray_t")) {
            if (--index < 0) {
                for (n = 0; n < b->narrays; n++) {
                    if (0 == strcmp (b->array[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < b->narrays) {
                return cgi_add_posit((void *)&b->array[index],
                           label, index + 1, b->array[index].id);
            }
        }
        else if (0 == strcmp (label, "UserDefinedData_t")) {
            if (--index < 0) {
                for (n = 0; n < b->nuser_data; n++) {
                    if (0 == strcmp (b->user_data[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < b->nuser_data) {
                return cgi_add_posit((void *)&b->user_data[index],
                           label, index + 1, b->user_data[index].id);
            }
        }
        else
            return CG_INCORRECT_PATH;
    }

    /* DiscreteData_t */

    else if (0 == strcmp (posit->label, "DiscreteData_t")) {
        cgns_discrete *d = (cgns_discrete *)posit->posit;
        if (0 == strcmp (label, "DataArray_t")) {
            if (--index < 0) {
                for (n = 0; n < d->narrays; n++) {
                    if (0 == strcmp (d->array[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < d->narrays) {
                return cgi_add_posit((void *)&d->array[index],
                           label, index + 1, d->array[index].id);
            }
        }
        else if (0 == strcmp (label, "UserDefinedData_t")) {
            if (--index < 0) {
                for (n = 0; n < d->nuser_data; n++) {
                    if (0 == strcmp (d->user_data[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < d->nuser_data) {
                return cgi_add_posit((void *)&d->user_data[index],
                           label, index + 1, d->user_data[index].id);
            }
        }
        else
            return CG_INCORRECT_PATH;
    }

    /* FlowEquationSet_t */

    else if (0 == strcmp (posit->label, "FlowEquationSet_t")) {
        cgns_equations *e = (cgns_equations *)posit->posit;
        if (0 == strcmp (label, "GoverningEquations_t")) {
            if (e->governing &&
                (index == 1 || 0 == strcmp (e->governing->name, name))) {
                return cgi_add_posit((void *)e->governing,
                           label, 1, e->governing->id);
            }
        }
        else if (0 == strcmp (label, "GasModel_t")) {
            if (e->gas &&
                (index == 1 || 0 == strcmp (e->gas->name, name))) {
                return cgi_add_posit((void *)e->gas,
                           label, 1, e->gas->id);
            }
        }
        else if (0 == strcmp (label, "ViscosityModel_t")) {
            if (e->visc &&
                (index == 1 || 0 == strcmp (e->visc->name, name))) {
                return cgi_add_posit((void *)e->visc,
                           label, 1, e->visc->id);
            }
        }
        else if (0 == strcmp (label, "ThermalConductivityModel_t")) {
            if (e->conduct &&
                (index == 1 || 0 == strcmp (e->conduct->name, name))) {
                return cgi_add_posit((void *)e->conduct,
                           label, 1, e->conduct->id);
            }
        }
        else if (0 == strcmp (label, "TurbulenceModel_t")) {
            if (e->turbulence &&
                (index == 1 || 0 == strcmp (e->turbulence->name, name))) {
                return cgi_add_posit((void *)e->turbulence,
                           label, 1, e->turbulence->id);
            }
        }
        else if (0 == strcmp (label, "TurbulenceClosure_t")) {
            if (e->closure &&
                (index == 1 || 0 == strcmp (e->closure->name, name))) {
                return cgi_add_posit((void *)e->closure,
                           label, 1, e->closure->id);
            }
        }
        else if (0 == strcmp (label, "ThermalRelaxationModel_t")) {
            if (e->relaxation &&
                (index == 1 || 0 == strcmp (e->relaxation->name, name))) {
                return cgi_add_posit((void *)e->relaxation,
                           label, 1, e->relaxation->id);
            }
        }
        else if (0 == strcmp (label, "ChemicalKineticsModel_t")) {
            if (e->chemkin &&
                (index == 1 || 0 == strcmp (e->chemkin->name, name))) {
                return cgi_add_posit((void *)e->chemkin,
                           label, 1, e->chemkin->id);
            }
        }
        else if (0 == strcmp (label, "EMConductivityModel_t")) {
            if (e->emconduct &&
                (index == 1 || 0 == strcmp (e->emconduct->name, name))) {
                return cgi_add_posit((void *)e->emconduct,
                           label, 1, e->emconduct->id);
            }
        }
        else if (0 == strcmp (label, "EMElectricFieldModel_t")) {
            if (e->elecfield &&
                (index == 1 || 0 == strcmp (e->elecfield->name, name))) {
                return cgi_add_posit((void *)e->elecfield,
                           label, 1, e->elecfield->id);
            }
        }
        else if (0 == strcmp (label, "EMMagneticFieldModel_t")) {
            if (e->magnfield &&
                (index == 1 || 0 == strcmp (e->magnfield->name, name))) {
                return cgi_add_posit((void *)e->magnfield,
                           label, 1, e->magnfield->id);
            }
        }
        else if (0 == strcmp (label, "UserDefinedData_t")) {
            if (--index < 0) {
                for (n = 0; n < e->nuser_data; n++) {
                    if (0 == strcmp (e->user_data[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < e->nuser_data) {
                return cgi_add_posit((void *)&e->user_data[index],
                           label, index + 1, e->user_data[index].id);
            }
        }
        else
            return CG_INCORRECT_PATH;
    }

    /* GoverningEquations_t */

    else if (0 == strcmp (posit->label, "GoverningEquations_t")) {
        cgns_governing *g = (cgns_governing *)posit->posit;
        if (0 == strcmp (label, "UserDefinedData_t")) {
            if (--index < 0) {
                for (n = 0; n < g->nuser_data; n++) {
                    if (0 == strcmp (g->user_data[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < g->nuser_data) {
                return cgi_add_posit((void *)&g->user_data[index],
                           label, index + 1, g->user_data[index].id);
            }
        }
        else
            return CG_INCORRECT_PATH;
    }

    /* GasModel_t */
    /* ViscosityModel_t */
    /* ThermalConductivityModel_t */
    /* TurbulenceModel_t */
    /* TurbulenceClosure_t */
    /* ThermalRelaxationModel_t */
    /* ChemicalKineticsModel_t */
    /* EMConductivityModel_t */
    /* EMElectricFieldModel_t */
    /* EMMagneticFieldModel_t */

    else if (0 == strcmp (posit->label, "GasModel_t") ||
             0 == strcmp (posit->label, "ViscosityModel_t") ||
             0 == strcmp (posit->label, "ThermalConductivityModel_t") ||
             0 == strcmp (posit->label, "TurbulenceModel_t") ||
             0 == strcmp (posit->label, "TurbulenceClosure_t") ||
             0 == strcmp (posit->label, "ThermalRelaxationModel_t") ||
             0 == strcmp (posit->label, "ChemicalKineticsModel_t") ||
             0 == strcmp (posit->label, "EMConductivityModel_t") ||
             0 == strcmp (posit->label, "EMElectricFieldModel_t") ||
             0 == strcmp (posit->label, "EMMagneticFieldModel_t")) {
        cgns_model *m = (cgns_model *)posit->posit;
        if (0 == strcmp (label, "DataArray_t")) {
            if (--index < 0) {
                for (n = 0; n < m->narrays; n++) {
                    if (0 == strcmp (m->array[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < m->narrays) {
                return cgi_add_posit((void *)&m->array[index],
                           label, index + 1, m->array[index].id);
            }
        }
        else if (0 == strcmp (label, "UserDefinedData_t")) {
            if (--index < 0) {
                for (n = 0; n < m->nuser_data; n++) {
                    if (0 == strcmp (m->user_data[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < m->nuser_data) {
                return cgi_add_posit((void *)&m->user_data[index],
                           label, index + 1, m->user_data[index].id);
            }
        }
        else
            return CG_INCORRECT_PATH;
    }

    /* ParticleEquationSet_t */

    else if (0 == strcmp (posit->label, "ParticleEquationSet_t")) {
        cgns_pequations *e = (cgns_pequations *)posit->posit;
        if (0 == strcmp (label, "ParticleGoverningEquations_t")) {
            if (e->governing &&
                (index == 1 || 0 == strcmp (e->governing->name, name))) {
                return cgi_add_posit((void *)e->governing,
                           label, 1, e->governing->id);
            }
        }
        else if (0 == strcmp (label, "ParticleCollisionModel_t")) {
            if (e->collision &&
                (index == 1 || 0 == strcmp (e->collision->name, name))) {
                return cgi_add_posit((void *)e->collision,
                           label, 1, e->collision->id);
            }
        }
        else if (0 == strcmp (label, "ParticleBreakupModel_t")) {
            if (e->breakup &&
                (index == 1 || 0 == strcmp (e->breakup->name, name))) {
                return cgi_add_posit((void *)e->breakup,
                           label, 1, e->breakup->id);
            }
        }
        else if (0 == strcmp (label, "ParticleForceModel_t")) {
            if (e->force &&
                (index == 1 || 0 == strcmp (e->force->name, name))) {
                return cgi_add_posit((void *)e->force,
                           label, 1, e->force->id);
            }
        }
        else if (0 == strcmp (label, "ParticleWallInteractionModel_t")) {
            if (e->wallinteract &&
                (index == 1 || 0 == strcmp (e->wallinteract->name, name))) {
                return cgi_add_posit((void *)e->wallinteract,
                           label, 1, e->wallinteract->id);
            }
        }
        else if (0 == strcmp (label, "ParticlePhaseChangeModel_t")) {
            if (e->phasechange &&
                (index == 1 || 0 == strcmp (e->phasechange->name, name))) {
                return cgi_add_posit((void *)e->phasechange,
                           label, 1, e->phasechange->id);
            }
        }

        else if (0 == strcmp (label, "UserDefinedData_t")) {
            if (--index < 0) {
                for (n = 0; n < e->nuser_data; n++) {
                    if (0 == strcmp (e->user_data[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < e->nuser_data) {
                return cgi_add_posit((void *)&e->user_data[index],
                           label, index + 1, e->user_data[index].id);
            }
        }
        else
            return CG_INCORRECT_PATH;
    }

    /* ParticleGoverningEquations_t */

    else if (0 == strcmp (posit->label, "ParticleGoverningEquations_t")) {
        cgns_pgoverning *g = (cgns_pgoverning *)posit->posit;
        if (0 == strcmp (label, "UserDefinedData_t")) {
            if (--index < 0) {
                for (n = 0; n < g->nuser_data; n++) {
                    if (0 == strcmp (g->user_data[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < g->nuser_data) {
                return cgi_add_posit((void *)&g->user_data[index],
                           label, index + 1, g->user_data[index].id);
            }
        }
        else
            return CG_INCORRECT_PATH;
    }


    /* ParticleCollisionModel_t */
    /* ParticleBreakupModel_t */
    /* ParticleForceModel_t */
    /* ParticleWallInteractionModel_t */
    /* ParticlePhaseChangeModel_t */

    else if (0 == strcmp (posit->label, "ParticleCollisionModel_t") ||
             0 == strcmp (posit->label, "ParticleBreakupModel_t") ||
             0 == strcmp (posit->label, "ParticleForceModel_t") ||
             0 == strcmp (posit->label, "ParticleWallInteractionModel_t") ||
             0 == strcmp (posit->label, "ParticlePhaseChangeModel_t")) {
        cgns_pmodel *m = (cgns_pmodel *)posit->posit;
        if (0 == strcmp (label, "DataArray_t")) {
            if (--index < 0) {
                for (n = 0; n < m->narrays; n++) {
                    if (0 == strcmp (m->array[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < m->narrays) {
                return cgi_add_posit((void *)&m->array[index],
                           label, index + 1, m->array[index].id);
            }
        }
        else if (0 == strcmp (label, "UserDefinedData_t")) {
            if (--index < 0) {
                for (n = 0; n < m->nuser_data; n++) {
                    if (0 == strcmp (m->user_data[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < m->nuser_data) {
                return cgi_add_posit((void *)&m->user_data[index],
                           label, index + 1, m->user_data[index].id);
            }
        }
        else
            return CG_INCORRECT_PATH;
    }

    /* ConvergenceHistory_t */

    else if (0 == strcmp (posit->label, "ConvergenceHistory_t")) {
        cgns_converg *c = (cgns_converg *)posit->posit;
        if (0 == strcmp (label, "DataArray_t")) {
            if (--index < 0) {
                for (n = 0; n < c->narrays; n++) {
                    if (0 == strcmp (c->array[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < c->narrays) {
                return cgi_add_posit((void *)&c->array[index],
                           label, index + 1, c->array[index].id);
            }
        }
        else if (0 == strcmp (label, "UserDefinedData_t")) {
            if (--index < 0) {
                for (n = 0; n < c->nuser_data; n++) {
                    if (0 == strcmp (c->user_data[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < c->nuser_data) {
                return cgi_add_posit((void *)&c->user_data[index],
                           label, index + 1, c->user_data[index].id);
            }
        }
        else
            return CG_INCORRECT_PATH;
    }

    /* IntegralData_t */

    else if (0 == strcmp (posit->label, "IntegralData_t")) {
        cgns_integral *i = (cgns_integral *)posit->posit;
        if (0 == strcmp (label, "DataArray_t")) {
            if (--index < 0) {
                for (n = 0; n < i->narrays; n++) {
                    if (0 == strcmp (i->array[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < i->narrays) {
                return cgi_add_posit((void *)&i->array[index],
                           label, index + 1, i->array[index].id);
            }
        }
        else if (0 == strcmp (label, "UserDefinedData_t")) {
            if (--index < 0) {
                for (n = 0; n < i->nuser_data; n++) {
                    if (0 == strcmp (i->user_data[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < i->nuser_data) {
                return cgi_add_posit((void *)&i->user_data[index],
                           label, index + 1, i->user_data[index].id);
            }
        }
        else
            return CG_INCORRECT_PATH;
    }

    /* ReferenceState_t */

    else if (0 == strcmp (posit->label, "ReferenceState_t")) {
        cgns_state *s = (cgns_state *)posit->posit;
        if (0 == strcmp (label, "DataArray_t")) {
            if (--index < 0) {
                for (n = 0; n < s->narrays; n++) {
                    if (0 == strcmp (s->array[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < s->narrays) {
                return cgi_add_posit((void *)&s->array[index],
                           label, index + 1, s->array[index].id);
            }
        }
        else if (0 == strcmp (label, "UserDefinedData_t")) {
            if (--index < 0) {
                for (n = 0; n < s->nuser_data; n++) {
                    if (0 == strcmp (s->user_data[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < s->nuser_data) {
                return cgi_add_posit((void *)&s->user_data[index],
                           label, index + 1, s->user_data[index].id);
            }
        }
        else
            return CG_INCORRECT_PATH;
    }

    /* Elements_t */

    else if (0 == strcmp (posit->label, "Elements_t")) {
        cgns_section *s = (cgns_section *)posit->posit;
        if (0 == strcmp (label, "UserDefinedData_t")) {
            if (--index < 0) {
                for (n = 0; n < s->nuser_data; n++) {
                    if (0 == strcmp (s->user_data[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < s->nuser_data) {
                return cgi_add_posit((void *)&s->user_data[index],
                           label, index + 1, s->user_data[index].id);
            }
        }
        else
            return CG_INCORRECT_PATH;
    }

    /* Family_t */

    else if (0 == strcmp (posit->label, "Family_t")) {
        cgns_family *f = (cgns_family *)posit->posit;
        if (0 == strcmp (label, "GeometryReference_t")) {
            if (--index < 0) {
                for (n = 0; n < f->ngeos; n++) {
                    if (0 == strcmp (f->geo[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < f->ngeos) {
                return cgi_add_posit((void *)&f->geo[index],
                           label, index + 1, f->geo[index].id);
            }
        }
        else if (0 == strcmp (label, "FamilyBC_t")) {
            if (--index < 0) {
                for (n = 0; n < f->nfambc; n++) {
                    if (0 == strcmp (f->fambc[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < f->nfambc) {
                return cgi_add_posit((void *)&f->fambc[index],
                           label, index + 1, f->fambc[index].id);
            }
        }
        else if (0 == strcmp (label, "RotatingCoordinates_t")) {
            if (f->rotating &&
                (index == 1 || 0 == strcmp (f->rotating->name, name))) {
                return cgi_add_posit((void *)f->rotating,
                           label, 1, f->rotating->id);
            }
        }
        else if (0 == strcmp (label, "UserDefinedData_t")) {
            if (--index < 0) {
                for (n = 0; n < f->nuser_data; n++) {
                    if (0 == strcmp (f->user_data[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < f->nuser_data) {
                return cgi_add_posit((void *)&f->user_data[index],
                           label, index + 1, f->user_data[index].id);
            }
        }
        /* CPEX 045: the interpolation nodes own DataArray_t children, so they
         * need a posit for the generic cg_narrays/cg_array_info interface to
         * reach them -- notably the LagrangeControlPoints extent, which is the
         * authoritative degree-of-freedom count. */
        else if (0 == strcmp (label, "ElementInterpolation_t")) {
            if (--index < 0) {
                for (n = 0; n < f->nelementinterpolation; n++) {
                    if (0 == strcmp (f->elementinterpolations[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < f->nelementinterpolation) {
                return cgi_add_posit((void *)&f->elementinterpolations[index],
                           label, index + 1, f->elementinterpolations[index].id);
            }
        }
        else if (0 == strcmp (label, "SolutionInterpolation_t")) {
            if (--index < 0) {
                for (n = 0; n < f->nsolutioninterpolation; n++) {
                    if (0 == strcmp (f->solutioninterpolations[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < f->nsolutioninterpolation) {
                return cgi_add_posit((void *)&f->solutioninterpolations[index],
                           label, index + 1, f->solutioninterpolations[index].id);
            }
        }
        /* ** FAMILY TREE ** */
        else if (0 == strcmp (label, "Family_t")) {
            if (--index < 0) {
                for (n = 0; n < f->nfamilies; n++) {
                    if (0 == strcmp (f->family[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }

            if (index >= 0 && index < f->nfamilies) {
                return cgi_add_posit((void *)&f->family[index],
                           label, index + 1, f->family[index].id);
            }
        }
        else
            return CG_INCORRECT_PATH;
    }

    /* GeometryReference_t */

    else if (0 == strcmp (posit->label, "GeometryReference_t")) {
        cgns_geo *g = (cgns_geo *)posit->posit;
        if (0 == strcmp (label, "UserDefinedData_t")) {
            if (--index < 0) {
                for (n = 0; n < g->nuser_data; n++) {
                    if (0 == strcmp (g->user_data[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < g->nuser_data) {
                return cgi_add_posit((void *)&g->user_data[index],
                           label, index + 1, g->user_data[index].id);
            }
        }
        else
            return CG_INCORRECT_PATH;
    }

    /* FamilyBC_t */

    else if (0 == strcmp (posit->label, "FamilyBC_t")) {
        cgns_fambc *f = (cgns_fambc *)posit->posit;
        if (0 == strcmp (label, "FamilyBCDataSet_t") ||
            /* backwards compatibility */
            0 == strcmp (label, "BCDataSet_t")) {
            if (--index < 0) {
                for (n = 0; n < f->ndataset; n++) {
                    if (0 == strcmp (f->dataset[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < f->ndataset) {
                return cgi_add_posit((void *)&f->dataset[index],
                           "FamilyBCDataSet_t", index + 1,
                           f->dataset[index].id);
            }
        }
        else
            return CG_INCORRECT_PATH;
    }

    /* RigidGridMotion_t */

    else if (0 == strcmp (posit->label, "RigidGridMotion_t")) {
        cgns_rmotion *m = (cgns_rmotion *)posit->posit;
        if (0 == strcmp (label, "DataArray_t")) {
            if (--index < 0) {
                for (n = 0; n < m->narrays; n++) {
                    if (0 == strcmp (m->array[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < m->narrays) {
                return cgi_add_posit((void *)&m->array[index],
                           label, index + 1, m->array[index].id);
            }
        }
        else if (0 == strcmp (label, "UserDefinedData_t")) {
            if (--index < 0) {
                for (n = 0; n < m->nuser_data; n++) {
                    if (0 == strcmp (m->user_data[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < m->nuser_data) {
                return cgi_add_posit((void *)&m->user_data[index],
                           label, index + 1, m->user_data[index].id);
            }
        }
        else
            return CG_INCORRECT_PATH;
    }

    /* ArbitraryGridMotion_t */

    else if (0 == strcmp (posit->label, "ArbitraryGridMotion_t")) {
        cgns_amotion *m = (cgns_amotion *)posit->posit;
        if (0 == strcmp (label, "DataArray_t")) {
            if (--index < 0) {
                for (n = 0; n < m->narrays; n++) {
                    if (0 == strcmp (m->array[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < m->narrays) {
                return cgi_add_posit((void *)&m->array[index],
                           label, index + 1, m->array[index].id);
            }
        }
        else if (0 == strcmp (label, "UserDefinedData_t")) {
            if (--index < 0) {
                for (n = 0; n < m->nuser_data; n++) {
                    if (0 == strcmp (m->user_data[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < m->nuser_data) {
                return cgi_add_posit((void *)&m->user_data[index],
                           label, index + 1, m->user_data[index].id);
            }
        }
        else
            return CG_INCORRECT_PATH;
    }

    /* BaseIterativeData_t */

    else if (0 == strcmp (posit->label, "BaseIterativeData_t")) {
        cgns_biter *b = (cgns_biter *)posit->posit;
        if (0 == strcmp (label, "DataArray_t")) {
            if (--index < 0) {
                for (n = 0; n < b->narrays; n++) {
                    if (0 == strcmp (b->array[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < b->narrays) {
                return cgi_add_posit((void *)&b->array[index],
                           label, index + 1, b->array[index].id);
            }
        }
        else if (0 == strcmp (label, "UserDefinedData_t")) {
            if (--index < 0) {
                for (n = 0; n < b->nuser_data; n++) {
                    if (0 == strcmp (b->user_data[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < b->nuser_data) {
                return cgi_add_posit((void *)&b->user_data[index],
                           label, index + 1, b->user_data[index].id);
            }
        }
        else
            return CG_INCORRECT_PATH;
    }

    /* ZoneIterativeData_t and ParticleIterativeData_t*/

    else if (0 == strcmp (posit->label, "ZoneIterativeData_t") ||
             0 == strcmp (posit->label, "ParticleIterativeData_t")) {
        cgns_ziter *z = (cgns_ziter *)posit->posit;
        if (0 == strcmp (label, "DataArray_t")) {
            if (--index < 0) {
                for (n = 0; n < z->narrays; n++) {
                    if (0 == strcmp (z->array[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < z->narrays) {
                return cgi_add_posit((void *)&z->array[index],
                           label, index + 1, z->array[index].id);
            }
        }
        else if (0 == strcmp (label, "UserDefinedData_t")) {
            if (--index < 0) {
                for (n = 0; n < z->nuser_data; n++) {
                    if (0 == strcmp (z->user_data[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < z->nuser_data) {
                return cgi_add_posit((void *)&z->user_data[index],
                           label, index + 1, z->user_data[index].id);
            }
        }
        else
            return CG_INCORRECT_PATH;
    }

    /* UserDefinedData_t */

    else if (0 == strcmp (posit->label, "UserDefinedData_t")) {
        cgns_user_data *u = (cgns_user_data *)posit->posit;
        if (0 == strcmp (label, "DataArray_t")) {
            if (--index < 0) {
                for (n = 0; n < u->narrays; n++) {
                    if (0 == strcmp (u->array[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < u->narrays) {
                return cgi_add_posit((void *)&u->array[index],
                           label, index + 1, u->array[index].id);
            }
        }
        else if (0 == strcmp (label, "UserDefinedData_t")) {
            if (--index < 0) {
                for (n = 0; n < u->nuser_data; n++) {
                    if (0 == strcmp (u->user_data[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < u->nuser_data) {
                return cgi_add_posit((void *)&u->user_data[index],
                           label, index + 1, u->user_data[index].id);
            }
        }
        else
            return CG_INCORRECT_PATH;
    }

    /* Gravity_t */

    else if (0 == strcmp (posit->label, "Gravity_t")) {
        cgns_gravity *g = (cgns_gravity *)posit->posit;
        if (0 == strcmp (label, "DataArray_t")) {
            if (--index < 0) {
                for (n = 0; n < g->narrays; n++) {
                    if (0 == strcmp (g->vector[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < g->narrays) {
                return cgi_add_posit((void *)&g->vector[index],
                           label, index + 1, g->vector[index].id);
            }
        }
        else if (0 == strcmp (label, "UserDefinedData_t")) {
            if (--index < 0) {
                for (n = 0; n < g->nuser_data; n++) {
                    if (0 == strcmp (g->user_data[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < g->nuser_data) {
                return cgi_add_posit((void *)&g->user_data[index],
                           label, index + 1, g->user_data[index].id);
            }
        }
        else
            return CG_INCORRECT_PATH;
    }

    /* Axisymmetry_t */

    else if (0 == strcmp (posit->label, "Axisymmetry_t")) {
        cgns_axisym *a = (cgns_axisym *)posit->posit;
        if (0 == strcmp (label, "DataArray_t")) {
            if (--index < 0) {
                for (n = 0; n < a->narrays; n++) {
                    if (0 == strcmp (a->array[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < a->narrays) {
                return cgi_add_posit((void *)&a->array[index],
                           label, index + 1, a->array[index].id);
            }
        }
        else if (0 == strcmp (label, "UserDefinedData_t")) {
            if (--index < 0) {
                for (n = 0; n < a->nuser_data; n++) {
                    if (0 == strcmp (a->user_data[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < a->nuser_data) {
                return cgi_add_posit((void *)&a->user_data[index],
                           label, index + 1, a->user_data[index].id);
            }
        }
        else
            return CG_INCORRECT_PATH;
    }

    /* RotatingCoordinates_t */

    else if (0 == strcmp (posit->label, "RotatingCoordinates_t")) {
        cgns_rotating *r = (cgns_rotating *)posit->posit;
        if (0 == strcmp (label, "DataArray_t")) {
            if (--index < 0) {
                for (n = 0; n < r->narrays; n++) {
                    if (0 == strcmp (r->array[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < r->narrays) {
                return cgi_add_posit((void *)&r->array[index],
                           label, index + 1, r->array[index].id);
            }
        }
        else if (0 == strcmp (label, "UserDefinedData_t")) {
            if (--index < 0) {
                for (n = 0; n < r->nuser_data; n++) {
                    if (0 == strcmp (r->user_data[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < r->nuser_data) {
                return cgi_add_posit((void *)&r->user_data[index],
                           label, index + 1, r->user_data[index].id);
            }
        }
        else
            return CG_INCORRECT_PATH;
    }

    /* BCProperty_t */

    else if (0 == strcmp (posit->label, "BCProperty_t")) {
        cgns_bprop *b = (cgns_bprop *)posit->posit;
        if (0 == strcmp (label, "WallFunction_t")) {
            if (b->bcwall &&
                (index == 1 || 0 == strcmp (b->bcwall->name, name))) {
                return cgi_add_posit((void *)b->bcwall,
                           label, 1, b->bcwall->id);
            }
        }
        else if (0 == strcmp (label, "Area_t")) {
            if (b->bcarea &&
                (index == 1 || 0 == strcmp (b->bcarea->name, name))) {
                return cgi_add_posit((void *)b->bcarea,
                           label, 1, b->bcarea->id);
            }
        }
        else if (0 == strcmp (label, "UserDefinedData_t")) {
            if (--index < 0) {
                for (n = 0; n < b->nuser_data; n++) {
                    if (0 == strcmp (b->user_data[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < b->nuser_data) {
                return cgi_add_posit((void *)&b->user_data[index],
                           label, index + 1, b->user_data[index].id);
            }
        }
        else
            return CG_INCORRECT_PATH;
    }

    /* WallFunction_t */

    else if (0 == strcmp (posit->label, "WallFunction_t")) {
        cgns_bcwall *w = (cgns_bcwall *)posit->posit;
        if (0 == strcmp (label, "UserDefinedData_t")) {
            if (--index < 0) {
                for (n = 0; n < w->nuser_data; n++) {
                    if (0 == strcmp (w->user_data[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < w->nuser_data) {
                return cgi_add_posit((void *)&w->user_data[index],
                           label, index + 1, w->user_data[index].id);
            }
        }
        else
            return CG_INCORRECT_PATH;
    }

    /* Area_t */

    else if (0 == strcmp (posit->label, "Area_t")) {
        cgns_bcarea *a = (cgns_bcarea *)posit->posit;
        if (0 == strcmp (label, "DataArray_t")) {
            if (--index < 0) {
                for (n = 0; n < a->narrays; n++) {
                    if (0 == strcmp (a->array[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < a->narrays) {
                return cgi_add_posit((void *)&a->array[index],
                           label, index + 1, a->array[index].id);
            }
        }
        else if (0 == strcmp (label, "UserDefinedData_t")) {
            if (--index < 0) {
                for (n = 0; n < a->nuser_data; n++) {
                    if (0 == strcmp (a->user_data[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < a->nuser_data) {
                return cgi_add_posit((void *)&a->user_data[index],
                           label, index + 1, a->user_data[index].id);
            }
        }
        else
            return CG_INCORRECT_PATH;
    }

    /* GridConnectivityProperty_t */

    else if (0 == strcmp (posit->label, "GridConnectivityProperty_t")) {
        cgns_cprop *c = (cgns_cprop *)posit->posit;
        if (0 == strcmp (label, "Periodic_t")) {
            if (c->cperio &&
                (index == 1 || 0 == strcmp (c->cperio->name, name))) {
                return cgi_add_posit((void *)c->cperio,
                           label, 1, c->cperio->id);
            }
        }
        else if (0 == strcmp (label, "AverageInterface_t")) {
            if (c->caverage &&
                (index == 1 || 0 == strcmp (c->caverage->name, name))) {
                return cgi_add_posit((void *)c->caverage,
                           label, 1, c->caverage->id);
            }
        }
        else if (0 == strcmp (label, "UserDefinedData_t")) {
            if (--index < 0) {
                for (n = 0; n < c->nuser_data; n++) {
                    if (0 == strcmp (c->user_data[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < c->nuser_data) {
                return cgi_add_posit((void *)&c->user_data[index],
                           label, index + 1, c->user_data[index].id);
            }
        }
        else
            return CG_INCORRECT_PATH;
    }

    /* Periodic_t */

    else if (0 == strcmp (posit->label, "Periodic_t")) {
        cgns_cperio *p = (cgns_cperio *)posit->posit;
        if (0 == strcmp (label, "DataArray_t")) {
            if (--index < 0) {
                for (n = 0; n < p->narrays; n++) {
                    if (0 == strcmp (p->array[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < p->narrays) {
                return cgi_add_posit((void *)&p->array[index],
                           label, index + 1, p->array[index].id);
            }
        }
        else if (0 == strcmp (label, "UserDefinedData_t")) {
            if (--index < 0) {
                for (n = 0; n < p->nuser_data; n++) {
                    if (0 == strcmp (p->user_data[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < p->nuser_data) {
                return cgi_add_posit((void *)&p->user_data[index],
                           label, index + 1, p->user_data[index].id);
            }
        }
        else
            return CG_INCORRECT_PATH;
    }

    /* AverageInterface_t */

    else if (0 == strcmp (posit->label, "AverageInterface_t")) {
        cgns_caverage *a = (cgns_caverage *)posit->posit;
        if (0 == strcmp (label, "UserDefinedData_t")) {
            if (--index < 0) {
                for (n = 0; n < a->nuser_data; n++) {
                    if (0 == strcmp (a->user_data[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < a->nuser_data) {
                return cgi_add_posit((void *)&a->user_data[index],
                           label, index + 1, a->user_data[index].id);
            }
        }
        else
            return CG_INCORRECT_PATH;
    }

    /* ZoneSubRegion_t */

    else if (0 == strcmp (posit->label, "ZoneSubRegion_t")) {
        cgns_subreg *r = (cgns_subreg *)posit->posit;
        if (0 == strcmp (label, "DataArray_t")) {
            if (--index < 0) {
                for (n = 0; n < r->narrays; n++) {
                    if (0 == strcmp (r->array[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < r->narrays) {
                return cgi_add_posit((void *)&r->array[index],
                           label, index + 1, r->array[index].id);
            }
        }
        else if (0 == strcmp (label, "UserDefinedData_t")) {
            if (--index < 0) {
                for (n = 0; n < r->nuser_data; n++) {
                    if (0 == strcmp (r->user_data[n].name, name)) {
                        index = n;
                        break;
                    }
                }
            }
            if (index >= 0 && index < r->nuser_data) {
                return cgi_add_posit((void *)&r->user_data[index],
                           label, index + 1, r->user_data[index].id);
            }
        }
        else
            return CG_INCORRECT_PATH;
    }

    /* invalid */

    else
        return CG_INCORRECT_PATH;

    return CG_NODE_NOT_FOUND;
}

int cgi_update_posit(int cnt, int *index, char **label)
{
    int n, ierr;
    double pid, id;
    char lab[33], name[33];

    if (posit == 0) {
        cgi_error("goto position not set");
        return CG_ERROR;
    }

    for (n = 0; n < cnt; n++) {
        if (index[n] > 0) {
            strcpy(lab, label[n]);
            *name = 0;
        }
        else if (0 == strcmp(label[n], ".")) {
            continue;
        }
        else if (0 == strcmp(label[n], "..")) {
            if (posit_depth == 1) {
                cgi_error("can't go up beyond CGNSBase_t node");
                posit = 0;
                return CG_ERROR;
            }
            if (0 == strcmp(posit->label, "Zone_t")) posit_zone = 0;
            posit_depth--;
            posit = &posit_stack[posit_depth-1];
            continue;
        }
        else {
            if (cgi_posit_id (&pid)) {
                posit = 0;
                return CG_ERROR;
            }
            strcpy(name, label[n]);
            if (cgio_get_node_id(cg->cgio, pid, name, &id)) {
                posit = 0;
                cgi_error ("goto path not found");
                return CG_NODE_NOT_FOUND;
            }
            if (cgio_get_label(cg->cgio, id, lab)) {
                posit = 0;
                cg_io_error("cgio_get_label");
                return CG_ERROR;
            }
        }
        ierr = cgi_next_posit(lab, index[n], name);
        if (ierr) {
            if (ierr == CG_INCORRECT_PATH) {
                cgi_error("can't go to label '%s' under '%s'",
                    lab, posit->label);
            }
            if (ierr == CG_NODE_NOT_FOUND) {
                if (index[n] > 0)
                    cgi_error("index %d, label '%s' not a child of '%s'",
                        index[n], lab, posit->label);
                else
                    cgi_error("node '%s' not a child of '%s'",
                        name, posit->label);
            }
            posit = 0;
            return ierr;
        }
    }

    return CG_OK;
}

int cgi_set_posit(int fn, int B, int n, int *index, char **label)
{
    cgns_base *base;

    /* initialize */
    posit = 0;
    posit_file = posit_base = posit_zone = posit_depth = 0;

    /* get file pointer */
    cg = cgi_get_file(fn);
    if (cg == 0) return CG_OK;

    base = cgi_get_base(cg, B);
    if (base == 0) return CG_NODE_NOT_FOUND;

    posit_file = fn;
    posit_base = B;
    cgi_add_posit((void *)base, "CGNSBase_t", B, base->id);

    return cgi_update_posit(n, index, label);
}

int cgi_posit_id(double *posit_id)
{
    /* check for valid posit */
    if (posit == 0) {
        cgi_error("No current position set by cg_goto\n");
        return CG_ERROR;
    }
    *posit_id = posit->id;
    return CG_OK;
}

cgns_posit *cgi_get_posit()
{
    /* check for valid posit */
    if (posit == 0) {
        cgi_error("No current position set by cg_goto\n");
        return NULL;
    }
    return posit;
}

int cgi_posit_index_dim()
{
    if (posit_base) {
        if (posit_zone)
            return cg->base[posit_base-1].zone[posit_zone-1].index_dim;
        return cg->base[posit_base-1].cell_dim;
    }
    return CG_OK;
}

/* All cgi_xxxxx_address functions return the memory address of the given *\
 * xxxxx data structure, depending on the parent pointed to by cg_goto.   *
\* All possible parents of a given data structure must be represented.    */

cgns_descr *cgi_descr_address(int local_mode, int given_no,
                              char const *given_name, int *ier)
{
    cgns_descr *descr=0;
    int n, allow_dup=0, error1=0, error2=0;
    double parent_id=0;

    /* check for valid posit */
    if (posit == 0) {
        cgi_error("No current position set by cg_goto\n");
        (*ier) = CG_ERROR;
        return CG_OK;
    }

/* Possible parents of Descriptor_t node:
 *  CGNSBase_t, Zone_t, GridCoordinates_t, Elements_t, FlowSolution_t,
 *  DiscreteData_t, ZoneGridConnectivity_t, GridConnectivity1to1_t,
 *  GridConnectivity_t, OversetHoles_t, ZoneBC_t, BC_t, BCDataSet_t,
 *  BCData_t, FlowEquationSet_t, GoverningEquations_t, GasModel_t,
 *  ViscosityModel_t, ThermalConductivityModel_t, TurbulenceClosure_t,
 *  TurbulenceModel_t, ThermalRelaxationModel_t, ChemicalKineticsModel_t,
 *  EMElectricFieldModel_t, EMMagneticFieldModel_t, ParticleCollisionModel_t,
 *  ParticleBreakupModel_t, ParticleForceModel_t, ParticleWallInteractionModel_t,
 *  ParticlePhaseChangeModel_t,  ConvergenceHistory_t, IntegralData_t, ReferenceState_t,
 *  DataArray_t, Family_t, GeometryReference_t, RigidGridMotion_t,
 *  ArbitraryGridMotion_t, BaseIterativeData_t, ZoneIterativeData_t,
 *  UserDefinedData_t, Gravity_t, Axisymmetry_t, RotatingCoordinates_t,
 *  BCProperty_t, WallFunction_t, Area_t,
 *  GridConnectivityProperty_t, Periodic_t, AverageInterface_t
 *  FamilyBCDataSet_t, ParticleZone_t, ParticleCoordinates_t,
 *  ParticleSolution_t, ParticleGoverningEquations_t
 */

    if (strcmp(posit->label,"CGNSBase_t")==0)
        ADDRESS4MULTIPLE(cgns_base, ndescr, descr, cgns_descr)
    else if (strcmp(posit->label,"Zone_t")==0)
        ADDRESS4MULTIPLE(cgns_zone, ndescr, descr, cgns_descr)
    else if (strcmp(posit->label,"GridCoordinates_t")==0)
        ADDRESS4MULTIPLE(cgns_zcoor, ndescr, descr, cgns_descr)
    else if (strcmp(posit->label,"ParticleCoordinates_t")==0)
        ADDRESS4MULTIPLE(cgns_pcoor, ndescr, descr, cgns_descr)
    else if (strcmp(posit->label,"Elements_t")==0)
        ADDRESS4MULTIPLE(cgns_section, ndescr, descr, cgns_descr)
    else if (strcmp(posit->label,"FlowSolution_t")==0)
        ADDRESS4MULTIPLE(cgns_sol, ndescr, descr, cgns_descr)
    else if (strcmp(posit->label,"ParticleSolution_t")==0)
        ADDRESS4MULTIPLE(cgns_psol, ndescr, descr, cgns_descr)
    else if (strcmp(posit->label,"DiscreteData_t")==0)
        ADDRESS4MULTIPLE(cgns_discrete, ndescr, descr, cgns_descr)
    else if (strcmp(posit->label,"ZoneGridConnectivity_t")==0)
        ADDRESS4MULTIPLE(cgns_zconn, ndescr, descr, cgns_descr)
    else if (strcmp(posit->label,"GridConnectivity1to1_t")==0)
        ADDRESS4MULTIPLE(cgns_1to1, ndescr, descr, cgns_descr)
    else if (strcmp(posit->label,"GridConnectivity_t")==0)
        ADDRESS4MULTIPLE(cgns_conn, ndescr, descr, cgns_descr)
    else if (strcmp(posit->label,"OversetHoles_t")==0)
        ADDRESS4MULTIPLE(cgns_hole, ndescr, descr, cgns_descr)
    else if (strcmp(posit->label,"ZoneBC_t")==0)
        ADDRESS4MULTIPLE(cgns_zboco, ndescr, descr, cgns_descr)
    else if (strcmp(posit->label,"BC_t")==0)
        ADDRESS4MULTIPLE(cgns_boco, ndescr, descr, cgns_descr)
    else if (strcmp(posit->label,"BCDataSet_t")==0 ||
             strcmp(posit->label,"FamilyBCDataSet_t")==0)
        ADDRESS4MULTIPLE(cgns_dataset, ndescr, descr, cgns_descr)
    else if (strcmp(posit->label,"BCData_t")==0)
        ADDRESS4MULTIPLE(cgns_bcdata, ndescr, descr, cgns_descr)
    else if (strcmp(posit->label,"FlowEquationSet_t")==0)
        ADDRESS4MULTIPLE(cgns_equations, ndescr, descr, cgns_descr)
    else if (strcmp(posit->label,"GoverningEquations_t")==0)
        ADDRESS4MULTIPLE(cgns_governing, ndescr, descr, cgns_descr)
    else if (strcmp(posit->label,"GasModel_t")==0 ||
         strcmp(posit->label,"ViscosityModel_t")==0 ||
         strcmp(posit->label,"ThermalConductivityModel_t")==0 ||
         strcmp(posit->label,"TurbulenceModel_t")==0 ||
         strcmp(posit->label,"TurbulenceClosure_t")==0 ||
         strcmp(posit->label,"ThermalRelaxationModel_t")==0 ||
         strcmp(posit->label,"ChemicalKineticsModel_t")==0 ||
         strcmp(posit->label,"EMElectricFieldModel_t")==0 ||
         strcmp(posit->label,"EMMagneticFieldModel_t")==0 ||
         strcmp(posit->label,"EMConductivityModel_t")==0)
        ADDRESS4MULTIPLE(cgns_model, ndescr, descr, cgns_descr)
    else if (strcmp(posit->label,"ParticleEquationSet_t")==0)
        ADDRESS4MULTIPLE(cgns_pequations, ndescr, descr, cgns_descr)
    else if (strcmp(posit->label,"ParticleGoverningEquations_t")==0)
        ADDRESS4MULTIPLE(cgns_pgoverning, ndescr, descr, cgns_descr)
    else if (strcmp(posit->label,"ParticleCollisionModel_t")==0 ||
         strcmp(posit->label,"ParticleBreakupModel_t")==0 ||
         strcmp(posit->label,"ParticleForceModel_t")==0 ||
         strcmp(posit->label,"ParticleWallInteractionModel_t")==0 ||
         strcmp(posit->label,"ParticlePhaseChangeModel_t")==0)
        ADDRESS4MULTIPLE(cgns_pmodel, ndescr, descr, cgns_descr)
    else if (strcmp(posit->label,"ConvergenceHistory_t")==0)
        ADDRESS4MULTIPLE(cgns_converg, ndescr, descr, cgns_descr)
    else if (strcmp(posit->label,"IntegralData_t")==0)
        ADDRESS4MULTIPLE(cgns_integral, ndescr, descr, cgns_descr)
    else if (strcmp(posit->label,"ReferenceState_t")==0)
        ADDRESS4MULTIPLE(cgns_state, ndescr, descr, cgns_descr)
    else if (strcmp(posit->label,"DataArray_t")==0)
        ADDRESS4MULTIPLE(cgns_array, ndescr, descr, cgns_descr)
    else if (strcmp(posit->label,"Family_t")==0)/* -- FAMILY TREE -- */
        ADDRESS4MULTIPLE(cgns_family, ndescr, descr, cgns_descr)
    else if (strcmp(posit->label,"GeometryReference_t")==0)
        ADDRESS4MULTIPLE(cgns_geo, ndescr, descr, cgns_descr)
    else if (strcmp(posit->label,"RigidGridMotion_t")==0)
        ADDRESS4MULTIPLE(cgns_rmotion, ndescr, descr, cgns_descr)
    else if (strcmp(posit->label,"ArbitraryGridMotion_t")==0)
        ADDRESS4MULTIPLE(cgns_amotion, ndescr, descr, cgns_descr)
    else if (strcmp(posit->label,"BaseIterativeData_t")==0)
        ADDRESS4MULTIPLE(cgns_biter, ndescr, descr, cgns_descr)
    else if (strcmp(posit->label,"ZoneIterativeData_t")==0 ||
             strcmp(posit->label,"ParticleIterativeData_t")==0)
        ADDRESS4MULTIPLE(cgns_ziter, ndescr, descr, cgns_descr)
    else if (strcmp(posit->label,"UserDefinedData_t")==0)
        ADDRESS4MULTIPLE(cgns_user_data, ndescr, descr, cgns_descr)
    else if (strcmp(posit->label,"Gravity_t")==0)
        ADDRESS4MULTIPLE(cgns_gravity, ndescr, descr, cgns_descr)
    else if (strcmp(posit->label,"Axisymmetry_t")==0)
        ADDRESS4MULTIPLE(cgns_axisym, ndescr, descr, cgns_descr)
    else if (strcmp(posit->label,"RotatingCoordinates_t")==0)
        ADDRESS4MULTIPLE(cgns_rotating, ndescr, descr, cgns_descr)
    else if (strcmp(posit->label,"BCProperty_t")==0)
        ADDRESS4MULTIPLE(cgns_bprop, ndescr, descr, cgns_descr)
    else if (strcmp(posit->label,"WallFunction_t")==0)
        ADDRESS4MULTIPLE(cgns_bcwall, ndescr, descr, cgns_descr)
    else if (strcmp(posit->label,"Area_t")==0)
        ADDRESS4MULTIPLE(cgns_bcarea, ndescr, descr, cgns_descr)
    else if (strcmp(posit->label,"GridConnectivityProperty_t")==0)
        ADDRESS4MULTIPLE(cgns_cprop, ndescr, descr, cgns_descr)
    else if (strcmp(posit->label,"Periodic_t")==0)
        ADDRESS4MULTIPLE(cgns_cperio, ndescr, descr, cgns_descr)
    else if (strcmp(posit->label,"AverageInterface_t")==0)
        ADDRESS4MULTIPLE(cgns_caverage, ndescr, descr, cgns_descr)
    else if (strcmp(posit->label,"ZoneSubRegion_t")==0)
        ADDRESS4MULTIPLE(cgns_subreg, ndescr, descr, cgns_descr)
    else if (strcmp(posit->label,"ParticleZone_t")==0)
        ADDRESS4MULTIPLE(cgns_pzone, ndescr, descr, cgns_descr)
    else {
        cgi_error("Descriptor_t node not supported under '%s' type node (cgi_descr_address)",
            posit->label);
        (*ier) = CG_INCORRECT_PATH;
        return CG_OK;
    }

    if (error1) {
        cgi_error("Duplicate child name found (%s) found under %s",
            given_name, posit->label);
        (*ier) = CG_ERROR;
        return CG_OK;
    }
    if (error2) {
        cgi_error("Descriptor number %d doesn't exist under %s",
               given_no, posit->label);
        (*ier) = CG_NODE_NOT_FOUND;
        return CG_OK;
    }
    if (parent_id) {    /* parent_id!=0 only when overwriting */
        if (cgi_delete_node (parent_id, descr->id)) {
            (*ier) = CG_ERROR;
            return CG_OK;
        }
        cgi_free_descr(descr);
    }
    return descr;
}

char *cgi_famname_address(int local_mode, int *ier)
{
    double *id, parent_id;
    char *family_name=0;
    int nnod;

    /* check for valid posit */
    if (posit == 0) {
        cgi_error("No current position set by cg_goto\n");
        (*ier) = CG_ERROR;
        return CG_OK;
    }

/* Possible parents of FamilyName_t node:
 *  Zone_t, BC_t, ZoneSubRegion_t, UserDefinedData_t,
 *  ParticleZone_t
 */
    if (strcmp(posit->label,"Zone_t")==0) {
        cgns_zone *zone = (cgns_zone *)posit->posit;
        family_name = zone->family_name;
        parent_id = zone->id;
    } else if (strcmp(posit->label,"BC_t")==0) {
        cgns_boco *boco = (cgns_boco *)posit->posit;
        family_name = boco->family_name;
        parent_id = boco->id;
    } else if (strcmp(posit->label,"UserDefinedData_t")==0) {
        cgns_user_data *user_data = (cgns_user_data *)posit->posit;
        family_name = user_data->family_name;
        parent_id = user_data->id;
    } else if (strcmp(posit->label,"ZoneSubRegion_t")==0) {
        cgns_subreg *subreg = (cgns_subreg *)posit->posit;
        family_name = subreg->family_name;
        parent_id = subreg->id;
    } else if (strcmp(posit->label,"ParticleZone_t")==0) {
       cgns_pzone *pzone = (cgns_pzone *)posit->posit;
       family_name = pzone->family_name;
       parent_id = pzone->id;
    } else {
       cgi_error("FamilyName_t node not supported under '%s' type node",posit->label);
       (*ier) = CG_INCORRECT_PATH;
       return CG_OK;
    }
    if (cg->mode == CG_MODE_MODIFY && local_mode == CG_MODE_WRITE) {
        if (cgi_get_nodes(parent_id, "FamilyName_t", &nnod, &id)) {/* -- FAMILY TREE -- */
            *ier = CG_ERROR;
            return CG_OK;
        }
        if (nnod>0) {
            if (cgi_delete_node (parent_id, id[0])) {
                (*ier) = CG_ERROR;
                return CG_OK;
            }
            CGNS_FREE(id);
        }
    }
    return family_name;
}

cgns_famname *cgi_multfam_address(int local_mode, int given_no,
                                  char const *given_name, int *ier)
{
    cgns_famname *famname=0;
    int n, allow_dup=0, error1=0, error2=0;
    double parent_id=0;

    if (posit == 0) {
        cgi_error("No current position set by cg_goto\n");
        (*ier) = CG_ERROR;
        return CG_OK;
    }
    if (0 == strcmp(posit->label, "Zone_t"))
        ADDRESS4MULTIPLE(cgns_zone, nfamname, famname, cgns_famname)
    else if (0 == strcmp(posit->label, "BC_t"))
        ADDRESS4MULTIPLE(cgns_boco, nfamname, famname, cgns_famname)
    else if (0 == strcmp(posit->label, "ZoneSubRegion_t"))
        ADDRESS4MULTIPLE(cgns_subreg, nfamname, famname, cgns_famname)
    else if (0 == strcmp(posit->label, "UserDefinedData_t"))
        ADDRESS4MULTIPLE(cgns_user_data, nfamname, famname, cgns_famname)
    else if (0 == strcmp(posit->label, "Family_t")) /* ** FAMILY TREE ** */
        ADDRESS4MULTIPLE(cgns_family, nfamname, famname, cgns_famname)
    else if (0 == strcmp(posit->label, "ParticleZone_t"))
        ADDRESS4MULTIPLE(cgns_pzone, nfamname, famname, cgns_famname)
    else {
        cgi_error("AdditionalFamilyName_t node not supported under '%s' type node",posit->label);
        (*ier) = CG_INCORRECT_PATH;
        return CG_OK;
    }
    if (error1) {
        cgi_error("Duplicate child name found (%s) found under %s",
            given_name, posit->label);
        (*ier) = CG_ERROR;
        return CG_OK;
    }
    if (error2) {
        cgi_error("AdditionalFamilyName index number %d doesn't exist under %s",
            given_no, posit->label);
        (*ier) = CG_NODE_NOT_FOUND;
        return CG_OK;
    }
    if (parent_id) {     /* parent_id!=0 only when overwriting */
        if (cgi_delete_node (parent_id, famname->id)) {
            (*ier) = CG_ERROR;
            return CG_OK;
        }
    }
    return famname;
}

CGNS_ENUMV(DataClass_t) *cgi_dataclass_address(int local_mode, int *ier)
{
    double *id, parent_id;
    CGNS_ENUMV( DataClass_t ) *data_class=0;
    int nnod;

    /* check for valid posit */
    if (posit == 0) {
        cgi_error("No current position set by cg_goto\n");
        (*ier) = CG_ERROR;
        return CG_OK;
    }

/* Possible parents of DataClass_t node:
 *  CGNSBase_t, Zone_t, GridCoordinates_t, FlowSolution_t, DiscreteData_t,
 *  ZoneBC_t, BC_t, BCDataSet_t, BCData_t, FlowEquationSet_t, GasModel_t,
 *  ViscosityModel_t, ThermalConductivityModel_t, TurbulenceClosure_t,
 *  TurbulenceModel_t, ThermalRelaxationModel_t, ChemicalKineticsModel_t,
 *  EMElectricFieldModel_t, EMMagneticFieldModel_t,  ParticleCollisionModel_t,
 *  ParticleBreakupModel_t, ParticleForceModel_t, ParticleWallInteractionModel_t,
 *  ParticlePhaseChangeModel_t, ConvergenceHistory_t, IntegralData_t, ReferenceState_t,
 *  DataArray_t, RigidGridMotion_t, ArbitraryGridMotion_t, BaseIterativeData_t,
 *  ZoneIterativeData_t, UserDefinedData_t, Gravity_t, Axisymmetry_t
 *  RotatingCoordinates_t, Periodic_t, FamilyBCDataSet_t, ParticleZone_t,
 *  ParticleCoordinates_t, ParticleSolution_t, ParticleIterativeData_t
 */
    if (strcmp(posit->label,"CGNSBase_t")==0)
        ADDRESS4SINGLE_ALLOC(cgns_base, data_class)
    else if (strcmp(posit->label,"Zone_t")==0)
        ADDRESS4SINGLE_ALLOC(cgns_zone, data_class)
    else if (strcmp(posit->label,"GridCoordinates_t")==0)
        ADDRESS4SINGLE_ALLOC(cgns_zcoor, data_class)
    else if (strcmp(posit->label,"ParticleCoordinates_t")==0)
        ADDRESS4SINGLE_ALLOC(cgns_pcoor, data_class)
    else if (strcmp(posit->label,"FlowSolution_t")==0)
        ADDRESS4SINGLE_ALLOC(cgns_sol, data_class)
   else if (strcmp(posit->label,"ParticleSolution_t")==0)
        ADDRESS4SINGLE_ALLOC(cgns_psol, data_class)
    else if (strcmp(posit->label,"DiscreteData_t")==0)
        ADDRESS4SINGLE_ALLOC(cgns_discrete, data_class)
    else if (strcmp(posit->label,"ZoneBC_t")==0)
        ADDRESS4SINGLE_ALLOC(cgns_zboco, data_class)
    else if (strcmp(posit->label,"BC_t")==0)
        ADDRESS4SINGLE_ALLOC(cgns_boco, data_class)
    else if (strcmp(posit->label,"BCDataSet_t")==0 ||
             strcmp(posit->label,"FamilyBCDataSet_t")==0)
        ADDRESS4SINGLE_ALLOC(cgns_dataset, data_class)
    else if (strcmp(posit->label,"BCData_t")==0)
        ADDRESS4SINGLE_ALLOC(cgns_bcdata, data_class)
    else if (strcmp(posit->label,"FlowEquationSet_t")==0)
            ADDRESS4SINGLE_ALLOC(cgns_equations, data_class)
    else if (strcmp(posit->label,"GasModel_t")==0 ||
         strcmp(posit->label,"ViscosityModel_t")==0 ||
             strcmp(posit->label,"ThermalConductivityModel_t")==0 ||
         strcmp(posit->label,"TurbulenceModel_t")==0 ||
         strcmp(posit->label,"TurbulenceClosure_t")==0 ||
         strcmp(posit->label,"ThermalRelaxationModel_t")==0 ||
         strcmp(posit->label,"ChemicalKineticsModel_t")==0 ||
         strcmp(posit->label,"EMElectricFieldModel_t")==0 ||
         strcmp(posit->label,"EMMagneticFieldModel_t")==0 ||
         strcmp(posit->label,"EMConductivityModel_t")==0)
        ADDRESS4SINGLE_ALLOC(cgns_model, data_class)
    else if (strcmp(posit->label,"ParticleEquationSet_t")==0)
        ADDRESS4SINGLE_ALLOC(cgns_pequations, data_class)
    else if (strcmp(posit->label,"ParticleCollisionModel_t")==0 ||
         strcmp(posit->label,"ParticleBreakupModel_t")==0 ||
         strcmp(posit->label,"ParticleForceModel_t")==0 ||
         strcmp(posit->label,"ParticleWallInteractionModel_t")==0 ||
         strcmp(posit->label,"ParticlePhaseChangeModel_t")==0)
        ADDRESS4SINGLE_ALLOC(cgns_pmodel, data_class)
    else if (strcmp(posit->label,"ConvergenceHistory_t")==0)
        ADDRESS4SINGLE_ALLOC(cgns_converg, data_class)
    else if (strcmp(posit->label,"IntegralData_t")==0)
        ADDRESS4SINGLE_ALLOC(cgns_integral, data_class)
    else if (strcmp(posit->label,"ReferenceState_t")==0)
        ADDRESS4SINGLE_ALLOC(cgns_state, data_class)
    else if (strcmp(posit->label,"DataArray_t")==0)
        ADDRESS4SINGLE_ALLOC(cgns_array, data_class)
    else if (strcmp(posit->label,"RigidGridMotion_t")==0)
        ADDRESS4SINGLE_ALLOC(cgns_rmotion, data_class)
    else if (strcmp(posit->label,"ArbitraryGridMotion_t")==0)
        ADDRESS4SINGLE_ALLOC(cgns_amotion, data_class)
    else if (strcmp(posit->label,"BaseIterativeData_t")==0)
        ADDRESS4SINGLE_ALLOC(cgns_biter, data_class)
    else if (strcmp(posit->label,"ZoneIterativeData_t")==0 ||
             strcmp(posit->label,"ParticleIterativeData_t")==0)
        ADDRESS4SINGLE_ALLOC(cgns_ziter, data_class)
    else if (strcmp(posit->label,"UserDefinedData_t")==0)
        ADDRESS4SINGLE_ALLOC(cgns_user_data, data_class)
    else if (strcmp(posit->label,"Gravity_t")==0)
        ADDRESS4SINGLE_ALLOC(cgns_gravity, data_class)
    else if (strcmp(posit->label,"Axisymmetry_t")==0)
        ADDRESS4SINGLE_ALLOC(cgns_axisym, data_class)
    else if (strcmp(posit->label,"RotatingCoordinates_t")==0)
        ADDRESS4SINGLE_ALLOC(cgns_rotating, data_class)
    else if (strcmp(posit->label,"Periodic_t")==0)
        ADDRESS4SINGLE_ALLOC(cgns_cperio, data_class)
    else if (strcmp(posit->label,"ZoneSubRegion_t")==0)
        ADDRESS4SINGLE_ALLOC(cgns_subreg, data_class)
    else if (strcmp(posit->label,"ParticleZone_t")==0)
        ADDRESS4SINGLE_ALLOC(cgns_pzone, data_class)
    else {
        cgi_error("DataClass_t node not supported under '%s' type node",posit->label);
        (*ier) = CG_INCORRECT_PATH;
        return CG_OK;
    }
    if (cg->mode == CG_MODE_MODIFY && local_mode == CG_MODE_WRITE) {
        if (cgi_get_nodes(parent_id, "DataClass_t", &nnod, &id)) return CG_OK;
        if (nnod>0) {
            if (cgi_delete_node (parent_id, id[0])) {
                (*ier) = CG_ERROR;
                return CG_OK;
            }
            CGNS_FREE(id);
        }
    }
    return data_class;
}

cgns_units *cgi_units_address(int local_mode, int *ier)
{
    cgns_units *units=0;
    double parent_id=0;
    int error1=0;

    /* check for valid posit */
    if (posit == 0) {
        cgi_error("No current position set by cg_goto\n");
        (*ier) = CG_ERROR;
        return CG_OK;
    }

/* Possible parents of DimensionalUnits_t node:
 *  CGNSBase_t, Zone_t, GridCoordinates_t, FlowSolution_t, DiscreteData_t,
 *  ZoneBC_t, BC_t, BCDataSet_t, BCData_t, FlowEquationSet_t, GasModel_t,
 *  ViscosityModel_t, ThermalConductivityModel_t, TurbulenceClosure_t,
 *  TurbulenceModel_t, ThermalRelaxationModel_t, ChemicalKineticsModel_t,
 *  EMElectricFieldModel_t, EMMagneticFieldModel_t, ParticleEquationSet_t,
 *  ParticleCollisionModel_t, ParticleBreakupModel_t, ParticleForceModel_t,
 *  ParticleWallInteractionModel_t, ParticlePhaseChangeModel_t,
 *  ConvergenceHistory_t, IntegralData_t, ReferenceState_t,
 *  DataArray_t, RigidGridMotion_t, ArbitraryGridMotion_t, BaseIterativeData_t,
 *  ZoneIterativeData_t, UserDefinedData_t, Gravity_t, Axisymmetry_t
 *  RotatingCoordinates_t, Periodic_t, FamilyBCDataSet_t, ParticleZone_t
 *  ParticleCoordinates_t, ParticleSolution_t, ParticleIterativeData_t,
 *  ParticleEquationSet_t, ParticleCollisionModel_t, ParticleBreakupModel_t,
 *  ParticleForceModel_t, ParticleWallInteractionModel_t, ParticleWallInteractionModel_t,
 *  ParticlePhaseChangeModel_t
 */
    if (strcmp(posit->label,"CGNSBase_t")==0)
        ADDRESS4SINGLE(cgns_base, units, cgns_units, 1)
    else if  (strcmp(posit->label,"Zone_t")==0)
        ADDRESS4SINGLE(cgns_zone, units, cgns_units, 1)
    else if (strcmp(posit->label,"GridCoordinates_t")==0)
        ADDRESS4SINGLE(cgns_zcoor, units, cgns_units, 1)
    else if (strcmp(posit->label,"ParticleCoordinates_t")==0)
        ADDRESS4SINGLE(cgns_pcoor, units, cgns_units, 1)
    else if (strcmp(posit->label,"FlowSolution_t")==0)
        ADDRESS4SINGLE(cgns_sol, units, cgns_units, 1)
    else if (strcmp(posit->label,"ParticleSolution_t")==0)
        ADDRESS4SINGLE(cgns_psol, units, cgns_units, 1)
    else if (strcmp(posit->label,"DiscreteData_t")==0)
        ADDRESS4SINGLE(cgns_discrete, units, cgns_units, 1)
    else if (strcmp(posit->label,"ZoneBC_t")==0)
        ADDRESS4SINGLE(cgns_zboco, units, cgns_units, 1)
    else if (strcmp(posit->label,"BC_t")==0)
        ADDRESS4SINGLE(cgns_boco, units, cgns_units, 1)
    else if (strcmp(posit->label,"BCDataSet_t")==0 ||
             strcmp(posit->label,"FamilyBCDataSet_t")==0)
        ADDRESS4SINGLE(cgns_dataset, units, cgns_units, 1)
    else if (strcmp(posit->label,"BCData_t")==0)
        ADDRESS4SINGLE(cgns_bcdata, units, cgns_units, 1)
    else if (strcmp(posit->label,"FlowEquationSet_t")==0)
        ADDRESS4SINGLE(cgns_equations, units, cgns_units, 1)
    else if (strcmp(posit->label,"GasModel_t")==0 ||
        strcmp(posit->label,"ViscosityModel_t")==0 ||
        strcmp(posit->label,"ThermalConductivityModel_t")==0 ||
        strcmp(posit->label,"TurbulenceModel_t")==0 ||
        strcmp(posit->label,"TurbulenceClosure_t")==0 ||
        strcmp(posit->label,"ThermalRelaxationModel_t")==0 ||
        strcmp(posit->label,"ChemicalKineticsModel_t")==0 ||
        strcmp(posit->label,"EMElectricFieldModel_t")==0 ||
        strcmp(posit->label,"EMMagneticFieldModel_t")==0 ||
        strcmp(posit->label,"EMConductivityModel_t")==0)
        ADDRESS4SINGLE(cgns_model, units, cgns_units, 1)
    else if (strcmp(posit->label,"ParticleEquationSet_t")==0)
        ADDRESS4SINGLE(cgns_pequations, units, cgns_units, 1)
    else if (strcmp(posit->label,"ParticleCollisionModel_t")==0 ||
        strcmp(posit->label,"ParticleBreakupModel_t")==0 ||
        strcmp(posit->label,"ParticleForceModel_t")==0 ||
        strcmp(posit->label,"ParticleWallInteractionModel_t")==0 ||
        strcmp(posit->label,"ParticlePhaseChangeModel_t")==0)
        ADDRESS4SINGLE(cgns_pmodel, units, cgns_units, 1)
    else if (strcmp(posit->label,"ConvergenceHistory_t")==0)
        ADDRESS4SINGLE(cgns_converg, units, cgns_units, 1)
    else if (strcmp(posit->label,"IntegralData_t")==0)
        ADDRESS4SINGLE(cgns_integral, units, cgns_units, 1)
    else if (strcmp(posit->label,"ReferenceState_t")==0)
        ADDRESS4SINGLE(cgns_state, units, cgns_units, 1)
    else if (strcmp(posit->label,"DataArray_t")==0)
        ADDRESS4SINGLE(cgns_array, units, cgns_units, 1)
    else if (strcmp(posit->label,"RigidGridMotion_t")==0)
        ADDRESS4SINGLE(cgns_rmotion, units, cgns_units, 1)
    else if (strcmp(posit->label,"ArbitraryGridMotion_t")==0)
        ADDRESS4SINGLE(cgns_amotion, units, cgns_units, 1)
    else if (strcmp(posit->label,"BaseIterativeData_t")==0)
        ADDRESS4SINGLE(cgns_biter, units, cgns_units, 1)
    else if (strcmp(posit->label,"ZoneIterativeData_t")==0 ||
             strcmp(posit->label,"ParticleIterativeData_t")==0)
        ADDRESS4SINGLE(cgns_ziter, units, cgns_units, 1)
    else if (strcmp(posit->label,"UserDefinedData_t")==0)
        ADDRESS4SINGLE(cgns_user_data, units, cgns_units, 1)
    else if (strcmp(posit->label,"Gravity_t")==0)
        ADDRESS4SINGLE(cgns_gravity, units, cgns_units, 1)
    else if (strcmp(posit->label,"Axisymmetry_t")==0)
        ADDRESS4SINGLE(cgns_axisym, units, cgns_units, 1)
    else if (strcmp(posit->label,"RotatingCoordinates_t")==0)
        ADDRESS4SINGLE(cgns_rotating, units, cgns_units, 1)
    else if (strcmp(posit->label,"Periodic_t")==0)
        ADDRESS4SINGLE(cgns_cperio, units, cgns_units, 1)
    else if (strcmp(posit->label,"ZoneSubRegion_t")==0)
        ADDRESS4SINGLE(cgns_subreg, units, cgns_units, 1)
    else if (strcmp(posit->label,"ParticleZone_t")==0)
        ADDRESS4SINGLE(cgns_pzone, units, cgns_units, 1)

    else {
        cgi_error("DimensionalUnits_t node not supported under '%s' type node",posit->label);
        (*ier) = CG_INCORRECT_PATH;
        return CG_OK;
    }
    if (error1==1) {
        cgi_error("DimensionalUnits_t already defined under %s",posit->label);
        (*ier) = CG_ERROR;
        return CG_OK;
    }
    if (!units && local_mode == CG_MODE_READ) {
        cgi_error("DimensionalUnits_t Node doesn't exist under %s",posit->label);
        (*ier) = CG_NODE_NOT_FOUND;
        return CG_OK;
    }
    if (parent_id) {
        if (cgi_delete_node (parent_id, units->id)) {
            (*ier) = CG_ERROR;
            return CG_OK;
        }
        cgi_free_units(units);
    }
    return units;
}

int *cgi_ordinal_address(int local_mode, int *ier)
{
    double *id;
    int nnod;
    int *ordinal;
    double parent_id;

    /* check for valid posit */
    if (posit == 0) {
        cgi_error("No current position set by cg_goto\n");
        (*ier) = CG_ERROR;
        return CG_OK;
    }

/* Possible parents of Ordinal_t node:
 *  Zone_t, GridConnectivity1to1_t, GridConnectivity_t, BC_t, Family_t,
 *      UserDefinedData_t
 */
    if (strcmp(posit->label,"Zone_t")==0)
        ADDRESS4SINGLE_ALLOC(cgns_zone, ordinal)

    else if (strcmp(posit->label,"GridConnectivity1to1_t")==0)
        ADDRESS4SINGLE_ALLOC(cgns_1to1, ordinal)

    else if (strcmp(posit->label,"GridConnectivity_t")==0)
        ADDRESS4SINGLE_ALLOC(cgns_conn, ordinal)

    else if (strcmp(posit->label,"BC_t")==0)
        ADDRESS4SINGLE_ALLOC(cgns_boco, ordinal)

    else if (strcmp(posit->label,"Family_t")==0)
        ADDRESS4SINGLE_ALLOC(cgns_family, ordinal)
    else if (strcmp(posit->label,"UserDefinedData_t")==0)
        ADDRESS4SINGLE_ALLOC(cgns_user_data, ordinal)
    else {
        cgi_error("Ordinal_t node not supported under '%s' type node",posit->label);
        (*ier) = CG_INCORRECT_PATH;
        return CG_OK;
    }
    if (cg->mode == CG_MODE_MODIFY && local_mode == CG_MODE_WRITE) {
        if (cgi_get_nodes(parent_id, "Ordinal_t", &nnod, &id)) return CG_OK;
        if (nnod>0) {
            if (cgi_delete_node (parent_id, id[0])) {
                (*ier) = CG_ERROR;
                return CG_OK;
            }
            CGNS_FREE(id);
        }
    }
/*    if ((*ordinal)==0) (*ier)= CG_NODE_NOT_FOUND;*/
    return ordinal;
}

int *cgi_rind_address(int local_mode, int *ier)
{
    int *rind_planes=0, nnod;
    double parent_id=0, *id;
    int error1, index_dim;

    /* check for valid posit */
    if (posit == 0) {
        cgi_error("No current position set by cg_goto\n");
        (*ier) = CG_ERROR;
        return CG_OK;
    }

    if (posit_base && posit_zone) {
        index_dim = cg->base[posit_base-1].zone[posit_zone-1].index_dim;
    } else {
        cgi_error("Can't find IndexDimension in cgi_rind_address");
        (*ier) = CG_ERROR;
        return CG_OK;
    }

/* Possible parents of Rind_t:
 * GridCoordinates_t, FlowSolution_t,DiscreteData_t, ArbitraryGridMotion_t
 */
    if (strcmp(posit->label,"GridCoordinates_t")==0)
        ADDRESS4SINGLE(cgns_zcoor, rind_planes, int, 2*index_dim)
    else if (strcmp(posit->label,"FlowSolution_t")==0)
        ADDRESS4SINGLE(cgns_sol, rind_planes, int, 2*index_dim)
    else if (strcmp(posit->label,"DiscreteData_t")==0)
        ADDRESS4SINGLE(cgns_discrete, rind_planes, int, 2*index_dim)
    else if (strcmp(posit->label,"ArbitraryGridMotion_t")==0)
        ADDRESS4SINGLE(cgns_amotion, rind_planes, int, 2*index_dim)
    else if (strcmp(posit->label,"Elements_t")==0)
        ADDRESS4SINGLE(cgns_section, rind_planes, int, 2*index_dim)
    else if (strcmp(posit->label,"ZoneSubRegion_t")==0)
        ADDRESS4SINGLE(cgns_subreg, rind_planes, int, 2*index_dim)

    else {
        cgi_error("Rind_t node not supported under '%s' type node",posit->label);
        (*ier) = CG_INCORRECT_PATH;
        return CG_OK;
    }

/* Corrected on July 27 2001 by Diane Poirier
    
    if (error1==1) {
        cgi_error("Rind_t already defined under %s",posit->label);
        (*ier) = CG_ERROR;
        return CG_OK;
    }
*/
    if (!rind_planes && local_mode == CG_MODE_READ) {
        cgi_error("Rind_t node doesn't exist under %s",posit->label);
        (*ier) = CG_NODE_NOT_FOUND;
        return CG_OK;
    }
    if (parent_id && cg->mode==CG_MODE_MODIFY) {
        if (cgi_get_nodes(parent_id, "Rind_t", &nnod, &id)) return CG_OK;
        if (nnod>0) {
            if (cgi_delete_node (parent_id, id[0])) {
                (*ier) = CG_ERROR;
                return CG_OK;
            }
            CGNS_FREE(id);
        }
    }
    return rind_planes;
}

CGNS_ENUMT(GridLocation_t) *cgi_location_address(int local_mode, int *ier)
{
    double *id, parent_id;
    CGNS_ENUMV( GridLocation_t ) *location=0;
    int nnod;

    /* check for valid posit */
    if (posit == 0) {
        cgi_error("No current position set by cg_goto\n");
        (*ier) = CG_ERROR;
        return CG_OK;
    }

/* Possible parents for GridLocation_t:
 * FlowSolution_t, DiscreteData_t, GridConnectivity_t, OversetHoles_t, BC_t,
 * ArbitraryGridMotion_t, UserDefinedData_t
 */
    if (strcmp(posit->label,"FlowSolution_t")==0)
        ADDRESS4SINGLE_ALLOC(cgns_sol, location)
    else if (strcmp(posit->label,"DiscreteData_t")==0)
        ADDRESS4SINGLE_ALLOC(cgns_discrete, location)
    else if (strcmp(posit->label,"GridConnectivity_t")==0)
        ADDRESS4SINGLE_ALLOC(cgns_conn, location)
    else if (strcmp(posit->label,"OversetHoles_t")==0)
        ADDRESS4SINGLE_ALLOC(cgns_hole, location)
    else if (strcmp(posit->label,"BC_t")==0)
        ADDRESS4SINGLE_ALLOC(cgns_boco, location)
    else if (strcmp(posit->label,"ArbitraryGridMotion_t")==0)
        ADDRESS4SINGLE_ALLOC(cgns_amotion, location)
    else if (strcmp(posit->label,"UserDefinedData_t")==0)
        ADDRESS4SINGLE_ALLOC(cgns_user_data, location)
    else if (strcmp(posit->label,"BCDataSet_t")==0)
        ADDRESS4SINGLE_ALLOC(cgns_dataset, location)
    else if (strcmp(posit->label,"ZoneSubRegion_t")==0)
        ADDRESS4SINGLE_ALLOC(cgns_subreg, location)
    else {
        cgi_error("GridLocation_t node not supported under '%s' type node",posit->label);
        (*ier) = CG_INCORRECT_PATH;
        return CG_OK;
    }
    if (cg->mode == CG_MODE_MODIFY && local_mode == CG_MODE_WRITE) {
        if (cgi_get_nodes(parent_id, "GridLocation_t", &nnod, &id)) return CG_OK;
        if (nnod>0) {
            if (cgi_delete_node (parent_id, id[0])) {
                (*ier) = CG_ERROR;
                return CG_OK;
            }
            CGNS_FREE(id);
        }
    }
    return location;
}

cgns_conversion *cgi_conversion_address(int local_mode, int *ier)
{
    cgns_conversion *convert=0;
    double parent_id=0;
    int error1=0;

    /* check for valid posit */
    if (posit == 0) {
        cgi_error("No current position set by cg_goto\n");
        (*ier) = CG_ERROR;
        return CG_OK;
    }

/* Possible parent: DataArray_t
 */
    if (strcmp(posit->label,"DataArray_t")==0)
        ADDRESS4SINGLE(cgns_array,convert, cgns_conversion, 1)

    else {
        cgi_error("DataConversion_t node not supported under '%s' type node",posit->label);
        (*ier) = CG_INCORRECT_PATH;
        return CG_OK;
    }
    if (error1==1) {
        cgi_error("DataConversion_t already defined under %s",posit->label);
        (*ier) = CG_ERROR;
        return CG_OK;
    }
    if (!convert && local_mode == CG_MODE_READ) {
        cgi_error("DataConversion_t node does not exist under %s",posit->label);
        (*ier) = CG_NODE_NOT_FOUND;
        return CG_OK;
    }
    if (parent_id) {
        if (cgi_delete_node (parent_id, convert->id)) {
            (*ier) = CG_ERROR;
            return CG_OK;
        }
        cgi_free_convert(convert);
    }
    return convert;
}

cgns_exponent *cgi_exponent_address(int local_mode, int *ier)
{
    cgns_exponent *exponents=0;
    double parent_id=0;
    int error1=0;

    /* check for valid posit */
    if (posit == 0) {
        cgi_error("No current position set by cg_goto\n");
        (*ier) = CG_ERROR;
        return CG_OK;
    }

/* Possible parent: DataArray_t
 */
    if (strcmp(posit->label,"DataArray_t")==0)
        ADDRESS4SINGLE(cgns_array, exponents, cgns_exponent, 1)

    else {
        cgi_error("DimensionalExponents_t node not supported under '%s' type node",posit->label);
        (*ier) = CG_INCORRECT_PATH;
        return CG_OK;
    }
    if (error1==1) {
        cgi_error("DimensionalExponents_t already defined under %s",posit->label);
        (*ier) = CG_ERROR;
        return CG_OK;
    }
    if (!exponents && local_mode == CG_MODE_READ) {
        cgi_error("DimensionalExponents_t node does not exist under %s",posit->label);
        (*ier) = CG_NODE_NOT_FOUND;
        return CG_OK;
    }
    if (parent_id) {
        if (cgi_delete_node (parent_id, exponents->id)) {
            (*ier) = CG_ERROR;
            return CG_OK;
        }
        cgi_free_exponents(exponents);
    }
    return exponents;
}

cgns_integral *cgi_integral_address(int local_mode, int given_no,
                                    char const *given_name, int *ier)
{
    cgns_integral *integral=0;
    int n, allow_dup=0, error1=0, error2=0;
    double parent_id=0;

    /* check for valid posit */
    if (posit == 0) {
        cgi_error("No current position set by cg_goto\n");
        (*ier) = CG_ERROR;
        return CG_OK;
    }

/* Possible parents of IntegralData_t node:
 *  CGNSBase_t, Zone_t, ParticleZone_t
 */
    if (strcmp(posit->label,"CGNSBase_t")==0)
        ADDRESS4MULTIPLE(cgns_base, nintegrals, integral, cgns_integral)
    else if (strcmp(posit->label,"Zone_t")==0)
        ADDRESS4MULTIPLE(cgns_zone, nintegrals, integral, cgns_integral)
    else if (strcmp(posit->label,"ParticleZone_t")==0)
        ADDRESS4MULTIPLE(cgns_pzone, nintegrals, integral, cgns_integral)
    else {
        cgi_error("IntegralData_t node not supported under '%s' type node",posit->label);
        (*ier) = CG_INCORRECT_PATH;
        return CG_OK;
    }
    if (error1) {
        cgi_error("Duplicate child name found (%s) found under %s",
            given_name, posit->label);
        (*ier) = CG_ERROR;
        return CG_OK;
    }
    if (error2) {
        cgi_error("IntegralData index number %d doesn't exist under %s",
            given_no, posit->label);
        (*ier) = CG_NODE_NOT_FOUND;
        return CG_OK;
    }
    if (parent_id) {     /* parent_id!=0 only when overwriting */
        if (cgi_delete_node (parent_id, integral->id)) {
            (*ier) = CG_ERROR;
            return CG_OK;
        }
        cgi_free_integral(integral);
    }
    return integral;
}

cgns_equations *cgi_equations_address(int local_mode, int *ier)
{
    cgns_equations *equations=0;
    double parent_id=0;
    int error1=0;

    /* check for valid posit */
    if (posit == 0) {
        cgi_error("No current position set by cg_goto\n");
        (*ier) = CG_ERROR;
        return CG_OK;
    }

/* Possible parents: CGNSBase_t, Zone_t
 */
    if (strcmp(posit->label,"CGNSBase_t")==0)
        ADDRESS4SINGLE(cgns_base, equations, cgns_equations, 1)

    else if (strcmp(posit->label,"Zone_t")==0)
        ADDRESS4SINGLE(cgns_zone, equations, cgns_equations, 1)

    else {
        cgi_error("FlowEquationSet_t node not supported under '%s' type node",posit->label);
        (*ier) = CG_INCORRECT_PATH;
        return CG_OK;
    }
    if (error1==1) {
        cgi_error("FlowEquationSet_t already defined under %s",posit->label);
        (*ier) = CG_ERROR;
        return CG_OK;
    }
    if (!equations && local_mode == CG_MODE_READ) {
        cgi_error("FlowEquationSet_t Node doesn't exist under %s",posit->label);
        (*ier) = CG_NODE_NOT_FOUND;
        return CG_OK;
    }
    if (parent_id) {
        if (cgi_delete_node (parent_id, equations->id)) {
            (*ier) = CG_ERROR;
            return CG_OK;
        }
        cgi_free_equations(equations);
    }
    return equations;
}

cgns_state *cgi_state_address(int local_mode, int *ier)
{
    cgns_state *state=0;
    double parent_id=0;
    int error1=0;

    /* check for valid posit */
    if (posit == 0) {
        cgi_error("No current position set by cg_goto\n");
        (*ier) = CG_ERROR;
        return CG_OK;
    }

/* Possible parents: CGNSBase_t, Zone_t, ZoneBC_t, BC_t
 *           BCDataSet_t, FamilyBCDataSet_t, ParticleZone_t
 */
    if (strcmp(posit->label,"CGNSBase_t")==0)
        ADDRESS4SINGLE(cgns_base, state, cgns_state, 1)

    else if (strcmp(posit->label,"Zone_t")==0)
        ADDRESS4SINGLE(cgns_zone, state, cgns_state, 1)

    else if (strcmp(posit->label,"ZoneBC_t")==0)
        ADDRESS4SINGLE(cgns_zboco, state, cgns_state, 1)

    else if (strcmp(posit->label,"BC_t")==0)
        ADDRESS4SINGLE(cgns_boco, state, cgns_state, 1)

    else if (strcmp(posit->label,"BCDataSet_t")==0 ||
             strcmp(posit->label,"FamilyBCDataSet_t")==0)
        ADDRESS4SINGLE(cgns_dataset, state, cgns_state, 1)
    else if (strcmp(posit->label,"ParticleZone_t")==0)
        ADDRESS4SINGLE(cgns_pzone, state, cgns_state, 1)

    else {
        cgi_error("ReferenceState_t node not supported under '%s' type node",posit->label);
        (*ier) = CG_INCORRECT_PATH;
        return CG_OK;
    }
    if (error1==1) {
        cgi_error("ReferenceState_t already defined under %s",posit->label);
        (*ier) = CG_ERROR;
        return CG_OK;
    }
    if (!state && local_mode == CG_MODE_READ) {
        cgi_error("ReferenceState_t Node doesn't exist under %s",posit->label);
        (*ier) = CG_NODE_NOT_FOUND;
        return CG_OK;
    }
    if (parent_id) {
        if (cgi_delete_node (parent_id, state->id)) {
            (*ier) = CG_ERROR;
            return CG_OK;
        }
        cgi_free_state(state);
    }
    return state;
}

cgns_converg *cgi_converg_address(int local_mode, int *ier)
{
    cgns_converg *converg=0;
    double parent_id=0;
    int error1=0;

    /* check for valid posit */
    if (posit == 0) {
        cgi_error("No current position set by cg_goto\n");
        (*ier) = CG_ERROR;
        return CG_OK;
    }

/* Possible parents for xxxConvergenceHistory_t node:
    CGNSBase_t, Zone_t
 */
    if (strcmp(posit->label,"CGNSBase_t")==0) {
        ADDRESS4SINGLE(cgns_base, converg, cgns_converg, 1)
        if (local_mode==CG_MODE_WRITE)
        strcpy(converg->name,"GlobalConvergenceHistory");

    } else if (strcmp(posit->label,"Zone_t")==0) {
        ADDRESS4SINGLE(cgns_zone, converg, cgns_converg, 1)
        if (local_mode==CG_MODE_WRITE)
        strcpy(converg->name,"ZoneConvergenceHistory");

    } else {
        cgi_error("ConvergenceHistory_t node not supported under '%s' type node",posit->label);
        (*ier) = CG_INCORRECT_PATH;
        return CG_OK;
    }
    if (error1==1) {
        cgi_error("ConvergenceHistory_t already defined under %s",posit->label);
        (*ier) = CG_ERROR;
        return CG_OK;
    }
    if (!converg && local_mode == CG_MODE_READ) {
        cgi_error("ConvergenceHistory_t Node doesn't exist under %s",posit->label);
        (*ier) = CG_NODE_NOT_FOUND;
        return CG_OK;
    }
    if (parent_id) {
        if (cgi_delete_node (parent_id, converg->id)) {
            (*ier) = CG_ERROR;
            return CG_OK;
        }
        cgi_free_converg(converg);
    }
    return converg;
}

cgns_governing *cgi_governing_address(int local_mode, int *ier)
{
    cgns_governing *governing;
    int error1=0;
    double parent_id=0;

    /* check for valid posit */
    if (posit == 0) {
        cgi_error("No current position set by cg_goto\n");
        (*ier) = CG_ERROR;
        return CG_OK;
    }

/* Possible parents for GoverningEquations_t:
    FlowEquationSet_t
 */
    if (strcmp(posit->label,"FlowEquationSet_t")==0)
        ADDRESS4SINGLE(cgns_equations, governing, cgns_governing,1)
    else {
        cgi_error("GoverningEquations_t node not supported under '%s' type node",posit->label);
        (*ier) = CG_INCORRECT_PATH;
        return CG_OK;
    }
    if (error1==1) {
        cgi_error("GoverningEquations_t already defined under %s",posit->label);
        (*ier) = CG_ERROR;
        return CG_OK;
    }
    if (!governing && local_mode == CG_MODE_READ) {
        cgi_error("ConvergenceHistory_t Node doesn't exist under %s",posit->label);
        (*ier) = CG_NODE_NOT_FOUND;
        return CG_OK;
    }
    if (parent_id) {
        if (cgi_delete_node (parent_id, governing->id)) {
            (*ier) = CG_ERROR;
            return CG_OK;
        }
        cgi_free_governing(governing);
    }
    return governing;
}

int *cgi_diffusion_address(int local_mode, int *ier)
{
    int *diffusion_model=0, error1=0, nnod;
    double parent_id=0, *id;

    /* check for valid posit */
    if (posit == 0) {
        cgi_error("No current position set by cg_goto\n");
        (*ier) = CG_ERROR;
        return CG_OK;
    }

/* possible parents for DiffusionModel:
    GoverningEquations_t, TurbulenceModel_t
 */
    if (strcmp(posit->label,"GoverningEquations_t")==0)
        ADDRESS4SINGLE(cgns_governing, diffusion_model, int, 6)

    else if (strcmp(posit->label,"TurbulenceModel_t")==0)
        ADDRESS4SINGLE(cgns_model, diffusion_model, int, 6)

    else {
        cgi_error("Diffusion Model node not supported under '%s' type node",posit->label);
        (*ier) = CG_INCORRECT_PATH;
        return CG_OK;
    }
    if (error1==1) {
        cgi_error("Diffusion Model already defined under %s",posit->label);
        (*ier) = CG_ERROR;
        return CG_OK;
    }
    if (!diffusion_model && local_mode == CG_MODE_READ) {
        cgi_error("Diffusion Model Node doesn't exist under %s",posit->label);
        (*ier) = CG_NODE_NOT_FOUND;
        return CG_OK;
    }
    if (parent_id) {
        if (cgi_get_nodes(parent_id, "\"int[1+...+IndexDimension]\"", &nnod, &id)) return CG_OK;
        if (nnod>0) {
            if (cgi_delete_node (parent_id, id[0])) {
                (*ier) = CG_ERROR;
                return CG_OK;
            }
            CGNS_FREE(id);
        }
        CGNS_FREE(diffusion_model);
        return CG_OK;
    }
    return diffusion_model;
}

cgns_array *cgi_array_address(int local_mode, int allow_dup, int given_no,
                              char const *given_name, int* have_dup, int *ier)
{
    cgns_array *array=0, *coord=0;
    int n, error1=0, error2=0;
    double parent_id=0;

    /* check for valid posit */
    if (posit == 0) {
        cgi_error("No current position set by cg_goto\n");
        (*ier) = CG_ERROR;
        return CG_OK;
    }

/* Possible parents of DataArray_t node:
 *  GridCoordinates_t, Elements_t, FlowSolution_t, DiscreteData_t, GridConnectivity_t, BC_t,
 *  BCData_t, GasModel_t, ViscosityModel_t, ThermalConductivityModel_t, TurbulenceClosure_t,
 *  TurbulenceModel_t, ThermalRelaxationModel_t, ChemicalKineticsModel_t,
 *  EMElectricFieldModel_t, EMMagneticFieldModel_t, ParticleCollisionModel_t,
 *  ParticleBreakupModel_t, ParticleForceModel_t, ParticleWallInteractionModel_t,
 *  ParticlePhaseChangeModel_t, ConvergenceHistory_t, IntegralData_t, ReferenceState_t,
 *  RigidGridMotion_t, ArbitraryGridMotion_t, BaseIterativeData_t, ZoneIterativeData_t,
 *  UserDefinedData_t, Gravity_t, Axisymmetry_t, RotatingCoordinates_t
 *  Area_t, Periodic_t, ZoneSubRegion_t, ParticleSolution_t, ParticleCoordinates_t,
 *  ParticleIterativeData_t
 */

     /* 0,N DataArray_t under GridCoordinates_t */
    if (strcmp(posit->label,"GridCoordinates_t")==0) {
        ADDRESS4MULTIPLE(cgns_zcoor, ncoords, coord, cgns_array)
        array = coord;

        /* 0,N DataArray_t under ParticleCoordinates_t */
    } else if (strcmp(posit->label,"ParticleCoordinates_t")==0) {
       ADDRESS4MULTIPLE(cgns_pcoor, ncoords, coord, cgns_array)
       array = coord;

    /* 2 DataArray_t under Elements_t: connect and parent */
    } else if (strcmp(posit->label,"Elements_t")==0) {
        cgns_section *section= (cgns_section *)posit->posit;
        if (local_mode==CG_MODE_WRITE) {
            if (strcmp(given_name,"ElementStartOffset") &&
                strcmp(given_name,"ElementConnectivity") &&
		strcmp(given_name,"ParentElements") &&
		strcmp(given_name,"ParentElementsPosition") &&
		strcmp(given_name,"ParentData")) {
                cgi_error("User defined DataArray_t node not supported under '%s' type node",posit->label);
                (*ier) = CG_ERROR;
                return CG_OK;
            }
            if (section->connect==0 && strcmp(given_name,"ElementConnectivity")==0) {
                section->connect = CGNS_NEW(cgns_array, 1);
                array = section->connect;
                if (array == NULL) {
                    (*ier) = CG_ERROR;
                    return CG_OK;
                }
            } else if (section->parelem==0 && (strcmp(given_name,"ParentElements")==0 ||
                       0 == strcmp(given_name, "ParentData"))) {
                section->parelem = CGNS_NEW(cgns_array, 1);
                array = section->parelem;
                if (array == NULL) {
                    (*ier) = CG_ERROR;
                    return CG_OK;
                }
            } else if (section->parface==0 && strcmp(given_name,"ParentElementsPosition")==0) {
                section->parface = CGNS_NEW(cgns_array, 1);
                array = section->parface;
                if (array == NULL) {
                    (*ier) = CG_ERROR;
                    return CG_OK;
                }
            } else {

                if (cg->mode == CG_MODE_WRITE) error1=1;
                else {
                    parent_id = section->id;
                    if (section->connect && strcmp(given_name,"ElementConnectivity")==0)
                        array = section->connect;
                    else if (section->parelem && (strcmp(given_name,"ParentElements")==0 ||
                             0 == strcmp(given_name,"ParentData")))
                        array = section->parelem;
                    else if (section->parface && strcmp(given_name,"ParentElementsPosition")==0)
                        array = section->parface;
                }
            }
        } else if (local_mode == CG_MODE_READ) {
            if (section->connect && strcmp(given_name,"ElementConnectivity")==0)
                array = section->connect;
            else if (section->parelem && (strcmp(given_name,"ParentElements")==0 ||
                     0 == strcmp(given_name,"ParentData")))
                array = section->parelem;
            else if (section->parface && strcmp(given_name,"ParentElementsPosition")==0)
                array = section->parface;
        }

    /* CPEX 045: 0,1 DataArray_t under ElementInterpolation_t.  Mesh
     * interpolation is nodal only, so LagrangeControlPoints is the only child.
     * Read-only: the dedicated cg_element_interpolation_points_write entry
     * maintains the node's invariants, so generic writes are refused. */
    } else if (strcmp(posit->label,"ElementInterpolation_t")==0) {
        cgns_elementInterpolation *ei =
            (cgns_elementInterpolation *)posit->posit;
        if (local_mode != CG_MODE_READ) {
            cgi_error("use cg_element_interpolation_points_write to write "
                      "DataArray_t children of '%s'", posit->label);
            (*ier) = CG_ERROR;
            return CG_OK;
        }
        /* Reads select by 1-based index (cg_array_info passes a dummy name),
         * writes and cg_array_read by name. */
        if (ei->lagrangePts &&
            (given_no == 1 ||
             strcmp(given_name,"LagrangeControlPoints")==0))
            array = ei->lagrangePts;
        /* Nothing selected must become CG_NODE_NOT_FOUND, per ADDRESS4MULTIPLE.
         * Falling through with error2 clear returns NULL while *ier stays 0, and
         * the callers (cg_array_info, cg_array_read, ...) then report CG_OK with
         * every output parameter left untouched. */
        else error2 = 1;

    /* CPEX 045: 0,1 DataArray_t under SolutionInterpolation_t */
    } else if (strcmp(posit->label,"SolutionInterpolation_t")==0) {
        cgns_solutionInterpolation *si =
            (cgns_solutionInterpolation *)posit->posit;
        if (local_mode != CG_MODE_READ) {
            cgi_error("use cg_solution_interpolation_points_write to write "
                      "DataArray_t children of '%s'", posit->label);
            (*ier) = CG_ERROR;
            return CG_OK;
        }
        /* A SolutionInterpolation_t carries at most one DataArray_t --
         * LagrangeControlPoints -- since modal bases store no array. */
        {
            if (si->lagrangePts &&
                (given_no == 1 ||
                 strcmp(given_name,"LagrangeControlPoints")==0))
                array = si->lagrangePts;
            /* see the ElementInterpolation_t branch above */
            else error2 = 1;
        }

     /* 0,N DataArray_t under FlowSolution_t */
    } else if (strcmp(posit->label,"FlowSolution_t")==0) {
        cgns_array *field;
        ADDRESS4MULTIPLE(cgns_sol, nfields, field, cgns_array)
        array = field;

     /* 0,N DataArray_t under ParticleSolution_t */
    } else if (strcmp(posit->label,"ParticleSolution_t")==0) {
        cgns_array *field;
        ADDRESS4MULTIPLE(cgns_psol, nfields, field, cgns_array)
        array = field;

     /* 0,N DataArray_t under DiscreteData_t */
    } else if (strcmp(posit->label,"DiscreteData_t")==0) {
        ADDRESS4MULTIPLE(cgns_discrete, narrays, array, cgns_array)

     /* 0,1 DataArray_t under GridConnectivity_t */
    } else if (strcmp(posit->label,"GridConnectivity_t")==0) {
        cgns_array *interpolants;
        if (local_mode==CG_MODE_WRITE && strcmp(given_name,"InterpolantsDonor")) {
            cgi_error("User defined DataArray_t node not supported under '%s' type node",posit->label);
            (*ier) = CG_ERROR;
            return CG_OK;
        }
        ADDRESS4SINGLE(cgns_conn, interpolants, cgns_array, 1)
        array = interpolants;

     /* 0,1 DataArray_t (in SIDS is IndexArray_t) for InwardNormalList */
    } else if (strcmp(posit->label,"BC_t")==0) {
        cgns_array *normal;
        ADDRESS4SINGLE(cgns_boco, normal, cgns_array, 1)
        array = normal;

     /* 0,N DataArray_t under BCData_t  */
    } else if (strcmp(posit->label,"BCData_t")==0) {
        ADDRESS4MULTIPLE(cgns_bcdata, narrays, array, cgns_array)

     /* 0,N DataArray_t under all Model_t */
    } else if (strcmp(posit->label,"GasModel_t")==0 ||
        strcmp(posit->label,"ViscosityModel_t")==0 ||
        strcmp(posit->label,"ThermalConductivityModel_t")==0 ||
        strcmp(posit->label,"TurbulenceModel_t")==0 ||
        strcmp(posit->label,"TurbulenceClosure_t")==0 ||
        strcmp(posit->label,"ThermalRelaxationModel_t")==0 ||
        strcmp(posit->label,"ChemicalKineticsModel_t")==0 ||
        strcmp(posit->label,"EMElectricFieldModel_t")==0 ||
        strcmp(posit->label,"EMMagneticFieldModel_t")==0 ||
        strcmp(posit->label,"EMConductivityModel_t")==0) {
        ADDRESS4MULTIPLE(cgns_model, narrays, array, cgns_array)

     /* 0,N DataArray_t under all ParticleModel_t */
    }  else if (strcmp(posit->label,"ParticleCollisionModel_t")==0 ||
                strcmp(posit->label,"ParticleBreakupModel_t")==0 ||
                strcmp(posit->label,"ParticleForceModel_t")==0 ||
                strcmp(posit->label,"ParticleWallInteractionModel_t")==0 ||
                strcmp(posit->label,"ParticlePhaseChangeModel_t")==0) {
       ADDRESS4MULTIPLE(cgns_pmodel, narrays, array, cgns_array)

     /* 0,N DataArray_t under ConvergenceHistory_t <any name> */
    }  else if (strcmp(posit->label,"ConvergenceHistory_t")==0) {
        ADDRESS4MULTIPLE(cgns_converg, narrays, array, cgns_array)

     /* 0,N DataArray_t under IntegralData_t <any name> */
    } else if (strcmp(posit->label,"IntegralData_t")==0) {
        ADDRESS4MULTIPLE(cgns_integral, narrays, array, cgns_array)

     /* 0,N DataArray_t under ReferenceState_t <any name> */
    } else if (strcmp(posit->label,"ReferenceState_t")==0) {
        ADDRESS4MULTIPLE(cgns_state, narrays, array, cgns_array)

     /* 0,N DataArray_t under RigidGridMotion_t:  <any name> */
    } else if (strcmp(posit->label, "RigidGridMotion_t")==0) {
        ADDRESS4MULTIPLE(cgns_rmotion, narrays, array, cgns_array)

     /* 0,N DataArray_t under ArbitraryGridMotion_t:  <any name> */
    } else if (strcmp(posit->label, "ArbitraryGridMotion_t")==0) {
        ADDRESS4MULTIPLE(cgns_amotion, narrays, array, cgns_array)

     /* 0,N DataArray_t under BaseIterativeData_t:  <any name> */
    } else if (strcmp(posit->label, "BaseIterativeData_t")==0) {
        ADDRESS4MULTIPLE(cgns_biter, narrays, array, cgns_array)

     /* 0,N DataArray_t under ZoneIterativeData_t:  <any name> */
    } else if (strcmp(posit->label, "ZoneIterativeData_t")==0 ||
               strcmp(posit->label, "ParticleIterativeData_t")==0) {
        ADDRESS4MULTIPLE(cgns_ziter, narrays, array, cgns_array)

     /* 0,N DataArray_t under UserDefinedData_t:  <any name> */
    } else if (strcmp(posit->label, "UserDefinedData_t")==0) {
        ADDRESS4MULTIPLE(cgns_user_data, narrays, array, cgns_array)

     /* 0,1 DataArray_t for GravityVector */
    } else if (strcmp(posit->label,"Gravity_t")==0) {
        cgns_array *vector;
        if (local_mode==CG_MODE_WRITE && strcmp(given_name,"GravityVector")) {
            cgi_error("User defined DataArray_t node not supported under '%s' type node",posit->label);
            (*ier) = CG_ERROR;
            return CG_OK;
        }
        ADDRESS4SINGLE(cgns_gravity, vector, cgns_array, 1)
        array = vector;

     /* 2,4 DataArray_t for Axisymmetry_t */
    } else if (strcmp(posit->label,"Axisymmetry_t")==0) {
        if (local_mode==CG_MODE_WRITE && strcmp(given_name,"AxisymmetryReferencePoint") &&
            strcmp(given_name,"AxisymmetryAxisVector") &&
            strcmp(given_name,"AxisymmetryAngle") &&
            strcmp(given_name,"CoordinateNames")) {
            cgi_error("User defined DataArray_t node not supported under '%s' type node",posit->label);
            (*ier) = CG_ERROR;
            return CG_OK;
        }
        ADDRESS4MULTIPLE(cgns_axisym, narrays, array, cgns_array)

     /* 2 DataArray_t for RotatingCoordinates_t */
    } else if (strcmp(posit->label,"RotatingCoordinates_t")==0) {
        if (local_mode==CG_MODE_WRITE && strcmp(given_name,"RotationCenter") &&
            strcmp(given_name,"RotationRateVector")) {
            cgi_error("User defined DataArray_t node not supported under '%s' type node",posit->label);
            (*ier) = CG_ERROR;
            return CG_OK;
        }
        ADDRESS4MULTIPLE(cgns_rotating, narrays, array, cgns_array)

     /* 2 DataArray_t for Area_t:  SurfaceArea, RegionName */
    } else if (strcmp(posit->label,"Area_t")==0) {
        if (local_mode==CG_MODE_WRITE && strcmp(given_name,"SurfaceArea") &&
            strcmp(given_name,"RegionName")) {
            cgi_error("User defined DataArray_t node not supported under '%s' type node",posit->label);
            (*ier) = CG_ERROR;
            return CG_OK;
        }
        ADDRESS4MULTIPLE(cgns_bcarea, narrays, array, cgns_array)

     /* 3 DataArray_t for Periodic_t: RotationCenter, RotationAngle, Translation */
    } else if (strcmp(posit->label,"Periodic_t")==0) {
        if (local_mode==CG_MODE_WRITE && strcmp(given_name,"RotationCenter") &&
            strcmp(given_name,"RotationAngle") && strcmp(given_name,"Translation")) {
            cgi_error("User defined DataArray_t node not supported under '%s' type node",posit->label);
            (*ier) = CG_ERROR;
            return CG_OK;
        }
        ADDRESS4MULTIPLE(cgns_cperio, narrays, array, cgns_array)

     /* 0,N DataArray_t under ZoneSubRegion_t */
    } else if (strcmp(posit->label, "ZoneSubRegion_t")==0) {
        ADDRESS4MULTIPLE(cgns_subreg, narrays, array, cgns_array)

    } else {
        cgi_error("DataArray_t node not supported under '%s' type node",posit->label);
        (*ier) = CG_INCORRECT_PATH;
        return CG_OK;
    }
    if (error1) {
        *have_dup = 1;
        if (!allow_dup) {
            cgi_error("Duplicate child name found (%s) found under %s",
                given_name, posit->label);
            (*ier) = CG_ERROR;
            return CG_OK;
        }
    }
    if (error2) {
        cgi_error("DataArray_t index number %d doesn't exist under %s",
            given_no, posit->label);
        (*ier) = CG_NODE_NOT_FOUND;
        return CG_OK;
    }
    if (parent_id && !allow_dup) {  /* parent_id!=0 only when overwriting */
        if (cgi_delete_node (parent_id, array->id)) {
            (*ier) = CG_ERROR;
            return CG_OK;
        }
        cgi_free_array(array);
    }
    return array;
}

cgns_model *cgi_model_address(int local_mode, char const *ModelLabel, int *ier)
{
    cgns_model *model=0;
    double parent_id=0;
    int error1=0;

    /* check for valid posit */
    if (posit == 0) {
        cgi_error("No current position set by cg_goto\n");
        (*ier) = CG_ERROR;
        return CG_OK;
    }

/* Possible parents for all xxxModel_t and TurbulenceClosure_t:
    FlowEquationSet_t
 */
    if (strcmp(posit->label,"FlowEquationSet_t")==0) {
        if (strcmp(ModelLabel, "GasModel_t")==0) {
            cgns_model *gas;
            ADDRESS4SINGLE(cgns_equations, gas, cgns_model, 1)
            model = gas;

        } else if (strcmp(ModelLabel, "ViscosityModel_t")==0) {
            cgns_model *visc;
            ADDRESS4SINGLE(cgns_equations, visc, cgns_model, 1)
            model = visc;

        } else if (strcmp(ModelLabel, "ThermalConductivityModel_t")==0) {
            cgns_model *conduct;
            ADDRESS4SINGLE(cgns_equations, conduct, cgns_model, 1)
            model = conduct;

        } else if (strcmp(ModelLabel, "TurbulenceClosure_t")==0) {
            cgns_model *closure;
            ADDRESS4SINGLE(cgns_equations, closure, cgns_model, 1)
            model = closure;

        } else if (strcmp(ModelLabel, "TurbulenceModel_t")==0) {
            cgns_model *turbulence;
            ADDRESS4SINGLE(cgns_equations, turbulence, cgns_model, 1)
            model = turbulence;

        } else if (strcmp(ModelLabel, "ThermalRelaxationModel_t")==0) {
            cgns_model *relaxation;
            ADDRESS4SINGLE(cgns_equations, relaxation, cgns_model, 1)
            model = relaxation;

        } else if (strcmp(ModelLabel, "ChemicalKineticsModel_t")==0) {
            cgns_model *chemkin;
            ADDRESS4SINGLE(cgns_equations, chemkin, cgns_model, 1)
            model = chemkin;
        } else if (strcmp(ModelLabel, "EMElectricFieldModel_t")==0) {
            cgns_model *elecfield;
            ADDRESS4SINGLE(cgns_equations, elecfield, cgns_model, 1)
            model = elecfield;

        } else if (strcmp(ModelLabel, "EMMagneticFieldModel_t")==0) {
            cgns_model *magnfield;
            ADDRESS4SINGLE(cgns_equations, magnfield, cgns_model, 1)
            model = magnfield;

        } else if (strcmp(ModelLabel, "EMConductivityModel_t")==0) {
            cgns_model *emconduct;
            ADDRESS4SINGLE(cgns_equations, emconduct, cgns_model, 1)
            model = emconduct;
        } else {
            cgi_error("Incorrect model type %s",ModelLabel);
            (*ier) = CG_ERROR;
            return CG_OK;
        }
    } else {
        cgi_error("%s node not supported under '%s' type node",ModelLabel,posit->label);
        (*ier)=CG_INCORRECT_PATH;
        return CG_OK;
    }
    if (!model && local_mode == CG_MODE_READ) {
        cgi_error("%s node doesn't exist under %s",ModelLabel,posit->label);
        (*ier) = CG_NODE_NOT_FOUND;
        return CG_OK;
    }
    if (error1) {
        cgi_error("%s node already defined under %s",ModelLabel,posit->label);
        (*ier) = CG_ERROR;
        return CG_OK;
    }
    if (parent_id) {
        if (cgi_delete_node (parent_id, model->id)) {
            (*ier) = CG_ERROR;
            return CG_OK;
        }
        cgi_free_model(model);
    }
    return model;
}


cgns_user_data *cgi_user_data_address(int local_mode, int given_no,
                                      char const *given_name, int *ier)
{
    cgns_user_data *user_data=0;
    int n, allow_dup=0, error1=0, error2=0;
    double parent_id=0;

    /* check for valid posit */
    if (posit == 0) {
        cgi_error("No current position set by cg_goto\n");
        (*ier) = CG_ERROR;
        return CG_OK;
    }

/* Possible parents of UserDefinedData_t node:
 *  IntegralData_t, DiscreteData_t, ConvergenceHistory_t, ReferenceState_t,
 *  xxxModel_t, GoverningEquations_t, FlowEquationSet_t, BCData_t, BCDataSet_t,
 *  Elements_t, BC_t, ZoneBC_t, OversetHoles_t, GridConnectivity_t,
 *  GridConnectivity1to1_t, ZoneGridConnectivity_t, FlowSolution_t,
 *  GridCoordinates_t, RigidGridMotion_t, ArbitraryGridMotion_t,
 *  ZoneIterativeData_t, BaseIterativeData_t, Zone_t, GeometryReference_t,
 *  Family_t, CGNSBase_t, Gravity_t, Axisymmetry_t, RotatingCoordinates_t
 *  BCProperty_t, WallFunction_t, Area_t,
 *  GridConnectivityProperty_t, Periodic_t, AverageInterface_t,
 *  UserDefinedData_t, ZoneSubRegion_t, FamilyBCDataSet_t,
 *  ParticleZone_t, ParticleCoordinates_t, ParticleSolution_t, ParticleIterativeData_t,
 *  ParticleEquationSet_t, ParticleGoverningEquations_t, ParticleCollisionModel_t,
 *  ParticleBreakupModel_t, ParticleForceModel_t, ParticleWallInteractionModel_t,
 *  ParticlePhaseChangeModel_t, ParticleGoverningEquations_t
 */
    if (strcmp(posit->label,"IntegralData_t")==0)
        ADDRESS4MULTIPLE(cgns_integral, nuser_data, user_data, cgns_user_data)
    else if (strcmp(posit->label,"DiscreteData_t")==0)
        ADDRESS4MULTIPLE(cgns_discrete, nuser_data, user_data, cgns_user_data)
    else if (strcmp(posit->label,"ConvergenceHistory_t")==0)
        ADDRESS4MULTIPLE(cgns_converg, nuser_data, user_data, cgns_user_data)
    else if (strcmp(posit->label,"ReferenceState_t")==0)
        ADDRESS4MULTIPLE(cgns_state, nuser_data, user_data, cgns_user_data)
    else if ( (strcmp(posit->label,"GasModel_t")==0)
        || (strcmp(posit->label,"ViscosityModel_t")==0)
        || (strcmp(posit->label,"ThermalConductivityModel_t")==0)
        || (strcmp(posit->label,"TurbulenceModel_t")==0)
        || (strcmp(posit->label,"TurbulenceClosureModel_t")==0)
        || (strcmp(posit->label,"ThermalRelaxationModel_t")==0)
        || (strcmp(posit->label,"ChemicalKineticsModel_t")==0)
        || (strcmp(posit->label,"EMElectricFieldModel_t")==0)
        || (strcmp(posit->label,"EMMagneticFieldModel_t")==0)
        || (strcmp(posit->label,"EMConductivityModel_t")==0) )
        ADDRESS4MULTIPLE(cgns_model, nuser_data, user_data, cgns_user_data)
    else if (strcmp(posit->label,"ParticleCollisionModel_t")==0
        || strcmp(posit->label,"ParticleBreakupModel_t")==0
        || strcmp(posit->label,"ParticleForceModel_t")==0
        || strcmp(posit->label,"ParticleWallInteractionModel_t")==0
        || strcmp(posit->label,"ParticlePhaseChangeModel_t")==0)
        ADDRESS4MULTIPLE(cgns_pmodel, nuser_data, user_data, cgns_user_data)
    else if (strcmp(posit->label,"GoverningEquations_t")==0)
        ADDRESS4MULTIPLE(cgns_governing, nuser_data, user_data, cgns_user_data)
    else if (strcmp(posit->label,"FlowEquationSet_t")==0)
        ADDRESS4MULTIPLE(cgns_equations, nuser_data, user_data, cgns_user_data)
    else if (strcmp(posit->label,"ParticleGoverningEquations_t")==0)
        ADDRESS4MULTIPLE(cgns_pgoverning, nuser_data, user_data, cgns_user_data)
    else if (strcmp(posit->label,"ParticleEquationSet_t")==0)
        ADDRESS4MULTIPLE(cgns_pequations, nuser_data, user_data, cgns_user_data)
    else if (strcmp(posit->label,"BCData_t")==0)
        ADDRESS4MULTIPLE(cgns_bcdata, nuser_data, user_data, cgns_user_data)
    else if (strcmp(posit->label,"BCDataSet_t")==0 ||
             strcmp(posit->label,"FamilyBCDataSet_t")==0)
        ADDRESS4MULTIPLE(cgns_dataset, nuser_data, user_data, cgns_user_data)
    else if (strcmp(posit->label,"Elements_t")==0)
        ADDRESS4MULTIPLE(cgns_section, nuser_data, user_data, cgns_user_data)
    else if (strcmp(posit->label,"BC_t")==0)
        ADDRESS4MULTIPLE(cgns_boco, nuser_data, user_data, cgns_user_data)
    else if (strcmp(posit->label,"ZoneBC_t")==0)
        ADDRESS4MULTIPLE(cgns_zboco, nuser_data, user_data, cgns_user_data)
    else if (strcmp(posit->label,"OversetHoles_t")==0)
        ADDRESS4MULTIPLE(cgns_hole, nuser_data, user_data, cgns_user_data)
    else if (strcmp(posit->label,"GridConnectivity_t")==0)
        ADDRESS4MULTIPLE(cgns_conn, nuser_data, user_data, cgns_user_data)
    else if (strcmp(posit->label,"GridConnectivity1to1_t")==0)
        ADDRESS4MULTIPLE(cgns_1to1, nuser_data, user_data, cgns_user_data)
    else if (strcmp(posit->label,"ZoneGridConnectivity_t")==0)
        ADDRESS4MULTIPLE(cgns_zconn, nuser_data, user_data, cgns_user_data)
    else if (strcmp(posit->label,"FlowSolution_t")==0)
        ADDRESS4MULTIPLE(cgns_sol, nuser_data, user_data, cgns_user_data)
    else if (strcmp(posit->label,"ParticleSolution_t")==0)
        ADDRESS4MULTIPLE(cgns_psol, nuser_data, user_data, cgns_user_data)
    else if (strcmp(posit->label,"GridCoordinates_t")==0)
        ADDRESS4MULTIPLE(cgns_zcoor, nuser_data, user_data, cgns_user_data)
    else if (strcmp(posit->label,"ParticleCoordinates_t")==0)
        ADDRESS4MULTIPLE(cgns_pcoor, nuser_data, user_data, cgns_user_data)
    else if (strcmp(posit->label,"RigidGridMotion_t")==0)
        ADDRESS4MULTIPLE(cgns_rmotion, nuser_data, user_data, cgns_user_data)
    else if (strcmp(posit->label,"ArbitraryGridMotion_t")==0)
        ADDRESS4MULTIPLE(cgns_amotion, nuser_data, user_data, cgns_user_data)
    else if (strcmp(posit->label,"ZoneIterativeData_t")==0 ||
             strcmp(posit->label,"ParticleIterativeData_t")==0)
        ADDRESS4MULTIPLE(cgns_ziter, nuser_data, user_data, cgns_user_data)
    else if (strcmp(posit->label,"BaseIterativeData_t")==0)
        ADDRESS4MULTIPLE(cgns_biter, nuser_data, user_data, cgns_user_data)
    else if (strcmp(posit->label,"Zone_t")==0)
        ADDRESS4MULTIPLE(cgns_zone, nuser_data, user_data, cgns_user_data)
    else if (strcmp(posit->label,"ParticleZone_t")==0)
        ADDRESS4MULTIPLE(cgns_pzone, nuser_data, user_data, cgns_user_data)
    else if (strcmp(posit->label,"GeometryReference_t")==0)
        ADDRESS4MULTIPLE(cgns_geo, nuser_data, user_data, cgns_user_data)
    else if (strcmp(posit->label,"Family_t")==0)
        ADDRESS4MULTIPLE(cgns_family, nuser_data, user_data, cgns_user_data)
    else if (strcmp(posit->label,"CGNSBase_t")==0)
        ADDRESS4MULTIPLE(cgns_base, nuser_data, user_data, cgns_user_data)
    else if (strcmp(posit->label,"Gravity_t")==0)
        ADDRESS4MULTIPLE(cgns_gravity, nuser_data, user_data, cgns_user_data)
    else if (strcmp(posit->label,"Axisymmetry_t")==0)
        ADDRESS4MULTIPLE(cgns_axisym, nuser_data, user_data, cgns_user_data)
    else if (strcmp(posit->label,"RotatingCoordinates_t")==0)
        ADDRESS4MULTIPLE(cgns_rotating, nuser_data, user_data, cgns_user_data)
    else if (strcmp(posit->label,"BCProperty_t")==0)
        ADDRESS4MULTIPLE(cgns_bprop, nuser_data, user_data, cgns_user_data)
    else if (strcmp(posit->label,"WallFunction_t")==0)
        ADDRESS4MULTIPLE(cgns_bcwall, nuser_data, user_data, cgns_user_data)
    else if (strcmp(posit->label,"Area_t")==0)
        ADDRESS4MULTIPLE(cgns_bcarea, nuser_data, user_data, cgns_user_data)
    else if (strcmp(posit->label,"GridConnectivityProperty_t")==0)
        ADDRESS4MULTIPLE(cgns_cprop, nuser_data, user_data, cgns_user_data)
    else if (strcmp(posit->label,"Periodic_t")==0)
        ADDRESS4MULTIPLE(cgns_cperio, nuser_data, user_data, cgns_user_data)
    else if (strcmp(posit->label,"AverageInterface_t")==0)
        ADDRESS4MULTIPLE(cgns_caverage, nuser_data, user_data, cgns_user_data)
    else if (strcmp(posit->label,"UserDefinedData_t")==0)
        ADDRESS4MULTIPLE(cgns_user_data, nuser_data, user_data, cgns_user_data)
    else if (strcmp(posit->label,"ZoneSubRegion_t")==0)
        ADDRESS4MULTIPLE(cgns_subreg, nuser_data, user_data, cgns_user_data)
    else {
        cgi_error("UserDefinedData_t node not supported under '%s' type node",posit->label);
        (*ier) = CG_INCORRECT_PATH;
        return CG_OK;
    }
    if (error1) {
        cgi_error("Duplicate child name found (%s) found under %s",
            given_name, posit->label);
        (*ier) = CG_ERROR;
        return CG_OK;
    }
    if (error2) {
        cgi_error("UserDefinedData index number %d doesn't exist under %s",
            given_no, posit->label);
        (*ier) = CG_NODE_NOT_FOUND;
        return CG_OK;
    }
    if (parent_id) {     /* parent_id!=0 only when overwriting */
        if (cgi_delete_node (parent_id, user_data->id)) {
            (*ier) = CG_ERROR;
            return CG_OK;
        }
        cgi_free_user_data(user_data);
    }
    return user_data;
}

/* ** FAMILY TREE ** */
cgns_family *cgi_family_address(int local_mode, int given_no,
                                char const *given_name, int *ier)
{
    cgns_family *family=0;
    int n, allow_dup=0, error1=0, error2=0;
    double parent_id=0;

    /* check for valid posit */
    if (posit == 0) {
        cgi_error("No current position set by cg_goto\n");
        (*ier) = CG_ERROR;
        return CG_OK;
    }

/* Possible parents of Family_t node:
 *  Family_t, CGNSBase_t
 */

    if (strcmp(posit->label,"Family_t")==0)
        ADDRESS4MULTIPLE(cgns_family, nfamilies, family, cgns_family)
    else if (strcmp(posit->label,"CGNSBase_t")==0)
        ADDRESS4MULTIPLE(cgns_base, nfamilies, family, cgns_family)
    else {
        cgi_error("Family_t node not supported under '%s' type node",posit->label);
        (*ier) = CG_INCORRECT_PATH;
        return CG_OK;
    }
    if (error1) {
        cgi_error("Duplicate child name found (%s) found under %s",
            given_name, posit->label);
        (*ier) = CG_ERROR;
        return CG_OK;
    }
    if (error2) {
        cgi_error("UserDefinedData index number %d doesn't exist under %s",
            given_no, posit->label);
        (*ier) = CG_NODE_NOT_FOUND;
        return CG_OK;
    }
    if (parent_id) {     /* parent_id!=0 only when overwriting */
        if (cgi_delete_node (parent_id, family->id)) {
            (*ier) = CG_ERROR;
            return CG_OK;
        }
        cgi_free_family(family);
    }
    return family;
}

cgns_rotating *cgi_rotating_address(int local_mode, int *ier)
{
    cgns_rotating *rotating=0;
    double parent_id=0;
    int error1=0;

    /* check for valid posit */
    if (posit == 0) {
        cgi_error("No current position set by cg_goto\n");
        (*ier) = CG_ERROR;
        return CG_OK;
    }

/* Possible parents: CGNSBase_t, Zone_t, Family_t
 */
    if (strcmp(posit->label,"CGNSBase_t")==0)
        ADDRESS4SINGLE(cgns_base, rotating, cgns_rotating, 1)

    else if (strcmp(posit->label,"Zone_t")==0)
        ADDRESS4SINGLE(cgns_zone, rotating, cgns_rotating, 1)
    else if (strcmp(posit->label,"Family_t")==0)
        ADDRESS4SINGLE(cgns_family, rotating, cgns_rotating, 1)
    else {
        cgi_error("RotatingCoordinates_t node not supported under '%s' type node",posit->label);
        (*ier) = CG_INCORRECT_PATH;
        return CG_OK;
    }
    if (error1==1) {
        cgi_error("RotatingCoordinates_t already defined under %s",posit->label);
        (*ier) = CG_ERROR;
        return CG_OK;
    }
    if (!rotating && local_mode == CG_MODE_READ) {
        cgi_error("RotatingCoordinates_t Node doesn't exist under %s",posit->label);
        (*ier) = CG_NODE_NOT_FOUND;
        return CG_OK;
    }
    if (parent_id) {
        if (cgi_delete_node (parent_id, rotating->id)) {
            (*ier) = CG_ERROR;
            return CG_OK;
        }
        cgi_free_rotating(rotating);
    }
    return rotating;
}

cgns_dataset *cgi_bcdataset_address(int local_mode, int given_no,
                                    char const *given_name, int *ier)
{
    cgns_dataset *dataset=0;
    int n, allow_dup=0, error1=0, error2=0;
    double parent_id=0;

    /* check for valid posit */
    if (posit == 0) {
        cgi_error("No current position set by cg_goto\n");
        (*ier) = CG_ERROR;
        return CG_OK;
    }

    /* Possible parents of FamilyBCDataSet_t node:
     *          FamilyBC_t
     */
    if (strcmp(posit->label,"FamilyBC_t")==0)
        ADDRESS4MULTIPLE(cgns_fambc, ndataset, dataset, cgns_dataset)
    else {
        cgi_error("FamilyBCDataSet_t node not supported under '%s' type node",posit->label);
        (*ier) = CG_INCORRECT_PATH;
        return CG_OK;
    }
    if (error1) {
        cgi_error("Duplicate child name found (%s) found under %s",
            given_name, posit->label);
        (*ier) = CG_ERROR;
        return CG_OK;
    }
    if (error2) {
        cgi_error("BCDataSet index number %d doesn't exist under %s",
            given_no, posit->label);
        (*ier) = CG_NODE_NOT_FOUND;
        return CG_OK;
    }
    if (parent_id) {     /* parent_id!=0 only when overwriting */
        if (cgi_delete_node (parent_id, dataset->id)) {
            (*ier) = CG_ERROR;
            return CG_OK;
        }
        cgi_free_dataset(dataset);
    }

    return dataset;
}

cgns_ptset *cgi_ptset_address(int local_mode, int *ier)
{
    cgns_ptset *ptset = 0;
    double parent_id=0;
    int error1=0;

    /* check for valid posit */
    if (posit == 0) {
        cgi_error("No current position set by cg_goto\n");
        (*ier) = CG_ERROR;
        return CG_OK;
    }

/* Possible parents of a PointSet (i.e., either an IndexArray_t or
 *                      IndexRange_t) node:
 *  UserDefinedData_t, BCDataSet_t, BC_t, OversetHoles_t, GridConnectivity_t
 *  GridConnectivity1to1_t
 */
    if (strcmp(posit->label,"UserDefinedData_t")==0)
        ADDRESS4SINGLE(cgns_user_data, ptset, cgns_ptset, 1)

    else if (strcmp(posit->label,"BCDataSet_t")==0)
        ADDRESS4SINGLE(cgns_dataset, ptset, cgns_ptset, 1)

    else if (strcmp(posit->label,"BC_t")==0)
        ADDRESS4SINGLE(cgns_boco, ptset, cgns_ptset, 1)

    else if (strcmp(posit->label,"OversetHoles_t")==0)
        ADDRESS4SINGLE(cgns_hole, ptset, cgns_ptset, 1)

    else if (strcmp(posit->label,"GridConnectivity_t")==0)
        ADDRESS4SINGLE_ALLOC(cgns_conn, ptset)

    else if (strcmp(posit->label,"GridConnectivity1to1_t")==0)
        ADDRESS4SINGLE_ALLOC(cgns_1to1, ptset)

    else if (strcmp(posit->label,"ZoneSubRegion_t")==0)
        ADDRESS4SINGLE(cgns_subreg, ptset, cgns_ptset, 1)

    else if (strcmp(posit->label,"FlowSolution_t")==0)
        ADDRESS4SINGLE(cgns_sol, ptset, cgns_ptset, 1)

    else if (strcmp(posit->label,"ParticleSolution_t")==0)
        ADDRESS4SINGLE(cgns_psol, ptset, cgns_ptset, 1)

    else if (strcmp(posit->label,"DiscreteData_t")==0)
        ADDRESS4SINGLE(cgns_discrete, ptset, cgns_ptset, 1)

    else {
        cgi_error("PointSet node not supported under '%s' type node",posit->label);
        (*ier) = CG_INCORRECT_PATH;
        return CG_OK;
    }

    if (error1==1) {
        cgi_error("IndexArray/Range_t already defined under %s",posit->label);
        (*ier) = CG_ERROR;
        return CG_OK;
    }
    if (!ptset && local_mode == CG_MODE_READ) {
        cgi_error("IndexArray/Range_t Node doesn't exist under %s",posit->label);
        (*ier) = CG_NODE_NOT_FOUND;
        return CG_OK;
    }
    if (parent_id) {
        if (cgi_delete_node (parent_id, ptset->id)) {
            (*ier) = CG_ERROR;
            return CG_OK;
        }
        cgi_free_ptset(ptset);
    }

    return ptset;
}

cgns_pequations *cgi_particle_equations_address(int local_mode, int *ier)
{
    cgns_pequations *equations=0;
    double parent_id=0;
    int error1=0;

    /* check for valid posit */
    if (posit == 0) {
        cgi_error("No current position set by cg_goto\n");
        (*ier) = CG_ERROR;
        return CG_OK;
    }

/* Possible parents: CGNSBase_t, ParticleZone_t
 */
    if (strcmp(posit->label,"CGNSBase_t")==0) {
        cgns_pequations *pequations = equations;
        ADDRESS4SINGLE(cgns_base, pequations, cgns_pequations, 1)
    }

    else if (strcmp(posit->label,"ParticleZone_t")==0)
        ADDRESS4SINGLE(cgns_pzone, equations, cgns_pequations, 1)

    else {
        cgi_error("ParticleEquationSet_t node not supported under '%s' type node",posit->label);
        (*ier) = CG_INCORRECT_PATH;
        return CG_OK;
    }
    if (error1==1) {
        cgi_error("ParticleEquationSet_t already defined under %s",posit->label);
        (*ier) = CG_ERROR;
        return CG_OK;
    }
    if (!equations && local_mode == CG_MODE_READ) {
        cgi_error("ParticleEquationSet_t Node doesn't exist under %s",posit->label);
        (*ier) = CG_NODE_NOT_FOUND;
        return CG_OK;
    }
    if (parent_id) {
        if (cgi_delete_node (parent_id, equations->id)) {
            (*ier) = CG_ERROR;
            return CG_OK;
        }
        cgi_free_particle_equations(equations);
    }
    return equations;
}

cgns_pgoverning *cgi_particle_governing_address(int local_mode, int *ier)
{
    cgns_pgoverning *governing;
    int error1=0;
    double parent_id=0;

    /* check for valid posit */
    if (posit == 0) {
        cgi_error("No current position set by cg_goto\n");
        (*ier) = CG_ERROR;
        return CG_OK;
    }

/* Possible parents for ParticleGoverningEquations_t:
    ParticleEquationSet_t
 */
    if (strcmp(posit->label,"ParticleEquationSet_t")==0)
        ADDRESS4SINGLE(cgns_pequations, governing, cgns_pgoverning,1)
    else {
        cgi_error("ParticleGoverningEquations_t node not supported under '%s' type node",posit->label);
        (*ier) = CG_INCORRECT_PATH;
        return CG_OK;
    }
    if (error1==1) {
        cgi_error("ParticleGoverningEquations_t already defined under %s",posit->label);
        (*ier) = CG_ERROR;
        return CG_OK;
    }
    if (parent_id) {
        if (cgi_delete_node (parent_id, governing->id)) {
            (*ier) = CG_ERROR;
            return CG_OK;
        }
        cgi_free_particle_governing(governing);
    }
    return governing;
}

cgns_pmodel *cgi_particle_model_address(int local_mode, char const *ModelLabel, int *ier)
{
    cgns_pmodel *model=0;
    double parent_id=0;
    int error1=0;

    /* check for valid posit */
    if (posit == 0) {
        cgi_error("No current position set by cg_goto\n");
        (*ier) = CG_ERROR;
        return CG_OK;
    }

/* Possible parents for all xxxParticleModel_t */
    if (strcmp(posit->label,"ParticleEquationSet_t")==0) {
        if (strcmp(ModelLabel, "ParticleCollisionModel_t")==0) {
            cgns_pmodel *collision;
            ADDRESS4SINGLE(cgns_pequations, collision, cgns_pmodel, 1)
            model = collision;

        } else if (strcmp(ModelLabel, "ParticleBreakupModel_t")==0) {
            cgns_pmodel *breakup;
            ADDRESS4SINGLE(cgns_pequations, breakup, cgns_pmodel, 1)
            model = breakup;

        } else if (strcmp(ModelLabel, "ParticleForceModel_t")==0) {
            cgns_pmodel *force;
            ADDRESS4SINGLE(cgns_pequations, force, cgns_pmodel, 1)
            model = force;

        } else if (strcmp(ModelLabel, "ParticleWallInteractionModel_t")==0) {
            cgns_pmodel *wallinteract;
            ADDRESS4SINGLE(cgns_pequations, wallinteract, cgns_pmodel, 1)
            model = wallinteract;

        } else if (strcmp(ModelLabel, "ParticlePhaseChangeModel_t")==0) {
            cgns_pmodel *phasechange;
            ADDRESS4SINGLE(cgns_pequations, phasechange, cgns_pmodel, 1)
            model = phasechange;
        } else {
            cgi_error("Incorrect model type %s",ModelLabel);
            (*ier) = CG_ERROR;
            return CG_OK;
        }
    } else {
        cgi_error("%s node not supported under '%s' type node",ModelLabel,posit->label);
        (*ier)=CG_INCORRECT_PATH;
        return CG_OK;
    }
    if (!model && local_mode == CG_MODE_READ) {
        cgi_error("%s node doesn't exist under %s",ModelLabel,posit->label);
        (*ier) = CG_NODE_NOT_FOUND;
        return CG_OK;
    }
    if (error1) {
        cgi_error("%s node already defined under %s",ModelLabel,posit->label);
        (*ier) = CG_ERROR;
        return CG_OK;
    }
    if (parent_id) {
        if (cgi_delete_node (parent_id, model->id)) {
            (*ier) = CG_ERROR;
            return CG_OK;
        }
        cgi_free_particle_model(model);
    }
    return model;
}

void cgi_free_particle_governing(cgns_pgoverning *governing)
{
    int n;
    if (governing->link) CGNS_FREE(governing->link);
    if (governing->ndescr) {
        for (n=0; n<governing->ndescr; n++)
            cgi_free_descr(&governing->descr[n]);
        CGNS_FREE(governing->descr);
    }
    if (governing->nuser_data) {
        for (n=0; n<governing->nuser_data; n++)
            cgi_free_user_data(&governing->user_data[n]);
        CGNS_FREE(governing->user_data);
    }
}


/***********************************************************************\
 *            Free memory                      *
\***********************************************************************/

void cgi_free_file(cgns_file *cg)
{
    int b;

    CGNS_FREE(cg->filename);
    if (cg->nbases) {
        for (b=0; b<cg->nbases; b++)
            cgi_free_base(&cg->base[b]);
        CGNS_FREE(cg->base);
    }
}

void cgi_free_base(cgns_base *base)
{
    int n;

    if (base->nzones) {
        for (n=0; n<base->nzones; n++)
            cgi_free_zone(&base->zone[n]);
        CGNS_FREE(base->zone);
    }
    if (base->zonemap) {
        cgi_hashmap_clear(base->zonemap);
        CGNS_FREE(base->zonemap);
    }
    if (base->ndescr) {
        for (n=0; n<base->ndescr; n++)
            cgi_free_descr(&base->descr[n]);
        CGNS_FREE(base->descr);
    }
    if (base->state) {
        cgi_free_state(base->state);
        CGNS_FREE(base->state);
    }
    if (base->units) {
        cgi_free_units(base->units);
        CGNS_FREE(base->units);
    }
    if (base->equations) {
        cgi_free_equations(base->equations);
        CGNS_FREE(base->equations);
    }
    if (base->converg) {
        cgi_free_converg(base->converg);
        CGNS_FREE(base->converg);
    }
    if (base->nintegrals) {
        for (n=0; n<base->nintegrals; n++)
            cgi_free_integral(&base->integral[n]);
        CGNS_FREE(base->integral);
    }
    if (base->nfamilies) {
        for (n=0; n<base->nfamilies; n++)
            cgi_free_family(&base->family[n]);
        CGNS_FREE(base->family);
    }
    if (base->biter) {
        cgi_free_biter(base->biter);
        CGNS_FREE(base->biter);
    }
    if (base->nuser_data) {
        for (n=0; n<base->nuser_data; n++)
            cgi_free_user_data(&base->user_data[n]);
        CGNS_FREE(base->user_data);
    }
    if (base->gravity) {
        cgi_free_gravity(base->gravity);
        CGNS_FREE(base->gravity);
    }
    if (base->axisym) {
        cgi_free_axisym(base->axisym);
        CGNS_FREE(base->axisym);
    }
    if (base->rotating) {
        cgi_free_rotating(base->rotating);
        CGNS_FREE(base->rotating);
    }
    if (base->pzone) {
        for(n=0; n<base->npzones; n++)
            cgi_free_particle(&base->pzone[n]);
        CGNS_FREE(base->pzone);
    }
    if (base->pzonemap) {
        cgi_hashmap_clear(base->pzonemap);
        CGNS_FREE(base->pzonemap);
    }
}

void cgi_free_zone(cgns_zone *zone)
{
    int n;

    if (zone->link) CGNS_FREE(zone->link);
    CGNS_FREE(zone->nijk);
    if (zone->ndescr) {
        for (n=0; n<zone->ndescr; n++)
            cgi_free_descr(&zone->descr[n]);
        CGNS_FREE(zone->descr);
    }
    if (zone->nzcoor) {
        for (n=0; n<zone->nzcoor; n++)
            cgi_free_zcoor(&zone->zcoor[n]);
        CGNS_FREE(zone->zcoor);
    }
    if (zone->nsections) {
        for (n=0; n<zone->nsections; n++)
            cgi_free_section(&zone->section[n]);
        CGNS_FREE(zone->section);
    }
    if (zone->nsols) {
        for (n=0; n<zone->nsols; n++)
            cgi_free_sol(&zone->sol[n]);
        CGNS_FREE(zone->sol);
    }
    if (zone->ndiscrete) {
        for (n=0; n<zone->ndiscrete; n++)
            cgi_free_discrete(&zone->discrete[n]);
        CGNS_FREE(zone->discrete);
    }
    if (zone->nintegrals) {
        for (n=0; n<zone->nintegrals; n++)
            cgi_free_integral(&zone->integral[n]);
        CGNS_FREE(zone->integral);
    }
    if (zone->nzconn) {
        for (n=0; n<zone->nzconn; n++)
            cgi_free_zconn(&zone->zconn[n]);
        CGNS_FREE(zone->zconn);
    }
    if (zone->zboco) {
        cgi_free_zboco(zone->zboco);
        CGNS_FREE(zone->zboco);
    }
    if (zone->state) {
        cgi_free_state(zone->state);
        CGNS_FREE(zone->state);
    }
    if (zone->units) {
        cgi_free_units(zone->units);
        CGNS_FREE(zone->units);
    }
    if (zone->equations) {
        cgi_free_equations(zone->equations);
        CGNS_FREE(zone->equations);
    }
    if (zone->converg) {
        cgi_free_converg(zone->converg);
        CGNS_FREE(zone->converg);
    }
    if (zone->nrmotions) {
        for (n=0; n<zone->nrmotions; n++)
            cgi_free_rmotion(&zone->rmotion[n]);
        CGNS_FREE(zone->rmotion);
    }
    if (zone->namotions) {
        for (n=0; n<zone->namotions; n++)
            cgi_free_amotion(&zone->amotion[n]);
        CGNS_FREE(zone->amotion);
    }
    if (zone->ziter) {
        cgi_free_ziter(zone->ziter);
        CGNS_FREE(zone->ziter);
    }
    if (zone->nuser_data) {
        for (n=0; n<zone->nuser_data; n++)
            cgi_free_user_data(&zone->user_data[n]);
        CGNS_FREE(zone->user_data);
    }
    if (zone->rotating) {
        cgi_free_rotating(zone->rotating);
        CGNS_FREE(zone->rotating);
    }
    if (zone->nsubreg) {
        for (n=0; n<zone->nsubreg; n++)
            cgi_free_subreg(&zone->subreg[n]);
        CGNS_FREE(zone->subreg);
    }
    if (zone->nfamname) {
        for (n = 0; n < zone->nfamname; n++)
            cgi_free_famname(&zone->famname[n]);
        CGNS_FREE(zone->famname);
    }
}

void cgi_free_section(cgns_section *section)
{
    int n;
    if (section->link) CGNS_FREE(section->link);
    if (section->ndescr) {
        for (n=0; n<section->ndescr; n++)
            cgi_free_descr(&section->descr[n]);
        CGNS_FREE(section->descr);
    }
    if (section->rind_planes) CGNS_FREE(section->rind_planes);
    if (section->connect) {
        cgi_free_array(section->connect);
        CGNS_FREE(section->connect);
    }
    if (section->connect_offset) {
        cgi_free_array(section->connect_offset);
        CGNS_FREE(section->connect_offset);
    }
    if (section->parelem) {
        cgi_free_array(section->parelem);
        CGNS_FREE(section->parelem);
    }
    if (section->parface) {
        cgi_free_array(section->parface);
        CGNS_FREE(section->parface);
    }
    if (section->nuser_data) {
        for (n=0; n<section->nuser_data; n++)
            cgi_free_user_data(&section->user_data[n]);
        CGNS_FREE(section->user_data);
    }
}

void cgi_free_family(cgns_family *family) /* ** FAMILY TREE ** */
{
    int n;
    if (family->link) CGNS_FREE(family->link);
    if (family->ndescr) {
        for (n=0; n<family->ndescr; n++)
            cgi_free_descr(&family->descr[n]);
        CGNS_FREE(family->descr);
    }
    if (family->nfambc) {
        for (n=0; n<family->nfambc; n++)
            cgi_free_fambc(&family->fambc[n]);
        CGNS_FREE(family->fambc);
    }
    if (family->ngeos) {
        for (n=0; n<family->ngeos; n++)
            cgi_free_geo(&family->geo[n]);
        CGNS_FREE(family->geo);
    }

    /* FAMILY TREE : Free Family_t nodes */
    if ( family->nfamilies ) {
        for( n = 0; n < family->nfamilies; n++ )
            cgi_free_family( &family->family[n] );
        CGNS_FREE( family->family );
    }

    if (family->nuser_data) {
        for (n=0; n<family->nuser_data; n++)
            cgi_free_user_data(&family->user_data[n]);
        CGNS_FREE(family->user_data);
    }
    if (family->rotating) {
        cgi_free_rotating(family->rotating);
        CGNS_FREE(family->rotating);
    }
    if (family->nfamname) {
        for (n = 0; n < family->nfamname; n++)
            cgi_free_famname(&family->famname[n]);
        CGNS_FREE(family->famname);
    }
    if (family->nelementinterpolation) {
        for (n = 0; n < family->nelementinterpolation; n++)
            cgi_free_element_interpolation(&family->elementinterpolations[n]);
        CGNS_FREE(family->elementinterpolations);
    }
    if (family->nsolutioninterpolation) {
        for (n = 0; n < family->nsolutioninterpolation; n++)
            cgi_free_solution_interpolation(&family->solutioninterpolations[n]);
        CGNS_FREE(family->solutioninterpolations);
    }
}

void cgi_free_fambc(cgns_fambc *fambc)
{
    if (fambc->link) CGNS_FREE(fambc->link);
    if (fambc->ndataset) {
        int n;
        for (n=0; n<fambc->ndataset; n++)
            cgi_free_dataset(&fambc->dataset[n]);
        CGNS_FREE(fambc->dataset);
    }
}

/* currently here only to support delete */
void cgi_free_famname(cgns_famname *famname)
{
    famname->name[0] = 0;
    famname->family[0] = 0;
}

void cgi_free_element_interpolation(cgns_elementInterpolation *einterp)
{
    einterp->name[0] = 0;
    if (einterp->lagrangePts) {
      cgi_free_array(einterp->lagrangePts);
      CGNS_FREE(einterp->lagrangePts);
    }
    einterp->lagrangePts = 0;
    if (einterp->lagrangeDist) {
      cgi_free_array(einterp->lagrangeDist);
      CGNS_FREE(einterp->lagrangeDist);
    }
    einterp->lagrangeDist = 0;
}

void cgi_free_solution_interpolation(cgns_solutionInterpolation *sinterp)
{
    sinterp->name[0] = 0;
    if (sinterp->lagrangePts) {
      cgi_free_array(sinterp->lagrangePts);
      CGNS_FREE(sinterp->lagrangePts);
    }
    sinterp->lagrangePts = 0;
    if (sinterp->lagrangeDist) {
      cgi_free_array(sinterp->lagrangeDist);
      CGNS_FREE(sinterp->lagrangeDist);
    }
    sinterp->lagrangeDist = 0;
    sinterp->type = CGNS_ENUMV(ElementTypeNull);
    sinterp->interpolationName = CGNS_ENUMV(InterpolationTypeNull);
}

void cgi_free_geo(cgns_geo *geo)
{
    int n;
    if (geo->link) CGNS_FREE(geo->link);
    if (geo->ndescr) {
        for (n=0; n<geo->ndescr; n++)
            cgi_free_descr(&geo->descr[n]);
        CGNS_FREE(geo->descr);
    }
    if (geo->file) CGNS_FREE(geo->file);
    if (geo->npart) {
        for (n=0; n<geo->npart; n++)
            cgi_free_part(&geo->part[n]);
        CGNS_FREE(geo->part);
    }
    if (geo->nuser_data) {
        for (n=0; n<geo->nuser_data; n++)
            cgi_free_user_data(&geo->user_data[n]);
        CGNS_FREE(geo->user_data);
    }
}

void cgi_free_part(cgns_part *part)
{
    if (part->link) CGNS_FREE(part->link);
}

void cgi_free_zcoor(cgns_zcoor *zcoor)
{
    int n;
    if (zcoor->link) CGNS_FREE(zcoor->link);
    if (zcoor->ndescr) {
        for (n=0; n<zcoor->ndescr; n++)
            cgi_free_descr(&zcoor->descr[n]);
        CGNS_FREE(zcoor->descr);
    }
    if (zcoor->rind_planes) CGNS_FREE(zcoor->rind_planes);
    if (zcoor->ncoords) {
        for (n=0; n<zcoor->ncoords; n++)
            cgi_free_array(&zcoor->coord[n]);
        CGNS_FREE(zcoor->coord);
    }
    if (zcoor->units) {
        cgi_free_units(zcoor->units);
        CGNS_FREE(zcoor->units);
    }
    if (zcoor->nuser_data) {
        for (n=0; n<zcoor->nuser_data; n++)
            cgi_free_user_data(&zcoor->user_data[n]);
        CGNS_FREE(zcoor->user_data);
    }
}

void cgi_free_zboco(cgns_zboco *zboco)
{
    int n;
    if (zboco->link) CGNS_FREE(zboco->link);
    if (zboco->ndescr) {
        for (n=0; n<zboco->ndescr; n++)
            cgi_free_descr(&zboco->descr[n]);
        CGNS_FREE(zboco->descr);
    }
    if (zboco->nbocos) {
        for (n=0; n<zboco->nbocos; n++)
            cgi_free_boco(&zboco->boco[n]);
        CGNS_FREE(zboco->boco);
    }
    if (zboco->state) {
        cgi_free_state(zboco->state);
        CGNS_FREE(zboco->state);
    }
    if (zboco->units) {
        cgi_free_units(zboco->units);
        CGNS_FREE(zboco->units);
    }
    if (zboco->nuser_data) {
        for (n=0; n<zboco->nuser_data; n++)
            cgi_free_user_data(&zboco->user_data[n]);
        CGNS_FREE(zboco->user_data);
    }
}

void cgi_free_zconn(cgns_zconn *zconn)
{
    int n;
    if (zconn->link) CGNS_FREE(zconn->link);
    if (zconn->ndescr) {
        for (n=0; n<zconn->ndescr; n++)
            cgi_free_descr(&zconn->descr[n]);
        CGNS_FREE(zconn->descr);
    }
    if (zconn->n1to1) {
        for (n=0; n<zconn->n1to1; n++)
            cgi_free_1to1(&zconn->one21[n]);
        CGNS_FREE(zconn->one21);
    }
    if (zconn->nconns) {
        for (n=0; n<zconn->nconns; n++)
            cgi_free_conn(&zconn->conn[n]);
        CGNS_FREE(zconn->conn);
    }
    if (zconn->nholes) {
        for (n=0; n<zconn->nholes; n++)
            cgi_free_hole(&zconn->hole[n]);
        CGNS_FREE(zconn->hole);
    }
    if (zconn->nuser_data) {
        for (n=0; n<zconn->nuser_data; n++)
            cgi_free_user_data(&zconn->user_data[n]);
        CGNS_FREE(zconn->user_data);
    }
}

void cgi_free_sol(cgns_sol *sol)
{
    int n;
    if (sol->link) CGNS_FREE(sol->link);
    if (sol->ndescr) {
        for (n=0; n<sol->ndescr; n++)
            cgi_free_descr(&sol->descr[n]);
        CGNS_FREE(sol->descr);
    }
    if (sol->nfields) {
        for (n=0; n<sol->nfields; n++)
            cgi_free_array(&sol->field[n]);
        CGNS_FREE(sol->field);
    }
    if (sol->rind_planes) CGNS_FREE(sol->rind_planes);
    if (sol->units) {
        cgi_free_units(sol->units);
        CGNS_FREE(sol->units);
    }
    if (sol->nuser_data) {
        for (n=0; n<sol->nuser_data; n++)
            cgi_free_user_data(&sol->user_data[n]);
        CGNS_FREE(sol->user_data);
    }
    if (sol->ptset) {
        cgi_free_ptset(sol->ptset);
        CGNS_FREE(sol->ptset);
    }
    sol->spatialDegree = -1;
    sol->temporalDegree = 0;
    sol->ho_ptset_datasize = -1;
}

void cgi_free_1to1(cgns_1to1 *one21)
{
    int n;
    if (one21->link) CGNS_FREE(one21->link);
    CGNS_FREE(one21->transform);
    if (one21->ndescr) {
        for (n=0; n<one21->ndescr; n++)
            cgi_free_descr(&one21->descr[n]);
        CGNS_FREE(one21->descr);
    }
    if (one21->nuser_data) {
        for (n=0; n<one21->nuser_data; n++)
            cgi_free_user_data(&one21->user_data[n]);
        CGNS_FREE(one21->user_data);
    }
    if (one21->cprop) {
        cgi_free_cprop(one21->cprop);
        CGNS_FREE(one21->cprop);
    }
}

void cgi_free_hole(cgns_hole *hole)
{
    int n;
    if (hole->link) CGNS_FREE(hole->link);
    if (hole->ndescr) {
        for (n=0; n<hole->ndescr; n++)
            cgi_free_descr(&hole->descr[n]);
        CGNS_FREE(hole->descr);
    }
    if (hole->nptsets) {
        for (n=0; n<hole->nptsets; n++)
            cgi_free_ptset(&hole->ptset[n]);
        CGNS_FREE(hole->ptset);
    }
    if (hole->nuser_data) {
        for (n=0; n<hole->nuser_data; n++)
            cgi_free_user_data(&hole->user_data[n]);
        CGNS_FREE(hole->user_data);
    }
}

void cgi_free_conn(cgns_conn *conn)
{
    int n;
    if (conn->link) CGNS_FREE(conn->link);
    if (conn->ndescr) {
        for (n=0; n<conn->ndescr; n++)
            cgi_free_descr(&conn->descr[n]);
        CGNS_FREE(conn->descr);
    }
    if (conn->interpolants) {
        cgi_free_array(conn->interpolants);
        CGNS_FREE(conn->interpolants);
    }
    if (conn->nuser_data) {
        for (n=0; n<conn->nuser_data; n++)
            cgi_free_user_data(&conn->user_data[n]);
        CGNS_FREE(conn->user_data);
    }
    if (conn->cprop) {
        cgi_free_cprop(conn->cprop);
        CGNS_FREE(conn->cprop);
    }
}

void cgi_free_boco(cgns_boco *boco)
{
    int n;
    if (boco->link) CGNS_FREE(boco->link);
    if (boco->ndescr) {
        for (n=0; n<boco->ndescr; n++)
            cgi_free_descr(&boco->descr[n]);
        CGNS_FREE(boco->descr);
    }
    if (boco->ptset) {
        cgi_free_ptset(boco->ptset);
        CGNS_FREE(boco->ptset);
    }
    if (boco->Nindex) CGNS_FREE(boco->Nindex);
    if (boco->normal) {
        cgi_free_array(boco->normal);
        CGNS_FREE(boco->normal);
    }
    if (boco->ndataset) {
        for (n=0; n<boco->ndataset; n++)
        {
            /* If dataset[n].ptset came from boco->ptset, don't want to
             * attempt to free it. This is stuff Ken put in here. I don't
             * think this every happens - but just in case
             */
            if(boco->dataset[n].ptset == boco->ptset)
                boco->dataset[n].ptset = 0;
            cgi_free_dataset(&boco->dataset[n]);
        }
        CGNS_FREE(boco->dataset);
    }
    if (boco->state) {
        cgi_free_state(boco->state);
        CGNS_FREE(boco->state);
    }
    if (boco->units) {
        cgi_free_units(boco->units);
        CGNS_FREE(boco->units);
    }
    if (boco->nuser_data) {
        for (n=0; n<boco->nuser_data; n++)
            cgi_free_user_data(&boco->user_data[n]);
        CGNS_FREE(boco->user_data);
    }
    if (boco->bprop) {
        cgi_free_bprop(boco->bprop);
        CGNS_FREE(boco->bprop);
    }
    if (boco->nfamname) {
        for (n = 0; n < boco->nfamname; n++)
            cgi_free_famname(&boco->famname[n]);
        CGNS_FREE(boco->famname);
    }
}

void cgi_free_dataset(cgns_dataset *dataset)
{
    int n;
    if (dataset->link) CGNS_FREE(dataset->link);
    if (dataset->ndescr) {
        for (n=0; n<dataset->ndescr; n++)
            cgi_free_descr(&dataset->descr[n]);
        CGNS_FREE(dataset->descr);
    }
    if (dataset->dirichlet) {
       cgi_free_bcdata(dataset->dirichlet);
       CGNS_FREE(dataset->dirichlet);
    }
    if (dataset->neumann) {
        cgi_free_bcdata(dataset->neumann);
        CGNS_FREE(dataset->neumann);
    }
    if (dataset->state) {
        cgi_free_state(dataset->state);
        CGNS_FREE(dataset->state);
    }
    if (dataset->units) {
        cgi_free_units(dataset->units);
        CGNS_FREE(dataset->units);
    }
    if (dataset->nuser_data) {
        for (n=0; n<dataset->nuser_data; n++)
            cgi_free_user_data(&dataset->user_data[n]);
        CGNS_FREE(dataset->user_data);
    }
    if (dataset->ptset) {
        cgi_free_ptset(dataset->ptset);
        CGNS_FREE(dataset->ptset);
    }
}

void cgi_free_bcdata(cgns_bcdata *bcdata)
{
    int n;
    if (bcdata->link) CGNS_FREE(bcdata->link);
    if (bcdata->ndescr) {
        for (n=0; n<bcdata->ndescr; n++)
            cgi_free_descr(&bcdata->descr[n]);
        CGNS_FREE(bcdata->descr);
    }
    if (bcdata->narrays) {
        for (n=0; n<bcdata->narrays; n++)
            cgi_free_array(&bcdata->array[n]);
        CGNS_FREE(bcdata->array);
    }
    if (bcdata->units) {
        cgi_free_units(bcdata->units);
        CGNS_FREE(bcdata->units);
    }
    if (bcdata->nuser_data) {
        for (n=0; n<bcdata->nuser_data; n++)
            cgi_free_user_data(&bcdata->user_data[n]);
        CGNS_FREE(bcdata->user_data);
    }
}

void cgi_free_ptset(cgns_ptset *ptset)
{
    if (ptset->link) CGNS_FREE(ptset->link);
    if (ptset->data) CGNS_FREE(ptset->data);
}

void cgi_free_equations(cgns_equations *equations)
{
    int n;
    if (equations->link) CGNS_FREE(equations->link);
    if (equations->ndescr) {
        for (n=0; n<equations->ndescr; n++)
            cgi_free_descr(&equations->descr[n]);
        CGNS_FREE(equations->descr);
    }
    if (equations->governing) {
        cgi_free_governing(equations->governing);
        CGNS_FREE(equations->governing);
    }
    if (equations->gas) {
        cgi_free_model(equations->gas);
        CGNS_FREE(equations->gas);
    }
    if (equations->visc) {
        cgi_free_model(equations->visc);
        CGNS_FREE(equations->visc);
    }
    if (equations->conduct) {
        cgi_free_model(equations->conduct);
        CGNS_FREE(equations->conduct);
    }
    if (equations->closure) {
        cgi_free_model(equations->closure);
        CGNS_FREE(equations->closure);
    }
    if (equations->turbulence) {
        if (equations->turbulence->diffusion_model)
            CGNS_FREE(equations->turbulence->diffusion_model);
        cgi_free_model(equations->turbulence);
        CGNS_FREE(equations->turbulence);
    }
    if (equations->relaxation) {
        cgi_free_model(equations->relaxation);
        CGNS_FREE(equations->relaxation);
    }
    if (equations->chemkin) {
        cgi_free_model(equations->chemkin);
        CGNS_FREE(equations->chemkin);
    }
    if (equations->units) {
        cgi_free_units(equations->units);
        CGNS_FREE(equations->units);
    }
    if (equations->nuser_data) {
        for (n=0; n<equations->nuser_data; n++)
            cgi_free_user_data(&equations->user_data[n]);
        CGNS_FREE(equations->user_data);
    }
    if (equations->elecfield) {
        cgi_free_model(equations->elecfield);
        CGNS_FREE(equations->elecfield);
    }
    if (equations->magnfield) {
        cgi_free_model(equations->magnfield);
        CGNS_FREE(equations->magnfield);
    }
    if (equations->emconduct) {
        cgi_free_model(equations->emconduct);
        CGNS_FREE(equations->emconduct);
    }
}

void cgi_free_governing(cgns_governing *governing)
{
    int n;
    if (governing->link) CGNS_FREE(governing->link);
    if (governing->ndescr) {
        for (n=0; n<governing->ndescr; n++)
            cgi_free_descr(&governing->descr[n]);
        CGNS_FREE(governing->descr);
    }
    if (governing->diffusion_model) CGNS_FREE(governing->diffusion_model);
    if (governing->nuser_data) {
        for (n=0; n<governing->nuser_data; n++)
            cgi_free_user_data(&governing->user_data[n]);
        CGNS_FREE(governing->user_data);
    }
}

void cgi_free_model(cgns_model *model)
{
    int n;
    if (model->link) CGNS_FREE(model->link);
    if (model->ndescr) {
        for (n=0; n<model->ndescr; n++)
            cgi_free_descr(&model->descr[n]);
        CGNS_FREE(model->descr);
    }
    if (model->narrays) {
        for (n=0; n<model->narrays; n++)
            cgi_free_array(&model->array[n]);
        CGNS_FREE(model->array);
    }
    if (model->units) {
        cgi_free_units(model->units);
        CGNS_FREE(model->units);
    }
    if (model->nuser_data) {
        for (n=0; n<model->nuser_data; n++)
            cgi_free_user_data(&model->user_data[n]);
        CGNS_FREE(model->user_data);
    }
}

void cgi_free_state(cgns_state *state)
{
    int n;
    if (state->link) CGNS_FREE(state->link);
    if (state->ndescr) {
        for (n=0; n<state->ndescr; n++)
            cgi_free_descr(&state->descr[n]);
        CGNS_FREE(state->descr);
    }
    if (state->StateDescription) {
        cgi_free_descr(state->StateDescription);
        CGNS_FREE(state->StateDescription);
    }
    if (state->narrays) {
        for (n=0; n<state->narrays; n++)
            cgi_free_array(&state->array[n]);
        CGNS_FREE(state->array);
    }
    if (state->units) {
        cgi_free_units(state->units);
        CGNS_FREE(state->units);
    }
    if (state->nuser_data) {
        for (n=0; n<state->nuser_data; n++)
            cgi_free_user_data(&state->user_data[n]);
        CGNS_FREE(state->user_data);
    }
}

void cgi_free_converg(cgns_converg *converg)
{
    int n;
    if (converg->link) CGNS_FREE(converg->link);
    if (converg->ndescr) {
        for (n=0; n<converg->ndescr; n++)
            cgi_free_descr(&converg->descr[n]);
        CGNS_FREE(converg->descr);
    }
    if (converg->NormDefinitions) {
        cgi_free_descr(converg->NormDefinitions);
        CGNS_FREE(converg->NormDefinitions);
    }
    if (converg->narrays) {
        for (n=0; n<converg->narrays; n++)
            cgi_free_array(&converg->array[n]);
        CGNS_FREE(converg->array);
    }
    if (converg->units) {
        cgi_free_units(converg->units);
        CGNS_FREE(converg->units);
    }
    if (converg->nuser_data) {
        for (n=0; n<converg->nuser_data; n++)
            cgi_free_user_data(&converg->user_data[n]);
        CGNS_FREE(converg->user_data);
    }
}

void cgi_free_discrete(cgns_discrete *discrete)
{
    int n;
    if (discrete->link) CGNS_FREE(discrete->link);
    if (discrete->ndescr) {
        for (n=0; n<discrete->ndescr; n++)
            cgi_free_descr(&discrete->descr[n]);
        CGNS_FREE(discrete->descr);
    }
    if (discrete->rind_planes) CGNS_FREE(discrete->rind_planes);
    if (discrete->narrays) {
        for (n=0; n<discrete->narrays; n++)
            cgi_free_array(&discrete->array[n]);
        CGNS_FREE(discrete->array);
    }
    if (discrete->units) {
        cgi_free_units(discrete->units);
        CGNS_FREE(discrete->units);
    }
    if (discrete->nuser_data) {
        for (n=0; n<discrete->nuser_data; n++)
            cgi_free_user_data(&discrete->user_data[n]);
        CGNS_FREE(discrete->user_data);
    }
    if (discrete->ptset) {
        cgi_free_ptset(discrete->ptset);
        CGNS_FREE(discrete->ptset);
    }
}

void cgi_free_integral(cgns_integral *integral)
{
    int n;
    if (integral->link) CGNS_FREE(integral->link);
    if (integral->ndescr) {
        for (n=0; n<integral->ndescr; n++)
            cgi_free_descr(&integral->descr[n]);
        CGNS_FREE(integral->descr);
    }
    if (integral->narrays) {
        for (n=0; n<integral->narrays; n++)
            cgi_free_array(&integral->array[n]);
        CGNS_FREE(integral->array);
    }
    if (integral->units) {
        cgi_free_units(integral->units);
        CGNS_FREE(integral->units);
    }
    if (integral->nuser_data) {
        for (n=0; n<integral->nuser_data; n++)
            cgi_free_user_data(&integral->user_data[n]);
        CGNS_FREE(integral->user_data);
    }
}

void cgi_free_array(cgns_array *array)
{
    int n;
    if (array->link) CGNS_FREE(array->link);
    if (array->data) CGNS_FREE(array->data);
    if (array->ndescr) {
        for (n=0; n<array->ndescr; n++)
            cgi_free_descr(&array->descr[n]);
        CGNS_FREE(array->descr);
    }
    if (array->units) {
        cgi_free_units(array->units);
        CGNS_FREE(array->units);
    }
    if (array->exponents) {
        cgi_free_exponents(array->exponents);
        CGNS_FREE(array->exponents);
    }
    if (array->convert) {
        cgi_free_convert(array->convert);
        CGNS_FREE(array->convert);
    }
}

void cgi_free_convert(cgns_conversion *convert)
{
    if (convert->link) CGNS_FREE(convert->link);
    CGNS_FREE(convert->data);
}

void cgi_free_exponents(cgns_exponent *exponents)
{
    if (exponents->link) CGNS_FREE(exponents->link);
    CGNS_FREE(exponents->data);
}

void cgi_free_units(cgns_units *units)
{
    if (units->link) CGNS_FREE(units->link);
}

void cgi_free_descr(cgns_descr *descr)
{
    if (descr->link) CGNS_FREE(descr->link);
    if (descr->text) CGNS_FREE(descr->text);
}

void cgi_free_rmotion(cgns_rmotion *rmotion)
{
    int n;
    if (rmotion->link) CGNS_FREE(rmotion->link);
    if (rmotion->ndescr) {
        for (n=0; n<rmotion->ndescr; n++)
            cgi_free_descr(&rmotion->descr[n]);
        CGNS_FREE(rmotion->descr);
    }
    if (rmotion->narrays) {
        for (n=0; n<rmotion->narrays; n++)
            cgi_free_array(&rmotion->array[n]);
        CGNS_FREE(rmotion->array);
    }
    if (rmotion->units) {
        cgi_free_units(rmotion->units);
        CGNS_FREE(rmotion->units);
    }
    if (rmotion->nuser_data) {
        for (n=0; n<rmotion->nuser_data; n++)
            cgi_free_user_data(&rmotion->user_data[n]);
        CGNS_FREE(rmotion->user_data);
    }
}

void cgi_free_amotion(cgns_amotion *amotion)
{
    int n;
    if (amotion->link) CGNS_FREE(amotion->link);
    if (amotion->ndescr) {
        for (n=0; n<amotion->ndescr; n++)
            cgi_free_descr(&amotion->descr[n]);
        CGNS_FREE(amotion->descr);
    }
    if (amotion->rind_planes) CGNS_FREE(amotion->rind_planes);
    if (amotion->narrays) {
        for (n=0; n<amotion->narrays; n++)
            cgi_free_array(&amotion->array[n]);
        CGNS_FREE(amotion->array);
    }
    if (amotion->units) {
        cgi_free_units(amotion->units);
        CGNS_FREE(amotion->units);
    }
    if (amotion->nuser_data) {
        for (n=0; n<amotion->nuser_data; n++)
            cgi_free_user_data(&amotion->user_data[n]);
        CGNS_FREE(amotion->user_data);
    }
}

void cgi_free_biter(cgns_biter *biter)
{
    int n;
    if (biter->link) CGNS_FREE(biter->link);
    if (biter->ndescr) {
        for (n=0; n<biter->ndescr; n++)
            cgi_free_descr(&biter->descr[n]);
        CGNS_FREE(biter->descr);
    }
    if (biter->narrays) {
        for (n=0; n<biter->narrays; n++)
            cgi_free_array(&biter->array[n]);
        CGNS_FREE(biter->array);
    }
    if (biter->units) {
        cgi_free_units(biter->units);
        CGNS_FREE(biter->units);
    }
    if (biter->nuser_data) {
        for (n=0; n<biter->nuser_data; n++)
            cgi_free_user_data(&biter->user_data[n]);
        CGNS_FREE(biter->user_data);
    }
}

void cgi_free_ziter(cgns_ziter *ziter)
{
    int n;
    if (ziter->link) CGNS_FREE(ziter->link);
    if (ziter->ndescr) {
        for (n=0; n<ziter->ndescr; n++)
            cgi_free_descr(&ziter->descr[n]);
        CGNS_FREE(ziter->descr);
    }
    if (ziter->narrays) {
        for (n=0; n<ziter->narrays; n++)
            cgi_free_array(&ziter->array[n]);
        CGNS_FREE(ziter->array);
    }
    if (ziter->units) {
        cgi_free_units(ziter->units);
        CGNS_FREE(ziter->units);
    }
    if (ziter->nuser_data) {
        for (n=0; n<ziter->nuser_data; n++)
            cgi_free_user_data(&ziter->user_data[n]);
        CGNS_FREE(ziter->user_data);
    }
}

void cgi_free_gravity(cgns_gravity *gravity)
{
    int n;
    if (gravity->link) CGNS_FREE(gravity->link);
    if (gravity->ndescr) {
        for (n=0; n<gravity->ndescr; n++)
            cgi_free_descr(&gravity->descr[n]);
        CGNS_FREE(gravity->descr);
    }
    if (gravity->vector) {
        cgi_free_array(gravity->vector);
        CGNS_FREE(gravity->vector);
    }
    if (gravity->units) {
        cgi_free_units(gravity->units);
        CGNS_FREE(gravity->units);
    }
    if (gravity->nuser_data) {
        for (n=0; n<gravity->nuser_data; n++)
            cgi_free_user_data(&gravity->user_data[n]);
        CGNS_FREE(gravity->user_data);
    }
}

void cgi_free_axisym(cgns_axisym *axisym)
{
    int n;
    if (axisym->link) CGNS_FREE(axisym->link);
    if (axisym->ndescr) {
        for (n=0; n<axisym->ndescr; n++)
            cgi_free_descr(&axisym->descr[n]);
        CGNS_FREE(axisym->descr);
    }
    if (axisym->units) {
        cgi_free_units(axisym->units);
        CGNS_FREE(axisym->units);
    }
    if (axisym->narrays) {
        for (n=0; n<axisym->narrays; n++)
            cgi_free_array(&axisym->array[n]);
        CGNS_FREE(axisym->array);
    }
    if (axisym->nuser_data) {
        for (n=0; n<axisym->nuser_data; n++)
            cgi_free_user_data(&axisym->user_data[n]);
        CGNS_FREE(axisym->user_data);
    }
}

void cgi_free_rotating(cgns_rotating *rotating)
{
    int n;
    if (rotating->link) CGNS_FREE(rotating->link);
    if (rotating->ndescr) {
        for (n=0; n<rotating->ndescr; n++)
            cgi_free_descr(&rotating->descr[n]);
        CGNS_FREE(rotating->descr);
    }
    if (rotating->units) {
        cgi_free_units(rotating->units);
        CGNS_FREE(rotating->units);
    }
    if (rotating->narrays) {
        for (n=0; n<rotating->narrays; n++)
            cgi_free_array(&rotating->array[n]);
        CGNS_FREE(rotating->array);
    }
    if (rotating->nuser_data) {
        for (n=0; n<rotating->nuser_data; n++)
            cgi_free_user_data(&rotating->user_data[n]);
        CGNS_FREE(rotating->user_data);
    }
}

void cgi_free_bprop(cgns_bprop *bprop)
{
    int n;
    if (bprop->link) CGNS_FREE(bprop->link);
    if (bprop->ndescr) {
        for (n=0; n<bprop->ndescr; n++)
            cgi_free_descr(&bprop->descr[n]);
        CGNS_FREE(bprop->descr);
    }
    if (bprop->bcwall) {
        cgi_free_bcwall(bprop->bcwall);
        CGNS_FREE(bprop->bcwall);
    }
    if (bprop->bcarea) {
        cgi_free_bcarea(bprop->bcarea);
        CGNS_FREE(bprop->bcarea);
    }
    if (bprop->nuser_data) {
        for (n=0; n<bprop->nuser_data; n++)
            cgi_free_user_data(&bprop->user_data[n]);
        CGNS_FREE(bprop->user_data);
    }
}

void cgi_free_cprop(cgns_cprop *cprop)
{
    int n;
    if (cprop->link) CGNS_FREE(cprop->link);
    if (cprop->ndescr) {
        for (n=0; n<cprop->ndescr; n++)
            cgi_free_descr(&cprop->descr[n]);
        CGNS_FREE(cprop->descr);
    }
    if (cprop->cperio) {
        cgi_free_cperio(cprop->cperio);
        CGNS_FREE(cprop->cperio);
    }
    if (cprop->caverage) {
        cgi_free_caverage(cprop->caverage);
        CGNS_FREE(cprop->caverage);
    }
    if (cprop->nuser_data) {
        for (n=0; n<cprop->nuser_data; n++)
            cgi_free_user_data(&cprop->user_data[n]);
        CGNS_FREE(cprop->user_data);
    }
}

void cgi_free_bcwall(cgns_bcwall *bcwall)
{
    int n;
    if (bcwall->link) CGNS_FREE(bcwall->link);
    if (bcwall->ndescr) {
        for (n=0; n<bcwall->ndescr; n++)
            cgi_free_descr(&bcwall->descr[n]);
        CGNS_FREE(bcwall->descr);
    }
    if (bcwall->nuser_data) {
        for (n=0; n<bcwall->nuser_data; n++)
            cgi_free_user_data(&bcwall->user_data[n]);
        CGNS_FREE(bcwall->user_data);
    }
}

void cgi_free_bcarea(cgns_bcarea *bcarea)
{
    int n;
    if (bcarea->link) CGNS_FREE(bcarea->link);
    if (bcarea->ndescr) {
        for (n=0; n<bcarea->ndescr; n++)
            cgi_free_descr(&bcarea->descr[n]);
        CGNS_FREE(bcarea->descr);
    }
    if (bcarea->narrays) {
        for (n=0; n<bcarea->narrays; n++)
            cgi_free_array(&bcarea->array[n]);
        CGNS_FREE(bcarea->array);
    }
    if (bcarea->nuser_data) {
        for (n=0; n<bcarea->nuser_data; n++)
            cgi_free_user_data(&bcarea->user_data[n]);
        CGNS_FREE(bcarea->user_data);
    }
}

void cgi_free_cperio(cgns_cperio *cperio)
{
    int n;
    if (cperio->link) CGNS_FREE(cperio->link);
    if (cperio->ndescr) {
        for (n=0; n<cperio->ndescr; n++)
            cgi_free_descr(&cperio->descr[n]);
        CGNS_FREE(cperio->descr);
    }
    if (cperio->narrays) {
        for (n=0; n<cperio->narrays; n++)
            cgi_free_array(&cperio->array[n]);
        CGNS_FREE(cperio->array);
    }
    if (cperio->units) {
        cgi_free_units(cperio->units);
        CGNS_FREE(cperio->units);
    }
    if (cperio->nuser_data) {
        for (n=0; n<cperio->nuser_data; n++)
            cgi_free_user_data(&cperio->user_data[n]);
        CGNS_FREE(cperio->user_data);
    }
}

void cgi_free_caverage(cgns_caverage *caverage)
{
    int n;
    if (caverage->link) CGNS_FREE(caverage->link);
    if (caverage->ndescr) {
        for (n=0; n<caverage->ndescr; n++)
            cgi_free_descr(&caverage->descr[n]);
        CGNS_FREE(caverage->descr);
    }
    if (caverage->nuser_data) {
        for (n=0; n<caverage->nuser_data; n++)
            cgi_free_user_data(&caverage->user_data[n]);
        CGNS_FREE(caverage->user_data);
    }
}

void cgi_free_user_data(cgns_user_data *user_data)
{
    int n;
    if (user_data->link) CGNS_FREE(user_data->link);
    if (user_data->ndescr) {
        for (n=0; n<user_data->ndescr; n++)
            cgi_free_descr(&user_data->descr[n]);
        CGNS_FREE(user_data->descr);
    }
    if (user_data->narrays) {
        for (n=0; n<user_data->narrays; n++)
            cgi_free_array(&user_data->array[n]);
        CGNS_FREE(user_data->array);
    }
    if (user_data->ptset) {
        cgi_free_ptset(user_data->ptset);
        CGNS_FREE(user_data->ptset);
    }
    if (user_data->units) {
        cgi_free_units(user_data->units);
        CGNS_FREE(user_data->units);
    }
    if (user_data->nuser_data) {
        for (n=0; n < user_data->nuser_data; n++)
            cgi_free_user_data(&user_data->user_data[n]);
        CGNS_FREE(user_data->user_data);
    }
    if (user_data->nfamname) {
        for (n = 0; n < user_data->nfamname; n++)
            cgi_free_famname(&user_data->famname[n]);
        CGNS_FREE(user_data->famname);
    }
}

void cgi_free_subreg(cgns_subreg *subreg)
{
    int n;
    if (subreg->link) CGNS_FREE(subreg->link);
    if (subreg->ndescr) {
        for (n=0; n<subreg->ndescr; n++)
            cgi_free_descr(&subreg->descr[n]);
        CGNS_FREE(subreg->descr);
    }
    if (subreg->narrays) {
        for (n=0; n<subreg->narrays; n++)
            cgi_free_array(&subreg->array[n]);
        CGNS_FREE(subreg->array);
    }
    if (subreg->ptset) {
        cgi_free_ptset(subreg->ptset);
        CGNS_FREE(subreg->ptset);
    }
    if (subreg->bcname){
      cgi_free_descr(subreg->bcname);
      CGNS_FREE(subreg->bcname);
    }
    if (subreg->gcname){
      cgi_free_descr(subreg->gcname);
      CGNS_FREE(subreg->gcname);
    }
    if (subreg->units) {
        cgi_free_units(subreg->units);
        CGNS_FREE(subreg->units);
    }
    if (subreg->rind_planes) CGNS_FREE(subreg->rind_planes);
    if (subreg->nuser_data) {
        for (n=0; n < subreg->nuser_data; n++)
            cgi_free_user_data(&subreg->user_data[n]);
        CGNS_FREE(subreg->user_data);
    }
    if (subreg->nfamname) {
        for (n = 0; n < subreg->nfamname; n++)
            cgi_free_famname(&subreg->famname[n]);
        CGNS_FREE(subreg->famname);
    }
}

void cgi_free_particle(cgns_pzone *pzone)
{
   int n;
   if (pzone->link) CGNS_FREE(pzone->link);
   if (pzone->nfamname) {
       for (n=0; n<pzone->nfamname; n++)
            cgi_free_famname(pzone->famname);
       CGNS_FREE(pzone->famname);
   }
   if (pzone->ndescr) {
       for (n=0; n<pzone->ndescr; n++)
            cgi_free_descr(&pzone->descr[n]);
       CGNS_FREE(pzone->descr);
   }
   if (pzone->npcoor) {
       for (n=0; n<pzone->npcoor; n++)
           cgi_free_pcoor(&pzone->pcoor[n]);
       CGNS_FREE(pzone->pcoor);
   }
   if (pzone->nsols) {
       for (n=0; n<pzone->nsols; n++)
            cgi_free_psol(&pzone->sol[n]);
       CGNS_FREE(pzone->sol);
   }
   if (pzone->nintegrals) {
       for (n=0; n<pzone->nintegrals; n++)
            cgi_free_integral(&pzone->integral[n]);
       CGNS_FREE(pzone->integral);
   }
   if (pzone->state) {
       cgi_free_state(pzone->state);
       CGNS_FREE(pzone->state);
   }
   if (pzone->units) {
       cgi_free_units(pzone->units);
       CGNS_FREE(pzone->units);
   }
   if (pzone->equations) {
       cgi_free_particle_equations(pzone->equations);
       CGNS_FREE(pzone->equations);
   }
   if (pzone->piter) {
       cgi_free_ziter(pzone->piter);
       CGNS_FREE(pzone->piter);
   }
   if (pzone->nuser_data) {
      for (n=0; n<pzone->nuser_data; n++)
           cgi_free_user_data(&pzone->user_data[n]);
      CGNS_FREE(pzone->user_data);
   }
}

void cgi_free_pcoor(cgns_pcoor *pcoor)
{
   int n;
   if (pcoor->link) CGNS_FREE(pcoor->link);
   if (pcoor->ndescr) {
       for (n=0; n<pcoor->ndescr; n++)
           cgi_free_descr(&pcoor->descr[n]);
       CGNS_FREE(pcoor->descr);
   }
   if (pcoor->ncoords) {
       for (n=0; n<pcoor->ncoords; n++)
           cgi_free_array(&pcoor->coord[n]);
       CGNS_FREE(pcoor->coord);
   }
   if (pcoor->units) {
       cgi_free_units(pcoor->units);
       CGNS_FREE(pcoor->units);
   }
   if (pcoor->nuser_data) {
       for (n=0; n<pcoor->nuser_data; n++)
           cgi_free_user_data(&pcoor->user_data[n]);
       CGNS_FREE(pcoor->user_data);
   }
}

void cgi_free_psol(cgns_psol *sol)
{
    int n;
    if (sol->link) CGNS_FREE(sol->link);
    if (sol->ndescr) {
        for (n=0; n<sol->ndescr; n++)
            cgi_free_descr(&sol->descr[n]);
        CGNS_FREE(sol->descr);
    }
    if (sol->nfields) {
        for (n=0; n<sol->nfields; n++)
            cgi_free_array(&sol->field[n]);
        CGNS_FREE(sol->field);
    }
    if (sol->units) {
        cgi_free_units(sol->units);
        CGNS_FREE(sol->units);
    }
    if (sol->nuser_data) {
        for (n=0; n<sol->nuser_data; n++)
            cgi_free_user_data(&sol->user_data[n]);
        CGNS_FREE(sol->user_data);
    }
    if (sol->ptset) {
        cgi_free_ptset(sol->ptset);
        CGNS_FREE(sol->ptset);
    }
}

void cgi_free_particle_model(cgns_pmodel *model)
{
    int n;
    if (model->link) CGNS_FREE(model->link);
    if (model->ndescr) {
        for (n=0; n<model->ndescr; n++)
            cgi_free_descr(&model->descr[n]);
        CGNS_FREE(model->descr);
    }
    if (model->narrays) {
        for (n=0; n<model->narrays; n++)
            cgi_free_array(&model->array[n]);
        CGNS_FREE(model->array);
    }
    if (model->units) {
        cgi_free_units(model->units);
        CGNS_FREE(model->units);
    }
    if (model->nuser_data) {
        for (n=0; n<model->nuser_data; n++)
            cgi_free_user_data(&model->user_data[n]);
        CGNS_FREE(model->user_data);
    }
}

void cgi_free_particle_equations(cgns_pequations *equations)
{
    int n;
    if (equations->link) CGNS_FREE(equations->link);
    if (equations->ndescr) {
        for (n=0; n<equations->ndescr; n++)
            cgi_free_descr(&equations->descr[n]);
        CGNS_FREE(equations->descr);
    }
    if (equations->governing) {
        cgi_free_particle_governing(equations->governing);
        CGNS_FREE(equations->governing);
    }
    if (equations->collision) {
        cgi_free_particle_model(equations->collision);
        CGNS_FREE(equations->collision);
    }
    if (equations->breakup) {
        cgi_free_particle_model(equations->breakup);
        CGNS_FREE(equations->breakup);
    }
    if (equations->force) {
        cgi_free_particle_model(equations->force);
        CGNS_FREE(equations->force);
    }
    if (equations->wallinteract) {
        cgi_free_particle_model(equations->wallinteract);
        CGNS_FREE(equations->wallinteract);
    }
    if (equations->phasechange) {
        cgi_free_particle_model(equations->phasechange);
        CGNS_FREE(equations->phasechange);
    }
}

/***********************************************************************\
 *            Return the string from enumeration           *
\***********************************************************************/

int cgi_GridLocation(char *LocationName, CGNS_ENUMT(GridLocation_t) *type)
{
    int i;
    for (i=0; i<NofValidGridLocation; i++) {
    if (strcmp(LocationName, GridLocationName[i])==0) {
      (*type) = (CGNS_ENUMV( GridLocation_t ))i;
            return CG_OK;
        }
    }
    if (cg->version > CGNSLibVersion) {
      (*type) = CGNS_ENUMV( GridLocationUserDefined );
        cgi_warning("Unrecognized Grid Location Type '%s' replaced with 'UserDefined'",LocationName);
        return CG_OK;
    }
    cgi_error("Unrecognized GridLocation: %s", LocationName);
    return CG_ERROR;
}

/* CPEX-0045: the two enumeration nodes this extension introduces are stored the
 * way every other CGNS enumeration node is -- the label carries the type and the
 * payload is the enumerator's name as a C1 string.  The numeric value is a
 * source-level constant and never reaches the file, which is what keeps a later
 * extension inserting an enumerator from changing how existing files read. */

int cgi_InterpolationType(char *Name, CGNS_ENUMT(InterpolationType_t) *type)
{
    int i;
    for (i=0; i<NofValidInterpolationTypes; i++) {
        if (strcmp(Name, InterpolationTypeName[i])==0) {
            (*type) = (CGNS_ENUMV( InterpolationType_t ))i;
            return CG_OK;
        }
    }
    if (cg->version > CGNSLibVersion) {
        (*type) = CGNS_ENUMV( InterpolationTypeUserDefined );
        cgi_warning("Unrecognized InterpolationType '%s' replaced with 'UserDefined'", Name);
        return CG_OK;
    }
    cgi_error("Unrecognized InterpolationType: %s", Name);
    return CG_ERROR;
}

int cgi_ControlPointDistribution(char *Name, CGNS_ENUMT(ControlPointDistribution_t) *type)
{
    int i;
    for (i=0; i<NofValidControlPointDistributions; i++) {
        if (strcmp(Name, ControlPointDistributionName[i])==0) {
            (*type) = (CGNS_ENUMV( ControlPointDistribution_t ))i;
            return CG_OK;
        }
    }
    if (cg->version > CGNSLibVersion) {
        (*type) = CGNS_ENUMV( ControlPointDistributionUserDefined );
        cgi_warning("Unrecognized ControlPointDistribution '%s' replaced with 'UserDefined'", Name);
        return CG_OK;
    }
    cgi_error("Unrecognized ControlPointDistribution: %s", Name);
    return CG_ERROR;
}

int cgi_GridConnectivityType(char *GridConnectivityName, CGNS_ENUMT(GridConnectivityType_t) *type)
{
    int i;
    for (i=0; i<NofValidGridConnectivityTypes; i++) {
        if (strcmp(GridConnectivityName, GridConnectivityTypeName[i])==0) {
          (*type) = (CGNS_ENUMV( GridConnectivityType_t ))i;
            return CG_OK;
        }
    }
    if (cg->version > CGNSLibVersion) {
      (*type) = CGNS_ENUMV( GridConnectivityTypeUserDefined );
        cgi_warning("Unrecognized Grid Connectivity Type '%s' replaced with 'UserDefined'",GridConnectivityName);
        return CG_OK;
    }
    cgi_error("Unrecognized GridConnectivityType: %s", GridConnectivityName);
    return CG_ERROR;
}

int cgi_PointSetType(char *PointSetName, CGNS_ENUMT(PointSetType_t) *type)
{
    int i;
    for (i=0; i<NofValidPointSetTypes; i++) {
        if (strcmp(PointSetName, PointSetTypeName[i])==0) {
          (*type) = (CGNS_ENUMV( PointSetType_t ))i;
            return CG_OK;
        }
    }
    if (cg->version > CGNSLibVersion) {
      (*type) = CGNS_ENUMV( PointSetTypeUserDefined );
        cgi_warning("Unrecognized Point Set Type '%s' replaced with 'UserDefined'",PointSetName);
        return CG_OK;
    }
    cgi_error("Unrecognized PointSetType: %s", PointSetName);
    return CG_ERROR;
}

int cgi_BCType(char *BCName, CGNS_ENUMT(BCType_t) *type)
{
    int i;
    for (i=0; i<NofValidBCTypes; i++) {
        if (strcmp(BCName, BCTypeName[i])==0) {
          (*type) = (CGNS_ENUMV( BCType_t ))i;
            return CG_OK;
        }
    }
    if (cg->version > CGNSLibVersion) {
      (*type) = CGNS_ENUMV( BCTypeUserDefined );
        cgi_warning("Unrecognized BCType '%s' replaced with 'UserDefined'",BCName);
        return CG_OK;
    }
    cgi_error("Unrecognized BCType: %s", BCName);
    return CG_ERROR;
}

int cgi_DataClass(char *Name, CGNS_ENUMT(DataClass_t) *data_class)
{
    int i;
    for (i=0; i<NofValidDataClass; i++) {
        if (strcmp(Name, DataClassName[i])==0) {
          (*data_class) = (CGNS_ENUMV( DataClass_t )) i;
            return CG_OK;
        }
    }
    if (cg->version > CGNSLibVersion) {
      (*data_class) = CGNS_ENUMV( DataClassUserDefined );
        cgi_warning("Unrecognized Data Class '%s' replaced with 'UserDefined'",Name);
        return CG_OK;
    }
    cgi_error("Unrecognized Data Class: %s",Name);
    return CG_ERROR;
}

int cgi_MassUnits(char *Name, CGNS_ENUMT(MassUnits_t) *mass_unit)
{
    int i;

    for (i=31; i>=0 && Name[i]==' '; i--);
    Name[i+1]='\0';

    for (i=0; i<NofValidMassUnits; i++) {
        if (strcmp(Name, MassUnitsName[i])==0) {
          (*mass_unit) = (CGNS_ENUMV( MassUnits_t )) i;
            return CG_OK;
        }
    }
    if (cg->version > CGNSLibVersion) {
      (*mass_unit) = CGNS_ENUMV( MassUnitsUserDefined );
        cgi_warning("Unrecognized Mass Unit '%s' replaced with 'UserDefined'",Name);
        return CG_OK;
    }
    (*mass_unit) = CGNS_ENUMV( MassUnitsNull );
    cgi_error("Unrecognized Mass Units Name: %s", Name);
    return CG_ERROR;
}

int cgi_LengthUnits(char *Name, CGNS_ENUMT(LengthUnits_t) *length_unit)
{
    int i;

    for (i=31; i>=0 && Name[i]==' '; i--);
    Name[i+1]='\0';

    for (i=0; i<NofValidLengthUnits; i++) {
        if (strcmp(Name, LengthUnitsName[i])==0) {
          (*length_unit) = (CGNS_ENUMV( LengthUnits_t )) i;
            return CG_OK;
        }
    }
    if (cg->version > CGNSLibVersion) {
      (*length_unit) = CGNS_ENUMV( LengthUnitsUserDefined );
        cgi_warning("Unrecognized Length Unit '%s' replaced with 'UserDefined'",Name);
        return CG_OK;
    }
    (*length_unit) = CGNS_ENUMV( LengthUnitsNull );
    cgi_error("Unrecognized Length Units Name: %s", Name);
    return CG_ERROR;
}

int cgi_TimeUnits(char *Name, CGNS_ENUMT(TimeUnits_t) *time_unit)
{
    int i;

    for (i=31; i>=0 && Name[i]==' '; i--);
    Name[i+1]='\0';

    for (i=0; i<NofValidTimeUnits; i++) {
        if (strcmp(Name, TimeUnitsName[i])==0) {
          (*time_unit) = (CGNS_ENUMV( TimeUnits_t )) i;
            return CG_OK;
        }
    }
    if (cg->version > CGNSLibVersion) {
      (*time_unit) = CGNS_ENUMV( TimeUnitsUserDefined );
        cgi_warning("Unrecognized Time Unit '%s' replaced with 'UserDefined'",Name);
        return CG_OK;
    }
    (*time_unit) = CGNS_ENUMV( TimeUnitsNull );
    cgi_error("Unrecognized Time Units Name: %s", Name);
    return CG_ERROR;
}

int cgi_TemperatureUnits(char *Name, CGNS_ENUMT(TemperatureUnits_t) *temperature_unit)
{
    int i;

    for (i=31; i>=0 && Name[i]==' '; i--);
    Name[i+1]='\0';
    if (0 == strcmp(Name, "Celcius")) {
      *temperature_unit = CGNS_ENUMV( Celsius );
        return CG_OK;
    }

    for (i=0; i<NofValidTemperatureUnits; i++) {
        if (strcmp(Name, TemperatureUnitsName[i])==0) {
          (*temperature_unit) = (CGNS_ENUMV( TemperatureUnits_t )) i;
            return CG_OK;
        }
    }
    if (cg->version > CGNSLibVersion) {
      (*temperature_unit) = CGNS_ENUMV( TemperatureUnitsUserDefined );
        cgi_warning("Unrecognized Temperature Unit '%s' replaced with 'UserDefined'",Name);
        return CG_OK;
    }
    (*temperature_unit) = CGNS_ENUMV( TemperatureUnitsNull );
    cgi_error("Unrecognized Temperature Units Name: %s", Name);
    return CG_ERROR;
}

int cgi_AngleUnits(char *Name, CGNS_ENUMT(AngleUnits_t) *angle_unit)
{
    int i;

    for (i=31; i>=0 && Name[i]==' '; i--);
    Name[i+1]='\0';

    for (i=0; i<NofValidAngleUnits; i++) {
        if (strcmp(Name, AngleUnitsName[i])==0) {
          (*angle_unit) = (CGNS_ENUMV( AngleUnits_t )) i;
            return CG_OK;
        }
    }
    if (cg->version > CGNSLibVersion) {
      (*angle_unit) = CGNS_ENUMV( AngleUnitsUserDefined );
        cgi_warning("Unrecognized Angle Unit '%s' replaced with 'UserDefined'",Name);
        return CG_OK;
    }
    (*angle_unit) = CGNS_ENUMV( AngleUnitsNull );
    cgi_error("Unrecognized Angle Units Name: %s", Name);
    return CG_ERROR;
}

int cgi_ElectricCurrentUnits(char *Name, CGNS_ENUMT(ElectricCurrentUnits_t) *unit)
{
    int i;

    for (i=31; i>=0 && Name[i]==' '; i--);
    Name[i+1]='\0';

    for (i=0; i<NofValidElectricCurrentUnits; i++) {
        if (strcmp(Name, ElectricCurrentUnitsName[i])==0) {
          (*unit) = (CGNS_ENUMV( ElectricCurrentUnits_t )) i;
            return CG_OK;
        }
    }
    if (cg->version > CGNSLibVersion) {
      (*unit) = CGNS_ENUMV( ElectricCurrentUnitsUserDefined );
        cgi_warning("Unrecognized ElectricCurrent Unit '%s' replaced with 'UserDefined'",Name);
        return CG_OK;
    }
    (*unit) = CGNS_ENUMV( ElectricCurrentUnitsNull );
    cgi_error("Unrecognized ElectricCurrent Units Name: %s", Name);
    return CG_ERROR;
}

int cgi_SubstanceAmountUnits(char *Name, CGNS_ENUMT(SubstanceAmountUnits_t) *unit)
{
    int i;

    for (i=31; i>=0 && Name[i]==' '; i--);
    Name[i+1]='\0';

    for (i=0; i<NofValidSubstanceAmountUnits; i++) {
        if (strcmp(Name, SubstanceAmountUnitsName[i])==0) {
          (*unit) = (CGNS_ENUMV( SubstanceAmountUnits_t )) i;
            return CG_OK;
        }
    }
    if (cg->version > CGNSLibVersion) {
      (*unit) = CGNS_ENUMV( SubstanceAmountUnitsUserDefined );
        cgi_warning("Unrecognized SubstanceAmount Unit '%s' replaced with 'UserDefined'",Name);
        return CG_OK;
    }
    (*unit) = CGNS_ENUMV( SubstanceAmountUnitsNull );
    cgi_error("Unrecognized SubstanceAmount Units Name: %s", Name);
    return CG_ERROR;
}

int cgi_LuminousIntensityUnits(char *Name, CGNS_ENUMT(LuminousIntensityUnits_t) *unit)
{
    int i;

    for (i=31; i>=0 && Name[i]==' '; i--);
    Name[i+1]='\0';

    for (i=0; i<NofValidLuminousIntensityUnits; i++) {
        if (strcmp(Name, LuminousIntensityUnitsName[i])==0) {
          (*unit) = (CGNS_ENUMT( LuminousIntensityUnits_t )) i;
            return CG_OK;
        }
    }
    if (cg->version > CGNSLibVersion) {
      (*unit) = CGNS_ENUMV( LuminousIntensityUnitsUserDefined );
        cgi_warning("Unrecognized LuminousIntensity Unit '%s' replaced with 'UserDefined'",Name);
        return CG_OK;
    }
    (*unit) = CGNS_ENUMV( LuminousIntensityUnitsNull );
    cgi_error("Unrecognized LuminousIntensity Units Name: %s", Name);
    return CG_ERROR;
}

int cgi_GoverningEquationsType(char *Name, CGNS_ENUMT(GoverningEquationsType_t) *type)
{
    int i;
    for (i=0; i<NofValidGoverningEquationsTypes; i++) {
        if (strcmp(Name, GoverningEquationsTypeName[i])==0) {
          (*type) = (CGNS_ENUMV( GoverningEquationsType_t )) i;
            return CG_OK;
        }
    }
    if (cg->version > CGNSLibVersion) {
      (*type) = CGNS_ENUMV( GoverningEquationsUserDefined );
        cgi_warning("Unrecognized Governing Equations Type '%s' replaced with 'UserDefined'",Name);
        return CG_OK;
    }
    cgi_error("Unrecognized Governing Equations Type: %s", Name);
    return CG_ERROR;
}

int cgi_ModelType(char *Name, CGNS_ENUMT(ModelType_t) *type)
{
    int i;
    for (i=0; i<NofValidModelTypes; i++) {
        if (strcmp(Name, ModelTypeName[i])==0) {
          (*type) = (CGNS_ENUMV( ModelType_t )) i;
            return CG_OK;
        }
    }
    if (cg->version > CGNSLibVersion) {
      (*type) = CGNS_ENUMV( ModelTypeUserDefined );
        cgi_warning("Unrecognized Model Type '%s' replaced with 'UserDefined'",Name);
        return CG_OK;
    }
    cgi_error("Unrecognized Model Type : %s", Name);
    return CG_ERROR;
}

int cgi_ParticleGoverningEquationsType(char *Name, CGNS_ENUMT(ParticleGoverningEquationsType_t) *type)
{
    int i;
    for (i=0; i<NofValidParticleGoverningEquationsTypes; i++) {
        if (strcmp(Name, ParticleGoverningEquationsTypeName[i])==0) {
          (*type) = (CGNS_ENUMV( ParticleGoverningEquationsType_t )) i;
            return CG_OK;
        }
    }
    if (cg->version > CGNSLibVersion) {
      (*type) = CGNS_ENUMV( ParticleGoverningEquationsUserDefined );
        cgi_warning("Unrecognized Governing Equations Type '%s' replaced with 'UserDefined'",Name);
        return CG_OK;
    }
    cgi_error("Unrecognized Governing Equations Type: %s", Name);
    return CG_ERROR;
}

int cgi_ParticleModelType(char *Name, CGNS_ENUMT(ParticleModelType_t) *type)
{
    int i;
    for (i=0; i<NofValidParticleModelTypes; i++) {
        if (strcmp(Name, ParticleModelTypeName[i])==0) {
          (*type) = (CGNS_ENUMV( ParticleModelType_t )) i;
            return CG_OK;
        }
    }
    if (cg->version > CGNSLibVersion) {
      (*type) = CGNS_ENUMV( ParticleModelTypeUserDefined );
        cgi_warning("Unrecognized Particle Model Type '%s' replaced with 'UserDefined'",Name);
        return CG_OK;
    }
    cgi_error("Unrecognized Particle Model Type : %s", Name);
    return CG_ERROR;
}

int cgi_ZoneType(char *Name, CGNS_ENUMT(ZoneType_t) *type)
{
    int i;
    for (i=0; i<NofValidZoneTypes; i++) {
        if (strcmp(Name, ZoneTypeName[i])==0) {
          (*type) = (CGNS_ENUMV( ZoneType_t )) i;
            return CG_OK;
        }
    }
    if (cg->version > CGNSLibVersion) {
      (*type) = CGNS_ENUMV( ZoneTypeUserDefined );
        cgi_warning("Unrecognized Zone Type '%s' replaced with 'UserDefined'",Name);
        return CG_OK;
    }
    cgi_error("Unrecognized Zone Type : %s", Name);
    return CG_ERROR;
}

int cgi_RigidGridMotionType(char *Name, CGNS_ENUMT(RigidGridMotionType_t) *type)
{
    int i;
    for (i=0; i<NofValidRigidGridMotionTypes; i++) {
        if (strcmp(Name, RigidGridMotionTypeName[i])==0) {
          (*type) = (CGNS_ENUMV( RigidGridMotionType_t )) i;
            return CG_OK;
        }
    }
    if (cg->version > CGNSLibVersion) {
      (*type) = CGNS_ENUMV( RigidGridMotionTypeUserDefined );
        cgi_warning("Unrecognized Rigid Grid Motion Type '%s' replaced with 'UserDefined'",Name);
        return CG_OK;
    }
    cgi_error("Unrecognized Rigid Grid Motion Type: %s", Name);
    return CG_ERROR;
}

int cgi_ArbitraryGridMotionType(char *Name, CGNS_ENUMT(ArbitraryGridMotionType_t) *type)
{
    int i;
    for (i=0; i<NofValidArbitraryGridMotionTypes; i++) {
        if (strcmp(Name, ArbitraryGridMotionTypeName[i])==0) {
          (*type) = (CGNS_ENUMV( ArbitraryGridMotionType_t )) i;
            return CG_OK;
        }
    }
    if (cg->version > CGNSLibVersion) {
      (*type) = CGNS_ENUMV( ArbitraryGridMotionTypeUserDefined );
        cgi_warning("Unrecognized Arbitrary Grid Motion Type '%s' replaced with 'UserDefined'",Name);
        return CG_OK;
    }
    cgi_error("Unrecognized Arbitrary Grid Motion Type: %s", Name);
    return CG_ERROR;
}

int cgi_SimulationType(char *Name, CGNS_ENUMT(SimulationType_t) *type)
{
    int i;
    for (i=0; i<NofValidSimulationTypes; i++) {
        if (strcmp(Name, SimulationTypeName[i])==0) {
          (*type) = (CGNS_ENUMV( SimulationType_t )) i;
            return CG_OK;
        }
    }
    if (cg->version > CGNSLibVersion) {
      (*type) = CGNS_ENUMV( SimulationTypeUserDefined );
        cgi_warning("Unrecognized Simulation Type '%s' replaced with 'UserDefined'",Name);
        return CG_OK;
    }
    cgi_error("Unrecognized Simulation Type: %s", Name);
    return CG_ERROR;
}

int cgi_WallFunctionType(char *Name, CGNS_ENUMT(WallFunctionType_t) *type)
{
    int i;
    for (i=0; i<NofValidWallFunctionTypes; i++) {
        if (strcmp(Name, WallFunctionTypeName[i])==0) {
          (*type) = (CGNS_ENUMV( WallFunctionType_t )) i;
            return CG_OK;
        }
    }
    if (cg->version > CGNSLibVersion) {
      (*type) = CGNS_ENUMV( WallFunctionTypeUserDefined );
        cgi_warning("Unrecognized Wall Function Type '%s' replaced with 'UserDefined'",Name);
        return CG_OK;
    }
    cgi_error("Unrecognized Wall Function Type: %s", Name);
    return CG_ERROR;
}

int cgi_AreaType(char *Name, CGNS_ENUMT(AreaType_t) *type)
{
    int i;
    for (i=0; i<NofValidAreaTypes; i++) {
        if (strcmp(Name, AreaTypeName[i])==0) {
          (*type) = (CGNS_ENUMV( AreaType_t )) i;
            return CG_OK;
        }
    }
    if (cg->version > CGNSLibVersion) {
      (*type) = CGNS_ENUMV( AreaTypeUserDefined );
        cgi_warning("Unrecognized Area Type '%s' replaced with 'UserDefined'",Name);
        return CG_OK;
    }
    cgi_error("Unrecognized Area Type: %s", Name);
    return CG_ERROR;
}

int cgi_AverageInterfaceType(char *Name, CGNS_ENUMT(AverageInterfaceType_t) *type)
{
    int i;
    for (i=0; i<NofValidAverageInterfaceTypes; i++) {
        if (strcmp(Name, AverageInterfaceTypeName[i])==0) {
          (*type) = (CGNS_ENUMV( AverageInterfaceType_t )) i;
            return CG_OK;
        }
    }
    if (cg->version > CGNSLibVersion) {
      (*type) = CGNS_ENUMV( AverageInterfaceTypeUserDefined );
        cgi_warning("Unrecognized Average Interface Type '%s' replaced with 'UserDefined'",Name);
        return CG_OK;
    }
    cgi_error("Unrecognized Average Interface Type: %s", Name);
    return CG_ERROR;
}

void cgi_array_print(char *routine, cgns_array *array)
{
    int n;

    printf("In %s:\n", routine);
    printf("\t array->name='%s'\n",array->name);
    printf("\t array->dim_vals=");
    for (n=0; n<array->data_dim; n++)
        printf("%" PRIdCGSIZE " ",array->dim_vals[n]);
    printf("\n");
    printf("\t array->data_type='%s'\n",DataTypeName[cgi_datatype(array->data_type)]);
    printf("\t array->id=%13.6e\n",array->id);
    printf("\t array->ndescr=%d\n",array->ndescr);
    for (n=0; n<array->ndescr; n++) printf("%s\n",array->descr->text);
    if (array->data_class)
        printf("\t array->data_class=%s\n",DataClassName[array->data_class]);
    for (n=0; n<(array->dim_vals[0]*array->dim_vals[1]); n++)
        printf("%d ", *((int *)array->data+n));

    return;
}

