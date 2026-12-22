/*
 * ho_test_points.h -- test helper for CPEX-0045 ParametricLagrange nodes.
 *
 * LagrangeControlPoints is required on every ParametricLagrange
 * SolutionInterpolation_t: its count identifies the space.  Tests that only
 * need a sized basis use cgt_sol_lagrange_write() to write the node together
 * with a complete-space point set.  The coordinates are distinct placeholder
 * values inside the reference box; they are not a named distribution, and no
 * ControlPointDistribution is written, so nothing compares them to one.
 */
#ifndef CGNS_HO_TEST_POINTS_H
#define CGNS_HO_TEST_POINTS_H

#include <stdlib.h>
#include "cgnslib.h"

#ifndef CGNS_ENUMV
#define CGNS_ENUMV(e) e
#define CGNS_ENUMT(e) e
#endif

/* Write npts placeholder LagrangeControlPoints (npts = 0: the complete space
 * at the node's degrees) to SolutionInterpolation_t sn. */
static int cgt_sol_lagrange_points(int fn, int B, int F, int sn,
                                   CGNS_ENUMT(ElementType_t) et, int p, int q,
                                   int npts)
{
    int i, ier;
    double *pu, *pv, *pw, *pt;

    if (npts <= 0 &&
        cg_solution_lagrange_interpolation_size(et, p, q, &npts) != CG_OK)
        return CG_ERROR;
    pu = (double *)malloc(4 * (size_t)npts * sizeof(double));
    if (pu == NULL) return CG_ERROR;
    pv = pu + npts;
    pw = pv + npts;
    pt = pw + npts;
    for (i = 0; i < npts; i++) {
        double s = (npts > 1) ? (double)i / (double)(npts - 1) : 0.0;
        pu[i] = -1.0 + s;
        pv[i] = -1.0 + 0.5 * s;
        pw[i] = -1.0 + 0.25 * s;
        pt[i] = -1.0 + 2.0 * s;
    }
    ier = cg_solution_interpolation_points_write(fn, B, F, sn, npts, pu, pv, pw,
                                                 q > 0 ? pt : NULL);
    free(pu);
    return ier;
}

/* cg_solution_interpolation_write for ParametricLagrange plus its required
 * complete-space LagrangeControlPoints. */
static int cgt_sol_lagrange_write(int fn, int B, int F, const char *name,
                                  CGNS_ENUMT(ElementType_t) et, int p, int q,
                                  int *sn)
{
    if (cg_solution_interpolation_write(fn, B, F, name, et, p, q,
                                        CGNS_ENUMV(ParametricLagrange), sn))
        return CG_ERROR;
    return cgt_sol_lagrange_points(fn, B, F, *sn, et, p, q, 0);
}

#endif
