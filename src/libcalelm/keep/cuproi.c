/*
 * Copyright (C) INRIA
 *
 * Derived from Scilab 5.5.2 (https://www.scilab.org), file
 * modules/elementary_functions/src/fortran/cuproi.f
 * This file is licensed under the CeCILL v2.1 (http://www.cecill.info).
 * Pursuant to article 5.3.4 of the CeCILL v2.1, it is distributed in nsp
 * under the GNU GPL, version 2 or any later version.
 */

/* cuproi.f -- translated by f2c (version 19961017). */

#include "calpack.h"

/*    Utility fct: cumulated product, complex argument 
 *    Copyright INRIA 
 */

int nsp_calpack_cuproi (const int *n, double *wr, double *wi)
{
  int k;
  double tr = 1., ti = 0.,  wwr;
  for (k = 0 ; k < *n ; k++) 
    {
      /*    w(k)=t*w(k)  */
      wwr = wr[k];
      wr[k] = tr * wwr - ti * wi[k];
      wi[k] = tr * wi[k] + ti * wwr;
      tr = wr[k];
      ti = wi[k];
    }
  return 0;
}

