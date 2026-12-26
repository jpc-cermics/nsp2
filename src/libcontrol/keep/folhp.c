/*
 * Copyright (C) INRIA
 *
 * Derived from Scilab 5.5.2 (https://www.scilab.org), file
 * modules/core/src/fortran/folhp.f
 * This file is licensed under the CeCILL v2.1 (http://www.cecill.info).
 * Pursuant to article 5.3.4 of the CeCILL v2.1, it is distributed in nsp
 * under the GNU GPL, version 2 or any later version.
 */

/* folhp.f -- translated by f2c (version 19961017).
 *
 *
 */

/*  Copyright INRIA 
 *
 *     this routine checks if 
 *   the real root alpha/beta lies in the open left half plane 
 *      (if ls=1) 
 *    the complex conjugate roots with sum s and product p lie 
 *    in the open left half plane (if ls=2) 
 *    if so, folhp=1, otherwise, folhp=-1 
 *     in this function the parameter p is not referenced 
 * 
 *    int function folhp(ls,alpha,beta,s,p) 
 *    int ls 
 *    double precision alpha,beta,s,p 
 */

#include "ctrlpack.h"

int
nsp_ctrlpack_folhp (int *ls, double *alpha, double *beta, double *s,
		    double *p)
{
  /* System generated locals */
  int ret_val;

  ret_val = -1;
  if (*ls == 2)
    {
      goto L2;
    }
  if (*alpha * *beta < 0.)
    {
      ret_val = 1;
    }
  return ret_val;
 L2:
  if (*s < 0.)
    {
      ret_val = 1;
    }
  return ret_val;
}
