/*
 * Copyright (C) 1999 - INRIA - Serge Steer
 *
 * Derived from Scilab 5.5.2 (https://www.scilab.org), file
 * modules/core/src/fortran/find.f
 * This file is licensed under the CeCILL v2.1 (http://www.cecill.info).
 * Pursuant to article 5.3.4 of the CeCILL v2.1, it is distributed in nsp
 * under the GNU GPL, version 2 or any later version.
 */

/* find.f -- translated by f2c (version 19961017). */

#include "ctrlpack.h"

/*  Copyright INRIA 
 *     this function checks if 
 *      the real root alpha/beta lies in the unit disc (if lsize=1) 
 *      the complex conjugate roots with sum s and product p lie 
 *      in the unit disc (if lsize=2) 
 *     if so, find=1, otherwise find=-1 
 *     in this function the parameter s is not referenced 
 * 
 *    int function find(lsize,alpha,beta,s,p) 
 *    int lsize 
 *    double precision alpha,beta,s,p 
 */

int
nsp_ctrlpack_find (int *lsize, double *alpha, double *beta, double *s, double *p)
{
  int ret_val = -1;
  if (*lsize == 2)
    {
      goto L2;
    }
  
  if (Abs (*alpha) < Abs (*beta))
    {
      ret_val = 1;
    }
  return ret_val;
 L2:
  if (Abs (*p) < 1.)
    {
      ret_val = 1;
    }
  return ret_val;
}

