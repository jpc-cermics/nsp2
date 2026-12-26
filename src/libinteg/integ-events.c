/* Nsp
 * Copyright (C) 2026 Jean-Philippe Chancelier Enpc/Cermics
 *
 * This library is free software; you can redistribute it and/or
 * modify it under the terms of the GNU General Public
 * License as published by the Free Software Foundation; either
 * version 2 of the License, or (at your option) any later version.
 *
 * This library is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
 * General Public License for more details.
 *
 * ode(..., type="roots"|"lsodar") : ode with event detection (lsodar).
 * ode(..., type="daskr") : dae f(t,x,xp)=0 with event detection (ddaskr).
 */

#include <math.h>
#include <float.h>

#include <nsp/nsp.h>
#include <nsp/matrix.h>
#include <nsp/cells.h>
#include <nsp/smatrix.h>
#include <nsp/plist.h>
#include <nsp/hash.h>
#include <nsp/interf.h>
#include <nsp/linking.h>

#include "nsp/ode_solvers.h"
#include "nsp/eval.h"
#include "integ.h"
#include "integ-events.h"

extern struct { int mesflag, lunit; } integ_eh0001;

/* data transmited to the callbacks. A previous value is saved and restored
 * in order to allow a callback to call ode again.
 */

typedef struct _events_data events_data;

struct _events_data
{
  NspObject *f, *jac, *g;              /* nsp functions or NULL */
  ode_f c_f; ode_jac c_jac; lsodar_g c_g; /* lsodar C functions */
  Dres c_res; Jacd c_jacd; Rt c_rt;       /* daskr C functions */
  NspMatrix *t, *y, *yp, *cj;          /* arguments of the nsp functions */
  NspObject *args;                     /* named copy of args= */
  NspObject **extra;                   /* extra arguments (from args=) */
  int nextra;
  NspObject **targs;                   /* work array for function calls */
  int neq, ng, ml, mu;
  int failed;
  int errcatch, pausecatch;
};

static events_data *ev = NULL;

/* evaluate the nsp function func with arguments (t,y[,yp[,cj]],extra...)
 * the result must be a real matrix of size mn which is copied in out.
 */

static int events_eval(NspObject *func, const char *name, double t,
                       const double *y, const double *yp, const double *cj,
                       double *out, int m, int n, int lda)
{
  events_data *d = ev;
  NspObject *ret = NULL;
  NspMatrix *M;
  int nret = 1, nargs = 0, i, j;

  d->t->R[0] = t;
  d->targs[nargs++] = NSP_OBJECT(d->t);
  memcpy(d->y->R, y, d->neq*sizeof(double));
  d->targs[nargs++] = NSP_OBJECT(d->y);
  if ( yp != NULL )
    {
      memcpy(d->yp->R, yp, d->neq*sizeof(double));
      d->targs[nargs++] = NSP_OBJECT(d->yp);
    }
  if ( cj != NULL )
    {
      d->cj->R[0] = *cj;
      d->targs[nargs++] = NSP_OBJECT(d->cj);
    }
  for ( i = 0 ; i < d->nextra ; i++) d->targs[nargs++] = d->extra[i];

  if ( nsp_gtk_eval_function_catch((NspPList *) func, d->targs, nargs, &ret, &nret,
                                   d->errcatch, d->pausecatch) == FAIL )
    goto fail;

  M = (NspMatrix *) ret;
  if ( nret != 1 || ! IsMat(ret) || M->rc_type != 'r' )
    {
      Scierror("Error: ode: %s should return a real matrix (at t=%g)\n", name, t);
      goto fail;
    }
  if ( (n == 1) ? M->mn != m : (M->m != m || M->n != n) )
    {
      Scierror("Error: ode: %s returned a %d x %d matrix, expected %d x %d\n",
               name, M->m, M->n, m, n);
      goto fail;
    }
  for ( j = 0 ; j < n ; j++)
    for ( i = 0 ; i < m ; i++)
      out[i + j*lda] = M->R[i + j*m];
  nsp_object_destroy(&ret);
  return OK;

 fail:
  if ( ret != NULL ) nsp_object_destroy(&ret);
  d->failed = TRUE;
  ierode_1.iero = 1;
  return FAIL;
}

/* callbacks for lsodar */

static int events_f(const int *neq, const double *t, const double *y, double *yd, void *param)
{
  return events_eval(ev->f, "f", *t, y, NULL, NULL, yd, ev->neq, 1, ev->neq);
}

static int events_jac(const int *neq, const double *t, const double *y,
                      const int *ml, const int *mu, double *jac,
                      const int *nrowj, void *param)
{
  int m = ( ev->ml >= 0 ) ? ev->ml + ev->mu + 1 : ev->neq;
  return events_eval(ev->jac, "jac", *t, y, NULL, NULL, jac, m, ev->neq, *nrowj);
}

static int events_g(const int *neq, const double *t, const double *y,
                    const int *ng, double *gout, double *param)
{
  return events_eval(ev->g, "g", *t, y, NULL, NULL, gout, *ng, 1, *ng);
}

/* callbacks for ddaskr */

static int events_res(double *t, double *y, double *yp, double *cj, double *delta,
                      int *ires, double *rpar, int *ipar)
{
  /* ires = -2 asks ddaskr to stop */
  if ( ev->failed
       || events_eval(ev->f, "f", *t, y, yp, NULL, delta, ev->neq, 1, ev->neq) == FAIL )
    *ires = -2;
  return 0;
}

static int events_jacd(double *t, double *y, double *yp, double *pd, double *cj,
                       double *rpar, int *ipar)
{
  if ( ev->failed ) return 0;
  if ( ev->ml >= 0 )
    {
      /* band storage: ml extra rows are needed on top for the factorization */
      int m = ev->ml + ev->mu + 1;
      events_eval(ev->jac, "jac", *t, y, yp, cj, pd + ev->ml, m, ev->neq, m + ev->ml);
    }
  else
    events_eval(ev->jac, "jac", *t, y, yp, cj, pd, ev->neq, ev->neq, ev->neq);
  return 0;
}

static int events_rt(int *neq, double *t, double *y, double *yp, int *nrt,
                     double *rval, double *rpar, int *ipar)
{
  if ( ev->failed
       || events_eval(ev->g, "g", *t, y, NULL, NULL, rval, *nrt, 1, *nrt) == FAIL )
    {
      int i;
      for ( i = 0 ; i < *nrt ; i++) rval[i] = 1.0;
    }
  return 0;
}

/* f is a nsp function or the name of a dynamically linked function */

static int events_function(NspObject *f, const char *name, NspObject **nsp_func, void **c_func)
{
  *nsp_func = NULL; *c_func = NULL;
  if ( f == NULL ) return OK;
  if ( IsNspPList(f) )
    {
      if ((*nsp_func = nsp_object_copy(f)) == NULL ) return FAIL;
      return nsp_object_set_name(*nsp_func, name);
    }
  else if ( IsString(f) )
    {
      function *func;
      const char *str = ((NspSMatrix *) f)->S[0];
      if ( nsp_link_search(str, -1, &func) == -1 )
        {
          Scierror("Error: function %s is not dynamically linked in nsp\n", str);
          return FAIL;
        }
      *c_func = (void *) func;
      return OK;
    }
  Scierror("Error: ode: %s should be a nsp function or a string\n", name);
  return FAIL;
}

static void events_clean(events_data *d)
{
  if ( d->f != NULL ) nsp_object_destroy(&d->f);
  if ( d->jac != NULL ) nsp_object_destroy(&d->jac);
  if ( d->g != NULL ) nsp_object_destroy(&d->g);
  if ( d->args != NULL ) nsp_object_destroy(&d->args);
  nsp_matrix_destroy(d->t);
  nsp_matrix_destroy(d->y);
  nsp_matrix_destroy(d->yp);
  nsp_matrix_destroy(d->cj);
  free(d->targs);
}

static int events_prepare(events_data *d, NspObject *f, NspObject *jac, NspObject *g,
                          NspObject *args, int neq, int dae)
{
  void *cf, *cjac, *cg;
  if ( events_function(f, "ode_f", &d->f, &cf) == FAIL ) return FAIL;
  if ( events_function(jac, "ode_jac", &d->jac, &cjac) == FAIL ) return FAIL;
  if ( events_function(g, "ode_g", &d->g, &cg) == FAIL ) return FAIL;

  if ( dae )
    {
      d->c_res = d->f ? events_res : (Dres) cf;
      d->c_jacd = d->jac ? events_jacd : (Jacd) cjac;
      d->c_rt = d->g ? events_rt : (Rt) cg;
    }
  else
    {
      d->c_f = d->f ? events_f : (ode_f) cf;
      d->c_jac = d->jac ? events_jac : (ode_jac) cjac;
      d->c_g = d->g ? events_g : (lsodar_g) cg;
    }

  if ( args != NULL )
    {
      /* a named copy: unnamed objects are destroyed by function evaluation */
      if ((d->args = nsp_object_copy(args)) == NULL ) return FAIL;
      if ( nsp_object_set_name(d->args,"arg") == FAIL ) return FAIL;
      if ( IsCells(d->args) )
        {
          d->extra = ((NspCells *) d->args)->objs;
          d->nextra = ((NspCells *) d->args)->mn;
        }
      else
        {
          d->extra = &d->args;
          d->nextra = 1;
        }
    }
  if ((d->targs = malloc((d->nextra + 4)*sizeof(NspObject *))) == NULL ) return FAIL;
  if ((d->t = nsp_matrix_create("t",'r',1,1)) == NULLMAT) return FAIL;
  if ((d->y = nsp_matrix_create("y",'r',neq,1)) == NULLMAT) return FAIL;
  if ((d->yp = nsp_matrix_create("yp",'r',neq,1)) == NULLMAT) return FAIL;
  if ((d->cj = nsp_matrix_create("cj",'r',1,1)) == NULLMAT) return FAIL;
  return OK;
}

/**
 * int_ode_events:
 * @dae: TRUE for ddaskr, FALSE for lsodar.
 *
 * Integration stops at the first root of g. The state at the root is then
 * the last column of x and rd = [troot, indices of the g components].
 *
 * Returns: [x,rd,ier] for task=1 and [x,tt,rd,ier] for task=2|3; rd is
 * omitted for daskr without g.
 **/

int int_ode_events(Stack stack, int dae, NspObject *f, NspObject *jac, NspObject *g,
                   NspObject *args, NspMatrix *y0, double t0, NspMatrix *time,
                   double rtol, NspMatrix *Matol, int task, Boolean warn, int lhs,
                   NspHash *odeoptions, int ng)
{
  int op_mxstep = 0, op_mxordn = 0, op_mxords = 0, op_ixpr = 0, op_ml = -1, op_mu = -1;
  double op_tcrit = 2*DBL_MAX, op_h0 = 0.0, op_hmax = 0.0, op_hmin = 0.0;
  nsp_option opts_lsodar[] ={
    { "h0",s_double, NULLOBJ,-1},
    { "hmax",s_double, NULLOBJ,-1},
    { "hmin",s_double, NULLOBJ,-1},
    { "ixpr",s_int, NULLOBJ,-1},
    { "ml",s_int, NULLOBJ,-1},
    { "mu",s_int, NULLOBJ,-1},
    { "mxordn",s_int, NULLOBJ,-1},
    { "mxords",s_int, NULLOBJ,-1},
    { "mxstep",s_int, NULLOBJ,-1},
    { "tcrit",s_double, NULLOBJ,-1},
    { NULL,t_end,NULLOBJ,-1}
  };
  nsp_option opts_daskr[] ={
    { "h0",s_double, NULLOBJ,-1},
    { "hmax",s_double, NULLOBJ,-1},
    { "ml",s_int, NULLOBJ,-1},
    { "mu",s_int, NULLOBJ,-1},
    { "mxord",s_int, NULLOBJ,-1},
    { "mxstep",s_int, NULLOBJ,-1},
    { "tcrit",s_double, NULLOBJ,-1},
    { NULL,t_end,NULLOBJ,-1}
  };
  events_data data = {0}, *previous = ev;
  NspMatrix *res = NULLMAT, *tt = NULLMAT, *rd = NULLMAT;
  int neq, nrows, lrw, liw, lrn, lrs, i, k, n = 0, size, found = FALSE, ier = 0;
  int istate = 1, iopt = 1, itol = 1, jt, has_rd = !dae || g != NULL;
  int info[20] = {0}, idid = 0, restarts = 0, max_restarts;
  int *iwork = NULL, *jroot = NULL;
  double *rwork = NULL, *y = NULL, *yp = NULL, *atol = NULL, *vrtol = NULL;
  double t = t0, tfinal = time->R[time->mn-1], rpar = 0.0;
  int ipar = 0;
  UJac ujac;
  UPsol psol;

  if ( task < 1 || task > 3 )
    {
      Scierror("%s: task optional parameter should be 1, 2 or 3 (got %d)\n",NspFname(stack), task);
      return RET_BUG;
    }
  if ( lhs > 2 + has_rd + (task != 1) )
    {
      Scierror("%s: Error: too much output arguments\n",NspFname(stack));
      return RET_BUG;
    }
  if ( dae && y0->n != 2 )
    {
      Scierror("%s: argument #1 should be a n x 2 matrix [x0,xp0] for type=\"daskr\"\n",NspFname(stack));
      return RET_BUG;
    }
  neq = dae ? y0->m : y0->mn;
  nrows = dae ? 2*neq : neq;
  if ( neq < 1 )
    {
      Scierror("%s: argument #1 should not be empty\n",NspFname(stack));
      return RET_BUG;
    }
  if ( !dae && g == NULL )
    {
      Scierror("%s: optional arguments g and ng are required for type=\"roots\"\n",NspFname(stack));
      return RET_BUG;
    }
  if ( g != NULL && ng < 1 )
    {
      Scierror("%s: optional argument ng (number of components of g) should be given\n",NspFname(stack));
      return RET_BUG;
    }
  if ( g == NULL ) ng = 0;
  if ( Matol != NULL && Matol->mn != 1 && Matol->mn != neq )
    {
      Scierror("%s: size of atol should be equal to state size %d\n",NspFname(stack), neq);
      return RET_BUG;
    }
  if ( odeoptions != NULL )
    {
      if ( dae )
        {
          if ( get_optional_args_from_hash(stack,odeoptions,opts_daskr,&op_h0,&op_hmax,
                                           &op_ml,&op_mu,&op_mxordn,&op_mxstep,&op_tcrit) == FAIL)
            return RET_BUG;
        }
      else if ( get_optional_args_from_hash(stack,odeoptions,opts_lsodar,&op_h0,&op_hmax,&op_hmin,
                                            &op_ixpr,&op_ml,&op_mu,&op_mxordn,&op_mxords,
                                            &op_mxstep,&op_tcrit) == FAIL)
        return RET_BUG;
    }
  if ( (op_ml >= 0) != (op_mu >= 0) || op_ml >= neq || op_mu >= neq )
    {
      Scierror("%s: lower and upper bandwith ml and mu badly specified\n",NspFname(stack));
      return RET_BUG;
    }

  data.neq = neq; data.ng = ng; data.ml = op_ml; data.mu = op_mu;
  data.errcatch = stack.val->errcatch;
  data.pausecatch = stack.val->pause;
  if ( events_prepare(&data, f, jac, g, args, neq, dae) == FAIL ) goto err;

  if ( rtol <= 0.0 ) rtol = 1.e-7;
  if ( (atol = malloc(neq*sizeof(double))) == NULL ) goto err;
  if ( (vrtol = malloc(neq*sizeof(double))) == NULL ) goto err;
  for ( i = 0 ; i < neq ; i++)
    {
      atol[i] = ( Matol == NULL ) ? 1.e-9 : Matol->R[Matol->mn == 1 ? 0 : i];
      vrtol[i] = rtol;
    }

  /* work arrays */
  if ( dae )
    {
      lrw = 60 + 9*neq + 3*ng;
      if ( op_mxordn > 5 ) op_mxordn = 5;
      if ( op_ml >= 0 )
        lrw += (2*op_ml+op_mu+1)*neq + 2*(neq/(op_ml+op_mu+1)+1);
      else
        lrw += neq*neq;
      /* the dense jacobian case of this ddaskr (modified for scicos) stores
       * h, sqrt(uround) and ewt after the matrix before calling jac.
       */
      if ( jac != NULL ) lrw += neq + 2;
      liw = 40 + neq + ng;
    }
  else
    {
      lrn = 20 + 16*neq + 3*ng;
      lrs = 22 + 9*neq + 3*ng + (op_ml >= 0 ? (2*op_ml+op_mu+1)*neq : neq*neq);
      lrw = Max(lrn, lrs);
      liw = 20 + neq;
    }
  if ( (rwork = calloc(lrw, sizeof(double))) == NULL ) goto err;
  if ( (iwork = calloc(liw, sizeof(int))) == NULL ) goto err;
  if ( (jroot = calloc(ng+1, sizeof(int))) == NULL ) goto err;
  if ( (y = malloc(neq*sizeof(double))) == NULL ) goto err;
  if ( (yp = malloc(neq*sizeof(double))) == NULL ) goto err;
  memcpy(y, y0->R, neq*sizeof(double));
  if ( dae ) memcpy(yp, y0->R+neq, neq*sizeof(double));

  size = ( task == 1 ) ? time->mn + 1 : 1000;
  if ((res = nsp_matrix_create(NVOID,'r',nrows,size)) == NULLMAT) goto err;
  if ( task != 1 )
    {
      if ((tt = nsp_matrix_create(NVOID,'r',1,size)) == NULLMAT) goto err;
      memcpy(res->R, y0->R, nrows*sizeof(double));
      tt->R[0] = t0;
      n = 1;
    }

  if ( dae )
    {
      info[1] = 1;               /* rtol and atol are vectors */
      info[2] = (task != 1);     /* return after each step */
      info[4] = (jac != NULL);
      if ( op_ml >= 0 ) { info[5] = 1; iwork[0] = op_ml; iwork[1] = op_mu; }
      if ( op_hmax > 0 ) { info[6] = 1; rwork[1] = op_hmax; }
      if ( op_h0 != 0 ) { info[7] = 1; rwork[2] = op_h0; }
      if ( op_mxordn > 0 ) { info[8] = 1; iwork[2] = op_mxordn; }
      if ( finite(op_tcrit) ) { info[3] = 1; rwork[0] = op_tcrit; }
      ujac.d = data.c_jacd;
      psol.d = &rpar;
      jt = 0;
    }
  else
    {
      /* with intermediate outputs tfinal is a critical time: lsodar
       * should not search roots after it.
       */
      if ( task != 1 && !(finite(op_tcrit) && (op_tcrit - tfinal)*(tfinal - t0) < 0) )
        op_tcrit = tfinal;
      rwork[0] = op_tcrit;
      rwork[4] = op_h0; rwork[5] = op_hmax; rwork[6] = op_hmin;
      iwork[0] = op_ml; iwork[1] = op_mu;
      iwork[4] = op_ixpr;
      iwork[5] = op_mxstep;
      iwork[7] = op_mxordn; iwork[8] = op_mxords;
      jt = (op_ml >= 0) ? (jac != NULL ? 4 : 5) : (jac != NULL ? 1 : 2);
    }
  /* ddaskr stops every 500 steps */
  max_restarts = ( op_mxstep > 0 ? op_mxstep : 100000 )/500;

  ev = &data;
  ierode_1.iero = 0;
  integ_eh0001.mesflag = warn;

  i = 0;
  while ( 1 )
    {
      double tout;
      if ( task == 1 )
        {
          if ( i >= time->mn ) break;
          tout = time->R[i];
        }
      else
        {
          tout = tfinal;
          if ( (tfinal - t)*(tfinal - t0) <= 0 ) break;
        }

      if ( task == 1 && tout == t )
        ;  /* nothing to compute */
      else if ( dae )
        {
          C2F(ddaskr)(data.c_res, &neq, &t, y, yp, &tout, info, vrtol, atol, &idid,
                      rwork, &lrw, iwork, &liw, &rpar, &ipar, ujac, psol,
                      data.c_rt, &ng, jroot);
          if ( data.failed ) goto err;
          if ( idid == -1 && ++restarts < max_restarts )
            {
              info[0] = 1;       /* continue */
              continue;
            }
          if ( idid < 0 ) { ier = -idid; break; }
          restarts = 0;
          found = (idid == 5);
        }
      else
        {
          int itask = finite(op_tcrit) ? (task == 1 ? 4 : 5) : (task == 1 ? 1 : 2);
          nsp_ode_lsodar(data.c_f, &neq, y, &t, &tout, &itol, &rtol, atol,
                         &itask, &istate, &iopt, rwork, &lrw, iwork, &liw,
                         data.c_jac, &jt, data.c_g, &ng, jroot, &rpar);
          if ( data.failed || ierode_1.iero != 0 ) goto err;
          if ( istate < 0 ) { ier = -istate; break; }
          found = (istate == 3);
        }

      if ( n >= size )
        {
          size *= 2;
          if ( nsp_matrix_resize(res, nrows, size) == FAIL ) goto err;
          if ( task != 1 && nsp_matrix_resize(tt, 1, size) == FAIL ) goto err;
        }
      memcpy(res->R + nrows*n, y, neq*sizeof(double));
      if ( dae ) memcpy(res->R + nrows*n + neq, yp, neq*sizeof(double));
      if ( task != 1 ) tt->R[n] = t;
      n++;

      if ( found ) break;
      /* with task=1, idid=1 or 6 means that tout is not yet reached */
      if ( task == 1 && ( !dae || t == tout || idid == 2 || idid == 3 )) i++;
      else if ( task == 1 ) n--;
    }

  if ( ier != 0 && lhs < 2 + has_rd + (task != 1) )
    {
      Scierror("Error: %s: integration fails (ier = %d)\n",NspFname(stack), ier);
      goto err;
    }

  if ( nsp_matrix_resize(res, nrows, n) == FAIL ) goto err;
  if ( task != 1 && nsp_matrix_resize(tt, 1, n) == FAIL ) goto err;

  if ( has_rd )
    {
      int nr = 0;
      if ( found )
        for ( k = 0 ; k < ng ; k++) if ( jroot[k] != 0 ) nr++;
      if ((rd = nsp_matrix_create(NVOID,'r', found ? 1 : 0, found ? nr+1 : 0)) == NULLMAT) goto err;
      if ( found )
        {
          rd->R[0] = t;
          for ( k = 0, nr = 1 ; k < ng ; k++) if ( jroot[k] != 0 ) rd->R[nr++] = k+1;
        }
    }

  ev = previous;
  events_clean(&data);
  free(atol); free(vrtol); free(rwork); free(iwork); free(jroot); free(y); free(yp);

  MoveObj(stack, 1, (NspObject *) res);
  k = 2;
  if ( task != 1 )
    {
      MoveObj(stack, 2, (NspObject *) tt);
      k = 3;
    }
  if ( has_rd )
    {
      if ( lhs >= k )
        {
          MoveObj(stack, k, (NspObject *) rd);
          k++;
        }
      else
        nsp_matrix_destroy(rd);
    }
  if ( lhs >= k )
    {
      if ( nsp_move_double(stack, k, (double) ier) == FAIL ) return RET_BUG;
    }
  return Max(1,lhs);

 err:
  ev = previous;
  events_clean(&data);
  free(atol); free(vrtol); free(rwork); free(iwork); free(jroot); free(y); free(yp);
  nsp_matrix_destroy(res);
  nsp_matrix_destroy(tt);
  nsp_matrix_destroy(rd);
  return RET_BUG;
}
