/* -*- Mode: C -*- */

/* This file is generated, please do not edit */
/* Nsp
 * Copyright (C) 1998-2019 Jean-Philippe Chancelier Enpc/Cermics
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
 * You should have received a copy of the GNU General Public
 * License along with this library; if not, write to the
 * Free Software Foundation, Inc., 59 Temple Place - Suite 330,
 * Boston, MA 02111-1307, USA.
 */





#line 4 "codegen-4.0/graphene.override"
#include <graphene.h>
#include <graphene-gobject.h>
#include <nsp/nsp.h>
#include <nsp/none.h>
#include <nsp/gtk/gboxed.h>
#include <nsp/gtk/gobject.h>
#include <nsp/gtk/gobject-util.h>
#line 36 "graphene.c"
/* ---------- types from other modules ---------- */
#include <nsp/gtk/gobject.h>
/* ---------- forward type declarations ---------- */
#include <nsp/gtk/graphene_box_t.h>
#include <nsp/gtk/graphene_euler_t.h>
#include <nsp/gtk/graphene_frustum_t.h>
#include <nsp/gtk/graphene_matrix_t.h>
#include <nsp/gtk/graphene_plane_t.h>
#include <nsp/gtk/graphene_point_t.h>
#include <nsp/gtk/graphene_point3d_t.h>
#include <nsp/gtk/graphene_quad_t.h>
#include <nsp/gtk/graphene_quaternion_t.h>
#include <nsp/gtk/graphene_ray_t.h>
#include <nsp/gtk/graphene_rect_t.h>
#include <nsp/gtk/graphene_size_t.h>
#include <nsp/gtk/graphene_sphere_t.h>
#include <nsp/gtk/graphene_triangle_t.h>
#include <nsp/gtk/graphene_vec2_t.h>
#include <nsp/gtk/graphene_vec3_t.h>
#include <nsp/gtk/graphene_vec4_t.h>


/* -----------Nspgraphene_box_t ----------- */


#define  Nspgraphene_box_t_Private 
#include <nsp/objects.h>
#include <nsp/gtk/graphene_box_t.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * Nspgraphene_box_t inherits from GBoxed 
 */

int nsp_type_graphene_box_t_id=0;
NspTypegraphene_box_t *nsp_type_graphene_box_t=NULL;

/*
 * Type object for Nspgraphene_box_t 
 * all the instance of NspTypegraphene_box_t share the same id. 
 * nsp_type_graphene_box_t: is an instance of NspTypegraphene_box_t 
 *    used for objects of Nspgraphene_box_t type (i.e built with new_graphene_box_t) 
 * other instances are used for derived classes 
 */
NspTypegraphene_box_t *new_type_graphene_box_t(type_mode mode)
{
  NspTypegraphene_box_t *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_graphene_box_t != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_graphene_box_t;
    }
  if (( type =  malloc(sizeof(NspTypeGBoxed))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gboxed(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = graphene_box_t_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = graphene_box_t_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_graphene_box_t;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for graphene_box_t */ 

  top->s_type =  (s_type_func *) nsp_graphene_box_t_type_as_string;
  top->sh_type = (sh_type_func *) nsp_graphene_box_t_type_short_string;
  /* top->create = (create_func*) int_graphene_box_t_create;*/

  /* specific methods for graphene_box_t */

  type->init = (init_func *) init_graphene_box_t;

  /* 
   * Nspgraphene_box_t interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_graphene_box_t_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypegraphene_box_t called nsp_type_graphene_box_t
       */
      type->id =  nsp_type_graphene_box_t_id = nsp_new_type_id();
      nsp_type_graphene_box_t = type;
      if ( nsp_register_type(nsp_type_graphene_box_t) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_graphene_box_t, GRAPHENE_TYPE_BOX);
      return ( mode == T_BASE ) ? type : new_type_graphene_box_t(mode);
    }
  else 
    {
      type->id = nsp_type_graphene_box_t_id;
      return type;
    }
}

/*
 * initialize Nspgraphene_box_t instances 
 * locally and by calling initializer on parent class 
 */

static int init_graphene_box_t(Nspgraphene_box_t *Obj,NspTypegraphene_box_t *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of Nspgraphene_box_t 
 */

Nspgraphene_box_t *new_graphene_box_t() 
{
  Nspgraphene_box_t *loc;
  /* type must exists */
  nsp_type_graphene_box_t = new_type_graphene_box_t(T_BASE);
  if ( (loc = malloc(sizeof(Nspgraphene_box_t)))== NULLGRAPHENE_BOX_T) return loc;
  /* initialize object */
  if ( init_graphene_box_t(loc,nsp_type_graphene_box_t) == FAIL) return NULLGRAPHENE_BOX_T;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for Nspgraphene_box_t 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char graphene_box_t_type_name[]="graphene_box_t";
static char graphene_box_t_short_type_name[]="graphene_box_t";

static char *nsp_graphene_box_t_type_as_string(void)
{
  return(graphene_box_t_type_name);
}

static char *nsp_graphene_box_t_type_short_string(NspObject *v)
{
  return(graphene_box_t_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for Nspgraphene_box_t objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

Nspgraphene_box_t   *nsp_graphene_box_t_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_graphene_box_t_id)  == TRUE  ) return ((Nspgraphene_box_t *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_graphene_box_t));
  return NULL;
}

int Isgraphene_box_tObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_graphene_box_t_id);
}

int Isgraphene_box_t(NspObject *O)
{
  return nsp_object_type(O,nsp_type_graphene_box_t_id);
}

Nspgraphene_box_t  *Getgraphene_box_tCopy(Stack stack, int i)
{
  if (  Getgraphene_box_t(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

Nspgraphene_box_t  *Getgraphene_box_t(Stack stack, int i)
{
  Nspgraphene_box_t *M;
  if (( M = nsp_graphene_box_t_object(NthObj(i))) == NULLGRAPHENE_BOX_T)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for boxed 
 */

Nspgraphene_box_t *graphene_box_t_copy(Nspgraphene_box_t *self)
{
  return gboxed_create(NVOID,((NspGBoxed *) self)->gtype,((NspGBoxed *) self)->boxed, TRUE, TRUE,
                              (NspTypeBase *) nsp_type_graphene_box_t);
}

/*-------------------------------------------------------------------
 * wrappers for the graphene_box_t
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int
_wrap_graphene_box_alloc (Stack stack, int rhs, int opt, int lhs)
{
  GObject *ret; NspObject *nsp_ret;
  CheckRhs(0,0);
  if ((ret = (GObject *)graphene_box_alloc())== NULL) return RET_BUG;

  nsp_type_graphene_box_t = new_type_graphene_box_t(T_BASE);
  nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_BOX, ret,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_box_t);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_graphene_box_contains_box(Nspgraphene_box_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  graphene_box_t *b = NULL;
  NspObject *nsp_b = NULL;
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_b) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_b, GRAPHENE_TYPE_BOX))
      b = nspg_boxed_get(nsp_b, graphene_box_t);
  else {
      Scierror( "Error: b should be a graphene_box_t\n");
      return RET_BUG;
  }
  ret =graphene_box_contains_box(NSP_GBOXED_GET(self, graphene_box_t),b);
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_graphene_box_contains_point(Nspgraphene_box_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  graphene_point3d_t *point = NULL;
  NspObject *nsp_point = NULL;
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_point) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_point, GRAPHENE_TYPE_POINT3D))
      point = nspg_boxed_get(nsp_point, graphene_point3d_t);
  else {
      Scierror( "Error: point should be a graphene_point3d_t\n");
      return RET_BUG;
  }
  ret =graphene_box_contains_point(NSP_GBOXED_GET(self, graphene_box_t),point);
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_graphene_box_equal(Nspgraphene_box_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  graphene_box_t *b = NULL;
  NspObject *nsp_b = NULL;
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_b) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_b, GRAPHENE_TYPE_BOX))
      b = nspg_boxed_get(nsp_b, graphene_box_t);
  else {
      Scierror( "Error: b should be a graphene_box_t\n");
      return RET_BUG;
  }
  ret =graphene_box_equal(NSP_GBOXED_GET(self, graphene_box_t),b);
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

#line 6 "codegen-4.0/graphene.override"
#line 7 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_box_expand(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check, t_end};
  NspObject *nsp_o = NULL;
  NspGBoxed *p_point;
  graphene_box_t p_res;
  CheckLhs(0,1);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_graphene_point3d_t, &p_point) == FAIL) return RET_BUG;
  graphene_box_expand(NSP_GBOXED_GET(self, graphene_box_t), NSP_GBOXED_GET(p_point, graphene_point3d_t), &p_res);
  nsp_type_graphene_box_t = new_type_graphene_box_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_BOX,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_box_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 337 "graphene.c"


#line 26 "codegen-4.0/graphene.override"
#line 27 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_box_expand_scalar(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {s_double, t_end};
  NspObject *nsp_o = NULL;
  double p_scalar;
  graphene_box_t p_res;
  CheckLhs(0,1);
  if ( GetArgs(stack,rhs,opt,T,&p_scalar) == FAIL) return RET_BUG;
  graphene_box_expand_scalar(NSP_GBOXED_GET(self, graphene_box_t), p_scalar, &p_res);
  nsp_type_graphene_box_t = new_type_graphene_box_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_BOX,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_box_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 359 "graphene.c"


#line 46 "codegen-4.0/graphene.override"
#line 47 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_box_expand_vec3(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check, t_end};
  NspObject *nsp_o = NULL;
  NspGBoxed *p_vec;
  graphene_box_t p_res;
  CheckLhs(0,1);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_graphene_vec3_t, &p_vec) == FAIL) return RET_BUG;
  graphene_box_expand_vec3(NSP_GBOXED_GET(self, graphene_box_t), NSP_GBOXED_GET(p_vec, graphene_vec3_t), &p_res);
  nsp_type_graphene_box_t = new_type_graphene_box_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_BOX,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_box_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 381 "graphene.c"


#line 66 "codegen-4.0/graphene.override"
#line 67 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_box_get_bounding_sphere(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  NspObject *nsp_o = NULL;
  graphene_sphere_t p_sphere;
  CheckLhs(0,1);
  CheckRhs(0,0);
  graphene_box_get_bounding_sphere(NSP_GBOXED_GET(self, graphene_box_t), &p_sphere);
  nsp_type_graphene_sphere_t = new_type_graphene_sphere_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_SPHERE,&p_sphere,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_sphere_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 401 "graphene.c"


#line 84 "codegen-4.0/graphene.override"
#line 85 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_box_get_center(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  NspObject *nsp_o = NULL;
  graphene_point3d_t p_center;
  CheckLhs(0,1);
  CheckRhs(0,0);
  graphene_box_get_center(NSP_GBOXED_GET(self, graphene_box_t), &p_center);
  nsp_type_graphene_point3d_t = new_type_graphene_point3d_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_POINT3D,&p_center,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_point3d_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 421 "graphene.c"


static int _wrap_graphene_box_get_depth(Nspgraphene_box_t *self,Stack stack,int rhs,int opt,int lhs)
{
  double ret;
  CheckRhs(0,0);
  ret =graphene_box_get_depth(NSP_GBOXED_GET(self, graphene_box_t));
  if ( nsp_move_double(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_graphene_box_get_height(Nspgraphene_box_t *self,Stack stack,int rhs,int opt,int lhs)
{
  double ret;
  CheckRhs(0,0);
  ret =graphene_box_get_height(NSP_GBOXED_GET(self, graphene_box_t));
  if ( nsp_move_double(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

#line 102 "codegen-4.0/graphene.override"
#line 103 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_box_get_max(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  NspObject *nsp_o = NULL;
  graphene_point3d_t p_max;
  CheckLhs(0,1);
  CheckRhs(0,0);
  graphene_box_get_max(NSP_GBOXED_GET(self, graphene_box_t), &p_max);
  nsp_type_graphene_point3d_t = new_type_graphene_point3d_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_POINT3D,&p_max,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_point3d_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 459 "graphene.c"


#line 120 "codegen-4.0/graphene.override"
#line 121 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_box_get_min(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  NspObject *nsp_o = NULL;
  graphene_point3d_t p_min;
  CheckLhs(0,1);
  CheckRhs(0,0);
  graphene_box_get_min(NSP_GBOXED_GET(self, graphene_box_t), &p_min);
  nsp_type_graphene_point3d_t = new_type_graphene_point3d_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_POINT3D,&p_min,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_point3d_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 479 "graphene.c"


#line 138 "codegen-4.0/graphene.override"
#line 139 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_box_get_size(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  NspObject *nsp_o = NULL;
  graphene_vec3_t p_size;
  CheckLhs(0,1);
  CheckRhs(0,0);
  graphene_box_get_size(NSP_GBOXED_GET(self, graphene_box_t), &p_size);
  nsp_type_graphene_vec3_t = new_type_graphene_vec3_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC3,&p_size,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_vec3_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 499 "graphene.c"


static int _wrap_graphene_box_get_width(Nspgraphene_box_t *self,Stack stack,int rhs,int opt,int lhs)
{
  double ret;
  CheckRhs(0,0);
  ret =graphene_box_get_width(NSP_GBOXED_GET(self, graphene_box_t));
  if ( nsp_move_double(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_graphene_box_init(Nspgraphene_box_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj,obj, t_end};
  graphene_point3d_t *min = NULL, *max = NULL;
  NspObject *nsp_min = NULL, *nsp_max = NULL, *nsp_ret;
  graphene_box_t *ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_min, &nsp_max) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_min, GRAPHENE_TYPE_POINT3D))
      min = nspg_boxed_get(nsp_min, graphene_point3d_t);
  else {
      Scierror( "Error: min should be a graphene_point3d_t\n");
      return RET_BUG;
  }
  if (nspg_boxed_check(nsp_max, GRAPHENE_TYPE_POINT3D))
      max = nspg_boxed_get(nsp_max, graphene_point3d_t);
  else {
      Scierror( "Error: max should be a graphene_point3d_t\n");
      return RET_BUG;
  }
  ret =graphene_box_init(NSP_GBOXED_GET(self, graphene_box_t),min,max);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_BOX, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_box_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_graphene_box_init_from_box(Nspgraphene_box_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  graphene_box_t *src = NULL, *ret;
  NspObject *nsp_src = NULL, *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_src) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_src, GRAPHENE_TYPE_BOX))
      src = nspg_boxed_get(nsp_src, graphene_box_t);
  else {
      Scierror( "Error: src should be a graphene_box_t\n");
      return RET_BUG;
  }
  ret =graphene_box_init_from_box(NSP_GBOXED_GET(self, graphene_box_t),src);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_BOX, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_box_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_graphene_box_init_from_points(Nspgraphene_box_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_int,obj, t_end};
  int n_points;
  graphene_point3d_t *points = NULL;
  NspObject *nsp_points = NULL, *nsp_ret;
  graphene_box_t *ret;
  if ( GetArgs(stack,rhs,opt,T,&n_points, &nsp_points) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_points, GRAPHENE_TYPE_POINT3D))
      points = nspg_boxed_get(nsp_points, graphene_point3d_t);
  else {
      Scierror( "Error: points should be a graphene_point3d_t\n");
      return RET_BUG;
  }
  ret =graphene_box_init_from_points(NSP_GBOXED_GET(self, graphene_box_t),n_points,points);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_BOX, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_box_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_graphene_box_init_from_vec3(Nspgraphene_box_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj,obj, t_end};
  graphene_vec3_t *min = NULL, *max = NULL;
  NspObject *nsp_min = NULL, *nsp_max = NULL, *nsp_ret;
  graphene_box_t *ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_min, &nsp_max) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_min, GRAPHENE_TYPE_VEC3))
      min = nspg_boxed_get(nsp_min, graphene_vec3_t);
  else {
      Scierror( "Error: min should be a graphene_vec3_t\n");
      return RET_BUG;
  }
  if (nspg_boxed_check(nsp_max, GRAPHENE_TYPE_VEC3))
      max = nspg_boxed_get(nsp_max, graphene_vec3_t);
  else {
      Scierror( "Error: max should be a graphene_vec3_t\n");
      return RET_BUG;
  }
  ret =graphene_box_init_from_vec3(NSP_GBOXED_GET(self, graphene_box_t),min,max);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_BOX, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_box_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_graphene_box_init_from_vectors(Nspgraphene_box_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_int,obj, t_end};
  int n_vectors;
  graphene_vec3_t *vectors = NULL;
  NspObject *nsp_vectors = NULL, *nsp_ret;
  graphene_box_t *ret;
  if ( GetArgs(stack,rhs,opt,T,&n_vectors, &nsp_vectors) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_vectors, GRAPHENE_TYPE_VEC3))
      vectors = nspg_boxed_get(nsp_vectors, graphene_vec3_t);
  else {
      Scierror( "Error: vectors should be a graphene_vec3_t\n");
      return RET_BUG;
  }
  ret =graphene_box_init_from_vectors(NSP_GBOXED_GET(self, graphene_box_t),n_vectors,vectors);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_BOX, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_box_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

#line 156 "codegen-4.0/graphene.override"
#line 157 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_box_intersection(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check, t_end};
  NspObject *nsp_o = NULL;
  NspGBoxed *p_b;
  graphene_box_t p_res;
  bool ret;
  CheckLhs(0,2);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_graphene_box_t, &p_b) == FAIL) return RET_BUG;
  ret = graphene_box_intersection(NSP_GBOXED_GET(self, graphene_box_t), NSP_GBOXED_GET(p_b, graphene_box_t), &p_res);
  if ( nsp_move_boolean(stack,1,ret) == FAIL) return RET_BUG;
  if ( lhs >= 2 )
    {
    nsp_type_graphene_box_t = new_type_graphene_box_t(T_BASE);
    if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_BOX,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_box_t)) == NULL) return RET_BUG;
    MoveObj(stack,2,nsp_o);
    }
  return Max(lhs,1);
}

#line 653 "graphene.c"


#line 181 "codegen-4.0/graphene.override"
#line 182 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_box_union(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check, t_end};
  NspObject *nsp_o = NULL;
  NspGBoxed *p_b;
  graphene_box_t p_res;
  CheckLhs(0,1);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_graphene_box_t, &p_b) == FAIL) return RET_BUG;
  graphene_box_union(NSP_GBOXED_GET(self, graphene_box_t), NSP_GBOXED_GET(p_b, graphene_box_t), &p_res);
  nsp_type_graphene_box_t = new_type_graphene_box_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_BOX,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_box_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 675 "graphene.c"


static NspMethods graphene_box_t_methods[] = {
  {"contains_box",(nsp_method *) _wrap_graphene_box_contains_box},
  {"contains_point",(nsp_method *) _wrap_graphene_box_contains_point},
  {"equal",(nsp_method *) _wrap_graphene_box_equal},
  {"expand",(nsp_method *) _wrap_graphene_box_expand},
  {"expand_scalar",(nsp_method *) _wrap_graphene_box_expand_scalar},
  {"expand_vec3",(nsp_method *) _wrap_graphene_box_expand_vec3},
  {"get_bounding_sphere",(nsp_method *) _wrap_graphene_box_get_bounding_sphere},
  {"get_center",(nsp_method *) _wrap_graphene_box_get_center},
  {"get_depth",(nsp_method *) _wrap_graphene_box_get_depth},
  {"get_height",(nsp_method *) _wrap_graphene_box_get_height},
  {"get_max",(nsp_method *) _wrap_graphene_box_get_max},
  {"get_min",(nsp_method *) _wrap_graphene_box_get_min},
  {"get_size",(nsp_method *) _wrap_graphene_box_get_size},
  {"get_width",(nsp_method *) _wrap_graphene_box_get_width},
  {"init",(nsp_method *) _wrap_graphene_box_init},
  {"init_from_box",(nsp_method *) _wrap_graphene_box_init_from_box},
  {"init_from_points",(nsp_method *) _wrap_graphene_box_init_from_points},
  {"init_from_vec3",(nsp_method *) _wrap_graphene_box_init_from_vec3},
  {"init_from_vectors",(nsp_method *) _wrap_graphene_box_init_from_vectors},
  {"intersection",(nsp_method *) _wrap_graphene_box_intersection},
  {"union",(nsp_method *) _wrap_graphene_box_union},
  { NULL, NULL}
};

static NspMethods *graphene_box_t_get_methods(void) { return graphene_box_t_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab graphene_box_t_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------Nspgraphene_euler_t ----------- */


#define  Nspgraphene_euler_t_Private 
#include <nsp/objects.h>
#include <nsp/gtk/graphene_euler_t.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * Nspgraphene_euler_t inherits from GBoxed 
 */

int nsp_type_graphene_euler_t_id=0;
NspTypegraphene_euler_t *nsp_type_graphene_euler_t=NULL;

/*
 * Type object for Nspgraphene_euler_t 
 * all the instance of NspTypegraphene_euler_t share the same id. 
 * nsp_type_graphene_euler_t: is an instance of NspTypegraphene_euler_t 
 *    used for objects of Nspgraphene_euler_t type (i.e built with new_graphene_euler_t) 
 * other instances are used for derived classes 
 */
NspTypegraphene_euler_t *new_type_graphene_euler_t(type_mode mode)
{
  NspTypegraphene_euler_t *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_graphene_euler_t != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_graphene_euler_t;
    }
  if (( type =  malloc(sizeof(NspTypeGBoxed))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gboxed(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = graphene_euler_t_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = graphene_euler_t_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_graphene_euler_t;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for graphene_euler_t */ 

  top->s_type =  (s_type_func *) nsp_graphene_euler_t_type_as_string;
  top->sh_type = (sh_type_func *) nsp_graphene_euler_t_type_short_string;
  /* top->create = (create_func*) int_graphene_euler_t_create;*/

  /* specific methods for graphene_euler_t */

  type->init = (init_func *) init_graphene_euler_t;

  /* 
   * Nspgraphene_euler_t interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_graphene_euler_t_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypegraphene_euler_t called nsp_type_graphene_euler_t
       */
      type->id =  nsp_type_graphene_euler_t_id = nsp_new_type_id();
      nsp_type_graphene_euler_t = type;
      if ( nsp_register_type(nsp_type_graphene_euler_t) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_graphene_euler_t, GRAPHENE_TYPE_EULER);
      return ( mode == T_BASE ) ? type : new_type_graphene_euler_t(mode);
    }
  else 
    {
      type->id = nsp_type_graphene_euler_t_id;
      return type;
    }
}

/*
 * initialize Nspgraphene_euler_t instances 
 * locally and by calling initializer on parent class 
 */

static int init_graphene_euler_t(Nspgraphene_euler_t *Obj,NspTypegraphene_euler_t *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of Nspgraphene_euler_t 
 */

Nspgraphene_euler_t *new_graphene_euler_t() 
{
  Nspgraphene_euler_t *loc;
  /* type must exists */
  nsp_type_graphene_euler_t = new_type_graphene_euler_t(T_BASE);
  if ( (loc = malloc(sizeof(Nspgraphene_euler_t)))== NULLGRAPHENE_EULER_T) return loc;
  /* initialize object */
  if ( init_graphene_euler_t(loc,nsp_type_graphene_euler_t) == FAIL) return NULLGRAPHENE_EULER_T;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for Nspgraphene_euler_t 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char graphene_euler_t_type_name[]="graphene_euler_t";
static char graphene_euler_t_short_type_name[]="graphene_euler_t";

static char *nsp_graphene_euler_t_type_as_string(void)
{
  return(graphene_euler_t_type_name);
}

static char *nsp_graphene_euler_t_type_short_string(NspObject *v)
{
  return(graphene_euler_t_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for Nspgraphene_euler_t objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

Nspgraphene_euler_t   *nsp_graphene_euler_t_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_graphene_euler_t_id)  == TRUE  ) return ((Nspgraphene_euler_t *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_graphene_euler_t));
  return NULL;
}

int Isgraphene_euler_tObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_graphene_euler_t_id);
}

int Isgraphene_euler_t(NspObject *O)
{
  return nsp_object_type(O,nsp_type_graphene_euler_t_id);
}

Nspgraphene_euler_t  *Getgraphene_euler_tCopy(Stack stack, int i)
{
  if (  Getgraphene_euler_t(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

Nspgraphene_euler_t  *Getgraphene_euler_t(Stack stack, int i)
{
  Nspgraphene_euler_t *M;
  if (( M = nsp_graphene_euler_t_object(NthObj(i))) == NULLGRAPHENE_EULER_T)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for boxed 
 */

Nspgraphene_euler_t *graphene_euler_t_copy(Nspgraphene_euler_t *self)
{
  return gboxed_create(NVOID,((NspGBoxed *) self)->gtype,((NspGBoxed *) self)->boxed, TRUE, TRUE,
                              (NspTypeBase *) nsp_type_graphene_euler_t);
}

/*-------------------------------------------------------------------
 * wrappers for the graphene_euler_t
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int
_wrap_graphene_euler_alloc (Stack stack, int rhs, int opt, int lhs)
{
  GObject *ret; NspObject *nsp_ret;
  CheckRhs(0,0);
  if ((ret = (GObject *)graphene_euler_alloc())== NULL) return RET_BUG;

  nsp_type_graphene_euler_t = new_type_graphene_euler_t(T_BASE);
  nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_EULER, ret,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_euler_t);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_graphene_euler_equal(Nspgraphene_euler_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  graphene_euler_t *b = NULL;
  NspObject *nsp_b = NULL;
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_b) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_b, GRAPHENE_TYPE_EULER))
      b = nspg_boxed_get(nsp_b, graphene_euler_t);
  else {
      Scierror( "Error: b should be a graphene_euler_t\n");
      return RET_BUG;
  }
  ret =graphene_euler_equal(NSP_GBOXED_GET(self, graphene_euler_t),b);
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_graphene_euler_get_alpha(Nspgraphene_euler_t *self,Stack stack,int rhs,int opt,int lhs)
{
  double ret;
  CheckRhs(0,0);
  ret =graphene_euler_get_alpha(NSP_GBOXED_GET(self, graphene_euler_t));
  if ( nsp_move_double(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_graphene_euler_get_beta(Nspgraphene_euler_t *self,Stack stack,int rhs,int opt,int lhs)
{
  double ret;
  CheckRhs(0,0);
  ret =graphene_euler_get_beta(NSP_GBOXED_GET(self, graphene_euler_t));
  if ( nsp_move_double(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_graphene_euler_get_gamma(Nspgraphene_euler_t *self,Stack stack,int rhs,int opt,int lhs)
{
  double ret;
  CheckRhs(0,0);
  ret =graphene_euler_get_gamma(NSP_GBOXED_GET(self, graphene_euler_t));
  if ( nsp_move_double(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_graphene_euler_get_order(Nspgraphene_euler_t *self,Stack stack,int rhs,int opt,int lhs)
{
  gint ret;
  CheckRhs(0,0);
  ret =graphene_euler_get_order(NSP_GBOXED_GET(self, graphene_euler_t));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_graphene_euler_get_x(Nspgraphene_euler_t *self,Stack stack,int rhs,int opt,int lhs)
{
  double ret;
  CheckRhs(0,0);
  ret =graphene_euler_get_x(NSP_GBOXED_GET(self, graphene_euler_t));
  if ( nsp_move_double(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_graphene_euler_get_y(Nspgraphene_euler_t *self,Stack stack,int rhs,int opt,int lhs)
{
  double ret;
  CheckRhs(0,0);
  ret =graphene_euler_get_y(NSP_GBOXED_GET(self, graphene_euler_t));
  if ( nsp_move_double(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_graphene_euler_get_z(Nspgraphene_euler_t *self,Stack stack,int rhs,int opt,int lhs)
{
  double ret;
  CheckRhs(0,0);
  ret =graphene_euler_get_z(NSP_GBOXED_GET(self, graphene_euler_t));
  if ( nsp_move_double(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_graphene_euler_init(Nspgraphene_euler_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_double,s_double,s_double, t_end};
  double x, y, z;
  graphene_euler_t *ret;
  NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&x, &y, &z) == FAIL) return RET_BUG;
  ret =graphene_euler_init(NSP_GBOXED_GET(self, graphene_euler_t),x,y,z);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_EULER, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_euler_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_graphene_euler_init_from_euler(Nspgraphene_euler_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  graphene_euler_t *src = NULL, *ret;
  NspObject *nsp_src = NULL, *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_src) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_src, GRAPHENE_TYPE_EULER))
      src = nspg_boxed_get(nsp_src, graphene_euler_t);
  else {
      Scierror( "Error: src should be a graphene_euler_t\n");
      return RET_BUG;
  }
  ret =graphene_euler_init_from_euler(NSP_GBOXED_GET(self, graphene_euler_t),src);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_EULER, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_euler_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_graphene_euler_init_from_matrix(Nspgraphene_euler_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj,obj, t_end};
  graphene_matrix_t *m = NULL;
  NspObject *nsp_m = NULL, *nsp_order = NULL, *nsp_ret;
  graphene_euler_order_t order;
  graphene_euler_t *ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_m, &nsp_order) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_m, GRAPHENE_TYPE_MATRIX))
      m = nspg_boxed_get(nsp_m, graphene_matrix_t);
  else {
      Scierror( "Error: m should be a graphene_matrix_t\n");
      return RET_BUG;
  }
  if (nspg_enum_get_value(G_TYPE_NONE, nsp_order, &order)== FAIL)
      return RET_BUG;
  ret =graphene_euler_init_from_matrix(NSP_GBOXED_GET(self, graphene_euler_t),m,order);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_EULER, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_euler_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_graphene_euler_init_from_quaternion(Nspgraphene_euler_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj,obj, t_end};
  graphene_quaternion_t *q = NULL;
  NspObject *nsp_q = NULL, *nsp_order = NULL, *nsp_ret;
  graphene_euler_order_t order;
  graphene_euler_t *ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_q, &nsp_order) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_q, GRAPHENE_TYPE_QUATERNION))
      q = nspg_boxed_get(nsp_q, graphene_quaternion_t);
  else {
      Scierror( "Error: q should be a graphene_quaternion_t\n");
      return RET_BUG;
  }
  if (nspg_enum_get_value(G_TYPE_NONE, nsp_order, &order)== FAIL)
      return RET_BUG;
  ret =graphene_euler_init_from_quaternion(NSP_GBOXED_GET(self, graphene_euler_t),q,order);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_EULER, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_euler_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_graphene_euler_init_from_radians(Nspgraphene_euler_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_double,s_double,s_double,obj, t_end};
  double x, y, z;
  graphene_euler_order_t order;
  NspObject *nsp_order = NULL, *nsp_ret;
  graphene_euler_t *ret;
  if ( GetArgs(stack,rhs,opt,T,&x, &y, &z, &nsp_order) == FAIL) return RET_BUG;
  if (nspg_enum_get_value(G_TYPE_NONE, nsp_order, &order)== FAIL)
      return RET_BUG;
  ret =graphene_euler_init_from_radians(NSP_GBOXED_GET(self, graphene_euler_t),x,y,z,order);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_EULER, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_euler_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_graphene_euler_init_from_vec3(Nspgraphene_euler_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj,obj, t_end};
  graphene_vec3_t *v = NULL;
  NspObject *nsp_v = NULL, *nsp_order = NULL, *nsp_ret;
  graphene_euler_order_t order;
  graphene_euler_t *ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_v, &nsp_order) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_v, GRAPHENE_TYPE_VEC3))
      v = nspg_boxed_get(nsp_v, graphene_vec3_t);
  else {
      Scierror( "Error: v should be a graphene_vec3_t\n");
      return RET_BUG;
  }
  if (nspg_enum_get_value(G_TYPE_NONE, nsp_order, &order)== FAIL)
      return RET_BUG;
  ret =graphene_euler_init_from_vec3(NSP_GBOXED_GET(self, graphene_euler_t),v,order);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_EULER, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_euler_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_graphene_euler_init_with_order(Nspgraphene_euler_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_double,s_double,s_double,obj, t_end};
  double x, y, z;
  graphene_euler_order_t order;
  NspObject *nsp_order = NULL, *nsp_ret;
  graphene_euler_t *ret;
  if ( GetArgs(stack,rhs,opt,T,&x, &y, &z, &nsp_order) == FAIL) return RET_BUG;
  if (nspg_enum_get_value(G_TYPE_NONE, nsp_order, &order)== FAIL)
      return RET_BUG;
  ret =graphene_euler_init_with_order(NSP_GBOXED_GET(self, graphene_euler_t),x,y,z,order);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_EULER, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_euler_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

#line 201 "codegen-4.0/graphene.override"
#line 202 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_euler_to_matrix(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  NspObject *nsp_o = NULL;
  graphene_matrix_t p_res;
  CheckLhs(0,1);
  CheckRhs(0,0);
  graphene_euler_to_matrix(NSP_GBOXED_GET(self, graphene_euler_t), &p_res);
  nsp_type_graphene_matrix_t = new_type_graphene_matrix_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_MATRIX,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_matrix_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 1157 "graphene.c"


#line 219 "codegen-4.0/graphene.override"
#line 220 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_euler_to_quaternion(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  NspObject *nsp_o = NULL;
  graphene_quaternion_t p_res;
  CheckLhs(0,1);
  CheckRhs(0,0);
  graphene_euler_to_quaternion(NSP_GBOXED_GET(self, graphene_euler_t), &p_res);
  nsp_type_graphene_quaternion_t = new_type_graphene_quaternion_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_QUATERNION,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_quaternion_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 1177 "graphene.c"


#line 237 "codegen-4.0/graphene.override"
#line 238 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_euler_to_vec3(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  NspObject *nsp_o = NULL;
  graphene_vec3_t p_res;
  CheckLhs(0,1);
  CheckRhs(0,0);
  graphene_euler_to_vec3(NSP_GBOXED_GET(self, graphene_euler_t), &p_res);
  nsp_type_graphene_vec3_t = new_type_graphene_vec3_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC3,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_vec3_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 1197 "graphene.c"


static NspMethods graphene_euler_t_methods[] = {
  {"equal",(nsp_method *) _wrap_graphene_euler_equal},
  {"get_alpha",(nsp_method *) _wrap_graphene_euler_get_alpha},
  {"get_beta",(nsp_method *) _wrap_graphene_euler_get_beta},
  {"get_gamma",(nsp_method *) _wrap_graphene_euler_get_gamma},
  {"get_order",(nsp_method *) _wrap_graphene_euler_get_order},
  {"get_x",(nsp_method *) _wrap_graphene_euler_get_x},
  {"get_y",(nsp_method *) _wrap_graphene_euler_get_y},
  {"get_z",(nsp_method *) _wrap_graphene_euler_get_z},
  {"init",(nsp_method *) _wrap_graphene_euler_init},
  {"init_from_euler",(nsp_method *) _wrap_graphene_euler_init_from_euler},
  {"init_from_matrix",(nsp_method *) _wrap_graphene_euler_init_from_matrix},
  {"init_from_quaternion",(nsp_method *) _wrap_graphene_euler_init_from_quaternion},
  {"init_from_radians",(nsp_method *) _wrap_graphene_euler_init_from_radians},
  {"init_from_vec3",(nsp_method *) _wrap_graphene_euler_init_from_vec3},
  {"init_with_order",(nsp_method *) _wrap_graphene_euler_init_with_order},
  {"to_matrix",(nsp_method *) _wrap_graphene_euler_to_matrix},
  {"to_quaternion",(nsp_method *) _wrap_graphene_euler_to_quaternion},
  {"to_vec3",(nsp_method *) _wrap_graphene_euler_to_vec3},
  { NULL, NULL}
};

static NspMethods *graphene_euler_t_get_methods(void) { return graphene_euler_t_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab graphene_euler_t_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------Nspgraphene_frustum_t ----------- */


#define  Nspgraphene_frustum_t_Private 
#include <nsp/objects.h>
#include <nsp/gtk/graphene_frustum_t.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * Nspgraphene_frustum_t inherits from GBoxed 
 */

int nsp_type_graphene_frustum_t_id=0;
NspTypegraphene_frustum_t *nsp_type_graphene_frustum_t=NULL;

/*
 * Type object for Nspgraphene_frustum_t 
 * all the instance of NspTypegraphene_frustum_t share the same id. 
 * nsp_type_graphene_frustum_t: is an instance of NspTypegraphene_frustum_t 
 *    used for objects of Nspgraphene_frustum_t type (i.e built with new_graphene_frustum_t) 
 * other instances are used for derived classes 
 */
NspTypegraphene_frustum_t *new_type_graphene_frustum_t(type_mode mode)
{
  NspTypegraphene_frustum_t *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_graphene_frustum_t != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_graphene_frustum_t;
    }
  if (( type =  malloc(sizeof(NspTypeGBoxed))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gboxed(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = graphene_frustum_t_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = graphene_frustum_t_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_graphene_frustum_t;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for graphene_frustum_t */ 

  top->s_type =  (s_type_func *) nsp_graphene_frustum_t_type_as_string;
  top->sh_type = (sh_type_func *) nsp_graphene_frustum_t_type_short_string;
  /* top->create = (create_func*) int_graphene_frustum_t_create;*/

  /* specific methods for graphene_frustum_t */

  type->init = (init_func *) init_graphene_frustum_t;

  /* 
   * Nspgraphene_frustum_t interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_graphene_frustum_t_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypegraphene_frustum_t called nsp_type_graphene_frustum_t
       */
      type->id =  nsp_type_graphene_frustum_t_id = nsp_new_type_id();
      nsp_type_graphene_frustum_t = type;
      if ( nsp_register_type(nsp_type_graphene_frustum_t) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_graphene_frustum_t, GRAPHENE_TYPE_FRUSTUM);
      return ( mode == T_BASE ) ? type : new_type_graphene_frustum_t(mode);
    }
  else 
    {
      type->id = nsp_type_graphene_frustum_t_id;
      return type;
    }
}

/*
 * initialize Nspgraphene_frustum_t instances 
 * locally and by calling initializer on parent class 
 */

static int init_graphene_frustum_t(Nspgraphene_frustum_t *Obj,NspTypegraphene_frustum_t *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of Nspgraphene_frustum_t 
 */

Nspgraphene_frustum_t *new_graphene_frustum_t() 
{
  Nspgraphene_frustum_t *loc;
  /* type must exists */
  nsp_type_graphene_frustum_t = new_type_graphene_frustum_t(T_BASE);
  if ( (loc = malloc(sizeof(Nspgraphene_frustum_t)))== NULLGRAPHENE_FRUSTUM_T) return loc;
  /* initialize object */
  if ( init_graphene_frustum_t(loc,nsp_type_graphene_frustum_t) == FAIL) return NULLGRAPHENE_FRUSTUM_T;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for Nspgraphene_frustum_t 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char graphene_frustum_t_type_name[]="graphene_frustum_t";
static char graphene_frustum_t_short_type_name[]="graphene_frustum_t";

static char *nsp_graphene_frustum_t_type_as_string(void)
{
  return(graphene_frustum_t_type_name);
}

static char *nsp_graphene_frustum_t_type_short_string(NspObject *v)
{
  return(graphene_frustum_t_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for Nspgraphene_frustum_t objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

Nspgraphene_frustum_t   *nsp_graphene_frustum_t_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_graphene_frustum_t_id)  == TRUE  ) return ((Nspgraphene_frustum_t *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_graphene_frustum_t));
  return NULL;
}

int Isgraphene_frustum_tObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_graphene_frustum_t_id);
}

int Isgraphene_frustum_t(NspObject *O)
{
  return nsp_object_type(O,nsp_type_graphene_frustum_t_id);
}

Nspgraphene_frustum_t  *Getgraphene_frustum_tCopy(Stack stack, int i)
{
  if (  Getgraphene_frustum_t(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

Nspgraphene_frustum_t  *Getgraphene_frustum_t(Stack stack, int i)
{
  Nspgraphene_frustum_t *M;
  if (( M = nsp_graphene_frustum_t_object(NthObj(i))) == NULLGRAPHENE_FRUSTUM_T)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for boxed 
 */

Nspgraphene_frustum_t *graphene_frustum_t_copy(Nspgraphene_frustum_t *self)
{
  return gboxed_create(NVOID,((NspGBoxed *) self)->gtype,((NspGBoxed *) self)->boxed, TRUE, TRUE,
                              (NspTypeBase *) nsp_type_graphene_frustum_t);
}

/*-------------------------------------------------------------------
 * wrappers for the graphene_frustum_t
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int
_wrap_graphene_frustum_alloc (Stack stack, int rhs, int opt, int lhs)
{
  GObject *ret; NspObject *nsp_ret;
  CheckRhs(0,0);
  if ((ret = (GObject *)graphene_frustum_alloc())== NULL) return RET_BUG;

  nsp_type_graphene_frustum_t = new_type_graphene_frustum_t(T_BASE);
  nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_FRUSTUM, ret,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_frustum_t);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_graphene_frustum_contains_point(Nspgraphene_frustum_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  graphene_point3d_t *point = NULL;
  NspObject *nsp_point = NULL;
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_point) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_point, GRAPHENE_TYPE_POINT3D))
      point = nspg_boxed_get(nsp_point, graphene_point3d_t);
  else {
      Scierror( "Error: point should be a graphene_point3d_t\n");
      return RET_BUG;
  }
  ret =graphene_frustum_contains_point(NSP_GBOXED_GET(self, graphene_frustum_t),point);
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_graphene_frustum_equal(Nspgraphene_frustum_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  graphene_frustum_t *b = NULL;
  NspObject *nsp_b = NULL;
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_b) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_b, GRAPHENE_TYPE_FRUSTUM))
      b = nspg_boxed_get(nsp_b, graphene_frustum_t);
  else {
      Scierror( "Error: b should be a graphene_frustum_t\n");
      return RET_BUG;
  }
  ret =graphene_frustum_equal(NSP_GBOXED_GET(self, graphene_frustum_t),b);
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_graphene_frustum_init(Nspgraphene_frustum_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj,obj,obj,obj,obj,obj, t_end};
  graphene_plane_t *p0 = NULL, *p1 = NULL, *p2 = NULL, *p3 = NULL, *p4 = NULL, *p5 = NULL;
  NspObject *nsp_p0 = NULL, *nsp_p1 = NULL, *nsp_p2 = NULL, *nsp_p3 = NULL, *nsp_p4 = NULL, *nsp_p5 = NULL, *nsp_ret;
  graphene_frustum_t *ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_p0, &nsp_p1, &nsp_p2, &nsp_p3, &nsp_p4, &nsp_p5) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_p0, GRAPHENE_TYPE_PLANE))
      p0 = nspg_boxed_get(nsp_p0, graphene_plane_t);
  else {
      Scierror( "Error: p0 should be a graphene_plane_t\n");
      return RET_BUG;
  }
  if (nspg_boxed_check(nsp_p1, GRAPHENE_TYPE_PLANE))
      p1 = nspg_boxed_get(nsp_p1, graphene_plane_t);
  else {
      Scierror( "Error: p1 should be a graphene_plane_t\n");
      return RET_BUG;
  }
  if (nspg_boxed_check(nsp_p2, GRAPHENE_TYPE_PLANE))
      p2 = nspg_boxed_get(nsp_p2, graphene_plane_t);
  else {
      Scierror( "Error: p2 should be a graphene_plane_t\n");
      return RET_BUG;
  }
  if (nspg_boxed_check(nsp_p3, GRAPHENE_TYPE_PLANE))
      p3 = nspg_boxed_get(nsp_p3, graphene_plane_t);
  else {
      Scierror( "Error: p3 should be a graphene_plane_t\n");
      return RET_BUG;
  }
  if (nspg_boxed_check(nsp_p4, GRAPHENE_TYPE_PLANE))
      p4 = nspg_boxed_get(nsp_p4, graphene_plane_t);
  else {
      Scierror( "Error: p4 should be a graphene_plane_t\n");
      return RET_BUG;
  }
  if (nspg_boxed_check(nsp_p5, GRAPHENE_TYPE_PLANE))
      p5 = nspg_boxed_get(nsp_p5, graphene_plane_t);
  else {
      Scierror( "Error: p5 should be a graphene_plane_t\n");
      return RET_BUG;
  }
  ret =graphene_frustum_init(NSP_GBOXED_GET(self, graphene_frustum_t),p0,p1,p2,p3,p4,p5);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_FRUSTUM, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_frustum_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_graphene_frustum_init_from_frustum(Nspgraphene_frustum_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  graphene_frustum_t *src = NULL, *ret;
  NspObject *nsp_src = NULL, *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_src) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_src, GRAPHENE_TYPE_FRUSTUM))
      src = nspg_boxed_get(nsp_src, graphene_frustum_t);
  else {
      Scierror( "Error: src should be a graphene_frustum_t\n");
      return RET_BUG;
  }
  ret =graphene_frustum_init_from_frustum(NSP_GBOXED_GET(self, graphene_frustum_t),src);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_FRUSTUM, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_frustum_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_graphene_frustum_init_from_matrix(Nspgraphene_frustum_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  graphene_matrix_t *matrix = NULL;
  NspObject *nsp_matrix = NULL, *nsp_ret;
  graphene_frustum_t *ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_matrix) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_matrix, GRAPHENE_TYPE_MATRIX))
      matrix = nspg_boxed_get(nsp_matrix, graphene_matrix_t);
  else {
      Scierror( "Error: matrix should be a graphene_matrix_t\n");
      return RET_BUG;
  }
  ret =graphene_frustum_init_from_matrix(NSP_GBOXED_GET(self, graphene_frustum_t),matrix);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_FRUSTUM, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_frustum_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_graphene_frustum_intersects_box(Nspgraphene_frustum_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  graphene_box_t *box = NULL;
  NspObject *nsp_box = NULL;
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_box) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_box, GRAPHENE_TYPE_BOX))
      box = nspg_boxed_get(nsp_box, graphene_box_t);
  else {
      Scierror( "Error: box should be a graphene_box_t\n");
      return RET_BUG;
  }
  ret =graphene_frustum_intersects_box(NSP_GBOXED_GET(self, graphene_frustum_t),box);
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_graphene_frustum_intersects_sphere(Nspgraphene_frustum_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  graphene_sphere_t *sphere = NULL;
  NspObject *nsp_sphere = NULL;
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_sphere) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_sphere, GRAPHENE_TYPE_SPHERE))
      sphere = nspg_boxed_get(nsp_sphere, graphene_sphere_t);
  else {
      Scierror( "Error: sphere should be a graphene_sphere_t\n");
      return RET_BUG;
  }
  ret =graphene_frustum_intersects_sphere(NSP_GBOXED_GET(self, graphene_frustum_t),sphere);
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static NspMethods graphene_frustum_t_methods[] = {
  {"contains_point",(nsp_method *) _wrap_graphene_frustum_contains_point},
  {"equal",(nsp_method *) _wrap_graphene_frustum_equal},
  {"init",(nsp_method *) _wrap_graphene_frustum_init},
  {"init_from_frustum",(nsp_method *) _wrap_graphene_frustum_init_from_frustum},
  {"init_from_matrix",(nsp_method *) _wrap_graphene_frustum_init_from_matrix},
  {"intersects_box",(nsp_method *) _wrap_graphene_frustum_intersects_box},
  {"intersects_sphere",(nsp_method *) _wrap_graphene_frustum_intersects_sphere},
  { NULL, NULL}
};

static NspMethods *graphene_frustum_t_get_methods(void) { return graphene_frustum_t_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab graphene_frustum_t_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------Nspgraphene_matrix_t ----------- */


#define  Nspgraphene_matrix_t_Private 
#include <nsp/objects.h>
#include <nsp/gtk/graphene_matrix_t.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * Nspgraphene_matrix_t inherits from GBoxed 
 */

int nsp_type_graphene_matrix_t_id=0;
NspTypegraphene_matrix_t *nsp_type_graphene_matrix_t=NULL;

/*
 * Type object for Nspgraphene_matrix_t 
 * all the instance of NspTypegraphene_matrix_t share the same id. 
 * nsp_type_graphene_matrix_t: is an instance of NspTypegraphene_matrix_t 
 *    used for objects of Nspgraphene_matrix_t type (i.e built with new_graphene_matrix_t) 
 * other instances are used for derived classes 
 */
NspTypegraphene_matrix_t *new_type_graphene_matrix_t(type_mode mode)
{
  NspTypegraphene_matrix_t *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_graphene_matrix_t != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_graphene_matrix_t;
    }
  if (( type =  malloc(sizeof(NspTypeGBoxed))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gboxed(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = graphene_matrix_t_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = graphene_matrix_t_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_graphene_matrix_t;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for graphene_matrix_t */ 

  top->s_type =  (s_type_func *) nsp_graphene_matrix_t_type_as_string;
  top->sh_type = (sh_type_func *) nsp_graphene_matrix_t_type_short_string;
  /* top->create = (create_func*) int_graphene_matrix_t_create;*/

  /* specific methods for graphene_matrix_t */

  type->init = (init_func *) init_graphene_matrix_t;

  /* 
   * Nspgraphene_matrix_t interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_graphene_matrix_t_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypegraphene_matrix_t called nsp_type_graphene_matrix_t
       */
      type->id =  nsp_type_graphene_matrix_t_id = nsp_new_type_id();
      nsp_type_graphene_matrix_t = type;
      if ( nsp_register_type(nsp_type_graphene_matrix_t) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_graphene_matrix_t, GRAPHENE_TYPE_MATRIX);
      return ( mode == T_BASE ) ? type : new_type_graphene_matrix_t(mode);
    }
  else 
    {
      type->id = nsp_type_graphene_matrix_t_id;
      return type;
    }
}

/*
 * initialize Nspgraphene_matrix_t instances 
 * locally and by calling initializer on parent class 
 */

static int init_graphene_matrix_t(Nspgraphene_matrix_t *Obj,NspTypegraphene_matrix_t *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of Nspgraphene_matrix_t 
 */

Nspgraphene_matrix_t *new_graphene_matrix_t() 
{
  Nspgraphene_matrix_t *loc;
  /* type must exists */
  nsp_type_graphene_matrix_t = new_type_graphene_matrix_t(T_BASE);
  if ( (loc = malloc(sizeof(Nspgraphene_matrix_t)))== NULLGRAPHENE_MATRIX_T) return loc;
  /* initialize object */
  if ( init_graphene_matrix_t(loc,nsp_type_graphene_matrix_t) == FAIL) return NULLGRAPHENE_MATRIX_T;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for Nspgraphene_matrix_t 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char graphene_matrix_t_type_name[]="graphene_matrix_t";
static char graphene_matrix_t_short_type_name[]="graphene_matrix_t";

static char *nsp_graphene_matrix_t_type_as_string(void)
{
  return(graphene_matrix_t_type_name);
}

static char *nsp_graphene_matrix_t_type_short_string(NspObject *v)
{
  return(graphene_matrix_t_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for Nspgraphene_matrix_t objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

Nspgraphene_matrix_t   *nsp_graphene_matrix_t_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_graphene_matrix_t_id)  == TRUE  ) return ((Nspgraphene_matrix_t *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_graphene_matrix_t));
  return NULL;
}

int Isgraphene_matrix_tObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_graphene_matrix_t_id);
}

int Isgraphene_matrix_t(NspObject *O)
{
  return nsp_object_type(O,nsp_type_graphene_matrix_t_id);
}

Nspgraphene_matrix_t  *Getgraphene_matrix_tCopy(Stack stack, int i)
{
  if (  Getgraphene_matrix_t(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

Nspgraphene_matrix_t  *Getgraphene_matrix_t(Stack stack, int i)
{
  Nspgraphene_matrix_t *M;
  if (( M = nsp_graphene_matrix_t_object(NthObj(i))) == NULLGRAPHENE_MATRIX_T)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for boxed 
 */

Nspgraphene_matrix_t *graphene_matrix_t_copy(Nspgraphene_matrix_t *self)
{
  return gboxed_create(NVOID,((NspGBoxed *) self)->gtype,((NspGBoxed *) self)->boxed, TRUE, TRUE,
                              (NspTypeBase *) nsp_type_graphene_matrix_t);
}

/*-------------------------------------------------------------------
 * wrappers for the graphene_matrix_t
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int
_wrap_graphene_matrix_alloc (Stack stack, int rhs, int opt, int lhs)
{
  GObject *ret; NspObject *nsp_ret;
  CheckRhs(0,0);
  if ((ret = (GObject *)graphene_matrix_alloc())== NULL) return RET_BUG;

  nsp_type_graphene_matrix_t = new_type_graphene_matrix_t(T_BASE);
  nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_MATRIX, ret,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_matrix_t);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

#line 255 "codegen-4.0/graphene.override"
#line 256 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_matrix_decompose(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  NspObject *nsp_o = NULL;
  graphene_vec3_t p_translate;
  graphene_vec3_t p_scale;
  graphene_quaternion_t p_rotate;
  graphene_vec3_t p_shear;
  graphene_vec4_t p_perspective;
  bool ret;
  CheckLhs(0,6);
  CheckRhs(0,0);
  ret = graphene_matrix_decompose(NSP_GBOXED_GET(self, graphene_matrix_t), &p_translate, &p_scale, &p_rotate, &p_shear, &p_perspective);
  if ( nsp_move_boolean(stack,1,ret) == FAIL) return RET_BUG;
  if ( lhs >= 2 )
    {
    nsp_type_graphene_vec3_t = new_type_graphene_vec3_t(T_BASE);
    if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC3,&p_translate,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_vec3_t)) == NULL) return RET_BUG;
    MoveObj(stack,2,nsp_o);
    }
  if ( lhs >= 3 )
    {
    nsp_type_graphene_vec3_t = new_type_graphene_vec3_t(T_BASE);
    if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC3,&p_scale,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_vec3_t)) == NULL) return RET_BUG;
    MoveObj(stack,3,nsp_o);
    }
  if ( lhs >= 4 )
    {
    nsp_type_graphene_quaternion_t = new_type_graphene_quaternion_t(T_BASE);
    if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_QUATERNION,&p_rotate,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_quaternion_t)) == NULL) return RET_BUG;
    MoveObj(stack,4,nsp_o);
    }
  if ( lhs >= 5 )
    {
    nsp_type_graphene_vec3_t = new_type_graphene_vec3_t(T_BASE);
    if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC3,&p_shear,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_vec3_t)) == NULL) return RET_BUG;
    MoveObj(stack,5,nsp_o);
    }
  if ( lhs >= 6 )
    {
    nsp_type_graphene_vec4_t = new_type_graphene_vec4_t(T_BASE);
    if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC4,&p_perspective,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_vec4_t)) == NULL) return RET_BUG;
    MoveObj(stack,6,nsp_o);
    }
  return Max(lhs,1);
}

#line 1873 "graphene.c"


static int _wrap_graphene_matrix_determinant(Nspgraphene_matrix_t *self,Stack stack,int rhs,int opt,int lhs)
{
  double ret;
  CheckRhs(0,0);
  ret =graphene_matrix_determinant(NSP_GBOXED_GET(self, graphene_matrix_t));
  if ( nsp_move_double(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_graphene_matrix_equal(Nspgraphene_matrix_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  graphene_matrix_t *b = NULL;
  NspObject *nsp_b = NULL;
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_b) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_b, GRAPHENE_TYPE_MATRIX))
      b = nspg_boxed_get(nsp_b, graphene_matrix_t);
  else {
      Scierror( "Error: b should be a graphene_matrix_t\n");
      return RET_BUG;
  }
  ret =graphene_matrix_equal(NSP_GBOXED_GET(self, graphene_matrix_t),b);
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_graphene_matrix_equal_fast(Nspgraphene_matrix_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  graphene_matrix_t *b = NULL;
  NspObject *nsp_b = NULL;
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_b) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_b, GRAPHENE_TYPE_MATRIX))
      b = nspg_boxed_get(nsp_b, graphene_matrix_t);
  else {
      Scierror( "Error: b should be a graphene_matrix_t\n");
      return RET_BUG;
  }
  ret =graphene_matrix_equal_fast(NSP_GBOXED_GET(self, graphene_matrix_t),b);
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

#line 306 "codegen-4.0/graphene.override"
#line 307 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_matrix_get_row(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {s_int, t_end};
  NspObject *nsp_o = NULL;
  int p_index_;
  graphene_vec4_t p_res;
  CheckLhs(0,1);
  if ( GetArgs(stack,rhs,opt,T,&p_index_) == FAIL) return RET_BUG;
  graphene_matrix_get_row(NSP_GBOXED_GET(self, graphene_matrix_t), p_index_, &p_res);
  nsp_type_graphene_vec4_t = new_type_graphene_vec4_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC4,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_vec4_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 1940 "graphene.c"


static int _wrap_graphene_matrix_get_value(Nspgraphene_matrix_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_int,s_int, t_end};
  int row, col;
  double ret;
  if ( GetArgs(stack,rhs,opt,T,&row, &col) == FAIL) return RET_BUG;
  ret =graphene_matrix_get_value(NSP_GBOXED_GET(self, graphene_matrix_t),row,col);
  if ( nsp_move_double(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_graphene_matrix_get_x_scale(Nspgraphene_matrix_t *self,Stack stack,int rhs,int opt,int lhs)
{
  double ret;
  CheckRhs(0,0);
  ret =graphene_matrix_get_x_scale(NSP_GBOXED_GET(self, graphene_matrix_t));
  if ( nsp_move_double(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_graphene_matrix_get_x_translation(Nspgraphene_matrix_t *self,Stack stack,int rhs,int opt,int lhs)
{
  double ret;
  CheckRhs(0,0);
  ret =graphene_matrix_get_x_translation(NSP_GBOXED_GET(self, graphene_matrix_t));
  if ( nsp_move_double(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_graphene_matrix_get_y_scale(Nspgraphene_matrix_t *self,Stack stack,int rhs,int opt,int lhs)
{
  double ret;
  CheckRhs(0,0);
  ret =graphene_matrix_get_y_scale(NSP_GBOXED_GET(self, graphene_matrix_t));
  if ( nsp_move_double(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_graphene_matrix_get_y_translation(Nspgraphene_matrix_t *self,Stack stack,int rhs,int opt,int lhs)
{
  double ret;
  CheckRhs(0,0);
  ret =graphene_matrix_get_y_translation(NSP_GBOXED_GET(self, graphene_matrix_t));
  if ( nsp_move_double(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_graphene_matrix_get_z_scale(Nspgraphene_matrix_t *self,Stack stack,int rhs,int opt,int lhs)
{
  double ret;
  CheckRhs(0,0);
  ret =graphene_matrix_get_z_scale(NSP_GBOXED_GET(self, graphene_matrix_t));
  if ( nsp_move_double(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_graphene_matrix_get_z_translation(Nspgraphene_matrix_t *self,Stack stack,int rhs,int opt,int lhs)
{
  double ret;
  CheckRhs(0,0);
  ret =graphene_matrix_get_z_translation(NSP_GBOXED_GET(self, graphene_matrix_t));
  if ( nsp_move_double(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_graphene_matrix_init_from_2d(Nspgraphene_matrix_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_double,s_double,s_double,s_double,s_double,s_double, t_end};
  double xx, yx, xy, yy, x_0, y_0;
  graphene_matrix_t *ret;
  NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&xx, &yx, &xy, &yy, &x_0, &y_0) == FAIL) return RET_BUG;
  ret =graphene_matrix_init_from_2d(NSP_GBOXED_GET(self, graphene_matrix_t),xx,yx,xy,yy,x_0,y_0);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_MATRIX, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_matrix_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_graphene_matrix_init_from_matrix(Nspgraphene_matrix_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  graphene_matrix_t *src = NULL, *ret;
  NspObject *nsp_src = NULL, *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_src) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_src, GRAPHENE_TYPE_MATRIX))
      src = nspg_boxed_get(nsp_src, graphene_matrix_t);
  else {
      Scierror( "Error: src should be a graphene_matrix_t\n");
      return RET_BUG;
  }
  ret =graphene_matrix_init_from_matrix(NSP_GBOXED_GET(self, graphene_matrix_t),src);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_MATRIX, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_matrix_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_graphene_matrix_init_from_vec4(Nspgraphene_matrix_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj,obj,obj,obj, t_end};
  graphene_vec4_t *v0 = NULL, *v1 = NULL, *v2 = NULL, *v3 = NULL;
  NspObject *nsp_v0 = NULL, *nsp_v1 = NULL, *nsp_v2 = NULL, *nsp_v3 = NULL, *nsp_ret;
  graphene_matrix_t *ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_v0, &nsp_v1, &nsp_v2, &nsp_v3) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_v0, GRAPHENE_TYPE_VEC4))
      v0 = nspg_boxed_get(nsp_v0, graphene_vec4_t);
  else {
      Scierror( "Error: v0 should be a graphene_vec4_t\n");
      return RET_BUG;
  }
  if (nspg_boxed_check(nsp_v1, GRAPHENE_TYPE_VEC4))
      v1 = nspg_boxed_get(nsp_v1, graphene_vec4_t);
  else {
      Scierror( "Error: v1 should be a graphene_vec4_t\n");
      return RET_BUG;
  }
  if (nspg_boxed_check(nsp_v2, GRAPHENE_TYPE_VEC4))
      v2 = nspg_boxed_get(nsp_v2, graphene_vec4_t);
  else {
      Scierror( "Error: v2 should be a graphene_vec4_t\n");
      return RET_BUG;
  }
  if (nspg_boxed_check(nsp_v3, GRAPHENE_TYPE_VEC4))
      v3 = nspg_boxed_get(nsp_v3, graphene_vec4_t);
  else {
      Scierror( "Error: v3 should be a graphene_vec4_t\n");
      return RET_BUG;
  }
  ret =graphene_matrix_init_from_vec4(NSP_GBOXED_GET(self, graphene_matrix_t),v0,v1,v2,v3);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_MATRIX, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_matrix_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_graphene_matrix_init_frustum(Nspgraphene_matrix_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_double,s_double,s_double,s_double,s_double,s_double, t_end};
  double left, right, bottom, top, z_near, z_far;
  graphene_matrix_t *ret;
  NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&left, &right, &bottom, &top, &z_near, &z_far) == FAIL) return RET_BUG;
  ret =graphene_matrix_init_frustum(NSP_GBOXED_GET(self, graphene_matrix_t),left,right,bottom,top,z_near,z_far);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_MATRIX, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_matrix_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_graphene_matrix_init_identity(Nspgraphene_matrix_t *self,Stack stack,int rhs,int opt,int lhs)
{
  graphene_matrix_t *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
  ret =graphene_matrix_init_identity(NSP_GBOXED_GET(self, graphene_matrix_t));
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_MATRIX, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_matrix_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_graphene_matrix_init_look_at(Nspgraphene_matrix_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj,obj,obj, t_end};
  graphene_vec3_t *eye = NULL, *center = NULL, *up = NULL;
  NspObject *nsp_eye = NULL, *nsp_center = NULL, *nsp_up = NULL, *nsp_ret;
  graphene_matrix_t *ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_eye, &nsp_center, &nsp_up) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_eye, GRAPHENE_TYPE_VEC3))
      eye = nspg_boxed_get(nsp_eye, graphene_vec3_t);
  else {
      Scierror( "Error: eye should be a graphene_vec3_t\n");
      return RET_BUG;
  }
  if (nspg_boxed_check(nsp_center, GRAPHENE_TYPE_VEC3))
      center = nspg_boxed_get(nsp_center, graphene_vec3_t);
  else {
      Scierror( "Error: center should be a graphene_vec3_t\n");
      return RET_BUG;
  }
  if (nspg_boxed_check(nsp_up, GRAPHENE_TYPE_VEC3))
      up = nspg_boxed_get(nsp_up, graphene_vec3_t);
  else {
      Scierror( "Error: up should be a graphene_vec3_t\n");
      return RET_BUG;
  }
  ret =graphene_matrix_init_look_at(NSP_GBOXED_GET(self, graphene_matrix_t),eye,center,up);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_MATRIX, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_matrix_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_graphene_matrix_init_ortho(Nspgraphene_matrix_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_double,s_double,s_double,s_double,s_double,s_double, t_end};
  double left, right, top, bottom, z_near, z_far;
  graphene_matrix_t *ret;
  NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&left, &right, &top, &bottom, &z_near, &z_far) == FAIL) return RET_BUG;
  ret =graphene_matrix_init_ortho(NSP_GBOXED_GET(self, graphene_matrix_t),left,right,top,bottom,z_near,z_far);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_MATRIX, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_matrix_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_graphene_matrix_init_perspective(Nspgraphene_matrix_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_double,s_double,s_double,s_double, t_end};
  double fovy, aspect, z_near, z_far;
  graphene_matrix_t *ret;
  NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&fovy, &aspect, &z_near, &z_far) == FAIL) return RET_BUG;
  ret =graphene_matrix_init_perspective(NSP_GBOXED_GET(self, graphene_matrix_t),fovy,aspect,z_near,z_far);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_MATRIX, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_matrix_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_graphene_matrix_init_rotate(Nspgraphene_matrix_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_double,obj, t_end};
  double angle;
  graphene_vec3_t *axis = NULL;
  NspObject *nsp_axis = NULL, *nsp_ret;
  graphene_matrix_t *ret;
  if ( GetArgs(stack,rhs,opt,T,&angle, &nsp_axis) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_axis, GRAPHENE_TYPE_VEC3))
      axis = nspg_boxed_get(nsp_axis, graphene_vec3_t);
  else {
      Scierror( "Error: axis should be a graphene_vec3_t\n");
      return RET_BUG;
  }
  ret =graphene_matrix_init_rotate(NSP_GBOXED_GET(self, graphene_matrix_t),angle,axis);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_MATRIX, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_matrix_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_graphene_matrix_init_scale(Nspgraphene_matrix_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_double,s_double,s_double, t_end};
  double x, y, z;
  graphene_matrix_t *ret;
  NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&x, &y, &z) == FAIL) return RET_BUG;
  ret =graphene_matrix_init_scale(NSP_GBOXED_GET(self, graphene_matrix_t),x,y,z);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_MATRIX, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_matrix_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_graphene_matrix_init_skew(Nspgraphene_matrix_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_double,s_double, t_end};
  double x_skew, y_skew;
  graphene_matrix_t *ret;
  NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&x_skew, &y_skew) == FAIL) return RET_BUG;
  ret =graphene_matrix_init_skew(NSP_GBOXED_GET(self, graphene_matrix_t),x_skew,y_skew);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_MATRIX, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_matrix_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_graphene_matrix_init_translate(Nspgraphene_matrix_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  graphene_point3d_t *p = NULL;
  NspObject *nsp_p = NULL, *nsp_ret;
  graphene_matrix_t *ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_p) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_p, GRAPHENE_TYPE_POINT3D))
      p = nspg_boxed_get(nsp_p, graphene_point3d_t);
  else {
      Scierror( "Error: p should be a graphene_point3d_t\n");
      return RET_BUG;
  }
  ret =graphene_matrix_init_translate(NSP_GBOXED_GET(self, graphene_matrix_t),p);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_MATRIX, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_matrix_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

#line 326 "codegen-4.0/graphene.override"
#line 327 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_matrix_interpolate(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check,s_double, t_end};
  NspObject *nsp_o = NULL;
  NspGBoxed *p_b;
  double p_factor;
  graphene_matrix_t p_res;
  CheckLhs(0,1);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_graphene_matrix_t, &p_b, &p_factor) == FAIL) return RET_BUG;
  graphene_matrix_interpolate(NSP_GBOXED_GET(self, graphene_matrix_t), NSP_GBOXED_GET(p_b, graphene_matrix_t), p_factor, &p_res);
  nsp_type_graphene_matrix_t = new_type_graphene_matrix_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_MATRIX,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_matrix_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 2266 "graphene.c"


#line 347 "codegen-4.0/graphene.override"
#line 348 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_matrix_inverse(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  NspObject *nsp_o = NULL;
  graphene_matrix_t p_res;
  bool ret;
  CheckLhs(0,2);
  CheckRhs(0,0);
  ret = graphene_matrix_inverse(NSP_GBOXED_GET(self, graphene_matrix_t), &p_res);
  if ( nsp_move_boolean(stack,1,ret) == FAIL) return RET_BUG;
  if ( lhs >= 2 )
    {
    nsp_type_graphene_matrix_t = new_type_graphene_matrix_t(T_BASE);
    if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_MATRIX,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_matrix_t)) == NULL) return RET_BUG;
    MoveObj(stack,2,nsp_o);
    }
  return Max(lhs,1);
}

#line 2291 "graphene.c"


static int _wrap_graphene_matrix_is_2d(Nspgraphene_matrix_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
  ret =graphene_matrix_is_2d(NSP_GBOXED_GET(self, graphene_matrix_t));
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_graphene_matrix_is_backface_visible(Nspgraphene_matrix_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
  ret =graphene_matrix_is_backface_visible(NSP_GBOXED_GET(self, graphene_matrix_t));
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_graphene_matrix_is_identity(Nspgraphene_matrix_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
  ret =graphene_matrix_is_identity(NSP_GBOXED_GET(self, graphene_matrix_t));
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_graphene_matrix_is_singular(Nspgraphene_matrix_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
  ret =graphene_matrix_is_singular(NSP_GBOXED_GET(self, graphene_matrix_t));
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

#line 370 "codegen-4.0/graphene.override"
#line 371 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_matrix_multiply(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check, t_end};
  NspObject *nsp_o = NULL;
  NspGBoxed *p_b;
  graphene_matrix_t p_res;
  CheckLhs(0,1);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_graphene_matrix_t, &p_b) == FAIL) return RET_BUG;
  graphene_matrix_multiply(NSP_GBOXED_GET(self, graphene_matrix_t), NSP_GBOXED_GET(p_b, graphene_matrix_t), &p_res);
  nsp_type_graphene_matrix_t = new_type_graphene_matrix_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_MATRIX,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_matrix_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 2349 "graphene.c"


static int _wrap_graphene_matrix_near(Nspgraphene_matrix_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj,s_double, t_end};
  graphene_matrix_t *b = NULL;
  NspObject *nsp_b = NULL;
  double epsilon;
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_b, &epsilon) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_b, GRAPHENE_TYPE_MATRIX))
      b = nspg_boxed_get(nsp_b, graphene_matrix_t);
  else {
      Scierror( "Error: b should be a graphene_matrix_t\n");
      return RET_BUG;
  }
  ret =graphene_matrix_near(NSP_GBOXED_GET(self, graphene_matrix_t),b,epsilon);
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

#line 390 "codegen-4.0/graphene.override"
#line 391 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_matrix_normalize(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  NspObject *nsp_o = NULL;
  graphene_matrix_t p_res;
  CheckLhs(0,1);
  CheckRhs(0,0);
  graphene_matrix_normalize(NSP_GBOXED_GET(self, graphene_matrix_t), &p_res);
  nsp_type_graphene_matrix_t = new_type_graphene_matrix_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_MATRIX,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_matrix_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 2388 "graphene.c"


#line 408 "codegen-4.0/graphene.override"
#line 409 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_matrix_perspective(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {s_double, t_end};
  NspObject *nsp_o = NULL;
  double p_depth;
  graphene_matrix_t p_res;
  CheckLhs(0,1);
  if ( GetArgs(stack,rhs,opt,T,&p_depth) == FAIL) return RET_BUG;
  graphene_matrix_perspective(NSP_GBOXED_GET(self, graphene_matrix_t), p_depth, &p_res);
  nsp_type_graphene_matrix_t = new_type_graphene_matrix_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_MATRIX,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_matrix_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 2410 "graphene.c"


static int _wrap_graphene_matrix_print(Nspgraphene_matrix_t *self,Stack stack,int rhs,int opt,int lhs)
{
  CheckRhs(0,0);
  graphene_matrix_print(NSP_GBOXED_GET(self, graphene_matrix_t));
  return 0;
}

#line 428 "codegen-4.0/graphene.override"
#line 429 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_matrix_project_point(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check, t_end};
  NspObject *nsp_o = NULL;
  NspGBoxed *p_p;
  graphene_point_t p_res;
  CheckLhs(0,1);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_graphene_point_t, &p_p) == FAIL) return RET_BUG;
  graphene_matrix_project_point(NSP_GBOXED_GET(self, graphene_matrix_t), NSP_GBOXED_GET(p_p, graphene_point_t), &p_res);
  nsp_type_graphene_point_t = new_type_graphene_point_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_POINT,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_point_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 2439 "graphene.c"


#line 448 "codegen-4.0/graphene.override"
#line 449 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_matrix_project_rect(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check, t_end};
  NspObject *nsp_o = NULL;
  NspGBoxed *p_r;
  graphene_quad_t p_res;
  CheckLhs(0,1);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_graphene_rect_t, &p_r) == FAIL) return RET_BUG;
  graphene_matrix_project_rect(NSP_GBOXED_GET(self, graphene_matrix_t), NSP_GBOXED_GET(p_r, graphene_rect_t), &p_res);
  nsp_type_graphene_quad_t = new_type_graphene_quad_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_QUAD,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_quad_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 2461 "graphene.c"


#line 468 "codegen-4.0/graphene.override"
#line 469 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_matrix_project_rect_bounds(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check, t_end};
  NspObject *nsp_o = NULL;
  NspGBoxed *p_r;
  graphene_rect_t p_res;
  CheckLhs(0,1);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_graphene_rect_t, &p_r) == FAIL) return RET_BUG;
  graphene_matrix_project_rect_bounds(NSP_GBOXED_GET(self, graphene_matrix_t), NSP_GBOXED_GET(p_r, graphene_rect_t), &p_res);
  nsp_type_graphene_rect_t = new_type_graphene_rect_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_RECT,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_rect_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 2483 "graphene.c"


static int _wrap_graphene_matrix_rotate(Nspgraphene_matrix_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_double,obj, t_end};
  double angle;
  graphene_vec3_t *axis = NULL;
  NspObject *nsp_axis = NULL;
  if ( GetArgs(stack,rhs,opt,T,&angle, &nsp_axis) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_axis, GRAPHENE_TYPE_VEC3))
      axis = nspg_boxed_get(nsp_axis, graphene_vec3_t);
  else {
      Scierror( "Error: axis should be a graphene_vec3_t\n");
      return RET_BUG;
  }
  graphene_matrix_rotate(NSP_GBOXED_GET(self, graphene_matrix_t),angle,axis);
  return 0;
}

static int _wrap_graphene_matrix_rotate_euler(Nspgraphene_matrix_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  graphene_euler_t *e = NULL;
  NspObject *nsp_e = NULL;
  if ( GetArgs(stack,rhs,opt,T,&nsp_e) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_e, GRAPHENE_TYPE_EULER))
      e = nspg_boxed_get(nsp_e, graphene_euler_t);
  else {
      Scierror( "Error: e should be a graphene_euler_t\n");
      return RET_BUG;
  }
  graphene_matrix_rotate_euler(NSP_GBOXED_GET(self, graphene_matrix_t),e);
  return 0;
}

static int _wrap_graphene_matrix_rotate_quaternion(Nspgraphene_matrix_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  graphene_quaternion_t *q = NULL;
  NspObject *nsp_q = NULL;
  if ( GetArgs(stack,rhs,opt,T,&nsp_q) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_q, GRAPHENE_TYPE_QUATERNION))
      q = nspg_boxed_get(nsp_q, graphene_quaternion_t);
  else {
      Scierror( "Error: q should be a graphene_quaternion_t\n");
      return RET_BUG;
  }
  graphene_matrix_rotate_quaternion(NSP_GBOXED_GET(self, graphene_matrix_t),q);
  return 0;
}

static int _wrap_graphene_matrix_rotate_x(Nspgraphene_matrix_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_double, t_end};
  double angle;
  if ( GetArgs(stack,rhs,opt,T,&angle) == FAIL) return RET_BUG;
  graphene_matrix_rotate_x(NSP_GBOXED_GET(self, graphene_matrix_t),angle);
  return 0;
}

static int _wrap_graphene_matrix_rotate_y(Nspgraphene_matrix_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_double, t_end};
  double angle;
  if ( GetArgs(stack,rhs,opt,T,&angle) == FAIL) return RET_BUG;
  graphene_matrix_rotate_y(NSP_GBOXED_GET(self, graphene_matrix_t),angle);
  return 0;
}

static int _wrap_graphene_matrix_rotate_z(Nspgraphene_matrix_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_double, t_end};
  double angle;
  if ( GetArgs(stack,rhs,opt,T,&angle) == FAIL) return RET_BUG;
  graphene_matrix_rotate_z(NSP_GBOXED_GET(self, graphene_matrix_t),angle);
  return 0;
}

static int _wrap_graphene_matrix_scale(Nspgraphene_matrix_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_double,s_double,s_double, t_end};
  double factor_x, factor_y, factor_z;
  if ( GetArgs(stack,rhs,opt,T,&factor_x, &factor_y, &factor_z) == FAIL) return RET_BUG;
  graphene_matrix_scale(NSP_GBOXED_GET(self, graphene_matrix_t),factor_x,factor_y,factor_z);
  return 0;
}

static int _wrap_graphene_matrix_skew_xy(Nspgraphene_matrix_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_double, t_end};
  double factor;
  if ( GetArgs(stack,rhs,opt,T,&factor) == FAIL) return RET_BUG;
  graphene_matrix_skew_xy(NSP_GBOXED_GET(self, graphene_matrix_t),factor);
  return 0;
}

static int _wrap_graphene_matrix_skew_xz(Nspgraphene_matrix_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_double, t_end};
  double factor;
  if ( GetArgs(stack,rhs,opt,T,&factor) == FAIL) return RET_BUG;
  graphene_matrix_skew_xz(NSP_GBOXED_GET(self, graphene_matrix_t),factor);
  return 0;
}

static int _wrap_graphene_matrix_skew_yz(Nspgraphene_matrix_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_double, t_end};
  double factor;
  if ( GetArgs(stack,rhs,opt,T,&factor) == FAIL) return RET_BUG;
  graphene_matrix_skew_yz(NSP_GBOXED_GET(self, graphene_matrix_t),factor);
  return 0;
}

#line 488 "codegen-4.0/graphene.override"
#line 489 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_matrix_to_2d(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  double p_xx = 0;
  double p_yx = 0;
  double p_xy = 0;
  double p_yy = 0;
  double p_x_0 = 0;
  double p_y_0 = 0;
  bool ret;
  CheckLhs(0,7);
  CheckRhs(0,0);
  ret = graphene_matrix_to_2d(NSP_GBOXED_GET(self, graphene_matrix_t), &p_xx, &p_yx, &p_xy, &p_yy, &p_x_0, &p_y_0);
  if ( nsp_move_boolean(stack,1,ret) == FAIL) return RET_BUG;
  if ( lhs >= 2 )
    {
    if ( nsp_move_double(stack,2,(double) p_xx) == FAIL) return RET_BUG;
    }
  if ( lhs >= 3 )
    {
    if ( nsp_move_double(stack,3,(double) p_yx) == FAIL) return RET_BUG;
    }
  if ( lhs >= 4 )
    {
    if ( nsp_move_double(stack,4,(double) p_xy) == FAIL) return RET_BUG;
    }
  if ( lhs >= 5 )
    {
    if ( nsp_move_double(stack,5,(double) p_yy) == FAIL) return RET_BUG;
    }
  if ( lhs >= 6 )
    {
    if ( nsp_move_double(stack,6,(double) p_x_0) == FAIL) return RET_BUG;
    }
  if ( lhs >= 7 )
    {
    if ( nsp_move_double(stack,7,(double) p_y_0) == FAIL) return RET_BUG;
    }
  return Max(lhs,1);
}

#line 2642 "graphene.c"


#line 533 "codegen-4.0/graphene.override"
#line 534 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_matrix_transform_bounds(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check, t_end};
  NspObject *nsp_o = NULL;
  NspGBoxed *p_r;
  graphene_rect_t p_res;
  CheckLhs(0,1);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_graphene_rect_t, &p_r) == FAIL) return RET_BUG;
  graphene_matrix_transform_bounds(NSP_GBOXED_GET(self, graphene_matrix_t), NSP_GBOXED_GET(p_r, graphene_rect_t), &p_res);
  nsp_type_graphene_rect_t = new_type_graphene_rect_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_RECT,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_rect_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 2664 "graphene.c"


#line 553 "codegen-4.0/graphene.override"
#line 554 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_matrix_transform_box(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check, t_end};
  NspObject *nsp_o = NULL;
  NspGBoxed *p_b;
  graphene_box_t p_res;
  CheckLhs(0,1);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_graphene_box_t, &p_b) == FAIL) return RET_BUG;
  graphene_matrix_transform_box(NSP_GBOXED_GET(self, graphene_matrix_t), NSP_GBOXED_GET(p_b, graphene_box_t), &p_res);
  nsp_type_graphene_box_t = new_type_graphene_box_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_BOX,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_box_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 2686 "graphene.c"


#line 573 "codegen-4.0/graphene.override"
#line 574 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_matrix_transform_point(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check, t_end};
  NspObject *nsp_o = NULL;
  NspGBoxed *p_p;
  graphene_point_t p_res;
  CheckLhs(0,1);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_graphene_point_t, &p_p) == FAIL) return RET_BUG;
  graphene_matrix_transform_point(NSP_GBOXED_GET(self, graphene_matrix_t), NSP_GBOXED_GET(p_p, graphene_point_t), &p_res);
  nsp_type_graphene_point_t = new_type_graphene_point_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_POINT,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_point_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 2708 "graphene.c"


#line 593 "codegen-4.0/graphene.override"
#line 594 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_matrix_transform_point3d(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check, t_end};
  NspObject *nsp_o = NULL;
  NspGBoxed *p_p;
  graphene_point3d_t p_res;
  CheckLhs(0,1);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_graphene_point3d_t, &p_p) == FAIL) return RET_BUG;
  graphene_matrix_transform_point3d(NSP_GBOXED_GET(self, graphene_matrix_t), NSP_GBOXED_GET(p_p, graphene_point3d_t), &p_res);
  nsp_type_graphene_point3d_t = new_type_graphene_point3d_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_POINT3D,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_point3d_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 2730 "graphene.c"


#line 613 "codegen-4.0/graphene.override"
#line 614 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_matrix_transform_ray(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check, t_end};
  NspObject *nsp_o = NULL;
  NspGBoxed *p_r;
  graphene_ray_t p_res;
  CheckLhs(0,1);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_graphene_ray_t, &p_r) == FAIL) return RET_BUG;
  graphene_matrix_transform_ray(NSP_GBOXED_GET(self, graphene_matrix_t), NSP_GBOXED_GET(p_r, graphene_ray_t), &p_res);
  nsp_type_graphene_ray_t = new_type_graphene_ray_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_RAY,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_ray_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 2752 "graphene.c"


#line 633 "codegen-4.0/graphene.override"
#line 634 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_matrix_transform_rect(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check, t_end};
  NspObject *nsp_o = NULL;
  NspGBoxed *p_r;
  graphene_quad_t p_res;
  CheckLhs(0,1);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_graphene_rect_t, &p_r) == FAIL) return RET_BUG;
  graphene_matrix_transform_rect(NSP_GBOXED_GET(self, graphene_matrix_t), NSP_GBOXED_GET(p_r, graphene_rect_t), &p_res);
  nsp_type_graphene_quad_t = new_type_graphene_quad_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_QUAD,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_quad_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 2774 "graphene.c"


#line 653 "codegen-4.0/graphene.override"
#line 654 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_matrix_transform_sphere(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check, t_end};
  NspObject *nsp_o = NULL;
  NspGBoxed *p_s;
  graphene_sphere_t p_res;
  CheckLhs(0,1);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_graphene_sphere_t, &p_s) == FAIL) return RET_BUG;
  graphene_matrix_transform_sphere(NSP_GBOXED_GET(self, graphene_matrix_t), NSP_GBOXED_GET(p_s, graphene_sphere_t), &p_res);
  nsp_type_graphene_sphere_t = new_type_graphene_sphere_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_SPHERE,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_sphere_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 2796 "graphene.c"


#line 673 "codegen-4.0/graphene.override"
#line 674 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_matrix_transform_vec3(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check, t_end};
  NspObject *nsp_o = NULL;
  NspGBoxed *p_v;
  graphene_vec3_t p_res;
  CheckLhs(0,1);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_graphene_vec3_t, &p_v) == FAIL) return RET_BUG;
  graphene_matrix_transform_vec3(NSP_GBOXED_GET(self, graphene_matrix_t), NSP_GBOXED_GET(p_v, graphene_vec3_t), &p_res);
  nsp_type_graphene_vec3_t = new_type_graphene_vec3_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC3,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_vec3_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 2818 "graphene.c"


#line 693 "codegen-4.0/graphene.override"
#line 694 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_matrix_transform_vec4(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check, t_end};
  NspObject *nsp_o = NULL;
  NspGBoxed *p_v;
  graphene_vec4_t p_res;
  CheckLhs(0,1);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_graphene_vec4_t, &p_v) == FAIL) return RET_BUG;
  graphene_matrix_transform_vec4(NSP_GBOXED_GET(self, graphene_matrix_t), NSP_GBOXED_GET(p_v, graphene_vec4_t), &p_res);
  nsp_type_graphene_vec4_t = new_type_graphene_vec4_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC4,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_vec4_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 2840 "graphene.c"


static int _wrap_graphene_matrix_translate(Nspgraphene_matrix_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  graphene_point3d_t *pos = NULL;
  NspObject *nsp_pos = NULL;
  if ( GetArgs(stack,rhs,opt,T,&nsp_pos) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_pos, GRAPHENE_TYPE_POINT3D))
      pos = nspg_boxed_get(nsp_pos, graphene_point3d_t);
  else {
      Scierror( "Error: pos should be a graphene_point3d_t\n");
      return RET_BUG;
  }
  graphene_matrix_translate(NSP_GBOXED_GET(self, graphene_matrix_t),pos);
  return 0;
}

#line 713 "codegen-4.0/graphene.override"
#line 714 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_matrix_transpose(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  NspObject *nsp_o = NULL;
  graphene_matrix_t p_res;
  CheckLhs(0,1);
  CheckRhs(0,0);
  graphene_matrix_transpose(NSP_GBOXED_GET(self, graphene_matrix_t), &p_res);
  nsp_type_graphene_matrix_t = new_type_graphene_matrix_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_MATRIX,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_matrix_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 2876 "graphene.c"


#line 731 "codegen-4.0/graphene.override"
#line 732 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_matrix_unproject_point3d(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check,obj_check, t_end};
  NspObject *nsp_o = NULL;
  NspGBoxed *p_modelview;
  NspGBoxed *p_point;
  graphene_point3d_t p_res;
  CheckLhs(0,1);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_graphene_matrix_t, &p_modelview, &nsp_type_graphene_point3d_t, &p_point) == FAIL) return RET_BUG;
  graphene_matrix_unproject_point3d(NSP_GBOXED_GET(self, graphene_matrix_t), NSP_GBOXED_GET(p_modelview, graphene_matrix_t), NSP_GBOXED_GET(p_point, graphene_point3d_t), &p_res);
  nsp_type_graphene_point3d_t = new_type_graphene_point3d_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_POINT3D,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_point3d_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 2899 "graphene.c"


#line 752 "codegen-4.0/graphene.override"
#line 753 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_matrix_untransform_bounds(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check,obj_check, t_end};
  NspObject *nsp_o = NULL;
  NspGBoxed *p_r;
  NspGBoxed *p_bounds;
  graphene_rect_t p_res;
  CheckLhs(0,1);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_graphene_rect_t, &p_r, &nsp_type_graphene_rect_t, &p_bounds) == FAIL) return RET_BUG;
  graphene_matrix_untransform_bounds(NSP_GBOXED_GET(self, graphene_matrix_t), NSP_GBOXED_GET(p_r, graphene_rect_t), NSP_GBOXED_GET(p_bounds, graphene_rect_t), &p_res);
  nsp_type_graphene_rect_t = new_type_graphene_rect_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_RECT,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_rect_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 2922 "graphene.c"


#line 773 "codegen-4.0/graphene.override"
#line 774 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_matrix_untransform_point(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check,obj_check, t_end};
  NspObject *nsp_o = NULL;
  NspGBoxed *p_p;
  NspGBoxed *p_bounds;
  graphene_point_t p_res;
  bool ret;
  CheckLhs(0,2);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_graphene_point_t, &p_p, &nsp_type_graphene_rect_t, &p_bounds) == FAIL) return RET_BUG;
  ret = graphene_matrix_untransform_point(NSP_GBOXED_GET(self, graphene_matrix_t), NSP_GBOXED_GET(p_p, graphene_point_t), NSP_GBOXED_GET(p_bounds, graphene_rect_t), &p_res);
  if ( nsp_move_boolean(stack,1,ret) == FAIL) return RET_BUG;
  if ( lhs >= 2 )
    {
    nsp_type_graphene_point_t = new_type_graphene_point_t(T_BASE);
    if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_POINT,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_point_t)) == NULL) return RET_BUG;
    MoveObj(stack,2,nsp_o);
    }
  return Max(lhs,1);
}

#line 2950 "graphene.c"


static NspMethods graphene_matrix_t_methods[] = {
  {"decompose",(nsp_method *) _wrap_graphene_matrix_decompose},
  {"determinant",(nsp_method *) _wrap_graphene_matrix_determinant},
  {"equal",(nsp_method *) _wrap_graphene_matrix_equal},
  {"equal_fast",(nsp_method *) _wrap_graphene_matrix_equal_fast},
  {"get_row",(nsp_method *) _wrap_graphene_matrix_get_row},
  {"get_value",(nsp_method *) _wrap_graphene_matrix_get_value},
  {"get_x_scale",(nsp_method *) _wrap_graphene_matrix_get_x_scale},
  {"get_x_translation",(nsp_method *) _wrap_graphene_matrix_get_x_translation},
  {"get_y_scale",(nsp_method *) _wrap_graphene_matrix_get_y_scale},
  {"get_y_translation",(nsp_method *) _wrap_graphene_matrix_get_y_translation},
  {"get_z_scale",(nsp_method *) _wrap_graphene_matrix_get_z_scale},
  {"get_z_translation",(nsp_method *) _wrap_graphene_matrix_get_z_translation},
  {"init_from_2d",(nsp_method *) _wrap_graphene_matrix_init_from_2d},
  {"init_from_matrix",(nsp_method *) _wrap_graphene_matrix_init_from_matrix},
  {"init_from_vec4",(nsp_method *) _wrap_graphene_matrix_init_from_vec4},
  {"init_frustum",(nsp_method *) _wrap_graphene_matrix_init_frustum},
  {"init_identity",(nsp_method *) _wrap_graphene_matrix_init_identity},
  {"init_look_at",(nsp_method *) _wrap_graphene_matrix_init_look_at},
  {"init_ortho",(nsp_method *) _wrap_graphene_matrix_init_ortho},
  {"init_perspective",(nsp_method *) _wrap_graphene_matrix_init_perspective},
  {"init_rotate",(nsp_method *) _wrap_graphene_matrix_init_rotate},
  {"init_scale",(nsp_method *) _wrap_graphene_matrix_init_scale},
  {"init_skew",(nsp_method *) _wrap_graphene_matrix_init_skew},
  {"init_translate",(nsp_method *) _wrap_graphene_matrix_init_translate},
  {"interpolate",(nsp_method *) _wrap_graphene_matrix_interpolate},
  {"inverse",(nsp_method *) _wrap_graphene_matrix_inverse},
  {"is_2d",(nsp_method *) _wrap_graphene_matrix_is_2d},
  {"is_backface_visible",(nsp_method *) _wrap_graphene_matrix_is_backface_visible},
  {"is_identity",(nsp_method *) _wrap_graphene_matrix_is_identity},
  {"is_singular",(nsp_method *) _wrap_graphene_matrix_is_singular},
  {"multiply",(nsp_method *) _wrap_graphene_matrix_multiply},
  {"near",(nsp_method *) _wrap_graphene_matrix_near},
  {"normalize",(nsp_method *) _wrap_graphene_matrix_normalize},
  {"perspective",(nsp_method *) _wrap_graphene_matrix_perspective},
  {"print",(nsp_method *) _wrap_graphene_matrix_print},
  {"project_point",(nsp_method *) _wrap_graphene_matrix_project_point},
  {"project_rect",(nsp_method *) _wrap_graphene_matrix_project_rect},
  {"project_rect_bounds",(nsp_method *) _wrap_graphene_matrix_project_rect_bounds},
  {"rotate",(nsp_method *) _wrap_graphene_matrix_rotate},
  {"rotate_euler",(nsp_method *) _wrap_graphene_matrix_rotate_euler},
  {"rotate_quaternion",(nsp_method *) _wrap_graphene_matrix_rotate_quaternion},
  {"rotate_x",(nsp_method *) _wrap_graphene_matrix_rotate_x},
  {"rotate_y",(nsp_method *) _wrap_graphene_matrix_rotate_y},
  {"rotate_z",(nsp_method *) _wrap_graphene_matrix_rotate_z},
  {"scale",(nsp_method *) _wrap_graphene_matrix_scale},
  {"skew_xy",(nsp_method *) _wrap_graphene_matrix_skew_xy},
  {"skew_xz",(nsp_method *) _wrap_graphene_matrix_skew_xz},
  {"skew_yz",(nsp_method *) _wrap_graphene_matrix_skew_yz},
  {"to_2d",(nsp_method *) _wrap_graphene_matrix_to_2d},
  {"transform_bounds",(nsp_method *) _wrap_graphene_matrix_transform_bounds},
  {"transform_box",(nsp_method *) _wrap_graphene_matrix_transform_box},
  {"transform_point",(nsp_method *) _wrap_graphene_matrix_transform_point},
  {"transform_point3d",(nsp_method *) _wrap_graphene_matrix_transform_point3d},
  {"transform_ray",(nsp_method *) _wrap_graphene_matrix_transform_ray},
  {"transform_rect",(nsp_method *) _wrap_graphene_matrix_transform_rect},
  {"transform_sphere",(nsp_method *) _wrap_graphene_matrix_transform_sphere},
  {"transform_vec3",(nsp_method *) _wrap_graphene_matrix_transform_vec3},
  {"transform_vec4",(nsp_method *) _wrap_graphene_matrix_transform_vec4},
  {"translate",(nsp_method *) _wrap_graphene_matrix_translate},
  {"transpose",(nsp_method *) _wrap_graphene_matrix_transpose},
  {"unproject_point3d",(nsp_method *) _wrap_graphene_matrix_unproject_point3d},
  {"untransform_bounds",(nsp_method *) _wrap_graphene_matrix_untransform_bounds},
  {"untransform_point",(nsp_method *) _wrap_graphene_matrix_untransform_point},
  { NULL, NULL}
};

static NspMethods *graphene_matrix_t_get_methods(void) { return graphene_matrix_t_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab graphene_matrix_t_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------Nspgraphene_plane_t ----------- */


#define  Nspgraphene_plane_t_Private 
#include <nsp/objects.h>
#include <nsp/gtk/graphene_plane_t.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * Nspgraphene_plane_t inherits from GBoxed 
 */

int nsp_type_graphene_plane_t_id=0;
NspTypegraphene_plane_t *nsp_type_graphene_plane_t=NULL;

/*
 * Type object for Nspgraphene_plane_t 
 * all the instance of NspTypegraphene_plane_t share the same id. 
 * nsp_type_graphene_plane_t: is an instance of NspTypegraphene_plane_t 
 *    used for objects of Nspgraphene_plane_t type (i.e built with new_graphene_plane_t) 
 * other instances are used for derived classes 
 */
NspTypegraphene_plane_t *new_type_graphene_plane_t(type_mode mode)
{
  NspTypegraphene_plane_t *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_graphene_plane_t != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_graphene_plane_t;
    }
  if (( type =  malloc(sizeof(NspTypeGBoxed))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gboxed(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = graphene_plane_t_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = graphene_plane_t_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_graphene_plane_t;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for graphene_plane_t */ 

  top->s_type =  (s_type_func *) nsp_graphene_plane_t_type_as_string;
  top->sh_type = (sh_type_func *) nsp_graphene_plane_t_type_short_string;
  /* top->create = (create_func*) int_graphene_plane_t_create;*/

  /* specific methods for graphene_plane_t */

  type->init = (init_func *) init_graphene_plane_t;

  /* 
   * Nspgraphene_plane_t interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_graphene_plane_t_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypegraphene_plane_t called nsp_type_graphene_plane_t
       */
      type->id =  nsp_type_graphene_plane_t_id = nsp_new_type_id();
      nsp_type_graphene_plane_t = type;
      if ( nsp_register_type(nsp_type_graphene_plane_t) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_graphene_plane_t, GRAPHENE_TYPE_PLANE);
      return ( mode == T_BASE ) ? type : new_type_graphene_plane_t(mode);
    }
  else 
    {
      type->id = nsp_type_graphene_plane_t_id;
      return type;
    }
}

/*
 * initialize Nspgraphene_plane_t instances 
 * locally and by calling initializer on parent class 
 */

static int init_graphene_plane_t(Nspgraphene_plane_t *Obj,NspTypegraphene_plane_t *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of Nspgraphene_plane_t 
 */

Nspgraphene_plane_t *new_graphene_plane_t() 
{
  Nspgraphene_plane_t *loc;
  /* type must exists */
  nsp_type_graphene_plane_t = new_type_graphene_plane_t(T_BASE);
  if ( (loc = malloc(sizeof(Nspgraphene_plane_t)))== NULLGRAPHENE_PLANE_T) return loc;
  /* initialize object */
  if ( init_graphene_plane_t(loc,nsp_type_graphene_plane_t) == FAIL) return NULLGRAPHENE_PLANE_T;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for Nspgraphene_plane_t 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char graphene_plane_t_type_name[]="graphene_plane_t";
static char graphene_plane_t_short_type_name[]="graphene_plane_t";

static char *nsp_graphene_plane_t_type_as_string(void)
{
  return(graphene_plane_t_type_name);
}

static char *nsp_graphene_plane_t_type_short_string(NspObject *v)
{
  return(graphene_plane_t_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for Nspgraphene_plane_t objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

Nspgraphene_plane_t   *nsp_graphene_plane_t_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_graphene_plane_t_id)  == TRUE  ) return ((Nspgraphene_plane_t *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_graphene_plane_t));
  return NULL;
}

int Isgraphene_plane_tObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_graphene_plane_t_id);
}

int Isgraphene_plane_t(NspObject *O)
{
  return nsp_object_type(O,nsp_type_graphene_plane_t_id);
}

Nspgraphene_plane_t  *Getgraphene_plane_tCopy(Stack stack, int i)
{
  if (  Getgraphene_plane_t(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

Nspgraphene_plane_t  *Getgraphene_plane_t(Stack stack, int i)
{
  Nspgraphene_plane_t *M;
  if (( M = nsp_graphene_plane_t_object(NthObj(i))) == NULLGRAPHENE_PLANE_T)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for boxed 
 */

Nspgraphene_plane_t *graphene_plane_t_copy(Nspgraphene_plane_t *self)
{
  return gboxed_create(NVOID,((NspGBoxed *) self)->gtype,((NspGBoxed *) self)->boxed, TRUE, TRUE,
                              (NspTypeBase *) nsp_type_graphene_plane_t);
}

/*-------------------------------------------------------------------
 * wrappers for the graphene_plane_t
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int
_wrap_graphene_plane_alloc (Stack stack, int rhs, int opt, int lhs)
{
  GObject *ret; NspObject *nsp_ret;
  CheckRhs(0,0);
  if ((ret = (GObject *)graphene_plane_alloc())== NULL) return RET_BUG;

  nsp_type_graphene_plane_t = new_type_graphene_plane_t(T_BASE);
  nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_PLANE, ret,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_plane_t);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_graphene_plane_distance(Nspgraphene_plane_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  graphene_point3d_t *point = NULL;
  NspObject *nsp_point = NULL;
  double ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_point) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_point, GRAPHENE_TYPE_POINT3D))
      point = nspg_boxed_get(nsp_point, graphene_point3d_t);
  else {
      Scierror( "Error: point should be a graphene_point3d_t\n");
      return RET_BUG;
  }
  ret =graphene_plane_distance(NSP_GBOXED_GET(self, graphene_plane_t),point);
  if ( nsp_move_double(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_graphene_plane_equal(Nspgraphene_plane_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  graphene_plane_t *b = NULL;
  NspObject *nsp_b = NULL;
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_b) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_b, GRAPHENE_TYPE_PLANE))
      b = nspg_boxed_get(nsp_b, graphene_plane_t);
  else {
      Scierror( "Error: b should be a graphene_plane_t\n");
      return RET_BUG;
  }
  ret =graphene_plane_equal(NSP_GBOXED_GET(self, graphene_plane_t),b);
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_graphene_plane_get_constant(Nspgraphene_plane_t *self,Stack stack,int rhs,int opt,int lhs)
{
  double ret;
  CheckRhs(0,0);
  ret =graphene_plane_get_constant(NSP_GBOXED_GET(self, graphene_plane_t));
  if ( nsp_move_double(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

#line 799 "codegen-4.0/graphene.override"
#line 800 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_plane_get_normal(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  NspObject *nsp_o = NULL;
  graphene_vec3_t p_normal;
  CheckLhs(0,1);
  CheckRhs(0,0);
  graphene_plane_get_normal(NSP_GBOXED_GET(self, graphene_plane_t), &p_normal);
  nsp_type_graphene_vec3_t = new_type_graphene_vec3_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC3,&p_normal,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_vec3_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 3295 "graphene.c"


static int _wrap_graphene_plane_init(Nspgraphene_plane_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj,s_double, t_end};
  graphene_vec3_t *normal = NULL;
  NspObject *nsp_normal = NULL, *nsp_ret;
  double constant;
  graphene_plane_t *ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_normal, &constant) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_normal, GRAPHENE_TYPE_VEC3))
      normal = nspg_boxed_get(nsp_normal, graphene_vec3_t);
  else {
      Scierror( "Error: normal should be a graphene_vec3_t\n");
      return RET_BUG;
  }
  ret =graphene_plane_init(NSP_GBOXED_GET(self, graphene_plane_t),normal,constant);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_PLANE, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_plane_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_graphene_plane_init_from_plane(Nspgraphene_plane_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  graphene_plane_t *src = NULL, *ret;
  NspObject *nsp_src = NULL, *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_src) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_src, GRAPHENE_TYPE_PLANE))
      src = nspg_boxed_get(nsp_src, graphene_plane_t);
  else {
      Scierror( "Error: src should be a graphene_plane_t\n");
      return RET_BUG;
  }
  ret =graphene_plane_init_from_plane(NSP_GBOXED_GET(self, graphene_plane_t),src);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_PLANE, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_plane_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_graphene_plane_init_from_point(Nspgraphene_plane_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj,obj, t_end};
  graphene_vec3_t *normal = NULL;
  NspObject *nsp_normal = NULL, *nsp_point = NULL, *nsp_ret;
  graphene_point3d_t *point = NULL;
  graphene_plane_t *ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_normal, &nsp_point) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_normal, GRAPHENE_TYPE_VEC3))
      normal = nspg_boxed_get(nsp_normal, graphene_vec3_t);
  else {
      Scierror( "Error: normal should be a graphene_vec3_t\n");
      return RET_BUG;
  }
  if (nspg_boxed_check(nsp_point, GRAPHENE_TYPE_POINT3D))
      point = nspg_boxed_get(nsp_point, graphene_point3d_t);
  else {
      Scierror( "Error: point should be a graphene_point3d_t\n");
      return RET_BUG;
  }
  ret =graphene_plane_init_from_point(NSP_GBOXED_GET(self, graphene_plane_t),normal,point);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_PLANE, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_plane_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_graphene_plane_init_from_points(Nspgraphene_plane_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj,obj,obj, t_end};
  graphene_point3d_t *a = NULL, *b = NULL, *c = NULL;
  NspObject *nsp_a = NULL, *nsp_b = NULL, *nsp_c = NULL, *nsp_ret;
  graphene_plane_t *ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_a, &nsp_b, &nsp_c) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_a, GRAPHENE_TYPE_POINT3D))
      a = nspg_boxed_get(nsp_a, graphene_point3d_t);
  else {
      Scierror( "Error: a should be a graphene_point3d_t\n");
      return RET_BUG;
  }
  if (nspg_boxed_check(nsp_b, GRAPHENE_TYPE_POINT3D))
      b = nspg_boxed_get(nsp_b, graphene_point3d_t);
  else {
      Scierror( "Error: b should be a graphene_point3d_t\n");
      return RET_BUG;
  }
  if (nspg_boxed_check(nsp_c, GRAPHENE_TYPE_POINT3D))
      c = nspg_boxed_get(nsp_c, graphene_point3d_t);
  else {
      Scierror( "Error: c should be a graphene_point3d_t\n");
      return RET_BUG;
  }
  ret =graphene_plane_init_from_points(NSP_GBOXED_GET(self, graphene_plane_t),a,b,c);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_PLANE, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_plane_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_graphene_plane_init_from_vec4(Nspgraphene_plane_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  graphene_vec4_t *src = NULL;
  NspObject *nsp_src = NULL, *nsp_ret;
  graphene_plane_t *ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_src) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_src, GRAPHENE_TYPE_VEC4))
      src = nspg_boxed_get(nsp_src, graphene_vec4_t);
  else {
      Scierror( "Error: src should be a graphene_vec4_t\n");
      return RET_BUG;
  }
  ret =graphene_plane_init_from_vec4(NSP_GBOXED_GET(self, graphene_plane_t),src);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_PLANE, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_plane_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

#line 817 "codegen-4.0/graphene.override"
#line 818 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_plane_negate(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  NspObject *nsp_o = NULL;
  graphene_plane_t p_res;
  CheckLhs(0,1);
  CheckRhs(0,0);
  graphene_plane_negate(NSP_GBOXED_GET(self, graphene_plane_t), &p_res);
  nsp_type_graphene_plane_t = new_type_graphene_plane_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_PLANE,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_plane_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 3439 "graphene.c"


#line 835 "codegen-4.0/graphene.override"
#line 836 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_plane_normalize(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  NspObject *nsp_o = NULL;
  graphene_plane_t p_res;
  CheckLhs(0,1);
  CheckRhs(0,0);
  graphene_plane_normalize(NSP_GBOXED_GET(self, graphene_plane_t), &p_res);
  nsp_type_graphene_plane_t = new_type_graphene_plane_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_PLANE,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_plane_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 3459 "graphene.c"


#line 853 "codegen-4.0/graphene.override"
#line 854 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_plane_transform(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check,obj_check, t_end};
  NspObject *nsp_o = NULL;
  NspGBoxed *p_matrix;
  NspGBoxed *p_normal_matrix;
  graphene_plane_t p_res;
  CheckLhs(0,1);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_graphene_matrix_t, &p_matrix, &nsp_type_graphene_matrix_t, &p_normal_matrix) == FAIL) return RET_BUG;
  graphene_plane_transform(NSP_GBOXED_GET(self, graphene_plane_t), NSP_GBOXED_GET(p_matrix, graphene_matrix_t), NSP_GBOXED_GET(p_normal_matrix, graphene_matrix_t), &p_res);
  nsp_type_graphene_plane_t = new_type_graphene_plane_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_PLANE,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_plane_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 3482 "graphene.c"


static NspMethods graphene_plane_t_methods[] = {
  {"distance",(nsp_method *) _wrap_graphene_plane_distance},
  {"equal",(nsp_method *) _wrap_graphene_plane_equal},
  {"get_constant",(nsp_method *) _wrap_graphene_plane_get_constant},
  {"get_normal",(nsp_method *) _wrap_graphene_plane_get_normal},
  {"init",(nsp_method *) _wrap_graphene_plane_init},
  {"init_from_plane",(nsp_method *) _wrap_graphene_plane_init_from_plane},
  {"init_from_point",(nsp_method *) _wrap_graphene_plane_init_from_point},
  {"init_from_points",(nsp_method *) _wrap_graphene_plane_init_from_points},
  {"init_from_vec4",(nsp_method *) _wrap_graphene_plane_init_from_vec4},
  {"negate",(nsp_method *) _wrap_graphene_plane_negate},
  {"normalize",(nsp_method *) _wrap_graphene_plane_normalize},
  {"transform",(nsp_method *) _wrap_graphene_plane_transform},
  { NULL, NULL}
};

static NspMethods *graphene_plane_t_get_methods(void) { return graphene_plane_t_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab graphene_plane_t_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------Nspgraphene_point_t ----------- */


#define  Nspgraphene_point_t_Private 
#include <nsp/objects.h>
#include <nsp/gtk/graphene_point_t.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * Nspgraphene_point_t inherits from GBoxed 
 */

int nsp_type_graphene_point_t_id=0;
NspTypegraphene_point_t *nsp_type_graphene_point_t=NULL;

/*
 * Type object for Nspgraphene_point_t 
 * all the instance of NspTypegraphene_point_t share the same id. 
 * nsp_type_graphene_point_t: is an instance of NspTypegraphene_point_t 
 *    used for objects of Nspgraphene_point_t type (i.e built with new_graphene_point_t) 
 * other instances are used for derived classes 
 */
NspTypegraphene_point_t *new_type_graphene_point_t(type_mode mode)
{
  NspTypegraphene_point_t *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_graphene_point_t != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_graphene_point_t;
    }
  if (( type =  malloc(sizeof(NspTypeGBoxed))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gboxed(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = graphene_point_t_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = graphene_point_t_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_graphene_point_t;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for graphene_point_t */ 

  top->s_type =  (s_type_func *) nsp_graphene_point_t_type_as_string;
  top->sh_type = (sh_type_func *) nsp_graphene_point_t_type_short_string;
  /* top->create = (create_func*) int_graphene_point_t_create;*/

  /* specific methods for graphene_point_t */

  type->init = (init_func *) init_graphene_point_t;

  /* 
   * Nspgraphene_point_t interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_graphene_point_t_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypegraphene_point_t called nsp_type_graphene_point_t
       */
      type->id =  nsp_type_graphene_point_t_id = nsp_new_type_id();
      nsp_type_graphene_point_t = type;
      if ( nsp_register_type(nsp_type_graphene_point_t) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_graphene_point_t, GRAPHENE_TYPE_POINT);
      return ( mode == T_BASE ) ? type : new_type_graphene_point_t(mode);
    }
  else 
    {
      type->id = nsp_type_graphene_point_t_id;
      return type;
    }
}

/*
 * initialize Nspgraphene_point_t instances 
 * locally and by calling initializer on parent class 
 */

static int init_graphene_point_t(Nspgraphene_point_t *Obj,NspTypegraphene_point_t *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of Nspgraphene_point_t 
 */

Nspgraphene_point_t *new_graphene_point_t() 
{
  Nspgraphene_point_t *loc;
  /* type must exists */
  nsp_type_graphene_point_t = new_type_graphene_point_t(T_BASE);
  if ( (loc = malloc(sizeof(Nspgraphene_point_t)))== NULLGRAPHENE_POINT_T) return loc;
  /* initialize object */
  if ( init_graphene_point_t(loc,nsp_type_graphene_point_t) == FAIL) return NULLGRAPHENE_POINT_T;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for Nspgraphene_point_t 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char graphene_point_t_type_name[]="graphene_point_t";
static char graphene_point_t_short_type_name[]="graphene_point_t";

static char *nsp_graphene_point_t_type_as_string(void)
{
  return(graphene_point_t_type_name);
}

static char *nsp_graphene_point_t_type_short_string(NspObject *v)
{
  return(graphene_point_t_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for Nspgraphene_point_t objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

Nspgraphene_point_t   *nsp_graphene_point_t_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_graphene_point_t_id)  == TRUE  ) return ((Nspgraphene_point_t *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_graphene_point_t));
  return NULL;
}

int Isgraphene_point_tObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_graphene_point_t_id);
}

int Isgraphene_point_t(NspObject *O)
{
  return nsp_object_type(O,nsp_type_graphene_point_t_id);
}

Nspgraphene_point_t  *Getgraphene_point_tCopy(Stack stack, int i)
{
  if (  Getgraphene_point_t(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

Nspgraphene_point_t  *Getgraphene_point_t(Stack stack, int i)
{
  Nspgraphene_point_t *M;
  if (( M = nsp_graphene_point_t_object(NthObj(i))) == NULLGRAPHENE_POINT_T)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for boxed 
 */

Nspgraphene_point_t *graphene_point_t_copy(Nspgraphene_point_t *self)
{
  return gboxed_create(NVOID,((NspGBoxed *) self)->gtype,((NspGBoxed *) self)->boxed, TRUE, TRUE,
                              (NspTypeBase *) nsp_type_graphene_point_t);
}

/*-------------------------------------------------------------------
 * wrappers for the graphene_point_t
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int
_wrap_graphene_point_alloc (Stack stack, int rhs, int opt, int lhs)
{
  GObject *ret; NspObject *nsp_ret;
  CheckRhs(0,0);
  if ((ret = (GObject *)graphene_point_alloc())== NULL) return RET_BUG;

  nsp_type_graphene_point_t = new_type_graphene_point_t(T_BASE);
  nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_POINT, ret,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_point_t);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

#line 874 "codegen-4.0/graphene.override"
#line 875 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_point_distance(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check, t_end};
  NspGBoxed *p_b;
  float p_d_x = 0;
  float p_d_y = 0;
  float ret;
  CheckLhs(0,3);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_graphene_point_t, &p_b) == FAIL) return RET_BUG;
  ret = graphene_point_distance(NSP_GBOXED_GET(self, graphene_point_t), NSP_GBOXED_GET(p_b, graphene_point_t), &p_d_x, &p_d_y);
  if ( nsp_move_double(stack,1,(double) ret) == FAIL) return RET_BUG;
  if ( lhs >= 2 )
    {
    if ( nsp_move_double(stack,2,(double) p_d_x) == FAIL) return RET_BUG;
    }
  if ( lhs >= 3 )
    {
    if ( nsp_move_double(stack,3,(double) p_d_y) == FAIL) return RET_BUG;
    }
  return Max(lhs,1);
}

#line 3740 "graphene.c"


static int _wrap_graphene_point_equal(Nspgraphene_point_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  graphene_point_t *b = NULL;
  NspObject *nsp_b = NULL;
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_b) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_b, GRAPHENE_TYPE_POINT))
      b = nspg_boxed_get(nsp_b, graphene_point_t);
  else {
      Scierror( "Error: b should be a graphene_point_t\n");
      return RET_BUG;
  }
  ret =graphene_point_equal(NSP_GBOXED_GET(self, graphene_point_t),b);
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_graphene_point_init(Nspgraphene_point_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_double,s_double, t_end};
  double x, y;
  graphene_point_t *ret;
  NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&x, &y) == FAIL) return RET_BUG;
  ret =graphene_point_init(NSP_GBOXED_GET(self, graphene_point_t),x,y);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_POINT, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_point_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_graphene_point_init_from_point(Nspgraphene_point_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  graphene_point_t *src = NULL, *ret;
  NspObject *nsp_src = NULL, *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_src) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_src, GRAPHENE_TYPE_POINT))
      src = nspg_boxed_get(nsp_src, graphene_point_t);
  else {
      Scierror( "Error: src should be a graphene_point_t\n");
      return RET_BUG;
  }
  ret =graphene_point_init_from_point(NSP_GBOXED_GET(self, graphene_point_t),src);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_POINT, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_point_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_graphene_point_init_from_vec2(Nspgraphene_point_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  graphene_vec2_t *src = NULL;
  NspObject *nsp_src = NULL, *nsp_ret;
  graphene_point_t *ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_src) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_src, GRAPHENE_TYPE_VEC2))
      src = nspg_boxed_get(nsp_src, graphene_vec2_t);
  else {
      Scierror( "Error: src should be a graphene_vec2_t\n");
      return RET_BUG;
  }
  ret =graphene_point_init_from_vec2(NSP_GBOXED_GET(self, graphene_point_t),src);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_POINT, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_point_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

#line 901 "codegen-4.0/graphene.override"
#line 902 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_point_interpolate(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check,s_double, t_end};
  NspObject *nsp_o = NULL;
  NspGBoxed *p_b;
  double p_factor;
  graphene_point_t p_res;
  CheckLhs(0,1);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_graphene_point_t, &p_b, &p_factor) == FAIL) return RET_BUG;
  graphene_point_interpolate(NSP_GBOXED_GET(self, graphene_point_t), NSP_GBOXED_GET(p_b, graphene_point_t), p_factor, &p_res);
  nsp_type_graphene_point_t = new_type_graphene_point_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_POINT,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_point_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 3837 "graphene.c"


static int _wrap_graphene_point_near(Nspgraphene_point_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj,s_double, t_end};
  graphene_point_t *b = NULL;
  NspObject *nsp_b = NULL;
  double epsilon;
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_b, &epsilon) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_b, GRAPHENE_TYPE_POINT))
      b = nspg_boxed_get(nsp_b, graphene_point_t);
  else {
      Scierror( "Error: b should be a graphene_point_t\n");
      return RET_BUG;
  }
  ret =graphene_point_near(NSP_GBOXED_GET(self, graphene_point_t),b,epsilon);
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

#line 922 "codegen-4.0/graphene.override"
#line 923 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_point_to_vec2(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  NspObject *nsp_o = NULL;
  graphene_vec2_t p_v;
  CheckLhs(0,1);
  CheckRhs(0,0);
  graphene_point_to_vec2(NSP_GBOXED_GET(self, graphene_point_t), &p_v);
  nsp_type_graphene_vec2_t = new_type_graphene_vec2_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC2,&p_v,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_vec2_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 3876 "graphene.c"


static NspMethods graphene_point_t_methods[] = {
  {"distance",(nsp_method *) _wrap_graphene_point_distance},
  {"equal",(nsp_method *) _wrap_graphene_point_equal},
  {"init",(nsp_method *) _wrap_graphene_point_init},
  {"init_from_point",(nsp_method *) _wrap_graphene_point_init_from_point},
  {"init_from_vec2",(nsp_method *) _wrap_graphene_point_init_from_vec2},
  {"interpolate",(nsp_method *) _wrap_graphene_point_interpolate},
  {"near",(nsp_method *) _wrap_graphene_point_near},
  {"to_vec2",(nsp_method *) _wrap_graphene_point_to_vec2},
  { NULL, NULL}
};

static NspMethods *graphene_point_t_get_methods(void) { return graphene_point_t_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static NspObject *_wrap_graphene_point__get_x(NspObject *self,char *attr)
{
  double ret;
  NspObject *nsp_ret;
  ret = NSP_GBOXED_GET(self, graphene_point_t)->x;
  nsp_ret=nsp_create_object_from_double(NVOID,(double) ret);
  return nsp_ret;
}

static NspObject *_wrap_graphene_point__get_y(NspObject *self,char *attr)
{
  double ret;
  NspObject *nsp_ret;
  ret = NSP_GBOXED_GET(self, graphene_point_t)->y;
  nsp_ret=nsp_create_object_from_double(NVOID,(double) ret);
  return nsp_ret;
}

static AttrTab graphene_point_t_attrs[] = {
  { "x", (attr_get_function * )_wrap_graphene_point__get_x, (attr_set_function * )int_set_failed, (attr_get_object_function * )int_get_object_failed, NULL },
  { "y", (attr_get_function * )_wrap_graphene_point__get_y, (attr_set_function * )int_set_failed, (attr_get_object_function * )int_get_object_failed, NULL },
  { NULL,NULL,NULL,NULL,NULL },
};



/* -----------Nspgraphene_point3d_t ----------- */


#define  Nspgraphene_point3d_t_Private 
#include <nsp/objects.h>
#include <nsp/gtk/graphene_point3d_t.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * Nspgraphene_point3d_t inherits from GBoxed 
 */

int nsp_type_graphene_point3d_t_id=0;
NspTypegraphene_point3d_t *nsp_type_graphene_point3d_t=NULL;

/*
 * Type object for Nspgraphene_point3d_t 
 * all the instance of NspTypegraphene_point3d_t share the same id. 
 * nsp_type_graphene_point3d_t: is an instance of NspTypegraphene_point3d_t 
 *    used for objects of Nspgraphene_point3d_t type (i.e built with new_graphene_point3d_t) 
 * other instances are used for derived classes 
 */
NspTypegraphene_point3d_t *new_type_graphene_point3d_t(type_mode mode)
{
  NspTypegraphene_point3d_t *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_graphene_point3d_t != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_graphene_point3d_t;
    }
  if (( type =  malloc(sizeof(NspTypeGBoxed))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gboxed(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = graphene_point3d_t_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = graphene_point3d_t_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_graphene_point3d_t;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for graphene_point3d_t */ 

  top->s_type =  (s_type_func *) nsp_graphene_point3d_t_type_as_string;
  top->sh_type = (sh_type_func *) nsp_graphene_point3d_t_type_short_string;
  /* top->create = (create_func*) int_graphene_point3d_t_create;*/

  /* specific methods for graphene_point3d_t */

  type->init = (init_func *) init_graphene_point3d_t;

  /* 
   * Nspgraphene_point3d_t interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_graphene_point3d_t_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypegraphene_point3d_t called nsp_type_graphene_point3d_t
       */
      type->id =  nsp_type_graphene_point3d_t_id = nsp_new_type_id();
      nsp_type_graphene_point3d_t = type;
      if ( nsp_register_type(nsp_type_graphene_point3d_t) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_graphene_point3d_t, GRAPHENE_TYPE_POINT3D);
      return ( mode == T_BASE ) ? type : new_type_graphene_point3d_t(mode);
    }
  else 
    {
      type->id = nsp_type_graphene_point3d_t_id;
      return type;
    }
}

/*
 * initialize Nspgraphene_point3d_t instances 
 * locally and by calling initializer on parent class 
 */

static int init_graphene_point3d_t(Nspgraphene_point3d_t *Obj,NspTypegraphene_point3d_t *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of Nspgraphene_point3d_t 
 */

Nspgraphene_point3d_t *new_graphene_point3d_t() 
{
  Nspgraphene_point3d_t *loc;
  /* type must exists */
  nsp_type_graphene_point3d_t = new_type_graphene_point3d_t(T_BASE);
  if ( (loc = malloc(sizeof(Nspgraphene_point3d_t)))== NULLGRAPHENE_POINT3D_T) return loc;
  /* initialize object */
  if ( init_graphene_point3d_t(loc,nsp_type_graphene_point3d_t) == FAIL) return NULLGRAPHENE_POINT3D_T;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for Nspgraphene_point3d_t 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char graphene_point3d_t_type_name[]="graphene_point3d_t";
static char graphene_point3d_t_short_type_name[]="graphene_point3d_t";

static char *nsp_graphene_point3d_t_type_as_string(void)
{
  return(graphene_point3d_t_type_name);
}

static char *nsp_graphene_point3d_t_type_short_string(NspObject *v)
{
  return(graphene_point3d_t_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for Nspgraphene_point3d_t objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

Nspgraphene_point3d_t   *nsp_graphene_point3d_t_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_graphene_point3d_t_id)  == TRUE  ) return ((Nspgraphene_point3d_t *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_graphene_point3d_t));
  return NULL;
}

int Isgraphene_point3d_tObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_graphene_point3d_t_id);
}

int Isgraphene_point3d_t(NspObject *O)
{
  return nsp_object_type(O,nsp_type_graphene_point3d_t_id);
}

Nspgraphene_point3d_t  *Getgraphene_point3d_tCopy(Stack stack, int i)
{
  if (  Getgraphene_point3d_t(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

Nspgraphene_point3d_t  *Getgraphene_point3d_t(Stack stack, int i)
{
  Nspgraphene_point3d_t *M;
  if (( M = nsp_graphene_point3d_t_object(NthObj(i))) == NULLGRAPHENE_POINT3D_T)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for boxed 
 */

Nspgraphene_point3d_t *graphene_point3d_t_copy(Nspgraphene_point3d_t *self)
{
  return gboxed_create(NVOID,((NspGBoxed *) self)->gtype,((NspGBoxed *) self)->boxed, TRUE, TRUE,
                              (NspTypeBase *) nsp_type_graphene_point3d_t);
}

/*-------------------------------------------------------------------
 * wrappers for the graphene_point3d_t
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int
_wrap_graphene_point3d_alloc (Stack stack, int rhs, int opt, int lhs)
{
  GObject *ret; NspObject *nsp_ret;
  CheckRhs(0,0);
  if ((ret = (GObject *)graphene_point3d_alloc())== NULL) return RET_BUG;

  nsp_type_graphene_point3d_t = new_type_graphene_point3d_t(T_BASE);
  nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_POINT3D, ret,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_point3d_t);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

#line 940 "codegen-4.0/graphene.override"
#line 941 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_point3d_cross(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check, t_end};
  NspObject *nsp_o = NULL;
  NspGBoxed *p_b;
  graphene_point3d_t p_res;
  CheckLhs(0,1);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_graphene_point3d_t, &p_b) == FAIL) return RET_BUG;
  graphene_point3d_cross(NSP_GBOXED_GET(self, graphene_point3d_t), NSP_GBOXED_GET(p_b, graphene_point3d_t), &p_res);
  nsp_type_graphene_point3d_t = new_type_graphene_point3d_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_POINT3D,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_point3d_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 4146 "graphene.c"


#line 960 "codegen-4.0/graphene.override"
#line 961 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_point3d_distance(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check, t_end};
  NspObject *nsp_o = NULL;
  NspGBoxed *p_b;
  graphene_vec3_t p_delta;
  float ret;
  CheckLhs(0,2);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_graphene_point3d_t, &p_b) == FAIL) return RET_BUG;
  ret = graphene_point3d_distance(NSP_GBOXED_GET(self, graphene_point3d_t), NSP_GBOXED_GET(p_b, graphene_point3d_t), &p_delta);
  if ( nsp_move_double(stack,1,(double) ret) == FAIL) return RET_BUG;
  if ( lhs >= 2 )
    {
    nsp_type_graphene_vec3_t = new_type_graphene_vec3_t(T_BASE);
    if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC3,&p_delta,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_vec3_t)) == NULL) return RET_BUG;
    MoveObj(stack,2,nsp_o);
    }
  return Max(lhs,1);
}

#line 4173 "graphene.c"


static int _wrap_graphene_point3d_dot(Nspgraphene_point3d_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  graphene_point3d_t *b = NULL;
  NspObject *nsp_b = NULL;
  double ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_b) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_b, GRAPHENE_TYPE_POINT3D))
      b = nspg_boxed_get(nsp_b, graphene_point3d_t);
  else {
      Scierror( "Error: b should be a graphene_point3d_t\n");
      return RET_BUG;
  }
  ret =graphene_point3d_dot(NSP_GBOXED_GET(self, graphene_point3d_t),b);
  if ( nsp_move_double(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_graphene_point3d_equal(Nspgraphene_point3d_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  graphene_point3d_t *b = NULL;
  NspObject *nsp_b = NULL;
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_b) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_b, GRAPHENE_TYPE_POINT3D))
      b = nspg_boxed_get(nsp_b, graphene_point3d_t);
  else {
      Scierror( "Error: b should be a graphene_point3d_t\n");
      return RET_BUG;
  }
  ret =graphene_point3d_equal(NSP_GBOXED_GET(self, graphene_point3d_t),b);
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_graphene_point3d_init(Nspgraphene_point3d_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_double,s_double,s_double, t_end};
  double x, y, z;
  graphene_point3d_t *ret;
  NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&x, &y, &z) == FAIL) return RET_BUG;
  ret =graphene_point3d_init(NSP_GBOXED_GET(self, graphene_point3d_t),x,y,z);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_POINT3D, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_point3d_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_graphene_point3d_init_from_point(Nspgraphene_point3d_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  graphene_point3d_t *src = NULL, *ret;
  NspObject *nsp_src = NULL, *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_src) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_src, GRAPHENE_TYPE_POINT3D))
      src = nspg_boxed_get(nsp_src, graphene_point3d_t);
  else {
      Scierror( "Error: src should be a graphene_point3d_t\n");
      return RET_BUG;
  }
  ret =graphene_point3d_init_from_point(NSP_GBOXED_GET(self, graphene_point3d_t),src);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_POINT3D, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_point3d_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_graphene_point3d_init_from_vec3(Nspgraphene_point3d_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  graphene_vec3_t *v = NULL;
  NspObject *nsp_v = NULL, *nsp_ret;
  graphene_point3d_t *ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_v) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_v, GRAPHENE_TYPE_VEC3))
      v = nspg_boxed_get(nsp_v, graphene_vec3_t);
  else {
      Scierror( "Error: v should be a graphene_vec3_t\n");
      return RET_BUG;
  }
  ret =graphene_point3d_init_from_vec3(NSP_GBOXED_GET(self, graphene_point3d_t),v);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_POINT3D, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_point3d_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

#line 985 "codegen-4.0/graphene.override"
#line 986 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_point3d_interpolate(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check,s_double, t_end};
  NspObject *nsp_o = NULL;
  NspGBoxed *p_b;
  double p_factor;
  graphene_point3d_t p_res;
  CheckLhs(0,1);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_graphene_point3d_t, &p_b, &p_factor) == FAIL) return RET_BUG;
  graphene_point3d_interpolate(NSP_GBOXED_GET(self, graphene_point3d_t), NSP_GBOXED_GET(p_b, graphene_point3d_t), p_factor, &p_res);
  nsp_type_graphene_point3d_t = new_type_graphene_point3d_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_POINT3D,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_point3d_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 4288 "graphene.c"


static int _wrap_graphene_point3d_length(Nspgraphene_point3d_t *self,Stack stack,int rhs,int opt,int lhs)
{
  double ret;
  CheckRhs(0,0);
  ret =graphene_point3d_length(NSP_GBOXED_GET(self, graphene_point3d_t));
  if ( nsp_move_double(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_graphene_point3d_near(Nspgraphene_point3d_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj,s_double, t_end};
  graphene_point3d_t *b = NULL;
  NspObject *nsp_b = NULL;
  double epsilon;
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_b, &epsilon) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_b, GRAPHENE_TYPE_POINT3D))
      b = nspg_boxed_get(nsp_b, graphene_point3d_t);
  else {
      Scierror( "Error: b should be a graphene_point3d_t\n");
      return RET_BUG;
  }
  ret =graphene_point3d_near(NSP_GBOXED_GET(self, graphene_point3d_t),b,epsilon);
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

#line 1006 "codegen-4.0/graphene.override"
#line 1007 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_point3d_normalize(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  NspObject *nsp_o = NULL;
  graphene_point3d_t p_res;
  CheckLhs(0,1);
  CheckRhs(0,0);
  graphene_point3d_normalize(NSP_GBOXED_GET(self, graphene_point3d_t), &p_res);
  nsp_type_graphene_point3d_t = new_type_graphene_point3d_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_POINT3D,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_point3d_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 4336 "graphene.c"


#line 1024 "codegen-4.0/graphene.override"
#line 1025 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_point3d_normalize_viewport(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check,s_double,s_double, t_end};
  NspObject *nsp_o = NULL;
  NspGBoxed *p_viewport;
  double p_z_near;
  double p_z_far;
  graphene_point3d_t p_res;
  CheckLhs(0,1);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_graphene_rect_t, &p_viewport, &p_z_near, &p_z_far) == FAIL) return RET_BUG;
  graphene_point3d_normalize_viewport(NSP_GBOXED_GET(self, graphene_point3d_t), NSP_GBOXED_GET(p_viewport, graphene_rect_t), p_z_near, p_z_far, &p_res);
  nsp_type_graphene_point3d_t = new_type_graphene_point3d_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_POINT3D,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_point3d_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 4360 "graphene.c"


#line 1046 "codegen-4.0/graphene.override"
#line 1047 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_point3d_scale(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {s_double, t_end};
  NspObject *nsp_o = NULL;
  double p_factor;
  graphene_point3d_t p_res;
  CheckLhs(0,1);
  if ( GetArgs(stack,rhs,opt,T,&p_factor) == FAIL) return RET_BUG;
  graphene_point3d_scale(NSP_GBOXED_GET(self, graphene_point3d_t), p_factor, &p_res);
  nsp_type_graphene_point3d_t = new_type_graphene_point3d_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_POINT3D,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_point3d_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 4382 "graphene.c"


#line 1066 "codegen-4.0/graphene.override"
#line 1067 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_point3d_to_vec3(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  NspObject *nsp_o = NULL;
  graphene_vec3_t p_v;
  CheckLhs(0,1);
  CheckRhs(0,0);
  graphene_point3d_to_vec3(NSP_GBOXED_GET(self, graphene_point3d_t), &p_v);
  nsp_type_graphene_vec3_t = new_type_graphene_vec3_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC3,&p_v,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_vec3_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 4402 "graphene.c"


static NspMethods graphene_point3d_t_methods[] = {
  {"cross",(nsp_method *) _wrap_graphene_point3d_cross},
  {"distance",(nsp_method *) _wrap_graphene_point3d_distance},
  {"dot",(nsp_method *) _wrap_graphene_point3d_dot},
  {"equal",(nsp_method *) _wrap_graphene_point3d_equal},
  {"init",(nsp_method *) _wrap_graphene_point3d_init},
  {"init_from_point",(nsp_method *) _wrap_graphene_point3d_init_from_point},
  {"init_from_vec3",(nsp_method *) _wrap_graphene_point3d_init_from_vec3},
  {"interpolate",(nsp_method *) _wrap_graphene_point3d_interpolate},
  {"length",(nsp_method *) _wrap_graphene_point3d_length},
  {"near",(nsp_method *) _wrap_graphene_point3d_near},
  {"normalize",(nsp_method *) _wrap_graphene_point3d_normalize},
  {"normalize_viewport",(nsp_method *) _wrap_graphene_point3d_normalize_viewport},
  {"scale",(nsp_method *) _wrap_graphene_point3d_scale},
  {"to_vec3",(nsp_method *) _wrap_graphene_point3d_to_vec3},
  { NULL, NULL}
};

static NspMethods *graphene_point3d_t_get_methods(void) { return graphene_point3d_t_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static NspObject *_wrap_graphene_point3d__get_x(NspObject *self,char *attr)
{
  double ret;
  NspObject *nsp_ret;
  ret = NSP_GBOXED_GET(self, graphene_point3d_t)->x;
  nsp_ret=nsp_create_object_from_double(NVOID,(double) ret);
  return nsp_ret;
}

static NspObject *_wrap_graphene_point3d__get_y(NspObject *self,char *attr)
{
  double ret;
  NspObject *nsp_ret;
  ret = NSP_GBOXED_GET(self, graphene_point3d_t)->y;
  nsp_ret=nsp_create_object_from_double(NVOID,(double) ret);
  return nsp_ret;
}

static NspObject *_wrap_graphene_point3d__get_z(NspObject *self,char *attr)
{
  double ret;
  NspObject *nsp_ret;
  ret = NSP_GBOXED_GET(self, graphene_point3d_t)->z;
  nsp_ret=nsp_create_object_from_double(NVOID,(double) ret);
  return nsp_ret;
}

static AttrTab graphene_point3d_t_attrs[] = {
  { "x", (attr_get_function * )_wrap_graphene_point3d__get_x, (attr_set_function * )int_set_failed, (attr_get_object_function * )int_get_object_failed, NULL },
  { "y", (attr_get_function * )_wrap_graphene_point3d__get_y, (attr_set_function * )int_set_failed, (attr_get_object_function * )int_get_object_failed, NULL },
  { "z", (attr_get_function * )_wrap_graphene_point3d__get_z, (attr_set_function * )int_set_failed, (attr_get_object_function * )int_get_object_failed, NULL },
  { NULL,NULL,NULL,NULL,NULL },
};



/* -----------Nspgraphene_quad_t ----------- */


#define  Nspgraphene_quad_t_Private 
#include <nsp/objects.h>
#include <nsp/gtk/graphene_quad_t.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * Nspgraphene_quad_t inherits from GBoxed 
 */

int nsp_type_graphene_quad_t_id=0;
NspTypegraphene_quad_t *nsp_type_graphene_quad_t=NULL;

/*
 * Type object for Nspgraphene_quad_t 
 * all the instance of NspTypegraphene_quad_t share the same id. 
 * nsp_type_graphene_quad_t: is an instance of NspTypegraphene_quad_t 
 *    used for objects of Nspgraphene_quad_t type (i.e built with new_graphene_quad_t) 
 * other instances are used for derived classes 
 */
NspTypegraphene_quad_t *new_type_graphene_quad_t(type_mode mode)
{
  NspTypegraphene_quad_t *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_graphene_quad_t != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_graphene_quad_t;
    }
  if (( type =  malloc(sizeof(NspTypeGBoxed))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gboxed(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = graphene_quad_t_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = graphene_quad_t_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_graphene_quad_t;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for graphene_quad_t */ 

  top->s_type =  (s_type_func *) nsp_graphene_quad_t_type_as_string;
  top->sh_type = (sh_type_func *) nsp_graphene_quad_t_type_short_string;
  /* top->create = (create_func*) int_graphene_quad_t_create;*/

  /* specific methods for graphene_quad_t */

  type->init = (init_func *) init_graphene_quad_t;

  /* 
   * Nspgraphene_quad_t interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_graphene_quad_t_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypegraphene_quad_t called nsp_type_graphene_quad_t
       */
      type->id =  nsp_type_graphene_quad_t_id = nsp_new_type_id();
      nsp_type_graphene_quad_t = type;
      if ( nsp_register_type(nsp_type_graphene_quad_t) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_graphene_quad_t, GRAPHENE_TYPE_QUAD);
      return ( mode == T_BASE ) ? type : new_type_graphene_quad_t(mode);
    }
  else 
    {
      type->id = nsp_type_graphene_quad_t_id;
      return type;
    }
}

/*
 * initialize Nspgraphene_quad_t instances 
 * locally and by calling initializer on parent class 
 */

static int init_graphene_quad_t(Nspgraphene_quad_t *Obj,NspTypegraphene_quad_t *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of Nspgraphene_quad_t 
 */

Nspgraphene_quad_t *new_graphene_quad_t() 
{
  Nspgraphene_quad_t *loc;
  /* type must exists */
  nsp_type_graphene_quad_t = new_type_graphene_quad_t(T_BASE);
  if ( (loc = malloc(sizeof(Nspgraphene_quad_t)))== NULLGRAPHENE_QUAD_T) return loc;
  /* initialize object */
  if ( init_graphene_quad_t(loc,nsp_type_graphene_quad_t) == FAIL) return NULLGRAPHENE_QUAD_T;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for Nspgraphene_quad_t 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char graphene_quad_t_type_name[]="graphene_quad_t";
static char graphene_quad_t_short_type_name[]="graphene_quad_t";

static char *nsp_graphene_quad_t_type_as_string(void)
{
  return(graphene_quad_t_type_name);
}

static char *nsp_graphene_quad_t_type_short_string(NspObject *v)
{
  return(graphene_quad_t_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for Nspgraphene_quad_t objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

Nspgraphene_quad_t   *nsp_graphene_quad_t_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_graphene_quad_t_id)  == TRUE  ) return ((Nspgraphene_quad_t *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_graphene_quad_t));
  return NULL;
}

int Isgraphene_quad_tObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_graphene_quad_t_id);
}

int Isgraphene_quad_t(NspObject *O)
{
  return nsp_object_type(O,nsp_type_graphene_quad_t_id);
}

Nspgraphene_quad_t  *Getgraphene_quad_tCopy(Stack stack, int i)
{
  if (  Getgraphene_quad_t(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

Nspgraphene_quad_t  *Getgraphene_quad_t(Stack stack, int i)
{
  Nspgraphene_quad_t *M;
  if (( M = nsp_graphene_quad_t_object(NthObj(i))) == NULLGRAPHENE_QUAD_T)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for boxed 
 */

Nspgraphene_quad_t *graphene_quad_t_copy(Nspgraphene_quad_t *self)
{
  return gboxed_create(NVOID,((NspGBoxed *) self)->gtype,((NspGBoxed *) self)->boxed, TRUE, TRUE,
                              (NspTypeBase *) nsp_type_graphene_quad_t);
}

/*-------------------------------------------------------------------
 * wrappers for the graphene_quad_t
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int
_wrap_graphene_quad_alloc (Stack stack, int rhs, int opt, int lhs)
{
  GObject *ret; NspObject *nsp_ret;
  CheckRhs(0,0);
  if ((ret = (GObject *)graphene_quad_alloc())== NULL) return RET_BUG;

  nsp_type_graphene_quad_t = new_type_graphene_quad_t(T_BASE);
  nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_QUAD, ret,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_quad_t);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

#line 1084 "codegen-4.0/graphene.override"
#line 1085 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_quad_bounds(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  NspObject *nsp_o = NULL;
  graphene_rect_t p_r;
  CheckLhs(0,1);
  CheckRhs(0,0);
  graphene_quad_bounds(NSP_GBOXED_GET(self, graphene_quad_t), &p_r);
  nsp_type_graphene_rect_t = new_type_graphene_rect_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_RECT,&p_r,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_rect_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 4686 "graphene.c"


static int _wrap_graphene_quad_contains(Nspgraphene_quad_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  graphene_point_t *p = NULL;
  NspObject *nsp_p = NULL;
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_p) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_p, GRAPHENE_TYPE_POINT))
      p = nspg_boxed_get(nsp_p, graphene_point_t);
  else {
      Scierror( "Error: p should be a graphene_point_t\n");
      return RET_BUG;
  }
  ret =graphene_quad_contains(NSP_GBOXED_GET(self, graphene_quad_t),p);
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_graphene_quad_get_point(Nspgraphene_quad_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_int, t_end};
  int index_;
  const graphene_point_t *ret;
  NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&index_) == FAIL) return RET_BUG;
  ret =graphene_quad_get_point(NSP_GBOXED_GET(self, graphene_quad_t),index_);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_POINT, (gpointer) ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_point_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_graphene_quad_init(Nspgraphene_quad_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj,obj,obj,obj, t_end};
  graphene_point_t *p1 = NULL, *p2 = NULL, *p3 = NULL, *p4 = NULL;
  NspObject *nsp_p1 = NULL, *nsp_p2 = NULL, *nsp_p3 = NULL, *nsp_p4 = NULL, *nsp_ret;
  graphene_quad_t *ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_p1, &nsp_p2, &nsp_p3, &nsp_p4) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_p1, GRAPHENE_TYPE_POINT))
      p1 = nspg_boxed_get(nsp_p1, graphene_point_t);
  else {
      Scierror( "Error: p1 should be a graphene_point_t\n");
      return RET_BUG;
  }
  if (nspg_boxed_check(nsp_p2, GRAPHENE_TYPE_POINT))
      p2 = nspg_boxed_get(nsp_p2, graphene_point_t);
  else {
      Scierror( "Error: p2 should be a graphene_point_t\n");
      return RET_BUG;
  }
  if (nspg_boxed_check(nsp_p3, GRAPHENE_TYPE_POINT))
      p3 = nspg_boxed_get(nsp_p3, graphene_point_t);
  else {
      Scierror( "Error: p3 should be a graphene_point_t\n");
      return RET_BUG;
  }
  if (nspg_boxed_check(nsp_p4, GRAPHENE_TYPE_POINT))
      p4 = nspg_boxed_get(nsp_p4, graphene_point_t);
  else {
      Scierror( "Error: p4 should be a graphene_point_t\n");
      return RET_BUG;
  }
  ret =graphene_quad_init(NSP_GBOXED_GET(self, graphene_quad_t),p1,p2,p3,p4);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_QUAD, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_quad_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_graphene_quad_init_from_points(Nspgraphene_quad_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  graphene_point_t *points = NULL;
  NspObject *nsp_points = NULL, *nsp_ret;
  graphene_quad_t *ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_points) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_points, GRAPHENE_TYPE_POINT))
      points = nspg_boxed_get(nsp_points, graphene_point_t);
  else {
      Scierror( "Error: points should be a graphene_point_t\n");
      return RET_BUG;
  }
  ret =graphene_quad_init_from_points(NSP_GBOXED_GET(self, graphene_quad_t),points);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_QUAD, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_quad_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_graphene_quad_init_from_rect(Nspgraphene_quad_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  graphene_rect_t *r = NULL;
  NspObject *nsp_r = NULL, *nsp_ret;
  graphene_quad_t *ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_r) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_r, GRAPHENE_TYPE_RECT))
      r = nspg_boxed_get(nsp_r, graphene_rect_t);
  else {
      Scierror( "Error: r should be a graphene_rect_t\n");
      return RET_BUG;
  }
  ret =graphene_quad_init_from_rect(NSP_GBOXED_GET(self, graphene_quad_t),r);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_QUAD, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_quad_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static NspMethods graphene_quad_t_methods[] = {
  {"bounds",(nsp_method *) _wrap_graphene_quad_bounds},
  {"contains",(nsp_method *) _wrap_graphene_quad_contains},
  {"get_point",(nsp_method *) _wrap_graphene_quad_get_point},
  {"init",(nsp_method *) _wrap_graphene_quad_init},
  {"init_from_points",(nsp_method *) _wrap_graphene_quad_init_from_points},
  {"init_from_rect",(nsp_method *) _wrap_graphene_quad_init_from_rect},
  { NULL, NULL}
};

static NspMethods *graphene_quad_t_get_methods(void) { return graphene_quad_t_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab graphene_quad_t_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------Nspgraphene_quaternion_t ----------- */


#define  Nspgraphene_quaternion_t_Private 
#include <nsp/objects.h>
#include <nsp/gtk/graphene_quaternion_t.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * Nspgraphene_quaternion_t inherits from GBoxed 
 */

int nsp_type_graphene_quaternion_t_id=0;
NspTypegraphene_quaternion_t *nsp_type_graphene_quaternion_t=NULL;

/*
 * Type object for Nspgraphene_quaternion_t 
 * all the instance of NspTypegraphene_quaternion_t share the same id. 
 * nsp_type_graphene_quaternion_t: is an instance of NspTypegraphene_quaternion_t 
 *    used for objects of Nspgraphene_quaternion_t type (i.e built with new_graphene_quaternion_t) 
 * other instances are used for derived classes 
 */
NspTypegraphene_quaternion_t *new_type_graphene_quaternion_t(type_mode mode)
{
  NspTypegraphene_quaternion_t *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_graphene_quaternion_t != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_graphene_quaternion_t;
    }
  if (( type =  malloc(sizeof(NspTypeGBoxed))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gboxed(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = graphene_quaternion_t_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = graphene_quaternion_t_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_graphene_quaternion_t;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for graphene_quaternion_t */ 

  top->s_type =  (s_type_func *) nsp_graphene_quaternion_t_type_as_string;
  top->sh_type = (sh_type_func *) nsp_graphene_quaternion_t_type_short_string;
  /* top->create = (create_func*) int_graphene_quaternion_t_create;*/

  /* specific methods for graphene_quaternion_t */

  type->init = (init_func *) init_graphene_quaternion_t;

  /* 
   * Nspgraphene_quaternion_t interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_graphene_quaternion_t_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypegraphene_quaternion_t called nsp_type_graphene_quaternion_t
       */
      type->id =  nsp_type_graphene_quaternion_t_id = nsp_new_type_id();
      nsp_type_graphene_quaternion_t = type;
      if ( nsp_register_type(nsp_type_graphene_quaternion_t) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_graphene_quaternion_t, GRAPHENE_TYPE_QUATERNION);
      return ( mode == T_BASE ) ? type : new_type_graphene_quaternion_t(mode);
    }
  else 
    {
      type->id = nsp_type_graphene_quaternion_t_id;
      return type;
    }
}

/*
 * initialize Nspgraphene_quaternion_t instances 
 * locally and by calling initializer on parent class 
 */

static int init_graphene_quaternion_t(Nspgraphene_quaternion_t *Obj,NspTypegraphene_quaternion_t *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of Nspgraphene_quaternion_t 
 */

Nspgraphene_quaternion_t *new_graphene_quaternion_t() 
{
  Nspgraphene_quaternion_t *loc;
  /* type must exists */
  nsp_type_graphene_quaternion_t = new_type_graphene_quaternion_t(T_BASE);
  if ( (loc = malloc(sizeof(Nspgraphene_quaternion_t)))== NULLGRAPHENE_QUATERNION_T) return loc;
  /* initialize object */
  if ( init_graphene_quaternion_t(loc,nsp_type_graphene_quaternion_t) == FAIL) return NULLGRAPHENE_QUATERNION_T;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for Nspgraphene_quaternion_t 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char graphene_quaternion_t_type_name[]="graphene_quaternion_t";
static char graphene_quaternion_t_short_type_name[]="graphene_quaternion_t";

static char *nsp_graphene_quaternion_t_type_as_string(void)
{
  return(graphene_quaternion_t_type_name);
}

static char *nsp_graphene_quaternion_t_type_short_string(NspObject *v)
{
  return(graphene_quaternion_t_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for Nspgraphene_quaternion_t objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

Nspgraphene_quaternion_t   *nsp_graphene_quaternion_t_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_graphene_quaternion_t_id)  == TRUE  ) return ((Nspgraphene_quaternion_t *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_graphene_quaternion_t));
  return NULL;
}

int Isgraphene_quaternion_tObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_graphene_quaternion_t_id);
}

int Isgraphene_quaternion_t(NspObject *O)
{
  return nsp_object_type(O,nsp_type_graphene_quaternion_t_id);
}

Nspgraphene_quaternion_t  *Getgraphene_quaternion_tCopy(Stack stack, int i)
{
  if (  Getgraphene_quaternion_t(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

Nspgraphene_quaternion_t  *Getgraphene_quaternion_t(Stack stack, int i)
{
  Nspgraphene_quaternion_t *M;
  if (( M = nsp_graphene_quaternion_t_object(NthObj(i))) == NULLGRAPHENE_QUATERNION_T)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for boxed 
 */

Nspgraphene_quaternion_t *graphene_quaternion_t_copy(Nspgraphene_quaternion_t *self)
{
  return gboxed_create(NVOID,((NspGBoxed *) self)->gtype,((NspGBoxed *) self)->boxed, TRUE, TRUE,
                              (NspTypeBase *) nsp_type_graphene_quaternion_t);
}

/*-------------------------------------------------------------------
 * wrappers for the graphene_quaternion_t
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int
_wrap_graphene_quaternion_alloc (Stack stack, int rhs, int opt, int lhs)
{
  GObject *ret; NspObject *nsp_ret;
  CheckRhs(0,0);
  if ((ret = (GObject *)graphene_quaternion_alloc())== NULL) return RET_BUG;

  nsp_type_graphene_quaternion_t = new_type_graphene_quaternion_t(T_BASE);
  nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_QUATERNION, ret,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_quaternion_t);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

#line 1102 "codegen-4.0/graphene.override"
#line 1103 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_quaternion_add(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check, t_end};
  NspObject *nsp_o = NULL;
  NspGBoxed *p_b;
  graphene_quaternion_t p_res;
  CheckLhs(0,1);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_graphene_quaternion_t, &p_b) == FAIL) return RET_BUG;
  graphene_quaternion_add(NSP_GBOXED_GET(self, graphene_quaternion_t), NSP_GBOXED_GET(p_b, graphene_quaternion_t), &p_res);
  nsp_type_graphene_quaternion_t = new_type_graphene_quaternion_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_QUATERNION,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_quaternion_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 5045 "graphene.c"


static int _wrap_graphene_quaternion_dot(Nspgraphene_quaternion_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  graphene_quaternion_t *b = NULL;
  NspObject *nsp_b = NULL;
  double ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_b) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_b, GRAPHENE_TYPE_QUATERNION))
      b = nspg_boxed_get(nsp_b, graphene_quaternion_t);
  else {
      Scierror( "Error: b should be a graphene_quaternion_t\n");
      return RET_BUG;
  }
  ret =graphene_quaternion_dot(NSP_GBOXED_GET(self, graphene_quaternion_t),b);
  if ( nsp_move_double(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_graphene_quaternion_equal(Nspgraphene_quaternion_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  graphene_quaternion_t *b = NULL;
  NspObject *nsp_b = NULL;
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_b) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_b, GRAPHENE_TYPE_QUATERNION))
      b = nspg_boxed_get(nsp_b, graphene_quaternion_t);
  else {
      Scierror( "Error: b should be a graphene_quaternion_t\n");
      return RET_BUG;
  }
  ret =graphene_quaternion_equal(NSP_GBOXED_GET(self, graphene_quaternion_t),b);
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_graphene_quaternion_init(Nspgraphene_quaternion_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_double,s_double,s_double,s_double, t_end};
  double x, y, z, w;
  graphene_quaternion_t *ret;
  NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&x, &y, &z, &w) == FAIL) return RET_BUG;
  ret =graphene_quaternion_init(NSP_GBOXED_GET(self, graphene_quaternion_t),x,y,z,w);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_QUATERNION, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_quaternion_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_graphene_quaternion_init_from_angle_vec3(Nspgraphene_quaternion_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_double,obj, t_end};
  double angle;
  graphene_vec3_t *axis = NULL;
  NspObject *nsp_axis = NULL, *nsp_ret;
  graphene_quaternion_t *ret;
  if ( GetArgs(stack,rhs,opt,T,&angle, &nsp_axis) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_axis, GRAPHENE_TYPE_VEC3))
      axis = nspg_boxed_get(nsp_axis, graphene_vec3_t);
  else {
      Scierror( "Error: axis should be a graphene_vec3_t\n");
      return RET_BUG;
  }
  ret =graphene_quaternion_init_from_angle_vec3(NSP_GBOXED_GET(self, graphene_quaternion_t),angle,axis);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_QUATERNION, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_quaternion_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_graphene_quaternion_init_from_angles(Nspgraphene_quaternion_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_double,s_double,s_double, t_end};
  double deg_x, deg_y, deg_z;
  graphene_quaternion_t *ret;
  NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&deg_x, &deg_y, &deg_z) == FAIL) return RET_BUG;
  ret =graphene_quaternion_init_from_angles(NSP_GBOXED_GET(self, graphene_quaternion_t),deg_x,deg_y,deg_z);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_QUATERNION, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_quaternion_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_graphene_quaternion_init_from_euler(Nspgraphene_quaternion_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  graphene_euler_t *e = NULL;
  NspObject *nsp_e = NULL, *nsp_ret;
  graphene_quaternion_t *ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_e) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_e, GRAPHENE_TYPE_EULER))
      e = nspg_boxed_get(nsp_e, graphene_euler_t);
  else {
      Scierror( "Error: e should be a graphene_euler_t\n");
      return RET_BUG;
  }
  ret =graphene_quaternion_init_from_euler(NSP_GBOXED_GET(self, graphene_quaternion_t),e);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_QUATERNION, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_quaternion_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_graphene_quaternion_init_from_matrix(Nspgraphene_quaternion_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  graphene_matrix_t *m = NULL;
  NspObject *nsp_m = NULL, *nsp_ret;
  graphene_quaternion_t *ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_m) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_m, GRAPHENE_TYPE_MATRIX))
      m = nspg_boxed_get(nsp_m, graphene_matrix_t);
  else {
      Scierror( "Error: m should be a graphene_matrix_t\n");
      return RET_BUG;
  }
  ret =graphene_quaternion_init_from_matrix(NSP_GBOXED_GET(self, graphene_quaternion_t),m);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_QUATERNION, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_quaternion_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_graphene_quaternion_init_from_quaternion(Nspgraphene_quaternion_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  graphene_quaternion_t *src = NULL, *ret;
  NspObject *nsp_src = NULL, *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_src) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_src, GRAPHENE_TYPE_QUATERNION))
      src = nspg_boxed_get(nsp_src, graphene_quaternion_t);
  else {
      Scierror( "Error: src should be a graphene_quaternion_t\n");
      return RET_BUG;
  }
  ret =graphene_quaternion_init_from_quaternion(NSP_GBOXED_GET(self, graphene_quaternion_t),src);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_QUATERNION, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_quaternion_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_graphene_quaternion_init_from_radians(Nspgraphene_quaternion_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_double,s_double,s_double, t_end};
  double rad_x, rad_y, rad_z;
  graphene_quaternion_t *ret;
  NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&rad_x, &rad_y, &rad_z) == FAIL) return RET_BUG;
  ret =graphene_quaternion_init_from_radians(NSP_GBOXED_GET(self, graphene_quaternion_t),rad_x,rad_y,rad_z);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_QUATERNION, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_quaternion_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_graphene_quaternion_init_from_vec4(Nspgraphene_quaternion_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  graphene_vec4_t *src = NULL;
  NspObject *nsp_src = NULL, *nsp_ret;
  graphene_quaternion_t *ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_src) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_src, GRAPHENE_TYPE_VEC4))
      src = nspg_boxed_get(nsp_src, graphene_vec4_t);
  else {
      Scierror( "Error: src should be a graphene_vec4_t\n");
      return RET_BUG;
  }
  ret =graphene_quaternion_init_from_vec4(NSP_GBOXED_GET(self, graphene_quaternion_t),src);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_QUATERNION, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_quaternion_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_graphene_quaternion_init_identity(Nspgraphene_quaternion_t *self,Stack stack,int rhs,int opt,int lhs)
{
  graphene_quaternion_t *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
  ret =graphene_quaternion_init_identity(NSP_GBOXED_GET(self, graphene_quaternion_t));
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_QUATERNION, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_quaternion_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

#line 1122 "codegen-4.0/graphene.override"
#line 1123 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_quaternion_invert(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  NspObject *nsp_o = NULL;
  graphene_quaternion_t p_res;
  CheckLhs(0,1);
  CheckRhs(0,0);
  graphene_quaternion_invert(NSP_GBOXED_GET(self, graphene_quaternion_t), &p_res);
  nsp_type_graphene_quaternion_t = new_type_graphene_quaternion_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_QUATERNION,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_quaternion_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 5264 "graphene.c"


#line 1140 "codegen-4.0/graphene.override"
#line 1141 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_quaternion_multiply(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check, t_end};
  NspObject *nsp_o = NULL;
  NspGBoxed *p_b;
  graphene_quaternion_t p_res;
  CheckLhs(0,1);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_graphene_quaternion_t, &p_b) == FAIL) return RET_BUG;
  graphene_quaternion_multiply(NSP_GBOXED_GET(self, graphene_quaternion_t), NSP_GBOXED_GET(p_b, graphene_quaternion_t), &p_res);
  nsp_type_graphene_quaternion_t = new_type_graphene_quaternion_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_QUATERNION,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_quaternion_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 5286 "graphene.c"


#line 1160 "codegen-4.0/graphene.override"
#line 1161 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_quaternion_normalize(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  NspObject *nsp_o = NULL;
  graphene_quaternion_t p_res;
  CheckLhs(0,1);
  CheckRhs(0,0);
  graphene_quaternion_normalize(NSP_GBOXED_GET(self, graphene_quaternion_t), &p_res);
  nsp_type_graphene_quaternion_t = new_type_graphene_quaternion_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_QUATERNION,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_quaternion_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 5306 "graphene.c"


#line 1178 "codegen-4.0/graphene.override"
#line 1179 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_quaternion_scale(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {s_double, t_end};
  NspObject *nsp_o = NULL;
  double p_factor;
  graphene_quaternion_t p_res;
  CheckLhs(0,1);
  if ( GetArgs(stack,rhs,opt,T,&p_factor) == FAIL) return RET_BUG;
  graphene_quaternion_scale(NSP_GBOXED_GET(self, graphene_quaternion_t), p_factor, &p_res);
  nsp_type_graphene_quaternion_t = new_type_graphene_quaternion_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_QUATERNION,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_quaternion_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 5328 "graphene.c"


#line 1198 "codegen-4.0/graphene.override"
#line 1199 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_quaternion_slerp(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check,s_double, t_end};
  NspObject *nsp_o = NULL;
  NspGBoxed *p_b;
  double p_factor;
  graphene_quaternion_t p_res;
  CheckLhs(0,1);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_graphene_quaternion_t, &p_b, &p_factor) == FAIL) return RET_BUG;
  graphene_quaternion_slerp(NSP_GBOXED_GET(self, graphene_quaternion_t), NSP_GBOXED_GET(p_b, graphene_quaternion_t), p_factor, &p_res);
  nsp_type_graphene_quaternion_t = new_type_graphene_quaternion_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_QUATERNION,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_quaternion_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 5351 "graphene.c"


#line 1219 "codegen-4.0/graphene.override"
#line 1220 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_quaternion_to_angle_vec3(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  NspObject *nsp_o = NULL;
  float p_angle = 0;
  graphene_vec3_t p_axis;
  CheckLhs(0,2);
  CheckRhs(0,0);
  graphene_quaternion_to_angle_vec3(NSP_GBOXED_GET(self, graphene_quaternion_t), &p_angle, &p_axis);
  if ( nsp_move_double(stack,1,(double) p_angle) == FAIL) return RET_BUG;
  if ( lhs >= 2 )
    {
    nsp_type_graphene_vec3_t = new_type_graphene_vec3_t(T_BASE);
    if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC3,&p_axis,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_vec3_t)) == NULL) return RET_BUG;
    MoveObj(stack,2,nsp_o);
    }
  return Max(lhs,1);
}

#line 5376 "graphene.c"


#line 1242 "codegen-4.0/graphene.override"
#line 1243 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_quaternion_to_angles(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  float p_deg_x = 0;
  float p_deg_y = 0;
  float p_deg_z = 0;
  CheckLhs(0,3);
  CheckRhs(0,0);
  graphene_quaternion_to_angles(NSP_GBOXED_GET(self, graphene_quaternion_t), &p_deg_x, &p_deg_y, &p_deg_z);
  if ( nsp_move_double(stack,1,(double) p_deg_x) == FAIL) return RET_BUG;
  if ( lhs >= 2 )
    {
    if ( nsp_move_double(stack,2,(double) p_deg_y) == FAIL) return RET_BUG;
    }
  if ( lhs >= 3 )
    {
    if ( nsp_move_double(stack,3,(double) p_deg_z) == FAIL) return RET_BUG;
    }
  return Max(lhs,1);
}

#line 5403 "graphene.c"


#line 1267 "codegen-4.0/graphene.override"
#line 1268 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_quaternion_to_matrix(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  NspObject *nsp_o = NULL;
  graphene_matrix_t p_m;
  CheckLhs(0,1);
  CheckRhs(0,0);
  graphene_quaternion_to_matrix(NSP_GBOXED_GET(self, graphene_quaternion_t), &p_m);
  nsp_type_graphene_matrix_t = new_type_graphene_matrix_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_MATRIX,&p_m,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_matrix_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 5423 "graphene.c"


#line 1285 "codegen-4.0/graphene.override"
#line 1286 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_quaternion_to_radians(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  float p_rad_x = 0;
  float p_rad_y = 0;
  float p_rad_z = 0;
  CheckLhs(0,3);
  CheckRhs(0,0);
  graphene_quaternion_to_radians(NSP_GBOXED_GET(self, graphene_quaternion_t), &p_rad_x, &p_rad_y, &p_rad_z);
  if ( nsp_move_double(stack,1,(double) p_rad_x) == FAIL) return RET_BUG;
  if ( lhs >= 2 )
    {
    if ( nsp_move_double(stack,2,(double) p_rad_y) == FAIL) return RET_BUG;
    }
  if ( lhs >= 3 )
    {
    if ( nsp_move_double(stack,3,(double) p_rad_z) == FAIL) return RET_BUG;
    }
  return Max(lhs,1);
}

#line 5450 "graphene.c"


#line 1310 "codegen-4.0/graphene.override"
#line 1311 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_quaternion_to_vec4(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  NspObject *nsp_o = NULL;
  graphene_vec4_t p_res;
  CheckLhs(0,1);
  CheckRhs(0,0);
  graphene_quaternion_to_vec4(NSP_GBOXED_GET(self, graphene_quaternion_t), &p_res);
  nsp_type_graphene_vec4_t = new_type_graphene_vec4_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC4,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_vec4_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 5470 "graphene.c"


static NspMethods graphene_quaternion_t_methods[] = {
  {"add",(nsp_method *) _wrap_graphene_quaternion_add},
  {"dot",(nsp_method *) _wrap_graphene_quaternion_dot},
  {"equal",(nsp_method *) _wrap_graphene_quaternion_equal},
  {"init",(nsp_method *) _wrap_graphene_quaternion_init},
  {"init_from_angle_vec3",(nsp_method *) _wrap_graphene_quaternion_init_from_angle_vec3},
  {"init_from_angles",(nsp_method *) _wrap_graphene_quaternion_init_from_angles},
  {"init_from_euler",(nsp_method *) _wrap_graphene_quaternion_init_from_euler},
  {"init_from_matrix",(nsp_method *) _wrap_graphene_quaternion_init_from_matrix},
  {"init_from_quaternion",(nsp_method *) _wrap_graphene_quaternion_init_from_quaternion},
  {"init_from_radians",(nsp_method *) _wrap_graphene_quaternion_init_from_radians},
  {"init_from_vec4",(nsp_method *) _wrap_graphene_quaternion_init_from_vec4},
  {"init_identity",(nsp_method *) _wrap_graphene_quaternion_init_identity},
  {"invert",(nsp_method *) _wrap_graphene_quaternion_invert},
  {"multiply",(nsp_method *) _wrap_graphene_quaternion_multiply},
  {"normalize",(nsp_method *) _wrap_graphene_quaternion_normalize},
  {"scale",(nsp_method *) _wrap_graphene_quaternion_scale},
  {"slerp",(nsp_method *) _wrap_graphene_quaternion_slerp},
  {"to_angle_vec3",(nsp_method *) _wrap_graphene_quaternion_to_angle_vec3},
  {"to_angles",(nsp_method *) _wrap_graphene_quaternion_to_angles},
  {"to_matrix",(nsp_method *) _wrap_graphene_quaternion_to_matrix},
  {"to_radians",(nsp_method *) _wrap_graphene_quaternion_to_radians},
  {"to_vec4",(nsp_method *) _wrap_graphene_quaternion_to_vec4},
  { NULL, NULL}
};

static NspMethods *graphene_quaternion_t_get_methods(void) { return graphene_quaternion_t_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab graphene_quaternion_t_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------Nspgraphene_ray_t ----------- */


#define  Nspgraphene_ray_t_Private 
#include <nsp/objects.h>
#include <nsp/gtk/graphene_ray_t.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * Nspgraphene_ray_t inherits from GBoxed 
 */

int nsp_type_graphene_ray_t_id=0;
NspTypegraphene_ray_t *nsp_type_graphene_ray_t=NULL;

/*
 * Type object for Nspgraphene_ray_t 
 * all the instance of NspTypegraphene_ray_t share the same id. 
 * nsp_type_graphene_ray_t: is an instance of NspTypegraphene_ray_t 
 *    used for objects of Nspgraphene_ray_t type (i.e built with new_graphene_ray_t) 
 * other instances are used for derived classes 
 */
NspTypegraphene_ray_t *new_type_graphene_ray_t(type_mode mode)
{
  NspTypegraphene_ray_t *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_graphene_ray_t != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_graphene_ray_t;
    }
  if (( type =  malloc(sizeof(NspTypeGBoxed))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gboxed(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = graphene_ray_t_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = graphene_ray_t_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_graphene_ray_t;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for graphene_ray_t */ 

  top->s_type =  (s_type_func *) nsp_graphene_ray_t_type_as_string;
  top->sh_type = (sh_type_func *) nsp_graphene_ray_t_type_short_string;
  /* top->create = (create_func*) int_graphene_ray_t_create;*/

  /* specific methods for graphene_ray_t */

  type->init = (init_func *) init_graphene_ray_t;

  /* 
   * Nspgraphene_ray_t interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_graphene_ray_t_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypegraphene_ray_t called nsp_type_graphene_ray_t
       */
      type->id =  nsp_type_graphene_ray_t_id = nsp_new_type_id();
      nsp_type_graphene_ray_t = type;
      if ( nsp_register_type(nsp_type_graphene_ray_t) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_graphene_ray_t, GRAPHENE_TYPE_RAY);
      return ( mode == T_BASE ) ? type : new_type_graphene_ray_t(mode);
    }
  else 
    {
      type->id = nsp_type_graphene_ray_t_id;
      return type;
    }
}

/*
 * initialize Nspgraphene_ray_t instances 
 * locally and by calling initializer on parent class 
 */

static int init_graphene_ray_t(Nspgraphene_ray_t *Obj,NspTypegraphene_ray_t *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of Nspgraphene_ray_t 
 */

Nspgraphene_ray_t *new_graphene_ray_t() 
{
  Nspgraphene_ray_t *loc;
  /* type must exists */
  nsp_type_graphene_ray_t = new_type_graphene_ray_t(T_BASE);
  if ( (loc = malloc(sizeof(Nspgraphene_ray_t)))== NULLGRAPHENE_RAY_T) return loc;
  /* initialize object */
  if ( init_graphene_ray_t(loc,nsp_type_graphene_ray_t) == FAIL) return NULLGRAPHENE_RAY_T;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for Nspgraphene_ray_t 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char graphene_ray_t_type_name[]="graphene_ray_t";
static char graphene_ray_t_short_type_name[]="graphene_ray_t";

static char *nsp_graphene_ray_t_type_as_string(void)
{
  return(graphene_ray_t_type_name);
}

static char *nsp_graphene_ray_t_type_short_string(NspObject *v)
{
  return(graphene_ray_t_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for Nspgraphene_ray_t objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

Nspgraphene_ray_t   *nsp_graphene_ray_t_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_graphene_ray_t_id)  == TRUE  ) return ((Nspgraphene_ray_t *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_graphene_ray_t));
  return NULL;
}

int Isgraphene_ray_tObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_graphene_ray_t_id);
}

int Isgraphene_ray_t(NspObject *O)
{
  return nsp_object_type(O,nsp_type_graphene_ray_t_id);
}

Nspgraphene_ray_t  *Getgraphene_ray_tCopy(Stack stack, int i)
{
  if (  Getgraphene_ray_t(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

Nspgraphene_ray_t  *Getgraphene_ray_t(Stack stack, int i)
{
  Nspgraphene_ray_t *M;
  if (( M = nsp_graphene_ray_t_object(NthObj(i))) == NULLGRAPHENE_RAY_T)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for boxed 
 */

Nspgraphene_ray_t *graphene_ray_t_copy(Nspgraphene_ray_t *self)
{
  return gboxed_create(NVOID,((NspGBoxed *) self)->gtype,((NspGBoxed *) self)->boxed, TRUE, TRUE,
                              (NspTypeBase *) nsp_type_graphene_ray_t);
}

/*-------------------------------------------------------------------
 * wrappers for the graphene_ray_t
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int
_wrap_graphene_ray_alloc (Stack stack, int rhs, int opt, int lhs)
{
  GObject *ret; NspObject *nsp_ret;
  CheckRhs(0,0);
  if ((ret = (GObject *)graphene_ray_alloc())== NULL) return RET_BUG;

  nsp_type_graphene_ray_t = new_type_graphene_ray_t(T_BASE);
  nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_RAY, ret,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_ray_t);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_graphene_ray_equal(Nspgraphene_ray_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  graphene_ray_t *b = NULL;
  NspObject *nsp_b = NULL;
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_b) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_b, GRAPHENE_TYPE_RAY))
      b = nspg_boxed_get(nsp_b, graphene_ray_t);
  else {
      Scierror( "Error: b should be a graphene_ray_t\n");
      return RET_BUG;
  }
  ret =graphene_ray_equal(NSP_GBOXED_GET(self, graphene_ray_t),b);
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

#line 1328 "codegen-4.0/graphene.override"
#line 1329 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_ray_get_closest_point_to_point(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check, t_end};
  NspObject *nsp_o = NULL;
  NspGBoxed *p_p;
  graphene_point3d_t p_res;
  CheckLhs(0,1);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_graphene_point3d_t, &p_p) == FAIL) return RET_BUG;
  graphene_ray_get_closest_point_to_point(NSP_GBOXED_GET(self, graphene_ray_t), NSP_GBOXED_GET(p_p, graphene_point3d_t), &p_res);
  nsp_type_graphene_point3d_t = new_type_graphene_point3d_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_POINT3D,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_point3d_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 5749 "graphene.c"


#line 1348 "codegen-4.0/graphene.override"
#line 1349 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_ray_get_direction(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  NspObject *nsp_o = NULL;
  graphene_vec3_t p_direction;
  CheckLhs(0,1);
  CheckRhs(0,0);
  graphene_ray_get_direction(NSP_GBOXED_GET(self, graphene_ray_t), &p_direction);
  nsp_type_graphene_vec3_t = new_type_graphene_vec3_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC3,&p_direction,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_vec3_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 5769 "graphene.c"


static int _wrap_graphene_ray_get_distance_to_plane(Nspgraphene_ray_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  graphene_plane_t *p = NULL;
  NspObject *nsp_p = NULL;
  double ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_p) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_p, GRAPHENE_TYPE_PLANE))
      p = nspg_boxed_get(nsp_p, graphene_plane_t);
  else {
      Scierror( "Error: p should be a graphene_plane_t\n");
      return RET_BUG;
  }
  ret =graphene_ray_get_distance_to_plane(NSP_GBOXED_GET(self, graphene_ray_t),p);
  if ( nsp_move_double(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_graphene_ray_get_distance_to_point(Nspgraphene_ray_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  graphene_point3d_t *p = NULL;
  NspObject *nsp_p = NULL;
  double ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_p) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_p, GRAPHENE_TYPE_POINT3D))
      p = nspg_boxed_get(nsp_p, graphene_point3d_t);
  else {
      Scierror( "Error: p should be a graphene_point3d_t\n");
      return RET_BUG;
  }
  ret =graphene_ray_get_distance_to_point(NSP_GBOXED_GET(self, graphene_ray_t),p);
  if ( nsp_move_double(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

#line 1366 "codegen-4.0/graphene.override"
#line 1367 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_ray_get_origin(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  NspObject *nsp_o = NULL;
  graphene_point3d_t p_origin;
  CheckLhs(0,1);
  CheckRhs(0,0);
  graphene_ray_get_origin(NSP_GBOXED_GET(self, graphene_ray_t), &p_origin);
  nsp_type_graphene_point3d_t = new_type_graphene_point3d_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_POINT3D,&p_origin,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_point3d_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 5825 "graphene.c"


#line 1384 "codegen-4.0/graphene.override"
#line 1385 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_ray_get_position_at(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {s_double, t_end};
  NspObject *nsp_o = NULL;
  double p_t;
  graphene_point3d_t p_position;
  CheckLhs(0,1);
  if ( GetArgs(stack,rhs,opt,T,&p_t) == FAIL) return RET_BUG;
  graphene_ray_get_position_at(NSP_GBOXED_GET(self, graphene_ray_t), p_t, &p_position);
  nsp_type_graphene_point3d_t = new_type_graphene_point3d_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_POINT3D,&p_position,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_point3d_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 5847 "graphene.c"


static int _wrap_graphene_ray_init(Nspgraphene_ray_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj,obj, t_end};
  graphene_point3d_t *origin = NULL;
  NspObject *nsp_origin = NULL, *nsp_direction = NULL, *nsp_ret;
  graphene_vec3_t *direction = NULL;
  graphene_ray_t *ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_origin, &nsp_direction) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_origin, GRAPHENE_TYPE_POINT3D))
      origin = nspg_boxed_get(nsp_origin, graphene_point3d_t);
  else {
      Scierror( "Error: origin should be a graphene_point3d_t\n");
      return RET_BUG;
  }
  if (nspg_boxed_check(nsp_direction, GRAPHENE_TYPE_VEC3))
      direction = nspg_boxed_get(nsp_direction, graphene_vec3_t);
  else {
      Scierror( "Error: direction should be a graphene_vec3_t\n");
      return RET_BUG;
  }
  ret =graphene_ray_init(NSP_GBOXED_GET(self, graphene_ray_t),origin,direction);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_RAY, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_ray_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_graphene_ray_init_from_ray(Nspgraphene_ray_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  graphene_ray_t *src = NULL, *ret;
  NspObject *nsp_src = NULL, *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_src) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_src, GRAPHENE_TYPE_RAY))
      src = nspg_boxed_get(nsp_src, graphene_ray_t);
  else {
      Scierror( "Error: src should be a graphene_ray_t\n");
      return RET_BUG;
  }
  ret =graphene_ray_init_from_ray(NSP_GBOXED_GET(self, graphene_ray_t),src);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_RAY, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_ray_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_graphene_ray_init_from_vec3(Nspgraphene_ray_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj,obj, t_end};
  graphene_vec3_t *origin = NULL, *direction = NULL;
  NspObject *nsp_origin = NULL, *nsp_direction = NULL, *nsp_ret;
  graphene_ray_t *ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_origin, &nsp_direction) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_origin, GRAPHENE_TYPE_VEC3))
      origin = nspg_boxed_get(nsp_origin, graphene_vec3_t);
  else {
      Scierror( "Error: origin should be a graphene_vec3_t\n");
      return RET_BUG;
  }
  if (nspg_boxed_check(nsp_direction, GRAPHENE_TYPE_VEC3))
      direction = nspg_boxed_get(nsp_direction, graphene_vec3_t);
  else {
      Scierror( "Error: direction should be a graphene_vec3_t\n");
      return RET_BUG;
  }
  ret =graphene_ray_init_from_vec3(NSP_GBOXED_GET(self, graphene_ray_t),origin,direction);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_RAY, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_ray_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_graphene_ray_intersects_box(Nspgraphene_ray_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  graphene_box_t *b = NULL;
  NspObject *nsp_b = NULL;
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_b) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_b, GRAPHENE_TYPE_BOX))
      b = nspg_boxed_get(nsp_b, graphene_box_t);
  else {
      Scierror( "Error: b should be a graphene_box_t\n");
      return RET_BUG;
  }
  ret =graphene_ray_intersects_box(NSP_GBOXED_GET(self, graphene_ray_t),b);
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_graphene_ray_intersects_sphere(Nspgraphene_ray_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  graphene_sphere_t *s = NULL;
  NspObject *nsp_s = NULL;
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_s) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_s, GRAPHENE_TYPE_SPHERE))
      s = nspg_boxed_get(nsp_s, graphene_sphere_t);
  else {
      Scierror( "Error: s should be a graphene_sphere_t\n");
      return RET_BUG;
  }
  ret =graphene_ray_intersects_sphere(NSP_GBOXED_GET(self, graphene_ray_t),s);
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_graphene_ray_intersects_triangle(Nspgraphene_ray_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  graphene_triangle_t *t = NULL;
  NspObject *nsp_t = NULL;
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_t) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_t, GRAPHENE_TYPE_TRIANGLE))
      t = nspg_boxed_get(nsp_t, graphene_triangle_t);
  else {
      Scierror( "Error: t should be a graphene_triangle_t\n");
      return RET_BUG;
  }
  ret =graphene_ray_intersects_triangle(NSP_GBOXED_GET(self, graphene_ray_t),t);
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static NspMethods graphene_ray_t_methods[] = {
  {"equal",(nsp_method *) _wrap_graphene_ray_equal},
  {"get_closest_point_to_point",(nsp_method *) _wrap_graphene_ray_get_closest_point_to_point},
  {"get_direction",(nsp_method *) _wrap_graphene_ray_get_direction},
  {"get_distance_to_plane",(nsp_method *) _wrap_graphene_ray_get_distance_to_plane},
  {"get_distance_to_point",(nsp_method *) _wrap_graphene_ray_get_distance_to_point},
  {"get_origin",(nsp_method *) _wrap_graphene_ray_get_origin},
  {"get_position_at",(nsp_method *) _wrap_graphene_ray_get_position_at},
  {"init",(nsp_method *) _wrap_graphene_ray_init},
  {"init_from_ray",(nsp_method *) _wrap_graphene_ray_init_from_ray},
  {"init_from_vec3",(nsp_method *) _wrap_graphene_ray_init_from_vec3},
  {"intersects_box",(nsp_method *) _wrap_graphene_ray_intersects_box},
  {"intersects_sphere",(nsp_method *) _wrap_graphene_ray_intersects_sphere},
  {"intersects_triangle",(nsp_method *) _wrap_graphene_ray_intersects_triangle},
  { NULL, NULL}
};

static NspMethods *graphene_ray_t_get_methods(void) { return graphene_ray_t_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab graphene_ray_t_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------Nspgraphene_rect_t ----------- */


#define  Nspgraphene_rect_t_Private 
#include <nsp/objects.h>
#include <nsp/gtk/graphene_rect_t.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * Nspgraphene_rect_t inherits from GBoxed 
 */

int nsp_type_graphene_rect_t_id=0;
NspTypegraphene_rect_t *nsp_type_graphene_rect_t=NULL;

/*
 * Type object for Nspgraphene_rect_t 
 * all the instance of NspTypegraphene_rect_t share the same id. 
 * nsp_type_graphene_rect_t: is an instance of NspTypegraphene_rect_t 
 *    used for objects of Nspgraphene_rect_t type (i.e built with new_graphene_rect_t) 
 * other instances are used for derived classes 
 */
NspTypegraphene_rect_t *new_type_graphene_rect_t(type_mode mode)
{
  NspTypegraphene_rect_t *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_graphene_rect_t != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_graphene_rect_t;
    }
  if (( type =  malloc(sizeof(NspTypeGBoxed))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gboxed(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = graphene_rect_t_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = graphene_rect_t_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_graphene_rect_t;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for graphene_rect_t */ 

  top->s_type =  (s_type_func *) nsp_graphene_rect_t_type_as_string;
  top->sh_type = (sh_type_func *) nsp_graphene_rect_t_type_short_string;
  /* top->create = (create_func*) int_graphene_rect_t_create;*/

  /* specific methods for graphene_rect_t */

  type->init = (init_func *) init_graphene_rect_t;

  /* 
   * Nspgraphene_rect_t interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_graphene_rect_t_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypegraphene_rect_t called nsp_type_graphene_rect_t
       */
      type->id =  nsp_type_graphene_rect_t_id = nsp_new_type_id();
      nsp_type_graphene_rect_t = type;
      if ( nsp_register_type(nsp_type_graphene_rect_t) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_graphene_rect_t, GRAPHENE_TYPE_RECT);
      return ( mode == T_BASE ) ? type : new_type_graphene_rect_t(mode);
    }
  else 
    {
      type->id = nsp_type_graphene_rect_t_id;
      return type;
    }
}

/*
 * initialize Nspgraphene_rect_t instances 
 * locally and by calling initializer on parent class 
 */

static int init_graphene_rect_t(Nspgraphene_rect_t *Obj,NspTypegraphene_rect_t *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of Nspgraphene_rect_t 
 */

Nspgraphene_rect_t *new_graphene_rect_t() 
{
  Nspgraphene_rect_t *loc;
  /* type must exists */
  nsp_type_graphene_rect_t = new_type_graphene_rect_t(T_BASE);
  if ( (loc = malloc(sizeof(Nspgraphene_rect_t)))== NULLGRAPHENE_RECT_T) return loc;
  /* initialize object */
  if ( init_graphene_rect_t(loc,nsp_type_graphene_rect_t) == FAIL) return NULLGRAPHENE_RECT_T;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for Nspgraphene_rect_t 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char graphene_rect_t_type_name[]="graphene_rect_t";
static char graphene_rect_t_short_type_name[]="graphene_rect_t";

static char *nsp_graphene_rect_t_type_as_string(void)
{
  return(graphene_rect_t_type_name);
}

static char *nsp_graphene_rect_t_type_short_string(NspObject *v)
{
  return(graphene_rect_t_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for Nspgraphene_rect_t objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

Nspgraphene_rect_t   *nsp_graphene_rect_t_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_graphene_rect_t_id)  == TRUE  ) return ((Nspgraphene_rect_t *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_graphene_rect_t));
  return NULL;
}

int Isgraphene_rect_tObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_graphene_rect_t_id);
}

int Isgraphene_rect_t(NspObject *O)
{
  return nsp_object_type(O,nsp_type_graphene_rect_t_id);
}

Nspgraphene_rect_t  *Getgraphene_rect_tCopy(Stack stack, int i)
{
  if (  Getgraphene_rect_t(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

Nspgraphene_rect_t  *Getgraphene_rect_t(Stack stack, int i)
{
  Nspgraphene_rect_t *M;
  if (( M = nsp_graphene_rect_t_object(NthObj(i))) == NULLGRAPHENE_RECT_T)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for boxed 
 */

Nspgraphene_rect_t *graphene_rect_t_copy(Nspgraphene_rect_t *self)
{
  return gboxed_create(NVOID,((NspGBoxed *) self)->gtype,((NspGBoxed *) self)->boxed, TRUE, TRUE,
                              (NspTypeBase *) nsp_type_graphene_rect_t);
}

/*-------------------------------------------------------------------
 * wrappers for the graphene_rect_t
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int _wrap_graphene_rect_contains_point(Nspgraphene_rect_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  graphene_point_t *p = NULL;
  NspObject *nsp_p = NULL;
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_p) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_p, GRAPHENE_TYPE_POINT))
      p = nspg_boxed_get(nsp_p, graphene_point_t);
  else {
      Scierror( "Error: p should be a graphene_point_t\n");
      return RET_BUG;
  }
  ret =graphene_rect_contains_point(NSP_GBOXED_GET(self, graphene_rect_t),p);
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_graphene_rect_contains_rect(Nspgraphene_rect_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  graphene_rect_t *b = NULL;
  NspObject *nsp_b = NULL;
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_b) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_b, GRAPHENE_TYPE_RECT))
      b = nspg_boxed_get(nsp_b, graphene_rect_t);
  else {
      Scierror( "Error: b should be a graphene_rect_t\n");
      return RET_BUG;
  }
  ret =graphene_rect_contains_rect(NSP_GBOXED_GET(self, graphene_rect_t),b);
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_graphene_rect_equal(Nspgraphene_rect_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  graphene_rect_t *b = NULL;
  NspObject *nsp_b = NULL;
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_b) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_b, GRAPHENE_TYPE_RECT))
      b = nspg_boxed_get(nsp_b, graphene_rect_t);
  else {
      Scierror( "Error: b should be a graphene_rect_t\n");
      return RET_BUG;
  }
  ret =graphene_rect_equal(NSP_GBOXED_GET(self, graphene_rect_t),b);
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

#line 1404 "codegen-4.0/graphene.override"
#line 1405 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_rect_expand(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check, t_end};
  NspObject *nsp_o = NULL;
  NspGBoxed *p_p;
  graphene_rect_t p_res;
  CheckLhs(0,1);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_graphene_point_t, &p_p) == FAIL) return RET_BUG;
  graphene_rect_expand(NSP_GBOXED_GET(self, graphene_rect_t), NSP_GBOXED_GET(p_p, graphene_point_t), &p_res);
  nsp_type_graphene_rect_t = new_type_graphene_rect_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_RECT,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_rect_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 6268 "graphene.c"


static int _wrap_graphene_rect_get_area(Nspgraphene_rect_t *self,Stack stack,int rhs,int opt,int lhs)
{
  double ret;
  CheckRhs(0,0);
  ret =graphene_rect_get_area(NSP_GBOXED_GET(self, graphene_rect_t));
  if ( nsp_move_double(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

#line 1424 "codegen-4.0/graphene.override"
#line 1425 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_rect_get_bottom_left(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  NspObject *nsp_o = NULL;
  graphene_point_t p_p;
  CheckLhs(0,1);
  CheckRhs(0,0);
  graphene_rect_get_bottom_left(NSP_GBOXED_GET(self, graphene_rect_t), &p_p);
  nsp_type_graphene_point_t = new_type_graphene_point_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_POINT,&p_p,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_point_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 6297 "graphene.c"


#line 1442 "codegen-4.0/graphene.override"
#line 1443 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_rect_get_bottom_right(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  NspObject *nsp_o = NULL;
  graphene_point_t p_p;
  CheckLhs(0,1);
  CheckRhs(0,0);
  graphene_rect_get_bottom_right(NSP_GBOXED_GET(self, graphene_rect_t), &p_p);
  nsp_type_graphene_point_t = new_type_graphene_point_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_POINT,&p_p,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_point_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 6317 "graphene.c"


#line 1460 "codegen-4.0/graphene.override"
#line 1461 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_rect_get_center(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  NspObject *nsp_o = NULL;
  graphene_point_t p_p;
  CheckLhs(0,1);
  CheckRhs(0,0);
  graphene_rect_get_center(NSP_GBOXED_GET(self, graphene_rect_t), &p_p);
  nsp_type_graphene_point_t = new_type_graphene_point_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_POINT,&p_p,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_point_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 6337 "graphene.c"


static int _wrap_graphene_rect_get_height(Nspgraphene_rect_t *self,Stack stack,int rhs,int opt,int lhs)
{
  double ret;
  CheckRhs(0,0);
  ret =graphene_rect_get_height(NSP_GBOXED_GET(self, graphene_rect_t));
  if ( nsp_move_double(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

#line 1478 "codegen-4.0/graphene.override"
#line 1479 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_rect_get_top_left(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  NspObject *nsp_o = NULL;
  graphene_point_t p_p;
  CheckLhs(0,1);
  CheckRhs(0,0);
  graphene_rect_get_top_left(NSP_GBOXED_GET(self, graphene_rect_t), &p_p);
  nsp_type_graphene_point_t = new_type_graphene_point_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_POINT,&p_p,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_point_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 6366 "graphene.c"


#line 1496 "codegen-4.0/graphene.override"
#line 1497 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_rect_get_top_right(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  NspObject *nsp_o = NULL;
  graphene_point_t p_p;
  CheckLhs(0,1);
  CheckRhs(0,0);
  graphene_rect_get_top_right(NSP_GBOXED_GET(self, graphene_rect_t), &p_p);
  nsp_type_graphene_point_t = new_type_graphene_point_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_POINT,&p_p,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_point_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 6386 "graphene.c"


static int _wrap_graphene_rect_get_width(Nspgraphene_rect_t *self,Stack stack,int rhs,int opt,int lhs)
{
  double ret;
  CheckRhs(0,0);
  ret =graphene_rect_get_width(NSP_GBOXED_GET(self, graphene_rect_t));
  if ( nsp_move_double(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_graphene_rect_get_x(Nspgraphene_rect_t *self,Stack stack,int rhs,int opt,int lhs)
{
  double ret;
  CheckRhs(0,0);
  ret =graphene_rect_get_x(NSP_GBOXED_GET(self, graphene_rect_t));
  if ( nsp_move_double(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_graphene_rect_get_y(Nspgraphene_rect_t *self,Stack stack,int rhs,int opt,int lhs)
{
  double ret;
  CheckRhs(0,0);
  ret =graphene_rect_get_y(NSP_GBOXED_GET(self, graphene_rect_t));
  if ( nsp_move_double(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_graphene_rect_init(Nspgraphene_rect_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_double,s_double,s_double,s_double, t_end};
  double x, y, width, height;
  graphene_rect_t *ret;
  NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&x, &y, &width, &height) == FAIL) return RET_BUG;
  ret =graphene_rect_init(NSP_GBOXED_GET(self, graphene_rect_t),x,y,width,height);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_RECT, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_rect_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_graphene_rect_init_from_rect(Nspgraphene_rect_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  graphene_rect_t *src = NULL, *ret;
  NspObject *nsp_src = NULL, *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_src) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_src, GRAPHENE_TYPE_RECT))
      src = nspg_boxed_get(nsp_src, graphene_rect_t);
  else {
      Scierror( "Error: src should be a graphene_rect_t\n");
      return RET_BUG;
  }
  ret =graphene_rect_init_from_rect(NSP_GBOXED_GET(self, graphene_rect_t),src);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_RECT, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_rect_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_graphene_rect_inset(Nspgraphene_rect_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_double,s_double, t_end};
  double d_x, d_y;
  graphene_rect_t *ret;
  NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&d_x, &d_y) == FAIL) return RET_BUG;
  ret =graphene_rect_inset(NSP_GBOXED_GET(self, graphene_rect_t),d_x,d_y);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_RECT, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_rect_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

#line 1514 "codegen-4.0/graphene.override"
#line 1515 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_rect_inset_r(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {s_double,s_double, t_end};
  NspObject *nsp_o = NULL;
  double p_d_x;
  double p_d_y;
  graphene_rect_t p_res;
  CheckLhs(0,1);
  if ( GetArgs(stack,rhs,opt,T,&p_d_x, &p_d_y) == FAIL) return RET_BUG;
  graphene_rect_inset_r(NSP_GBOXED_GET(self, graphene_rect_t), p_d_x, p_d_y, &p_res);
  nsp_type_graphene_rect_t = new_type_graphene_rect_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_RECT,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_rect_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 6486 "graphene.c"


#line 1535 "codegen-4.0/graphene.override"
#line 1536 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_rect_interpolate(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check,s_double, t_end};
  NspObject *nsp_o = NULL;
  NspGBoxed *p_b;
  double p_factor;
  graphene_rect_t p_res;
  CheckLhs(0,1);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_graphene_rect_t, &p_b, &p_factor) == FAIL) return RET_BUG;
  graphene_rect_interpolate(NSP_GBOXED_GET(self, graphene_rect_t), NSP_GBOXED_GET(p_b, graphene_rect_t), p_factor, &p_res);
  nsp_type_graphene_rect_t = new_type_graphene_rect_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_RECT,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_rect_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 6509 "graphene.c"


#line 1556 "codegen-4.0/graphene.override"
#line 1557 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_rect_intersection(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check, t_end};
  NspObject *nsp_o = NULL;
  NspGBoxed *p_b;
  graphene_rect_t p_res;
  bool ret;
  CheckLhs(0,2);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_graphene_rect_t, &p_b) == FAIL) return RET_BUG;
  ret = graphene_rect_intersection(NSP_GBOXED_GET(self, graphene_rect_t), NSP_GBOXED_GET(p_b, graphene_rect_t), &p_res);
  if ( nsp_move_boolean(stack,1,ret) == FAIL) return RET_BUG;
  if ( lhs >= 2 )
    {
    nsp_type_graphene_rect_t = new_type_graphene_rect_t(T_BASE);
    if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_RECT,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_rect_t)) == NULL) return RET_BUG;
    MoveObj(stack,2,nsp_o);
    }
  return Max(lhs,1);
}

#line 6536 "graphene.c"


static int _wrap_graphene_rect_normalize(Nspgraphene_rect_t *self,Stack stack,int rhs,int opt,int lhs)
{
  graphene_rect_t *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
  ret =graphene_rect_normalize(NSP_GBOXED_GET(self, graphene_rect_t));
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_RECT, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_rect_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

#line 1581 "codegen-4.0/graphene.override"
#line 1582 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_rect_normalize_r(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  NspObject *nsp_o = NULL;
  graphene_rect_t p_res;
  CheckLhs(0,1);
  CheckRhs(0,0);
  graphene_rect_normalize_r(NSP_GBOXED_GET(self, graphene_rect_t), &p_res);
  nsp_type_graphene_rect_t = new_type_graphene_rect_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_RECT,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_rect_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 6569 "graphene.c"


static int _wrap_graphene_rect_offset(Nspgraphene_rect_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_double,s_double, t_end};
  double d_x, d_y;
  graphene_rect_t *ret;
  NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&d_x, &d_y) == FAIL) return RET_BUG;
  ret =graphene_rect_offset(NSP_GBOXED_GET(self, graphene_rect_t),d_x,d_y);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_RECT, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_rect_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

#line 1599 "codegen-4.0/graphene.override"
#line 1600 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_rect_offset_r(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {s_double,s_double, t_end};
  NspObject *nsp_o = NULL;
  double p_d_x;
  double p_d_y;
  graphene_rect_t p_res;
  CheckLhs(0,1);
  if ( GetArgs(stack,rhs,opt,T,&p_d_x, &p_d_y) == FAIL) return RET_BUG;
  graphene_rect_offset_r(NSP_GBOXED_GET(self, graphene_rect_t), p_d_x, p_d_y, &p_res);
  nsp_type_graphene_rect_t = new_type_graphene_rect_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_RECT,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_rect_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 6607 "graphene.c"


#line 1620 "codegen-4.0/graphene.override"
#line 1621 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_rect_round(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  NspObject *nsp_o = NULL;
  graphene_rect_t p_res;
  CheckLhs(0,1);
  CheckRhs(0,0);
  graphene_rect_round(NSP_GBOXED_GET(self, graphene_rect_t), &p_res);
  nsp_type_graphene_rect_t = new_type_graphene_rect_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_RECT,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_rect_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 6627 "graphene.c"


#line 1638 "codegen-4.0/graphene.override"
#line 1639 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_rect_round_extents(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  NspObject *nsp_o = NULL;
  graphene_rect_t p_res;
  CheckLhs(0,1);
  CheckRhs(0,0);
  graphene_rect_round_extents(NSP_GBOXED_GET(self, graphene_rect_t), &p_res);
  nsp_type_graphene_rect_t = new_type_graphene_rect_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_RECT,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_rect_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 6647 "graphene.c"


static int _wrap_graphene_rect_round_to_pixel(Nspgraphene_rect_t *self,Stack stack,int rhs,int opt,int lhs)
{
  graphene_rect_t *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
  ret =graphene_rect_round_to_pixel(NSP_GBOXED_GET(self, graphene_rect_t));
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_RECT, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_rect_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

#line 1656 "codegen-4.0/graphene.override"
#line 1657 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_rect_scale(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {s_double,s_double, t_end};
  NspObject *nsp_o = NULL;
  double p_s_h;
  double p_s_v;
  graphene_rect_t p_res;
  CheckLhs(0,1);
  if ( GetArgs(stack,rhs,opt,T,&p_s_h, &p_s_v) == FAIL) return RET_BUG;
  graphene_rect_scale(NSP_GBOXED_GET(self, graphene_rect_t), p_s_h, p_s_v, &p_res);
  nsp_type_graphene_rect_t = new_type_graphene_rect_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_RECT,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_rect_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 6683 "graphene.c"


#line 1677 "codegen-4.0/graphene.override"
#line 1678 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_rect_union(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check, t_end};
  NspObject *nsp_o = NULL;
  NspGBoxed *p_b;
  graphene_rect_t p_res;
  CheckLhs(0,1);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_graphene_rect_t, &p_b) == FAIL) return RET_BUG;
  graphene_rect_union(NSP_GBOXED_GET(self, graphene_rect_t), NSP_GBOXED_GET(p_b, graphene_rect_t), &p_res);
  nsp_type_graphene_rect_t = new_type_graphene_rect_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_RECT,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_rect_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 6705 "graphene.c"


static NspMethods graphene_rect_t_methods[] = {
  {"contains_point",(nsp_method *) _wrap_graphene_rect_contains_point},
  {"contains_rect",(nsp_method *) _wrap_graphene_rect_contains_rect},
  {"equal",(nsp_method *) _wrap_graphene_rect_equal},
  {"expand",(nsp_method *) _wrap_graphene_rect_expand},
  {"get_area",(nsp_method *) _wrap_graphene_rect_get_area},
  {"get_bottom_left",(nsp_method *) _wrap_graphene_rect_get_bottom_left},
  {"get_bottom_right",(nsp_method *) _wrap_graphene_rect_get_bottom_right},
  {"get_center",(nsp_method *) _wrap_graphene_rect_get_center},
  {"get_height",(nsp_method *) _wrap_graphene_rect_get_height},
  {"get_top_left",(nsp_method *) _wrap_graphene_rect_get_top_left},
  {"get_top_right",(nsp_method *) _wrap_graphene_rect_get_top_right},
  {"get_width",(nsp_method *) _wrap_graphene_rect_get_width},
  {"get_x",(nsp_method *) _wrap_graphene_rect_get_x},
  {"get_y",(nsp_method *) _wrap_graphene_rect_get_y},
  {"init",(nsp_method *) _wrap_graphene_rect_init},
  {"init_from_rect",(nsp_method *) _wrap_graphene_rect_init_from_rect},
  {"inset",(nsp_method *) _wrap_graphene_rect_inset},
  {"inset_r",(nsp_method *) _wrap_graphene_rect_inset_r},
  {"interpolate",(nsp_method *) _wrap_graphene_rect_interpolate},
  {"intersection",(nsp_method *) _wrap_graphene_rect_intersection},
  {"normalize",(nsp_method *) _wrap_graphene_rect_normalize},
  {"normalize_r",(nsp_method *) _wrap_graphene_rect_normalize_r},
  {"offset",(nsp_method *) _wrap_graphene_rect_offset},
  {"offset_r",(nsp_method *) _wrap_graphene_rect_offset_r},
  {"round",(nsp_method *) _wrap_graphene_rect_round},
  {"round_extents",(nsp_method *) _wrap_graphene_rect_round_extents},
  {"round_to_pixel",(nsp_method *) _wrap_graphene_rect_round_to_pixel},
  {"scale",(nsp_method *) _wrap_graphene_rect_scale},
  {"union",(nsp_method *) _wrap_graphene_rect_union},
  { NULL, NULL}
};

static NspMethods *graphene_rect_t_get_methods(void) { return graphene_rect_t_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab graphene_rect_t_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------Nspgraphene_size_t ----------- */


#define  Nspgraphene_size_t_Private 
#include <nsp/objects.h>
#include <nsp/gtk/graphene_size_t.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * Nspgraphene_size_t inherits from GBoxed 
 */

int nsp_type_graphene_size_t_id=0;
NspTypegraphene_size_t *nsp_type_graphene_size_t=NULL;

/*
 * Type object for Nspgraphene_size_t 
 * all the instance of NspTypegraphene_size_t share the same id. 
 * nsp_type_graphene_size_t: is an instance of NspTypegraphene_size_t 
 *    used for objects of Nspgraphene_size_t type (i.e built with new_graphene_size_t) 
 * other instances are used for derived classes 
 */
NspTypegraphene_size_t *new_type_graphene_size_t(type_mode mode)
{
  NspTypegraphene_size_t *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_graphene_size_t != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_graphene_size_t;
    }
  if (( type =  malloc(sizeof(NspTypeGBoxed))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gboxed(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = graphene_size_t_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = graphene_size_t_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_graphene_size_t;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for graphene_size_t */ 

  top->s_type =  (s_type_func *) nsp_graphene_size_t_type_as_string;
  top->sh_type = (sh_type_func *) nsp_graphene_size_t_type_short_string;
  /* top->create = (create_func*) int_graphene_size_t_create;*/

  /* specific methods for graphene_size_t */

  type->init = (init_func *) init_graphene_size_t;

  /* 
   * Nspgraphene_size_t interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_graphene_size_t_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypegraphene_size_t called nsp_type_graphene_size_t
       */
      type->id =  nsp_type_graphene_size_t_id = nsp_new_type_id();
      nsp_type_graphene_size_t = type;
      if ( nsp_register_type(nsp_type_graphene_size_t) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_graphene_size_t, GRAPHENE_TYPE_SIZE);
      return ( mode == T_BASE ) ? type : new_type_graphene_size_t(mode);
    }
  else 
    {
      type->id = nsp_type_graphene_size_t_id;
      return type;
    }
}

/*
 * initialize Nspgraphene_size_t instances 
 * locally and by calling initializer on parent class 
 */

static int init_graphene_size_t(Nspgraphene_size_t *Obj,NspTypegraphene_size_t *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of Nspgraphene_size_t 
 */

Nspgraphene_size_t *new_graphene_size_t() 
{
  Nspgraphene_size_t *loc;
  /* type must exists */
  nsp_type_graphene_size_t = new_type_graphene_size_t(T_BASE);
  if ( (loc = malloc(sizeof(Nspgraphene_size_t)))== NULLGRAPHENE_SIZE_T) return loc;
  /* initialize object */
  if ( init_graphene_size_t(loc,nsp_type_graphene_size_t) == FAIL) return NULLGRAPHENE_SIZE_T;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for Nspgraphene_size_t 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char graphene_size_t_type_name[]="graphene_size_t";
static char graphene_size_t_short_type_name[]="graphene_size_t";

static char *nsp_graphene_size_t_type_as_string(void)
{
  return(graphene_size_t_type_name);
}

static char *nsp_graphene_size_t_type_short_string(NspObject *v)
{
  return(graphene_size_t_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for Nspgraphene_size_t objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

Nspgraphene_size_t   *nsp_graphene_size_t_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_graphene_size_t_id)  == TRUE  ) return ((Nspgraphene_size_t *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_graphene_size_t));
  return NULL;
}

int Isgraphene_size_tObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_graphene_size_t_id);
}

int Isgraphene_size_t(NspObject *O)
{
  return nsp_object_type(O,nsp_type_graphene_size_t_id);
}

Nspgraphene_size_t  *Getgraphene_size_tCopy(Stack stack, int i)
{
  if (  Getgraphene_size_t(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

Nspgraphene_size_t  *Getgraphene_size_t(Stack stack, int i)
{
  Nspgraphene_size_t *M;
  if (( M = nsp_graphene_size_t_object(NthObj(i))) == NULLGRAPHENE_SIZE_T)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for boxed 
 */

Nspgraphene_size_t *graphene_size_t_copy(Nspgraphene_size_t *self)
{
  return gboxed_create(NVOID,((NspGBoxed *) self)->gtype,((NspGBoxed *) self)->boxed, TRUE, TRUE,
                              (NspTypeBase *) nsp_type_graphene_size_t);
}

/*-------------------------------------------------------------------
 * wrappers for the graphene_size_t
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int
_wrap_graphene_size_alloc (Stack stack, int rhs, int opt, int lhs)
{
  GObject *ret; NspObject *nsp_ret;
  CheckRhs(0,0);
  if ((ret = (GObject *)graphene_size_alloc())== NULL) return RET_BUG;

  nsp_type_graphene_size_t = new_type_graphene_size_t(T_BASE);
  nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_SIZE, ret,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_size_t);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_graphene_size_equal(Nspgraphene_size_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  graphene_size_t *b = NULL;
  NspObject *nsp_b = NULL;
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_b) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_b, GRAPHENE_TYPE_SIZE))
      b = nspg_boxed_get(nsp_b, graphene_size_t);
  else {
      Scierror( "Error: b should be a graphene_size_t\n");
      return RET_BUG;
  }
  ret =graphene_size_equal(NSP_GBOXED_GET(self, graphene_size_t),b);
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_graphene_size_init(Nspgraphene_size_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_double,s_double, t_end};
  double width, height;
  graphene_size_t *ret;
  NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&width, &height) == FAIL) return RET_BUG;
  ret =graphene_size_init(NSP_GBOXED_GET(self, graphene_size_t),width,height);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_SIZE, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_size_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_graphene_size_init_from_size(Nspgraphene_size_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  graphene_size_t *src = NULL, *ret;
  NspObject *nsp_src = NULL, *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_src) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_src, GRAPHENE_TYPE_SIZE))
      src = nspg_boxed_get(nsp_src, graphene_size_t);
  else {
      Scierror( "Error: src should be a graphene_size_t\n");
      return RET_BUG;
  }
  ret =graphene_size_init_from_size(NSP_GBOXED_GET(self, graphene_size_t),src);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_SIZE, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_size_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

#line 1697 "codegen-4.0/graphene.override"
#line 1698 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_size_interpolate(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check,s_double, t_end};
  NspObject *nsp_o = NULL;
  NspGBoxed *p_b;
  double p_factor;
  graphene_size_t p_res;
  CheckLhs(0,1);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_graphene_size_t, &p_b, &p_factor) == FAIL) return RET_BUG;
  graphene_size_interpolate(NSP_GBOXED_GET(self, graphene_size_t), NSP_GBOXED_GET(p_b, graphene_size_t), p_factor, &p_res);
  nsp_type_graphene_size_t = new_type_graphene_size_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_SIZE,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_size_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 7027 "graphene.c"


#line 1718 "codegen-4.0/graphene.override"
#line 1719 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_size_scale(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {s_double, t_end};
  NspObject *nsp_o = NULL;
  double p_factor;
  graphene_size_t p_res;
  CheckLhs(0,1);
  if ( GetArgs(stack,rhs,opt,T,&p_factor) == FAIL) return RET_BUG;
  graphene_size_scale(NSP_GBOXED_GET(self, graphene_size_t), p_factor, &p_res);
  nsp_type_graphene_size_t = new_type_graphene_size_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_SIZE,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_size_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 7049 "graphene.c"


static NspMethods graphene_size_t_methods[] = {
  {"equal",(nsp_method *) _wrap_graphene_size_equal},
  {"init",(nsp_method *) _wrap_graphene_size_init},
  {"init_from_size",(nsp_method *) _wrap_graphene_size_init_from_size},
  {"interpolate",(nsp_method *) _wrap_graphene_size_interpolate},
  {"scale",(nsp_method *) _wrap_graphene_size_scale},
  { NULL, NULL}
};

static NspMethods *graphene_size_t_get_methods(void) { return graphene_size_t_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static NspObject *_wrap_graphene_size__get_width(NspObject *self,char *attr)
{
  double ret;
  NspObject *nsp_ret;
  ret = NSP_GBOXED_GET(self, graphene_size_t)->width;
  nsp_ret=nsp_create_object_from_double(NVOID,(double) ret);
  return nsp_ret;
}

static NspObject *_wrap_graphene_size__get_height(NspObject *self,char *attr)
{
  double ret;
  NspObject *nsp_ret;
  ret = NSP_GBOXED_GET(self, graphene_size_t)->height;
  nsp_ret=nsp_create_object_from_double(NVOID,(double) ret);
  return nsp_ret;
}

static AttrTab graphene_size_t_attrs[] = {
  { "width", (attr_get_function * )_wrap_graphene_size__get_width, (attr_set_function * )int_set_failed, (attr_get_object_function * )int_get_object_failed, NULL },
  { "height", (attr_get_function * )_wrap_graphene_size__get_height, (attr_set_function * )int_set_failed, (attr_get_object_function * )int_get_object_failed, NULL },
  { NULL,NULL,NULL,NULL,NULL },
};



/* -----------Nspgraphene_sphere_t ----------- */


#define  Nspgraphene_sphere_t_Private 
#include <nsp/objects.h>
#include <nsp/gtk/graphene_sphere_t.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * Nspgraphene_sphere_t inherits from GBoxed 
 */

int nsp_type_graphene_sphere_t_id=0;
NspTypegraphene_sphere_t *nsp_type_graphene_sphere_t=NULL;

/*
 * Type object for Nspgraphene_sphere_t 
 * all the instance of NspTypegraphene_sphere_t share the same id. 
 * nsp_type_graphene_sphere_t: is an instance of NspTypegraphene_sphere_t 
 *    used for objects of Nspgraphene_sphere_t type (i.e built with new_graphene_sphere_t) 
 * other instances are used for derived classes 
 */
NspTypegraphene_sphere_t *new_type_graphene_sphere_t(type_mode mode)
{
  NspTypegraphene_sphere_t *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_graphene_sphere_t != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_graphene_sphere_t;
    }
  if (( type =  malloc(sizeof(NspTypeGBoxed))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gboxed(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = graphene_sphere_t_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = graphene_sphere_t_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_graphene_sphere_t;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for graphene_sphere_t */ 

  top->s_type =  (s_type_func *) nsp_graphene_sphere_t_type_as_string;
  top->sh_type = (sh_type_func *) nsp_graphene_sphere_t_type_short_string;
  /* top->create = (create_func*) int_graphene_sphere_t_create;*/

  /* specific methods for graphene_sphere_t */

  type->init = (init_func *) init_graphene_sphere_t;

  /* 
   * Nspgraphene_sphere_t interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_graphene_sphere_t_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypegraphene_sphere_t called nsp_type_graphene_sphere_t
       */
      type->id =  nsp_type_graphene_sphere_t_id = nsp_new_type_id();
      nsp_type_graphene_sphere_t = type;
      if ( nsp_register_type(nsp_type_graphene_sphere_t) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_graphene_sphere_t, GRAPHENE_TYPE_SPHERE);
      return ( mode == T_BASE ) ? type : new_type_graphene_sphere_t(mode);
    }
  else 
    {
      type->id = nsp_type_graphene_sphere_t_id;
      return type;
    }
}

/*
 * initialize Nspgraphene_sphere_t instances 
 * locally and by calling initializer on parent class 
 */

static int init_graphene_sphere_t(Nspgraphene_sphere_t *Obj,NspTypegraphene_sphere_t *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of Nspgraphene_sphere_t 
 */

Nspgraphene_sphere_t *new_graphene_sphere_t() 
{
  Nspgraphene_sphere_t *loc;
  /* type must exists */
  nsp_type_graphene_sphere_t = new_type_graphene_sphere_t(T_BASE);
  if ( (loc = malloc(sizeof(Nspgraphene_sphere_t)))== NULLGRAPHENE_SPHERE_T) return loc;
  /* initialize object */
  if ( init_graphene_sphere_t(loc,nsp_type_graphene_sphere_t) == FAIL) return NULLGRAPHENE_SPHERE_T;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for Nspgraphene_sphere_t 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char graphene_sphere_t_type_name[]="graphene_sphere_t";
static char graphene_sphere_t_short_type_name[]="graphene_sphere_t";

static char *nsp_graphene_sphere_t_type_as_string(void)
{
  return(graphene_sphere_t_type_name);
}

static char *nsp_graphene_sphere_t_type_short_string(NspObject *v)
{
  return(graphene_sphere_t_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for Nspgraphene_sphere_t objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

Nspgraphene_sphere_t   *nsp_graphene_sphere_t_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_graphene_sphere_t_id)  == TRUE  ) return ((Nspgraphene_sphere_t *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_graphene_sphere_t));
  return NULL;
}

int Isgraphene_sphere_tObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_graphene_sphere_t_id);
}

int Isgraphene_sphere_t(NspObject *O)
{
  return nsp_object_type(O,nsp_type_graphene_sphere_t_id);
}

Nspgraphene_sphere_t  *Getgraphene_sphere_tCopy(Stack stack, int i)
{
  if (  Getgraphene_sphere_t(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

Nspgraphene_sphere_t  *Getgraphene_sphere_t(Stack stack, int i)
{
  Nspgraphene_sphere_t *M;
  if (( M = nsp_graphene_sphere_t_object(NthObj(i))) == NULLGRAPHENE_SPHERE_T)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for boxed 
 */

Nspgraphene_sphere_t *graphene_sphere_t_copy(Nspgraphene_sphere_t *self)
{
  return gboxed_create(NVOID,((NspGBoxed *) self)->gtype,((NspGBoxed *) self)->boxed, TRUE, TRUE,
                              (NspTypeBase *) nsp_type_graphene_sphere_t);
}

/*-------------------------------------------------------------------
 * wrappers for the graphene_sphere_t
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int
_wrap_graphene_sphere_alloc (Stack stack, int rhs, int opt, int lhs)
{
  GObject *ret; NspObject *nsp_ret;
  CheckRhs(0,0);
  if ((ret = (GObject *)graphene_sphere_alloc())== NULL) return RET_BUG;

  nsp_type_graphene_sphere_t = new_type_graphene_sphere_t(T_BASE);
  nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_SPHERE, ret,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_sphere_t);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_graphene_sphere_contains_point(Nspgraphene_sphere_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  graphene_point3d_t *point = NULL;
  NspObject *nsp_point = NULL;
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_point) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_point, GRAPHENE_TYPE_POINT3D))
      point = nspg_boxed_get(nsp_point, graphene_point3d_t);
  else {
      Scierror( "Error: point should be a graphene_point3d_t\n");
      return RET_BUG;
  }
  ret =graphene_sphere_contains_point(NSP_GBOXED_GET(self, graphene_sphere_t),point);
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_graphene_sphere_distance(Nspgraphene_sphere_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  graphene_point3d_t *point = NULL;
  NspObject *nsp_point = NULL;
  double ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_point) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_point, GRAPHENE_TYPE_POINT3D))
      point = nspg_boxed_get(nsp_point, graphene_point3d_t);
  else {
      Scierror( "Error: point should be a graphene_point3d_t\n");
      return RET_BUG;
  }
  ret =graphene_sphere_distance(NSP_GBOXED_GET(self, graphene_sphere_t),point);
  if ( nsp_move_double(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_graphene_sphere_equal(Nspgraphene_sphere_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  graphene_sphere_t *b = NULL;
  NspObject *nsp_b = NULL;
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_b) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_b, GRAPHENE_TYPE_SPHERE))
      b = nspg_boxed_get(nsp_b, graphene_sphere_t);
  else {
      Scierror( "Error: b should be a graphene_sphere_t\n");
      return RET_BUG;
  }
  ret =graphene_sphere_equal(NSP_GBOXED_GET(self, graphene_sphere_t),b);
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

#line 1738 "codegen-4.0/graphene.override"
#line 1739 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_sphere_get_bounding_box(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  NspObject *nsp_o = NULL;
  graphene_box_t p_box;
  CheckLhs(0,1);
  CheckRhs(0,0);
  graphene_sphere_get_bounding_box(NSP_GBOXED_GET(self, graphene_sphere_t), &p_box);
  nsp_type_graphene_box_t = new_type_graphene_box_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_BOX,&p_box,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_box_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 7368 "graphene.c"


#line 1756 "codegen-4.0/graphene.override"
#line 1757 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_sphere_get_center(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  NspObject *nsp_o = NULL;
  graphene_point3d_t p_center;
  CheckLhs(0,1);
  CheckRhs(0,0);
  graphene_sphere_get_center(NSP_GBOXED_GET(self, graphene_sphere_t), &p_center);
  nsp_type_graphene_point3d_t = new_type_graphene_point3d_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_POINT3D,&p_center,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_point3d_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 7388 "graphene.c"


static int _wrap_graphene_sphere_get_radius(Nspgraphene_sphere_t *self,Stack stack,int rhs,int opt,int lhs)
{
  double ret;
  CheckRhs(0,0);
  ret =graphene_sphere_get_radius(NSP_GBOXED_GET(self, graphene_sphere_t));
  if ( nsp_move_double(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_graphene_sphere_init(Nspgraphene_sphere_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj,s_double, t_end};
  graphene_point3d_t *center = NULL;
  NspObject *nsp_center = NULL, *nsp_ret;
  double radius;
  graphene_sphere_t *ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_center, &radius) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_center, GRAPHENE_TYPE_POINT3D))
      center = nspg_boxed_get(nsp_center, graphene_point3d_t);
  else {
      Scierror( "Error: center should be a graphene_point3d_t\n");
      return RET_BUG;
  }
  ret =graphene_sphere_init(NSP_GBOXED_GET(self, graphene_sphere_t),center,radius);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_SPHERE, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_sphere_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_graphene_sphere_init_from_points(Nspgraphene_sphere_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_int,obj,obj, t_end};
  int n_points;
  graphene_point3d_t *points = NULL, *center = NULL;
  NspObject *nsp_points = NULL, *nsp_center = NULL, *nsp_ret;
  graphene_sphere_t *ret;
  if ( GetArgs(stack,rhs,opt,T,&n_points, &nsp_points, &nsp_center) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_points, GRAPHENE_TYPE_POINT3D))
      points = nspg_boxed_get(nsp_points, graphene_point3d_t);
  else {
      Scierror( "Error: points should be a graphene_point3d_t\n");
      return RET_BUG;
  }
  if (nspg_boxed_check(nsp_center, GRAPHENE_TYPE_POINT3D))
      center = nspg_boxed_get(nsp_center, graphene_point3d_t);
  else {
      Scierror( "Error: center should be a graphene_point3d_t\n");
      return RET_BUG;
  }
  ret =graphene_sphere_init_from_points(NSP_GBOXED_GET(self, graphene_sphere_t),n_points,points,center);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_SPHERE, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_sphere_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_graphene_sphere_init_from_vectors(Nspgraphene_sphere_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_int,obj,obj, t_end};
  int n_vectors;
  graphene_vec3_t *vectors = NULL;
  NspObject *nsp_vectors = NULL, *nsp_center = NULL, *nsp_ret;
  graphene_point3d_t *center = NULL;
  graphene_sphere_t *ret;
  if ( GetArgs(stack,rhs,opt,T,&n_vectors, &nsp_vectors, &nsp_center) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_vectors, GRAPHENE_TYPE_VEC3))
      vectors = nspg_boxed_get(nsp_vectors, graphene_vec3_t);
  else {
      Scierror( "Error: vectors should be a graphene_vec3_t\n");
      return RET_BUG;
  }
  if (nspg_boxed_check(nsp_center, GRAPHENE_TYPE_POINT3D))
      center = nspg_boxed_get(nsp_center, graphene_point3d_t);
  else {
      Scierror( "Error: center should be a graphene_point3d_t\n");
      return RET_BUG;
  }
  ret =graphene_sphere_init_from_vectors(NSP_GBOXED_GET(self, graphene_sphere_t),n_vectors,vectors,center);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_SPHERE, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_sphere_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_graphene_sphere_is_empty(Nspgraphene_sphere_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
  ret =graphene_sphere_is_empty(NSP_GBOXED_GET(self, graphene_sphere_t));
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

#line 1774 "codegen-4.0/graphene.override"
#line 1775 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_sphere_translate(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check, t_end};
  NspObject *nsp_o = NULL;
  NspGBoxed *p_point;
  graphene_sphere_t p_res;
  CheckLhs(0,1);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_graphene_point3d_t, &p_point) == FAIL) return RET_BUG;
  graphene_sphere_translate(NSP_GBOXED_GET(self, graphene_sphere_t), NSP_GBOXED_GET(p_point, graphene_point3d_t), &p_res);
  nsp_type_graphene_sphere_t = new_type_graphene_sphere_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_SPHERE,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_sphere_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 7507 "graphene.c"


static NspMethods graphene_sphere_t_methods[] = {
  {"contains_point",(nsp_method *) _wrap_graphene_sphere_contains_point},
  {"distance",(nsp_method *) _wrap_graphene_sphere_distance},
  {"equal",(nsp_method *) _wrap_graphene_sphere_equal},
  {"get_bounding_box",(nsp_method *) _wrap_graphene_sphere_get_bounding_box},
  {"get_center",(nsp_method *) _wrap_graphene_sphere_get_center},
  {"get_radius",(nsp_method *) _wrap_graphene_sphere_get_radius},
  {"init",(nsp_method *) _wrap_graphene_sphere_init},
  {"init_from_points",(nsp_method *) _wrap_graphene_sphere_init_from_points},
  {"init_from_vectors",(nsp_method *) _wrap_graphene_sphere_init_from_vectors},
  {"is_empty",(nsp_method *) _wrap_graphene_sphere_is_empty},
  {"translate",(nsp_method *) _wrap_graphene_sphere_translate},
  { NULL, NULL}
};

static NspMethods *graphene_sphere_t_get_methods(void) { return graphene_sphere_t_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab graphene_sphere_t_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------Nspgraphene_triangle_t ----------- */


#define  Nspgraphene_triangle_t_Private 
#include <nsp/objects.h>
#include <nsp/gtk/graphene_triangle_t.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * Nspgraphene_triangle_t inherits from GBoxed 
 */

int nsp_type_graphene_triangle_t_id=0;
NspTypegraphene_triangle_t *nsp_type_graphene_triangle_t=NULL;

/*
 * Type object for Nspgraphene_triangle_t 
 * all the instance of NspTypegraphene_triangle_t share the same id. 
 * nsp_type_graphene_triangle_t: is an instance of NspTypegraphene_triangle_t 
 *    used for objects of Nspgraphene_triangle_t type (i.e built with new_graphene_triangle_t) 
 * other instances are used for derived classes 
 */
NspTypegraphene_triangle_t *new_type_graphene_triangle_t(type_mode mode)
{
  NspTypegraphene_triangle_t *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_graphene_triangle_t != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_graphene_triangle_t;
    }
  if (( type =  malloc(sizeof(NspTypeGBoxed))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gboxed(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = graphene_triangle_t_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = graphene_triangle_t_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_graphene_triangle_t;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for graphene_triangle_t */ 

  top->s_type =  (s_type_func *) nsp_graphene_triangle_t_type_as_string;
  top->sh_type = (sh_type_func *) nsp_graphene_triangle_t_type_short_string;
  /* top->create = (create_func*) int_graphene_triangle_t_create;*/

  /* specific methods for graphene_triangle_t */

  type->init = (init_func *) init_graphene_triangle_t;

  /* 
   * Nspgraphene_triangle_t interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_graphene_triangle_t_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypegraphene_triangle_t called nsp_type_graphene_triangle_t
       */
      type->id =  nsp_type_graphene_triangle_t_id = nsp_new_type_id();
      nsp_type_graphene_triangle_t = type;
      if ( nsp_register_type(nsp_type_graphene_triangle_t) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_graphene_triangle_t, GRAPHENE_TYPE_TRIANGLE);
      return ( mode == T_BASE ) ? type : new_type_graphene_triangle_t(mode);
    }
  else 
    {
      type->id = nsp_type_graphene_triangle_t_id;
      return type;
    }
}

/*
 * initialize Nspgraphene_triangle_t instances 
 * locally and by calling initializer on parent class 
 */

static int init_graphene_triangle_t(Nspgraphene_triangle_t *Obj,NspTypegraphene_triangle_t *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of Nspgraphene_triangle_t 
 */

Nspgraphene_triangle_t *new_graphene_triangle_t() 
{
  Nspgraphene_triangle_t *loc;
  /* type must exists */
  nsp_type_graphene_triangle_t = new_type_graphene_triangle_t(T_BASE);
  if ( (loc = malloc(sizeof(Nspgraphene_triangle_t)))== NULLGRAPHENE_TRIANGLE_T) return loc;
  /* initialize object */
  if ( init_graphene_triangle_t(loc,nsp_type_graphene_triangle_t) == FAIL) return NULLGRAPHENE_TRIANGLE_T;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for Nspgraphene_triangle_t 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char graphene_triangle_t_type_name[]="graphene_triangle_t";
static char graphene_triangle_t_short_type_name[]="graphene_triangle_t";

static char *nsp_graphene_triangle_t_type_as_string(void)
{
  return(graphene_triangle_t_type_name);
}

static char *nsp_graphene_triangle_t_type_short_string(NspObject *v)
{
  return(graphene_triangle_t_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for Nspgraphene_triangle_t objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

Nspgraphene_triangle_t   *nsp_graphene_triangle_t_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_graphene_triangle_t_id)  == TRUE  ) return ((Nspgraphene_triangle_t *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_graphene_triangle_t));
  return NULL;
}

int Isgraphene_triangle_tObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_graphene_triangle_t_id);
}

int Isgraphene_triangle_t(NspObject *O)
{
  return nsp_object_type(O,nsp_type_graphene_triangle_t_id);
}

Nspgraphene_triangle_t  *Getgraphene_triangle_tCopy(Stack stack, int i)
{
  if (  Getgraphene_triangle_t(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

Nspgraphene_triangle_t  *Getgraphene_triangle_t(Stack stack, int i)
{
  Nspgraphene_triangle_t *M;
  if (( M = nsp_graphene_triangle_t_object(NthObj(i))) == NULLGRAPHENE_TRIANGLE_T)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for boxed 
 */

Nspgraphene_triangle_t *graphene_triangle_t_copy(Nspgraphene_triangle_t *self)
{
  return gboxed_create(NVOID,((NspGBoxed *) self)->gtype,((NspGBoxed *) self)->boxed, TRUE, TRUE,
                              (NspTypeBase *) nsp_type_graphene_triangle_t);
}

/*-------------------------------------------------------------------
 * wrappers for the graphene_triangle_t
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int
_wrap_graphene_triangle_alloc (Stack stack, int rhs, int opt, int lhs)
{
  GObject *ret; NspObject *nsp_ret;
  CheckRhs(0,0);
  if ((ret = (GObject *)graphene_triangle_alloc())== NULL) return RET_BUG;

  nsp_type_graphene_triangle_t = new_type_graphene_triangle_t(T_BASE);
  nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_TRIANGLE, ret,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_triangle_t);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_graphene_triangle_contains_point(Nspgraphene_triangle_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  graphene_point3d_t *p = NULL;
  NspObject *nsp_p = NULL;
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_p) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_p, GRAPHENE_TYPE_POINT3D))
      p = nspg_boxed_get(nsp_p, graphene_point3d_t);
  else {
      Scierror( "Error: p should be a graphene_point3d_t\n");
      return RET_BUG;
  }
  ret =graphene_triangle_contains_point(NSP_GBOXED_GET(self, graphene_triangle_t),p);
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_graphene_triangle_equal(Nspgraphene_triangle_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  graphene_triangle_t *b = NULL;
  NspObject *nsp_b = NULL;
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_b) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_b, GRAPHENE_TYPE_TRIANGLE))
      b = nspg_boxed_get(nsp_b, graphene_triangle_t);
  else {
      Scierror( "Error: b should be a graphene_triangle_t\n");
      return RET_BUG;
  }
  ret =graphene_triangle_equal(NSP_GBOXED_GET(self, graphene_triangle_t),b);
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_graphene_triangle_get_area(Nspgraphene_triangle_t *self,Stack stack,int rhs,int opt,int lhs)
{
  double ret;
  CheckRhs(0,0);
  ret =graphene_triangle_get_area(NSP_GBOXED_GET(self, graphene_triangle_t));
  if ( nsp_move_double(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

#line 1794 "codegen-4.0/graphene.override"
#line 1795 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_triangle_get_barycoords(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check, t_end};
  NspObject *nsp_o = NULL;
  NspGBoxed *p_p;
  graphene_vec2_t p_res;
  bool ret;
  CheckLhs(0,2);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_graphene_point3d_t, &p_p) == FAIL) return RET_BUG;
  ret = graphene_triangle_get_barycoords(NSP_GBOXED_GET(self, graphene_triangle_t), NSP_GBOXED_GET(p_p, graphene_point3d_t), &p_res);
  if ( nsp_move_boolean(stack,1,ret) == FAIL) return RET_BUG;
  if ( lhs >= 2 )
    {
    nsp_type_graphene_vec2_t = new_type_graphene_vec2_t(T_BASE);
    if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC2,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_vec2_t)) == NULL) return RET_BUG;
    MoveObj(stack,2,nsp_o);
    }
  return Max(lhs,1);
}

#line 7807 "graphene.c"


#line 1819 "codegen-4.0/graphene.override"
#line 1820 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_triangle_get_bounding_box(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  NspObject *nsp_o = NULL;
  graphene_box_t p_res;
  CheckLhs(0,1);
  CheckRhs(0,0);
  graphene_triangle_get_bounding_box(NSP_GBOXED_GET(self, graphene_triangle_t), &p_res);
  nsp_type_graphene_box_t = new_type_graphene_box_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_BOX,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_box_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 7827 "graphene.c"


#line 1837 "codegen-4.0/graphene.override"
#line 1838 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_triangle_get_midpoint(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  NspObject *nsp_o = NULL;
  graphene_point3d_t p_res;
  CheckLhs(0,1);
  CheckRhs(0,0);
  graphene_triangle_get_midpoint(NSP_GBOXED_GET(self, graphene_triangle_t), &p_res);
  nsp_type_graphene_point3d_t = new_type_graphene_point3d_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_POINT3D,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_point3d_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 7847 "graphene.c"


#line 1855 "codegen-4.0/graphene.override"
#line 1856 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_triangle_get_normal(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  NspObject *nsp_o = NULL;
  graphene_vec3_t p_res;
  CheckLhs(0,1);
  CheckRhs(0,0);
  graphene_triangle_get_normal(NSP_GBOXED_GET(self, graphene_triangle_t), &p_res);
  nsp_type_graphene_vec3_t = new_type_graphene_vec3_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC3,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_vec3_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 7867 "graphene.c"


#line 1873 "codegen-4.0/graphene.override"
#line 1874 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_triangle_get_plane(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  NspObject *nsp_o = NULL;
  graphene_plane_t p_res;
  CheckLhs(0,1);
  CheckRhs(0,0);
  graphene_triangle_get_plane(NSP_GBOXED_GET(self, graphene_triangle_t), &p_res);
  nsp_type_graphene_plane_t = new_type_graphene_plane_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_PLANE,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_plane_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 7887 "graphene.c"


#line 1891 "codegen-4.0/graphene.override"
#line 1892 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_triangle_get_points(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  NspObject *nsp_o = NULL;
  graphene_point3d_t p_a;
  graphene_point3d_t p_b;
  graphene_point3d_t p_c;
  CheckLhs(0,3);
  CheckRhs(0,0);
  graphene_triangle_get_points(NSP_GBOXED_GET(self, graphene_triangle_t), &p_a, &p_b, &p_c);
  nsp_type_graphene_point3d_t = new_type_graphene_point3d_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_POINT3D,&p_a,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_point3d_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  if ( lhs >= 2 )
    {
    nsp_type_graphene_point3d_t = new_type_graphene_point3d_t(T_BASE);
    if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_POINT3D,&p_b,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_point3d_t)) == NULL) return RET_BUG;
    MoveObj(stack,2,nsp_o);
    }
  if ( lhs >= 3 )
    {
    nsp_type_graphene_point3d_t = new_type_graphene_point3d_t(T_BASE);
    if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_POINT3D,&p_c,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_point3d_t)) == NULL) return RET_BUG;
    MoveObj(stack,3,nsp_o);
    }
  return Max(lhs,1);
}

#line 7921 "graphene.c"


#line 1923 "codegen-4.0/graphene.override"
#line 1924 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_triangle_get_uv(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check,obj_check,obj_check,obj_check, t_end};
  NspObject *nsp_o = NULL;
  NspGBoxed *p_p;
  NspGBoxed *p_uv_a;
  NspGBoxed *p_uv_b;
  NspGBoxed *p_uv_c;
  graphene_vec2_t p_res;
  bool ret;
  CheckLhs(0,2);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_graphene_point3d_t, &p_p, &nsp_type_graphene_vec2_t, &p_uv_a, &nsp_type_graphene_vec2_t, &p_uv_b, &nsp_type_graphene_vec2_t, &p_uv_c) == FAIL) return RET_BUG;
  ret = graphene_triangle_get_uv(NSP_GBOXED_GET(self, graphene_triangle_t), NSP_GBOXED_GET(p_p, graphene_point3d_t), NSP_GBOXED_GET(p_uv_a, graphene_vec2_t), NSP_GBOXED_GET(p_uv_b, graphene_vec2_t), NSP_GBOXED_GET(p_uv_c, graphene_vec2_t), &p_res);
  if ( nsp_move_boolean(stack,1,ret) == FAIL) return RET_BUG;
  if ( lhs >= 2 )
    {
    nsp_type_graphene_vec2_t = new_type_graphene_vec2_t(T_BASE);
    if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC2,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_vec2_t)) == NULL) return RET_BUG;
    MoveObj(stack,2,nsp_o);
    }
  return Max(lhs,1);
}

#line 7951 "graphene.c"


#line 1951 "codegen-4.0/graphene.override"
#line 1952 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_triangle_get_vertices(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  NspObject *nsp_o = NULL;
  graphene_vec3_t p_a;
  graphene_vec3_t p_b;
  graphene_vec3_t p_c;
  CheckLhs(0,3);
  CheckRhs(0,0);
  graphene_triangle_get_vertices(NSP_GBOXED_GET(self, graphene_triangle_t), &p_a, &p_b, &p_c);
  nsp_type_graphene_vec3_t = new_type_graphene_vec3_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC3,&p_a,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_vec3_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  if ( lhs >= 2 )
    {
    nsp_type_graphene_vec3_t = new_type_graphene_vec3_t(T_BASE);
    if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC3,&p_b,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_vec3_t)) == NULL) return RET_BUG;
    MoveObj(stack,2,nsp_o);
    }
  if ( lhs >= 3 )
    {
    nsp_type_graphene_vec3_t = new_type_graphene_vec3_t(T_BASE);
    if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC3,&p_c,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_vec3_t)) == NULL) return RET_BUG;
    MoveObj(stack,3,nsp_o);
    }
  return Max(lhs,1);
}

#line 7985 "graphene.c"


static int _wrap_graphene_triangle_init_from_point3d(Nspgraphene_triangle_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj,obj,obj, t_end};
  graphene_point3d_t *a = NULL, *b = NULL, *c = NULL;
  NspObject *nsp_a = NULL, *nsp_b = NULL, *nsp_c = NULL, *nsp_ret;
  graphene_triangle_t *ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_a, &nsp_b, &nsp_c) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_a, GRAPHENE_TYPE_POINT3D))
      a = nspg_boxed_get(nsp_a, graphene_point3d_t);
  else {
      Scierror( "Error: a should be a graphene_point3d_t\n");
      return RET_BUG;
  }
  if (nspg_boxed_check(nsp_b, GRAPHENE_TYPE_POINT3D))
      b = nspg_boxed_get(nsp_b, graphene_point3d_t);
  else {
      Scierror( "Error: b should be a graphene_point3d_t\n");
      return RET_BUG;
  }
  if (nspg_boxed_check(nsp_c, GRAPHENE_TYPE_POINT3D))
      c = nspg_boxed_get(nsp_c, graphene_point3d_t);
  else {
      Scierror( "Error: c should be a graphene_point3d_t\n");
      return RET_BUG;
  }
  ret =graphene_triangle_init_from_point3d(NSP_GBOXED_GET(self, graphene_triangle_t),a,b,c);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_TRIANGLE, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_triangle_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_graphene_triangle_init_from_vec3(Nspgraphene_triangle_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj,obj,obj, t_end};
  graphene_vec3_t *a = NULL, *b = NULL, *c = NULL;
  NspObject *nsp_a = NULL, *nsp_b = NULL, *nsp_c = NULL, *nsp_ret;
  graphene_triangle_t *ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_a, &nsp_b, &nsp_c) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_a, GRAPHENE_TYPE_VEC3))
      a = nspg_boxed_get(nsp_a, graphene_vec3_t);
  else {
      Scierror( "Error: a should be a graphene_vec3_t\n");
      return RET_BUG;
  }
  if (nspg_boxed_check(nsp_b, GRAPHENE_TYPE_VEC3))
      b = nspg_boxed_get(nsp_b, graphene_vec3_t);
  else {
      Scierror( "Error: b should be a graphene_vec3_t\n");
      return RET_BUG;
  }
  if (nspg_boxed_check(nsp_c, GRAPHENE_TYPE_VEC3))
      c = nspg_boxed_get(nsp_c, graphene_vec3_t);
  else {
      Scierror( "Error: c should be a graphene_vec3_t\n");
      return RET_BUG;
  }
  ret =graphene_triangle_init_from_vec3(NSP_GBOXED_GET(self, graphene_triangle_t),a,b,c);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_TRIANGLE, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_triangle_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static NspMethods graphene_triangle_t_methods[] = {
  {"contains_point",(nsp_method *) _wrap_graphene_triangle_contains_point},
  {"equal",(nsp_method *) _wrap_graphene_triangle_equal},
  {"get_area",(nsp_method *) _wrap_graphene_triangle_get_area},
  {"get_barycoords",(nsp_method *) _wrap_graphene_triangle_get_barycoords},
  {"get_bounding_box",(nsp_method *) _wrap_graphene_triangle_get_bounding_box},
  {"get_midpoint",(nsp_method *) _wrap_graphene_triangle_get_midpoint},
  {"get_normal",(nsp_method *) _wrap_graphene_triangle_get_normal},
  {"get_plane",(nsp_method *) _wrap_graphene_triangle_get_plane},
  {"get_points",(nsp_method *) _wrap_graphene_triangle_get_points},
  {"get_uv",(nsp_method *) _wrap_graphene_triangle_get_uv},
  {"get_vertices",(nsp_method *) _wrap_graphene_triangle_get_vertices},
  {"init_from_point3d",(nsp_method *) _wrap_graphene_triangle_init_from_point3d},
  {"init_from_vec3",(nsp_method *) _wrap_graphene_triangle_init_from_vec3},
  { NULL, NULL}
};

static NspMethods *graphene_triangle_t_get_methods(void) { return graphene_triangle_t_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab graphene_triangle_t_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------Nspgraphene_vec2_t ----------- */


#define  Nspgraphene_vec2_t_Private 
#include <nsp/objects.h>
#include <nsp/gtk/graphene_vec2_t.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * Nspgraphene_vec2_t inherits from GBoxed 
 */

int nsp_type_graphene_vec2_t_id=0;
NspTypegraphene_vec2_t *nsp_type_graphene_vec2_t=NULL;

/*
 * Type object for Nspgraphene_vec2_t 
 * all the instance of NspTypegraphene_vec2_t share the same id. 
 * nsp_type_graphene_vec2_t: is an instance of NspTypegraphene_vec2_t 
 *    used for objects of Nspgraphene_vec2_t type (i.e built with new_graphene_vec2_t) 
 * other instances are used for derived classes 
 */
NspTypegraphene_vec2_t *new_type_graphene_vec2_t(type_mode mode)
{
  NspTypegraphene_vec2_t *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_graphene_vec2_t != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_graphene_vec2_t;
    }
  if (( type =  malloc(sizeof(NspTypeGBoxed))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gboxed(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = graphene_vec2_t_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = graphene_vec2_t_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_graphene_vec2_t;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for graphene_vec2_t */ 

  top->s_type =  (s_type_func *) nsp_graphene_vec2_t_type_as_string;
  top->sh_type = (sh_type_func *) nsp_graphene_vec2_t_type_short_string;
  /* top->create = (create_func*) int_graphene_vec2_t_create;*/

  /* specific methods for graphene_vec2_t */

  type->init = (init_func *) init_graphene_vec2_t;

  /* 
   * Nspgraphene_vec2_t interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_graphene_vec2_t_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypegraphene_vec2_t called nsp_type_graphene_vec2_t
       */
      type->id =  nsp_type_graphene_vec2_t_id = nsp_new_type_id();
      nsp_type_graphene_vec2_t = type;
      if ( nsp_register_type(nsp_type_graphene_vec2_t) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_graphene_vec2_t, GRAPHENE_TYPE_VEC2);
      return ( mode == T_BASE ) ? type : new_type_graphene_vec2_t(mode);
    }
  else 
    {
      type->id = nsp_type_graphene_vec2_t_id;
      return type;
    }
}

/*
 * initialize Nspgraphene_vec2_t instances 
 * locally and by calling initializer on parent class 
 */

static int init_graphene_vec2_t(Nspgraphene_vec2_t *Obj,NspTypegraphene_vec2_t *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of Nspgraphene_vec2_t 
 */

Nspgraphene_vec2_t *new_graphene_vec2_t() 
{
  Nspgraphene_vec2_t *loc;
  /* type must exists */
  nsp_type_graphene_vec2_t = new_type_graphene_vec2_t(T_BASE);
  if ( (loc = malloc(sizeof(Nspgraphene_vec2_t)))== NULLGRAPHENE_VEC2_T) return loc;
  /* initialize object */
  if ( init_graphene_vec2_t(loc,nsp_type_graphene_vec2_t) == FAIL) return NULLGRAPHENE_VEC2_T;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for Nspgraphene_vec2_t 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char graphene_vec2_t_type_name[]="graphene_vec2_t";
static char graphene_vec2_t_short_type_name[]="graphene_vec2_t";

static char *nsp_graphene_vec2_t_type_as_string(void)
{
  return(graphene_vec2_t_type_name);
}

static char *nsp_graphene_vec2_t_type_short_string(NspObject *v)
{
  return(graphene_vec2_t_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for Nspgraphene_vec2_t objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

Nspgraphene_vec2_t   *nsp_graphene_vec2_t_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_graphene_vec2_t_id)  == TRUE  ) return ((Nspgraphene_vec2_t *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_graphene_vec2_t));
  return NULL;
}

int Isgraphene_vec2_tObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_graphene_vec2_t_id);
}

int Isgraphene_vec2_t(NspObject *O)
{
  return nsp_object_type(O,nsp_type_graphene_vec2_t_id);
}

Nspgraphene_vec2_t  *Getgraphene_vec2_tCopy(Stack stack, int i)
{
  if (  Getgraphene_vec2_t(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

Nspgraphene_vec2_t  *Getgraphene_vec2_t(Stack stack, int i)
{
  Nspgraphene_vec2_t *M;
  if (( M = nsp_graphene_vec2_t_object(NthObj(i))) == NULLGRAPHENE_VEC2_T)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for boxed 
 */

Nspgraphene_vec2_t *graphene_vec2_t_copy(Nspgraphene_vec2_t *self)
{
  return gboxed_create(NVOID,((NspGBoxed *) self)->gtype,((NspGBoxed *) self)->boxed, TRUE, TRUE,
                              (NspTypeBase *) nsp_type_graphene_vec2_t);
}

/*-------------------------------------------------------------------
 * wrappers for the graphene_vec2_t
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int
_wrap_graphene_vec2_alloc (Stack stack, int rhs, int opt, int lhs)
{
  GObject *ret; NspObject *nsp_ret;
  CheckRhs(0,0);
  if ((ret = (GObject *)graphene_vec2_alloc())== NULL) return RET_BUG;

  nsp_type_graphene_vec2_t = new_type_graphene_vec2_t(T_BASE);
  nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC2, ret,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_vec2_t);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

#line 1983 "codegen-4.0/graphene.override"
#line 1984 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_vec2_add(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check, t_end};
  NspObject *nsp_o = NULL;
  NspGBoxed *p_b;
  graphene_vec2_t p_res;
  CheckLhs(0,1);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_graphene_vec2_t, &p_b) == FAIL) return RET_BUG;
  graphene_vec2_add(NSP_GBOXED_GET(self, graphene_vec2_t), NSP_GBOXED_GET(p_b, graphene_vec2_t), &p_res);
  nsp_type_graphene_vec2_t = new_type_graphene_vec2_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC2,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_vec2_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 8303 "graphene.c"


#line 2003 "codegen-4.0/graphene.override"
#line 2004 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_vec2_divide(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check, t_end};
  NspObject *nsp_o = NULL;
  NspGBoxed *p_b;
  graphene_vec2_t p_res;
  CheckLhs(0,1);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_graphene_vec2_t, &p_b) == FAIL) return RET_BUG;
  graphene_vec2_divide(NSP_GBOXED_GET(self, graphene_vec2_t), NSP_GBOXED_GET(p_b, graphene_vec2_t), &p_res);
  nsp_type_graphene_vec2_t = new_type_graphene_vec2_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC2,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_vec2_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 8325 "graphene.c"


static int _wrap_graphene_vec2_dot(Nspgraphene_vec2_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  graphene_vec2_t *b = NULL;
  NspObject *nsp_b = NULL;
  double ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_b) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_b, GRAPHENE_TYPE_VEC2))
      b = nspg_boxed_get(nsp_b, graphene_vec2_t);
  else {
      Scierror( "Error: b should be a graphene_vec2_t\n");
      return RET_BUG;
  }
  ret =graphene_vec2_dot(NSP_GBOXED_GET(self, graphene_vec2_t),b);
  if ( nsp_move_double(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_graphene_vec2_equal(Nspgraphene_vec2_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  graphene_vec2_t *v2 = NULL;
  NspObject *nsp_v2 = NULL;
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_v2) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_v2, GRAPHENE_TYPE_VEC2))
      v2 = nspg_boxed_get(nsp_v2, graphene_vec2_t);
  else {
      Scierror( "Error: v2 should be a graphene_vec2_t\n");
      return RET_BUG;
  }
  ret =graphene_vec2_equal(NSP_GBOXED_GET(self, graphene_vec2_t),v2);
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_graphene_vec2_get_x(Nspgraphene_vec2_t *self,Stack stack,int rhs,int opt,int lhs)
{
  double ret;
  CheckRhs(0,0);
  ret =graphene_vec2_get_x(NSP_GBOXED_GET(self, graphene_vec2_t));
  if ( nsp_move_double(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_graphene_vec2_get_y(Nspgraphene_vec2_t *self,Stack stack,int rhs,int opt,int lhs)
{
  double ret;
  CheckRhs(0,0);
  ret =graphene_vec2_get_y(NSP_GBOXED_GET(self, graphene_vec2_t));
  if ( nsp_move_double(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_graphene_vec2_init(Nspgraphene_vec2_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_double,s_double, t_end};
  double x, y;
  graphene_vec2_t *ret;
  NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&x, &y) == FAIL) return RET_BUG;
  ret =graphene_vec2_init(NSP_GBOXED_GET(self, graphene_vec2_t),x,y);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC2, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_vec2_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_graphene_vec2_init_from_vec2(Nspgraphene_vec2_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  graphene_vec2_t *src = NULL, *ret;
  NspObject *nsp_src = NULL, *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_src) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_src, GRAPHENE_TYPE_VEC2))
      src = nspg_boxed_get(nsp_src, graphene_vec2_t);
  else {
      Scierror( "Error: src should be a graphene_vec2_t\n");
      return RET_BUG;
  }
  ret =graphene_vec2_init_from_vec2(NSP_GBOXED_GET(self, graphene_vec2_t),src);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC2, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_vec2_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

#line 2023 "codegen-4.0/graphene.override"
#line 2024 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_vec2_interpolate(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check,s_double, t_end};
  NspObject *nsp_o = NULL;
  NspGBoxed *p_v2;
  double p_factor;
  graphene_vec2_t p_res;
  CheckLhs(0,1);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_graphene_vec2_t, &p_v2, &p_factor) == FAIL) return RET_BUG;
  graphene_vec2_interpolate(NSP_GBOXED_GET(self, graphene_vec2_t), NSP_GBOXED_GET(p_v2, graphene_vec2_t), p_factor, &p_res);
  nsp_type_graphene_vec2_t = new_type_graphene_vec2_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC2,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_vec2_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 8437 "graphene.c"


static int _wrap_graphene_vec2_length(Nspgraphene_vec2_t *self,Stack stack,int rhs,int opt,int lhs)
{
  double ret;
  CheckRhs(0,0);
  ret =graphene_vec2_length(NSP_GBOXED_GET(self, graphene_vec2_t));
  if ( nsp_move_double(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

#line 2044 "codegen-4.0/graphene.override"
#line 2045 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_vec2_max(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check, t_end};
  NspObject *nsp_o = NULL;
  NspGBoxed *p_b;
  graphene_vec2_t p_res;
  CheckLhs(0,1);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_graphene_vec2_t, &p_b) == FAIL) return RET_BUG;
  graphene_vec2_max(NSP_GBOXED_GET(self, graphene_vec2_t), NSP_GBOXED_GET(p_b, graphene_vec2_t), &p_res);
  nsp_type_graphene_vec2_t = new_type_graphene_vec2_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC2,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_vec2_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 8468 "graphene.c"


#line 2064 "codegen-4.0/graphene.override"
#line 2065 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_vec2_min(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check, t_end};
  NspObject *nsp_o = NULL;
  NspGBoxed *p_b;
  graphene_vec2_t p_res;
  CheckLhs(0,1);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_graphene_vec2_t, &p_b) == FAIL) return RET_BUG;
  graphene_vec2_min(NSP_GBOXED_GET(self, graphene_vec2_t), NSP_GBOXED_GET(p_b, graphene_vec2_t), &p_res);
  nsp_type_graphene_vec2_t = new_type_graphene_vec2_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC2,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_vec2_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 8490 "graphene.c"


#line 2084 "codegen-4.0/graphene.override"
#line 2085 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_vec2_multiply(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check, t_end};
  NspObject *nsp_o = NULL;
  NspGBoxed *p_b;
  graphene_vec2_t p_res;
  CheckLhs(0,1);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_graphene_vec2_t, &p_b) == FAIL) return RET_BUG;
  graphene_vec2_multiply(NSP_GBOXED_GET(self, graphene_vec2_t), NSP_GBOXED_GET(p_b, graphene_vec2_t), &p_res);
  nsp_type_graphene_vec2_t = new_type_graphene_vec2_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC2,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_vec2_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 8512 "graphene.c"


static int _wrap_graphene_vec2_near(Nspgraphene_vec2_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj,s_double, t_end};
  graphene_vec2_t *v2 = NULL;
  NspObject *nsp_v2 = NULL;
  double epsilon;
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_v2, &epsilon) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_v2, GRAPHENE_TYPE_VEC2))
      v2 = nspg_boxed_get(nsp_v2, graphene_vec2_t);
  else {
      Scierror( "Error: v2 should be a graphene_vec2_t\n");
      return RET_BUG;
  }
  ret =graphene_vec2_near(NSP_GBOXED_GET(self, graphene_vec2_t),v2,epsilon);
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

#line 2104 "codegen-4.0/graphene.override"
#line 2105 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_vec2_negate(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  NspObject *nsp_o = NULL;
  graphene_vec2_t p_res;
  CheckLhs(0,1);
  CheckRhs(0,0);
  graphene_vec2_negate(NSP_GBOXED_GET(self, graphene_vec2_t), &p_res);
  nsp_type_graphene_vec2_t = new_type_graphene_vec2_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC2,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_vec2_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 8551 "graphene.c"


#line 2122 "codegen-4.0/graphene.override"
#line 2123 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_vec2_normalize(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  NspObject *nsp_o = NULL;
  graphene_vec2_t p_res;
  CheckLhs(0,1);
  CheckRhs(0,0);
  graphene_vec2_normalize(NSP_GBOXED_GET(self, graphene_vec2_t), &p_res);
  nsp_type_graphene_vec2_t = new_type_graphene_vec2_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC2,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_vec2_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 8571 "graphene.c"


#line 2140 "codegen-4.0/graphene.override"
#line 2141 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_vec2_scale(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {s_double, t_end};
  NspObject *nsp_o = NULL;
  double p_factor;
  graphene_vec2_t p_res;
  CheckLhs(0,1);
  if ( GetArgs(stack,rhs,opt,T,&p_factor) == FAIL) return RET_BUG;
  graphene_vec2_scale(NSP_GBOXED_GET(self, graphene_vec2_t), p_factor, &p_res);
  nsp_type_graphene_vec2_t = new_type_graphene_vec2_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC2,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_vec2_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 8593 "graphene.c"


#line 2160 "codegen-4.0/graphene.override"
#line 2161 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_vec2_subtract(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check, t_end};
  NspObject *nsp_o = NULL;
  NspGBoxed *p_b;
  graphene_vec2_t p_res;
  CheckLhs(0,1);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_graphene_vec2_t, &p_b) == FAIL) return RET_BUG;
  graphene_vec2_subtract(NSP_GBOXED_GET(self, graphene_vec2_t), NSP_GBOXED_GET(p_b, graphene_vec2_t), &p_res);
  nsp_type_graphene_vec2_t = new_type_graphene_vec2_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC2,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_vec2_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 8615 "graphene.c"


static NspMethods graphene_vec2_t_methods[] = {
  {"add",(nsp_method *) _wrap_graphene_vec2_add},
  {"divide",(nsp_method *) _wrap_graphene_vec2_divide},
  {"dot",(nsp_method *) _wrap_graphene_vec2_dot},
  {"equal",(nsp_method *) _wrap_graphene_vec2_equal},
  {"get_x",(nsp_method *) _wrap_graphene_vec2_get_x},
  {"get_y",(nsp_method *) _wrap_graphene_vec2_get_y},
  {"init",(nsp_method *) _wrap_graphene_vec2_init},
  {"init_from_vec2",(nsp_method *) _wrap_graphene_vec2_init_from_vec2},
  {"interpolate",(nsp_method *) _wrap_graphene_vec2_interpolate},
  {"length",(nsp_method *) _wrap_graphene_vec2_length},
  {"max",(nsp_method *) _wrap_graphene_vec2_max},
  {"min",(nsp_method *) _wrap_graphene_vec2_min},
  {"multiply",(nsp_method *) _wrap_graphene_vec2_multiply},
  {"near",(nsp_method *) _wrap_graphene_vec2_near},
  {"negate",(nsp_method *) _wrap_graphene_vec2_negate},
  {"normalize",(nsp_method *) _wrap_graphene_vec2_normalize},
  {"scale",(nsp_method *) _wrap_graphene_vec2_scale},
  {"subtract",(nsp_method *) _wrap_graphene_vec2_subtract},
  { NULL, NULL}
};

static NspMethods *graphene_vec2_t_get_methods(void) { return graphene_vec2_t_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab graphene_vec2_t_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------Nspgraphene_vec3_t ----------- */


#define  Nspgraphene_vec3_t_Private 
#include <nsp/objects.h>
#include <nsp/gtk/graphene_vec3_t.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * Nspgraphene_vec3_t inherits from GBoxed 
 */

int nsp_type_graphene_vec3_t_id=0;
NspTypegraphene_vec3_t *nsp_type_graphene_vec3_t=NULL;

/*
 * Type object for Nspgraphene_vec3_t 
 * all the instance of NspTypegraphene_vec3_t share the same id. 
 * nsp_type_graphene_vec3_t: is an instance of NspTypegraphene_vec3_t 
 *    used for objects of Nspgraphene_vec3_t type (i.e built with new_graphene_vec3_t) 
 * other instances are used for derived classes 
 */
NspTypegraphene_vec3_t *new_type_graphene_vec3_t(type_mode mode)
{
  NspTypegraphene_vec3_t *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_graphene_vec3_t != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_graphene_vec3_t;
    }
  if (( type =  malloc(sizeof(NspTypeGBoxed))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gboxed(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = graphene_vec3_t_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = graphene_vec3_t_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_graphene_vec3_t;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for graphene_vec3_t */ 

  top->s_type =  (s_type_func *) nsp_graphene_vec3_t_type_as_string;
  top->sh_type = (sh_type_func *) nsp_graphene_vec3_t_type_short_string;
  /* top->create = (create_func*) int_graphene_vec3_t_create;*/

  /* specific methods for graphene_vec3_t */

  type->init = (init_func *) init_graphene_vec3_t;

  /* 
   * Nspgraphene_vec3_t interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_graphene_vec3_t_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypegraphene_vec3_t called nsp_type_graphene_vec3_t
       */
      type->id =  nsp_type_graphene_vec3_t_id = nsp_new_type_id();
      nsp_type_graphene_vec3_t = type;
      if ( nsp_register_type(nsp_type_graphene_vec3_t) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_graphene_vec3_t, GRAPHENE_TYPE_VEC3);
      return ( mode == T_BASE ) ? type : new_type_graphene_vec3_t(mode);
    }
  else 
    {
      type->id = nsp_type_graphene_vec3_t_id;
      return type;
    }
}

/*
 * initialize Nspgraphene_vec3_t instances 
 * locally and by calling initializer on parent class 
 */

static int init_graphene_vec3_t(Nspgraphene_vec3_t *Obj,NspTypegraphene_vec3_t *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of Nspgraphene_vec3_t 
 */

Nspgraphene_vec3_t *new_graphene_vec3_t() 
{
  Nspgraphene_vec3_t *loc;
  /* type must exists */
  nsp_type_graphene_vec3_t = new_type_graphene_vec3_t(T_BASE);
  if ( (loc = malloc(sizeof(Nspgraphene_vec3_t)))== NULLGRAPHENE_VEC3_T) return loc;
  /* initialize object */
  if ( init_graphene_vec3_t(loc,nsp_type_graphene_vec3_t) == FAIL) return NULLGRAPHENE_VEC3_T;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for Nspgraphene_vec3_t 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char graphene_vec3_t_type_name[]="graphene_vec3_t";
static char graphene_vec3_t_short_type_name[]="graphene_vec3_t";

static char *nsp_graphene_vec3_t_type_as_string(void)
{
  return(graphene_vec3_t_type_name);
}

static char *nsp_graphene_vec3_t_type_short_string(NspObject *v)
{
  return(graphene_vec3_t_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for Nspgraphene_vec3_t objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

Nspgraphene_vec3_t   *nsp_graphene_vec3_t_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_graphene_vec3_t_id)  == TRUE  ) return ((Nspgraphene_vec3_t *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_graphene_vec3_t));
  return NULL;
}

int Isgraphene_vec3_tObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_graphene_vec3_t_id);
}

int Isgraphene_vec3_t(NspObject *O)
{
  return nsp_object_type(O,nsp_type_graphene_vec3_t_id);
}

Nspgraphene_vec3_t  *Getgraphene_vec3_tCopy(Stack stack, int i)
{
  if (  Getgraphene_vec3_t(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

Nspgraphene_vec3_t  *Getgraphene_vec3_t(Stack stack, int i)
{
  Nspgraphene_vec3_t *M;
  if (( M = nsp_graphene_vec3_t_object(NthObj(i))) == NULLGRAPHENE_VEC3_T)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for boxed 
 */

Nspgraphene_vec3_t *graphene_vec3_t_copy(Nspgraphene_vec3_t *self)
{
  return gboxed_create(NVOID,((NspGBoxed *) self)->gtype,((NspGBoxed *) self)->boxed, TRUE, TRUE,
                              (NspTypeBase *) nsp_type_graphene_vec3_t);
}

/*-------------------------------------------------------------------
 * wrappers for the graphene_vec3_t
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int
_wrap_graphene_vec3_alloc (Stack stack, int rhs, int opt, int lhs)
{
  GObject *ret; NspObject *nsp_ret;
  CheckRhs(0,0);
  if ((ret = (GObject *)graphene_vec3_alloc())== NULL) return RET_BUG;

  nsp_type_graphene_vec3_t = new_type_graphene_vec3_t(T_BASE);
  nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC3, ret,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_vec3_t);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

#line 2180 "codegen-4.0/graphene.override"
#line 2181 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_vec3_add(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check, t_end};
  NspObject *nsp_o = NULL;
  NspGBoxed *p_b;
  graphene_vec3_t p_res;
  CheckLhs(0,1);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_graphene_vec3_t, &p_b) == FAIL) return RET_BUG;
  graphene_vec3_add(NSP_GBOXED_GET(self, graphene_vec3_t), NSP_GBOXED_GET(p_b, graphene_vec3_t), &p_res);
  nsp_type_graphene_vec3_t = new_type_graphene_vec3_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC3,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_vec3_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 8872 "graphene.c"


#line 2200 "codegen-4.0/graphene.override"
#line 2201 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_vec3_cross(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check, t_end};
  NspObject *nsp_o = NULL;
  NspGBoxed *p_b;
  graphene_vec3_t p_res;
  CheckLhs(0,1);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_graphene_vec3_t, &p_b) == FAIL) return RET_BUG;
  graphene_vec3_cross(NSP_GBOXED_GET(self, graphene_vec3_t), NSP_GBOXED_GET(p_b, graphene_vec3_t), &p_res);
  nsp_type_graphene_vec3_t = new_type_graphene_vec3_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC3,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_vec3_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 8894 "graphene.c"


#line 2220 "codegen-4.0/graphene.override"
#line 2221 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_vec3_divide(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check, t_end};
  NspObject *nsp_o = NULL;
  NspGBoxed *p_b;
  graphene_vec3_t p_res;
  CheckLhs(0,1);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_graphene_vec3_t, &p_b) == FAIL) return RET_BUG;
  graphene_vec3_divide(NSP_GBOXED_GET(self, graphene_vec3_t), NSP_GBOXED_GET(p_b, graphene_vec3_t), &p_res);
  nsp_type_graphene_vec3_t = new_type_graphene_vec3_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC3,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_vec3_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 8916 "graphene.c"


static int _wrap_graphene_vec3_dot(Nspgraphene_vec3_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  graphene_vec3_t *b = NULL;
  NspObject *nsp_b = NULL;
  double ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_b) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_b, GRAPHENE_TYPE_VEC3))
      b = nspg_boxed_get(nsp_b, graphene_vec3_t);
  else {
      Scierror( "Error: b should be a graphene_vec3_t\n");
      return RET_BUG;
  }
  ret =graphene_vec3_dot(NSP_GBOXED_GET(self, graphene_vec3_t),b);
  if ( nsp_move_double(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_graphene_vec3_equal(Nspgraphene_vec3_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  graphene_vec3_t *v2 = NULL;
  NspObject *nsp_v2 = NULL;
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_v2) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_v2, GRAPHENE_TYPE_VEC3))
      v2 = nspg_boxed_get(nsp_v2, graphene_vec3_t);
  else {
      Scierror( "Error: v2 should be a graphene_vec3_t\n");
      return RET_BUG;
  }
  ret =graphene_vec3_equal(NSP_GBOXED_GET(self, graphene_vec3_t),v2);
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_graphene_vec3_get_x(Nspgraphene_vec3_t *self,Stack stack,int rhs,int opt,int lhs)
{
  double ret;
  CheckRhs(0,0);
  ret =graphene_vec3_get_x(NSP_GBOXED_GET(self, graphene_vec3_t));
  if ( nsp_move_double(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

#line 2240 "codegen-4.0/graphene.override"
#line 2241 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_vec3_get_xy(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  NspObject *nsp_o = NULL;
  graphene_vec2_t p_res;
  CheckLhs(0,1);
  CheckRhs(0,0);
  graphene_vec3_get_xy(NSP_GBOXED_GET(self, graphene_vec3_t), &p_res);
  nsp_type_graphene_vec2_t = new_type_graphene_vec2_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC2,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_vec2_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 8981 "graphene.c"


#line 2258 "codegen-4.0/graphene.override"
#line 2259 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_vec3_get_xy0(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  NspObject *nsp_o = NULL;
  graphene_vec3_t p_res;
  CheckLhs(0,1);
  CheckRhs(0,0);
  graphene_vec3_get_xy0(NSP_GBOXED_GET(self, graphene_vec3_t), &p_res);
  nsp_type_graphene_vec3_t = new_type_graphene_vec3_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC3,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_vec3_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 9001 "graphene.c"


#line 2276 "codegen-4.0/graphene.override"
#line 2277 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_vec3_get_xyz0(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  NspObject *nsp_o = NULL;
  graphene_vec4_t p_res;
  CheckLhs(0,1);
  CheckRhs(0,0);
  graphene_vec3_get_xyz0(NSP_GBOXED_GET(self, graphene_vec3_t), &p_res);
  nsp_type_graphene_vec4_t = new_type_graphene_vec4_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC4,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_vec4_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 9021 "graphene.c"


#line 2294 "codegen-4.0/graphene.override"
#line 2295 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_vec3_get_xyz1(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  NspObject *nsp_o = NULL;
  graphene_vec4_t p_res;
  CheckLhs(0,1);
  CheckRhs(0,0);
  graphene_vec3_get_xyz1(NSP_GBOXED_GET(self, graphene_vec3_t), &p_res);
  nsp_type_graphene_vec4_t = new_type_graphene_vec4_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC4,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_vec4_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 9041 "graphene.c"


#line 2312 "codegen-4.0/graphene.override"
#line 2313 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_vec3_get_xyzw(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {s_double, t_end};
  NspObject *nsp_o = NULL;
  double p_w;
  graphene_vec4_t p_res;
  CheckLhs(0,1);
  if ( GetArgs(stack,rhs,opt,T,&p_w) == FAIL) return RET_BUG;
  graphene_vec3_get_xyzw(NSP_GBOXED_GET(self, graphene_vec3_t), p_w, &p_res);
  nsp_type_graphene_vec4_t = new_type_graphene_vec4_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC4,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_vec4_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 9063 "graphene.c"


static int _wrap_graphene_vec3_get_y(Nspgraphene_vec3_t *self,Stack stack,int rhs,int opt,int lhs)
{
  double ret;
  CheckRhs(0,0);
  ret =graphene_vec3_get_y(NSP_GBOXED_GET(self, graphene_vec3_t));
  if ( nsp_move_double(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_graphene_vec3_get_z(Nspgraphene_vec3_t *self,Stack stack,int rhs,int opt,int lhs)
{
  double ret;
  CheckRhs(0,0);
  ret =graphene_vec3_get_z(NSP_GBOXED_GET(self, graphene_vec3_t));
  if ( nsp_move_double(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_graphene_vec3_init(Nspgraphene_vec3_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_double,s_double,s_double, t_end};
  double x, y, z;
  graphene_vec3_t *ret;
  NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&x, &y, &z) == FAIL) return RET_BUG;
  ret =graphene_vec3_init(NSP_GBOXED_GET(self, graphene_vec3_t),x,y,z);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC3, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_vec3_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_graphene_vec3_init_from_vec3(Nspgraphene_vec3_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  graphene_vec3_t *src = NULL, *ret;
  NspObject *nsp_src = NULL, *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_src) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_src, GRAPHENE_TYPE_VEC3))
      src = nspg_boxed_get(nsp_src, graphene_vec3_t);
  else {
      Scierror( "Error: src should be a graphene_vec3_t\n");
      return RET_BUG;
  }
  ret =graphene_vec3_init_from_vec3(NSP_GBOXED_GET(self, graphene_vec3_t),src);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC3, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_vec3_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

#line 2332 "codegen-4.0/graphene.override"
#line 2333 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_vec3_interpolate(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check,s_double, t_end};
  NspObject *nsp_o = NULL;
  NspGBoxed *p_v2;
  double p_factor;
  graphene_vec3_t p_res;
  CheckLhs(0,1);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_graphene_vec3_t, &p_v2, &p_factor) == FAIL) return RET_BUG;
  graphene_vec3_interpolate(NSP_GBOXED_GET(self, graphene_vec3_t), NSP_GBOXED_GET(p_v2, graphene_vec3_t), p_factor, &p_res);
  nsp_type_graphene_vec3_t = new_type_graphene_vec3_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC3,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_vec3_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 9139 "graphene.c"


static int _wrap_graphene_vec3_length(Nspgraphene_vec3_t *self,Stack stack,int rhs,int opt,int lhs)
{
  double ret;
  CheckRhs(0,0);
  ret =graphene_vec3_length(NSP_GBOXED_GET(self, graphene_vec3_t));
  if ( nsp_move_double(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

#line 2353 "codegen-4.0/graphene.override"
#line 2354 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_vec3_max(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check, t_end};
  NspObject *nsp_o = NULL;
  NspGBoxed *p_b;
  graphene_vec3_t p_res;
  CheckLhs(0,1);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_graphene_vec3_t, &p_b) == FAIL) return RET_BUG;
  graphene_vec3_max(NSP_GBOXED_GET(self, graphene_vec3_t), NSP_GBOXED_GET(p_b, graphene_vec3_t), &p_res);
  nsp_type_graphene_vec3_t = new_type_graphene_vec3_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC3,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_vec3_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 9170 "graphene.c"


#line 2373 "codegen-4.0/graphene.override"
#line 2374 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_vec3_min(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check, t_end};
  NspObject *nsp_o = NULL;
  NspGBoxed *p_b;
  graphene_vec3_t p_res;
  CheckLhs(0,1);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_graphene_vec3_t, &p_b) == FAIL) return RET_BUG;
  graphene_vec3_min(NSP_GBOXED_GET(self, graphene_vec3_t), NSP_GBOXED_GET(p_b, graphene_vec3_t), &p_res);
  nsp_type_graphene_vec3_t = new_type_graphene_vec3_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC3,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_vec3_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 9192 "graphene.c"


#line 2393 "codegen-4.0/graphene.override"
#line 2394 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_vec3_multiply(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check, t_end};
  NspObject *nsp_o = NULL;
  NspGBoxed *p_b;
  graphene_vec3_t p_res;
  CheckLhs(0,1);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_graphene_vec3_t, &p_b) == FAIL) return RET_BUG;
  graphene_vec3_multiply(NSP_GBOXED_GET(self, graphene_vec3_t), NSP_GBOXED_GET(p_b, graphene_vec3_t), &p_res);
  nsp_type_graphene_vec3_t = new_type_graphene_vec3_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC3,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_vec3_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 9214 "graphene.c"


static int _wrap_graphene_vec3_near(Nspgraphene_vec3_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj,s_double, t_end};
  graphene_vec3_t *v2 = NULL;
  NspObject *nsp_v2 = NULL;
  double epsilon;
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_v2, &epsilon) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_v2, GRAPHENE_TYPE_VEC3))
      v2 = nspg_boxed_get(nsp_v2, graphene_vec3_t);
  else {
      Scierror( "Error: v2 should be a graphene_vec3_t\n");
      return RET_BUG;
  }
  ret =graphene_vec3_near(NSP_GBOXED_GET(self, graphene_vec3_t),v2,epsilon);
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

#line 2413 "codegen-4.0/graphene.override"
#line 2414 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_vec3_negate(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  NspObject *nsp_o = NULL;
  graphene_vec3_t p_res;
  CheckLhs(0,1);
  CheckRhs(0,0);
  graphene_vec3_negate(NSP_GBOXED_GET(self, graphene_vec3_t), &p_res);
  nsp_type_graphene_vec3_t = new_type_graphene_vec3_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC3,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_vec3_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 9253 "graphene.c"


#line 2431 "codegen-4.0/graphene.override"
#line 2432 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_vec3_normalize(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  NspObject *nsp_o = NULL;
  graphene_vec3_t p_res;
  CheckLhs(0,1);
  CheckRhs(0,0);
  graphene_vec3_normalize(NSP_GBOXED_GET(self, graphene_vec3_t), &p_res);
  nsp_type_graphene_vec3_t = new_type_graphene_vec3_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC3,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_vec3_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 9273 "graphene.c"


#line 2449 "codegen-4.0/graphene.override"
#line 2450 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_vec3_scale(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {s_double, t_end};
  NspObject *nsp_o = NULL;
  double p_factor;
  graphene_vec3_t p_res;
  CheckLhs(0,1);
  if ( GetArgs(stack,rhs,opt,T,&p_factor) == FAIL) return RET_BUG;
  graphene_vec3_scale(NSP_GBOXED_GET(self, graphene_vec3_t), p_factor, &p_res);
  nsp_type_graphene_vec3_t = new_type_graphene_vec3_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC3,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_vec3_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 9295 "graphene.c"


#line 2469 "codegen-4.0/graphene.override"
#line 2470 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_vec3_subtract(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check, t_end};
  NspObject *nsp_o = NULL;
  NspGBoxed *p_b;
  graphene_vec3_t p_res;
  CheckLhs(0,1);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_graphene_vec3_t, &p_b) == FAIL) return RET_BUG;
  graphene_vec3_subtract(NSP_GBOXED_GET(self, graphene_vec3_t), NSP_GBOXED_GET(p_b, graphene_vec3_t), &p_res);
  nsp_type_graphene_vec3_t = new_type_graphene_vec3_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC3,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_vec3_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 9317 "graphene.c"


static NspMethods graphene_vec3_t_methods[] = {
  {"add",(nsp_method *) _wrap_graphene_vec3_add},
  {"cross",(nsp_method *) _wrap_graphene_vec3_cross},
  {"divide",(nsp_method *) _wrap_graphene_vec3_divide},
  {"dot",(nsp_method *) _wrap_graphene_vec3_dot},
  {"equal",(nsp_method *) _wrap_graphene_vec3_equal},
  {"get_x",(nsp_method *) _wrap_graphene_vec3_get_x},
  {"get_xy",(nsp_method *) _wrap_graphene_vec3_get_xy},
  {"get_xy0",(nsp_method *) _wrap_graphene_vec3_get_xy0},
  {"get_xyz0",(nsp_method *) _wrap_graphene_vec3_get_xyz0},
  {"get_xyz1",(nsp_method *) _wrap_graphene_vec3_get_xyz1},
  {"get_xyzw",(nsp_method *) _wrap_graphene_vec3_get_xyzw},
  {"get_y",(nsp_method *) _wrap_graphene_vec3_get_y},
  {"get_z",(nsp_method *) _wrap_graphene_vec3_get_z},
  {"init",(nsp_method *) _wrap_graphene_vec3_init},
  {"init_from_vec3",(nsp_method *) _wrap_graphene_vec3_init_from_vec3},
  {"interpolate",(nsp_method *) _wrap_graphene_vec3_interpolate},
  {"length",(nsp_method *) _wrap_graphene_vec3_length},
  {"max",(nsp_method *) _wrap_graphene_vec3_max},
  {"min",(nsp_method *) _wrap_graphene_vec3_min},
  {"multiply",(nsp_method *) _wrap_graphene_vec3_multiply},
  {"near",(nsp_method *) _wrap_graphene_vec3_near},
  {"negate",(nsp_method *) _wrap_graphene_vec3_negate},
  {"normalize",(nsp_method *) _wrap_graphene_vec3_normalize},
  {"scale",(nsp_method *) _wrap_graphene_vec3_scale},
  {"subtract",(nsp_method *) _wrap_graphene_vec3_subtract},
  { NULL, NULL}
};

static NspMethods *graphene_vec3_t_get_methods(void) { return graphene_vec3_t_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab graphene_vec3_t_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------Nspgraphene_vec4_t ----------- */


#define  Nspgraphene_vec4_t_Private 
#include <nsp/objects.h>
#include <nsp/gtk/graphene_vec4_t.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * Nspgraphene_vec4_t inherits from GBoxed 
 */

int nsp_type_graphene_vec4_t_id=0;
NspTypegraphene_vec4_t *nsp_type_graphene_vec4_t=NULL;

/*
 * Type object for Nspgraphene_vec4_t 
 * all the instance of NspTypegraphene_vec4_t share the same id. 
 * nsp_type_graphene_vec4_t: is an instance of NspTypegraphene_vec4_t 
 *    used for objects of Nspgraphene_vec4_t type (i.e built with new_graphene_vec4_t) 
 * other instances are used for derived classes 
 */
NspTypegraphene_vec4_t *new_type_graphene_vec4_t(type_mode mode)
{
  NspTypegraphene_vec4_t *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_graphene_vec4_t != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_graphene_vec4_t;
    }
  if (( type =  malloc(sizeof(NspTypeGBoxed))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gboxed(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = graphene_vec4_t_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = graphene_vec4_t_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_graphene_vec4_t;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for graphene_vec4_t */ 

  top->s_type =  (s_type_func *) nsp_graphene_vec4_t_type_as_string;
  top->sh_type = (sh_type_func *) nsp_graphene_vec4_t_type_short_string;
  /* top->create = (create_func*) int_graphene_vec4_t_create;*/

  /* specific methods for graphene_vec4_t */

  type->init = (init_func *) init_graphene_vec4_t;

  /* 
   * Nspgraphene_vec4_t interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_graphene_vec4_t_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypegraphene_vec4_t called nsp_type_graphene_vec4_t
       */
      type->id =  nsp_type_graphene_vec4_t_id = nsp_new_type_id();
      nsp_type_graphene_vec4_t = type;
      if ( nsp_register_type(nsp_type_graphene_vec4_t) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_graphene_vec4_t, GRAPHENE_TYPE_VEC4);
      return ( mode == T_BASE ) ? type : new_type_graphene_vec4_t(mode);
    }
  else 
    {
      type->id = nsp_type_graphene_vec4_t_id;
      return type;
    }
}

/*
 * initialize Nspgraphene_vec4_t instances 
 * locally and by calling initializer on parent class 
 */

static int init_graphene_vec4_t(Nspgraphene_vec4_t *Obj,NspTypegraphene_vec4_t *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of Nspgraphene_vec4_t 
 */

Nspgraphene_vec4_t *new_graphene_vec4_t() 
{
  Nspgraphene_vec4_t *loc;
  /* type must exists */
  nsp_type_graphene_vec4_t = new_type_graphene_vec4_t(T_BASE);
  if ( (loc = malloc(sizeof(Nspgraphene_vec4_t)))== NULLGRAPHENE_VEC4_T) return loc;
  /* initialize object */
  if ( init_graphene_vec4_t(loc,nsp_type_graphene_vec4_t) == FAIL) return NULLGRAPHENE_VEC4_T;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for Nspgraphene_vec4_t 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char graphene_vec4_t_type_name[]="graphene_vec4_t";
static char graphene_vec4_t_short_type_name[]="graphene_vec4_t";

static char *nsp_graphene_vec4_t_type_as_string(void)
{
  return(graphene_vec4_t_type_name);
}

static char *nsp_graphene_vec4_t_type_short_string(NspObject *v)
{
  return(graphene_vec4_t_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for Nspgraphene_vec4_t objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

Nspgraphene_vec4_t   *nsp_graphene_vec4_t_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_graphene_vec4_t_id)  == TRUE  ) return ((Nspgraphene_vec4_t *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_graphene_vec4_t));
  return NULL;
}

int Isgraphene_vec4_tObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_graphene_vec4_t_id);
}

int Isgraphene_vec4_t(NspObject *O)
{
  return nsp_object_type(O,nsp_type_graphene_vec4_t_id);
}

Nspgraphene_vec4_t  *Getgraphene_vec4_tCopy(Stack stack, int i)
{
  if (  Getgraphene_vec4_t(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

Nspgraphene_vec4_t  *Getgraphene_vec4_t(Stack stack, int i)
{
  Nspgraphene_vec4_t *M;
  if (( M = nsp_graphene_vec4_t_object(NthObj(i))) == NULLGRAPHENE_VEC4_T)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for boxed 
 */

Nspgraphene_vec4_t *graphene_vec4_t_copy(Nspgraphene_vec4_t *self)
{
  return gboxed_create(NVOID,((NspGBoxed *) self)->gtype,((NspGBoxed *) self)->boxed, TRUE, TRUE,
                              (NspTypeBase *) nsp_type_graphene_vec4_t);
}

/*-------------------------------------------------------------------
 * wrappers for the graphene_vec4_t
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int
_wrap_graphene_vec4_alloc (Stack stack, int rhs, int opt, int lhs)
{
  GObject *ret; NspObject *nsp_ret;
  CheckRhs(0,0);
  if ((ret = (GObject *)graphene_vec4_alloc())== NULL) return RET_BUG;

  nsp_type_graphene_vec4_t = new_type_graphene_vec4_t(T_BASE);
  nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC4, ret,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_vec4_t);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

#line 2489 "codegen-4.0/graphene.override"
#line 2490 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_vec4_add(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check, t_end};
  NspObject *nsp_o = NULL;
  NspGBoxed *p_b;
  graphene_vec4_t p_res;
  CheckLhs(0,1);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_graphene_vec4_t, &p_b) == FAIL) return RET_BUG;
  graphene_vec4_add(NSP_GBOXED_GET(self, graphene_vec4_t), NSP_GBOXED_GET(p_b, graphene_vec4_t), &p_res);
  nsp_type_graphene_vec4_t = new_type_graphene_vec4_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC4,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_vec4_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 9581 "graphene.c"


#line 2509 "codegen-4.0/graphene.override"
#line 2510 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_vec4_divide(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check, t_end};
  NspObject *nsp_o = NULL;
  NspGBoxed *p_b;
  graphene_vec4_t p_res;
  CheckLhs(0,1);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_graphene_vec4_t, &p_b) == FAIL) return RET_BUG;
  graphene_vec4_divide(NSP_GBOXED_GET(self, graphene_vec4_t), NSP_GBOXED_GET(p_b, graphene_vec4_t), &p_res);
  nsp_type_graphene_vec4_t = new_type_graphene_vec4_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC4,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_vec4_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 9603 "graphene.c"


static int _wrap_graphene_vec4_dot(Nspgraphene_vec4_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  graphene_vec4_t *b = NULL;
  NspObject *nsp_b = NULL;
  double ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_b) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_b, GRAPHENE_TYPE_VEC4))
      b = nspg_boxed_get(nsp_b, graphene_vec4_t);
  else {
      Scierror( "Error: b should be a graphene_vec4_t\n");
      return RET_BUG;
  }
  ret =graphene_vec4_dot(NSP_GBOXED_GET(self, graphene_vec4_t),b);
  if ( nsp_move_double(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_graphene_vec4_equal(Nspgraphene_vec4_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  graphene_vec4_t *v2 = NULL;
  NspObject *nsp_v2 = NULL;
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_v2) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_v2, GRAPHENE_TYPE_VEC4))
      v2 = nspg_boxed_get(nsp_v2, graphene_vec4_t);
  else {
      Scierror( "Error: v2 should be a graphene_vec4_t\n");
      return RET_BUG;
  }
  ret =graphene_vec4_equal(NSP_GBOXED_GET(self, graphene_vec4_t),v2);
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_graphene_vec4_get_w(Nspgraphene_vec4_t *self,Stack stack,int rhs,int opt,int lhs)
{
  double ret;
  CheckRhs(0,0);
  ret =graphene_vec4_get_w(NSP_GBOXED_GET(self, graphene_vec4_t));
  if ( nsp_move_double(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_graphene_vec4_get_x(Nspgraphene_vec4_t *self,Stack stack,int rhs,int opt,int lhs)
{
  double ret;
  CheckRhs(0,0);
  ret =graphene_vec4_get_x(NSP_GBOXED_GET(self, graphene_vec4_t));
  if ( nsp_move_double(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

#line 2529 "codegen-4.0/graphene.override"
#line 2530 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_vec4_get_xy(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  NspObject *nsp_o = NULL;
  graphene_vec2_t p_res;
  CheckLhs(0,1);
  CheckRhs(0,0);
  graphene_vec4_get_xy(NSP_GBOXED_GET(self, graphene_vec4_t), &p_res);
  nsp_type_graphene_vec2_t = new_type_graphene_vec2_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC2,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_vec2_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 9677 "graphene.c"


#line 2547 "codegen-4.0/graphene.override"
#line 2548 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_vec4_get_xyz(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  NspObject *nsp_o = NULL;
  graphene_vec3_t p_res;
  CheckLhs(0,1);
  CheckRhs(0,0);
  graphene_vec4_get_xyz(NSP_GBOXED_GET(self, graphene_vec4_t), &p_res);
  nsp_type_graphene_vec3_t = new_type_graphene_vec3_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC3,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_vec3_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 9697 "graphene.c"


static int _wrap_graphene_vec4_get_y(Nspgraphene_vec4_t *self,Stack stack,int rhs,int opt,int lhs)
{
  double ret;
  CheckRhs(0,0);
  ret =graphene_vec4_get_y(NSP_GBOXED_GET(self, graphene_vec4_t));
  if ( nsp_move_double(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_graphene_vec4_get_z(Nspgraphene_vec4_t *self,Stack stack,int rhs,int opt,int lhs)
{
  double ret;
  CheckRhs(0,0);
  ret =graphene_vec4_get_z(NSP_GBOXED_GET(self, graphene_vec4_t));
  if ( nsp_move_double(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_graphene_vec4_init(Nspgraphene_vec4_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_double,s_double,s_double,s_double, t_end};
  double x, y, z, w;
  graphene_vec4_t *ret;
  NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&x, &y, &z, &w) == FAIL) return RET_BUG;
  ret =graphene_vec4_init(NSP_GBOXED_GET(self, graphene_vec4_t),x,y,z,w);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC4, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_vec4_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_graphene_vec4_init_from_vec2(Nspgraphene_vec4_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj,s_double,s_double, t_end};
  graphene_vec2_t *src = NULL;
  NspObject *nsp_src = NULL, *nsp_ret;
  double z, w;
  graphene_vec4_t *ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_src, &z, &w) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_src, GRAPHENE_TYPE_VEC2))
      src = nspg_boxed_get(nsp_src, graphene_vec2_t);
  else {
      Scierror( "Error: src should be a graphene_vec2_t\n");
      return RET_BUG;
  }
  ret =graphene_vec4_init_from_vec2(NSP_GBOXED_GET(self, graphene_vec4_t),src,z,w);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC4, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_vec4_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_graphene_vec4_init_from_vec3(Nspgraphene_vec4_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj,s_double, t_end};
  graphene_vec3_t *src = NULL;
  NspObject *nsp_src = NULL, *nsp_ret;
  double w;
  graphene_vec4_t *ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_src, &w) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_src, GRAPHENE_TYPE_VEC3))
      src = nspg_boxed_get(nsp_src, graphene_vec3_t);
  else {
      Scierror( "Error: src should be a graphene_vec3_t\n");
      return RET_BUG;
  }
  ret =graphene_vec4_init_from_vec3(NSP_GBOXED_GET(self, graphene_vec4_t),src,w);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC4, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_vec4_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_graphene_vec4_init_from_vec4(Nspgraphene_vec4_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  graphene_vec4_t *src = NULL, *ret;
  NspObject *nsp_src = NULL, *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_src) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_src, GRAPHENE_TYPE_VEC4))
      src = nspg_boxed_get(nsp_src, graphene_vec4_t);
  else {
      Scierror( "Error: src should be a graphene_vec4_t\n");
      return RET_BUG;
  }
  ret =graphene_vec4_init_from_vec4(NSP_GBOXED_GET(self, graphene_vec4_t),src);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC4, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_vec4_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

#line 2565 "codegen-4.0/graphene.override"
#line 2566 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_vec4_interpolate(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check,s_double, t_end};
  NspObject *nsp_o = NULL;
  NspGBoxed *p_v2;
  double p_factor;
  graphene_vec4_t p_res;
  CheckLhs(0,1);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_graphene_vec4_t, &p_v2, &p_factor) == FAIL) return RET_BUG;
  graphene_vec4_interpolate(NSP_GBOXED_GET(self, graphene_vec4_t), NSP_GBOXED_GET(p_v2, graphene_vec4_t), p_factor, &p_res);
  nsp_type_graphene_vec4_t = new_type_graphene_vec4_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC4,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_vec4_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 9817 "graphene.c"


static int _wrap_graphene_vec4_length(Nspgraphene_vec4_t *self,Stack stack,int rhs,int opt,int lhs)
{
  double ret;
  CheckRhs(0,0);
  ret =graphene_vec4_length(NSP_GBOXED_GET(self, graphene_vec4_t));
  if ( nsp_move_double(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

#line 2586 "codegen-4.0/graphene.override"
#line 2587 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_vec4_max(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check, t_end};
  NspObject *nsp_o = NULL;
  NspGBoxed *p_b;
  graphene_vec4_t p_res;
  CheckLhs(0,1);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_graphene_vec4_t, &p_b) == FAIL) return RET_BUG;
  graphene_vec4_max(NSP_GBOXED_GET(self, graphene_vec4_t), NSP_GBOXED_GET(p_b, graphene_vec4_t), &p_res);
  nsp_type_graphene_vec4_t = new_type_graphene_vec4_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC4,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_vec4_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 9848 "graphene.c"


#line 2606 "codegen-4.0/graphene.override"
#line 2607 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_vec4_min(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check, t_end};
  NspObject *nsp_o = NULL;
  NspGBoxed *p_b;
  graphene_vec4_t p_res;
  CheckLhs(0,1);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_graphene_vec4_t, &p_b) == FAIL) return RET_BUG;
  graphene_vec4_min(NSP_GBOXED_GET(self, graphene_vec4_t), NSP_GBOXED_GET(p_b, graphene_vec4_t), &p_res);
  nsp_type_graphene_vec4_t = new_type_graphene_vec4_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC4,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_vec4_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 9870 "graphene.c"


#line 2626 "codegen-4.0/graphene.override"
#line 2627 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_vec4_multiply(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check, t_end};
  NspObject *nsp_o = NULL;
  NspGBoxed *p_b;
  graphene_vec4_t p_res;
  CheckLhs(0,1);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_graphene_vec4_t, &p_b) == FAIL) return RET_BUG;
  graphene_vec4_multiply(NSP_GBOXED_GET(self, graphene_vec4_t), NSP_GBOXED_GET(p_b, graphene_vec4_t), &p_res);
  nsp_type_graphene_vec4_t = new_type_graphene_vec4_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC4,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_vec4_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 9892 "graphene.c"


static int _wrap_graphene_vec4_near(Nspgraphene_vec4_t *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj,s_double, t_end};
  graphene_vec4_t *v2 = NULL;
  NspObject *nsp_v2 = NULL;
  double epsilon;
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_v2, &epsilon) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_v2, GRAPHENE_TYPE_VEC4))
      v2 = nspg_boxed_get(nsp_v2, graphene_vec4_t);
  else {
      Scierror( "Error: v2 should be a graphene_vec4_t\n");
      return RET_BUG;
  }
  ret =graphene_vec4_near(NSP_GBOXED_GET(self, graphene_vec4_t),v2,epsilon);
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

#line 2646 "codegen-4.0/graphene.override"
#line 2647 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_vec4_negate(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  NspObject *nsp_o = NULL;
  graphene_vec4_t p_res;
  CheckLhs(0,1);
  CheckRhs(0,0);
  graphene_vec4_negate(NSP_GBOXED_GET(self, graphene_vec4_t), &p_res);
  nsp_type_graphene_vec4_t = new_type_graphene_vec4_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC4,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_vec4_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 9931 "graphene.c"


#line 2664 "codegen-4.0/graphene.override"
#line 2665 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_vec4_normalize(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  NspObject *nsp_o = NULL;
  graphene_vec4_t p_res;
  CheckLhs(0,1);
  CheckRhs(0,0);
  graphene_vec4_normalize(NSP_GBOXED_GET(self, graphene_vec4_t), &p_res);
  nsp_type_graphene_vec4_t = new_type_graphene_vec4_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC4,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_vec4_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 9951 "graphene.c"


#line 2682 "codegen-4.0/graphene.override"
#line 2683 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_vec4_scale(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {s_double, t_end};
  NspObject *nsp_o = NULL;
  double p_factor;
  graphene_vec4_t p_res;
  CheckLhs(0,1);
  if ( GetArgs(stack,rhs,opt,T,&p_factor) == FAIL) return RET_BUG;
  graphene_vec4_scale(NSP_GBOXED_GET(self, graphene_vec4_t), p_factor, &p_res);
  nsp_type_graphene_vec4_t = new_type_graphene_vec4_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC4,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_vec4_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 9973 "graphene.c"


#line 2702 "codegen-4.0/graphene.override"
#line 2703 "codegen-4.0/graphene-gen.override"
static int
_wrap_graphene_vec4_subtract(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check, t_end};
  NspObject *nsp_o = NULL;
  NspGBoxed *p_b;
  graphene_vec4_t p_res;
  CheckLhs(0,1);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_graphene_vec4_t, &p_b) == FAIL) return RET_BUG;
  graphene_vec4_subtract(NSP_GBOXED_GET(self, graphene_vec4_t), NSP_GBOXED_GET(p_b, graphene_vec4_t), &p_res);
  nsp_type_graphene_vec4_t = new_type_graphene_vec4_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC4,&p_res,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_vec4_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}
#line 9994 "graphene.c"


static NspMethods graphene_vec4_t_methods[] = {
  {"add",(nsp_method *) _wrap_graphene_vec4_add},
  {"divide",(nsp_method *) _wrap_graphene_vec4_divide},
  {"dot",(nsp_method *) _wrap_graphene_vec4_dot},
  {"equal",(nsp_method *) _wrap_graphene_vec4_equal},
  {"get_w",(nsp_method *) _wrap_graphene_vec4_get_w},
  {"get_x",(nsp_method *) _wrap_graphene_vec4_get_x},
  {"get_xy",(nsp_method *) _wrap_graphene_vec4_get_xy},
  {"get_xyz",(nsp_method *) _wrap_graphene_vec4_get_xyz},
  {"get_y",(nsp_method *) _wrap_graphene_vec4_get_y},
  {"get_z",(nsp_method *) _wrap_graphene_vec4_get_z},
  {"init",(nsp_method *) _wrap_graphene_vec4_init},
  {"init_from_vec2",(nsp_method *) _wrap_graphene_vec4_init_from_vec2},
  {"init_from_vec3",(nsp_method *) _wrap_graphene_vec4_init_from_vec3},
  {"init_from_vec4",(nsp_method *) _wrap_graphene_vec4_init_from_vec4},
  {"interpolate",(nsp_method *) _wrap_graphene_vec4_interpolate},
  {"length",(nsp_method *) _wrap_graphene_vec4_length},
  {"max",(nsp_method *) _wrap_graphene_vec4_max},
  {"min",(nsp_method *) _wrap_graphene_vec4_min},
  {"multiply",(nsp_method *) _wrap_graphene_vec4_multiply},
  {"near",(nsp_method *) _wrap_graphene_vec4_near},
  {"negate",(nsp_method *) _wrap_graphene_vec4_negate},
  {"normalize",(nsp_method *) _wrap_graphene_vec4_normalize},
  {"scale",(nsp_method *) _wrap_graphene_vec4_scale},
  {"subtract",(nsp_method *) _wrap_graphene_vec4_subtract},
  { NULL, NULL}
};

static NspMethods *graphene_vec4_t_get_methods(void) { return graphene_vec4_t_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab graphene_vec4_t_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;

/*-------------------------------------------
 * functions 
 *-------------------------------------------*/
int _wrap_graphene_box_empty(Stack stack, int rhs, int opt, int lhs) /* graphene_box_empty */
{
  const graphene_box_t *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =graphene_box_empty();
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_BOX, (gpointer) ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_box_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

int _wrap_graphene_box_infinite(Stack stack, int rhs, int opt, int lhs) /* graphene_box_infinite */
{
  const graphene_box_t *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =graphene_box_infinite();
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_BOX, (gpointer) ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_box_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

int _wrap_graphene_box_minus_one(Stack stack, int rhs, int opt, int lhs) /* graphene_box_minus_one */
{
  const graphene_box_t *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =graphene_box_minus_one();
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_BOX, (gpointer) ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_box_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

int _wrap_graphene_box_one(Stack stack, int rhs, int opt, int lhs) /* graphene_box_one */
{
  const graphene_box_t *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =graphene_box_one();
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_BOX, (gpointer) ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_box_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

int _wrap_graphene_box_one_minus_one(Stack stack, int rhs, int opt, int lhs) /* graphene_box_one_minus_one */
{
  const graphene_box_t *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =graphene_box_one_minus_one();
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_BOX, (gpointer) ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_box_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

int _wrap_graphene_box_zero(Stack stack, int rhs, int opt, int lhs) /* graphene_box_zero */
{
  const graphene_box_t *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =graphene_box_zero();
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_BOX, (gpointer) ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_box_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

int _wrap_graphene_point_zero(Stack stack, int rhs, int opt, int lhs) /* graphene_point_zero */
{
  const graphene_point_t *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =graphene_point_zero();
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_POINT, (gpointer) ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_point_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

int _wrap_graphene_point3d_zero(Stack stack, int rhs, int opt, int lhs) /* graphene_point3d_zero */
{
  const graphene_point3d_t *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =graphene_point3d_zero();
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_POINT3D, (gpointer) ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_point3d_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

int _wrap_graphene_rect_alloc(Stack stack, int rhs, int opt, int lhs) /* graphene_rect_alloc */
{
  graphene_rect_t *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =graphene_rect_alloc();
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_RECT, ret, FALSE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_rect_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

int _wrap_graphene_rect_zero(Stack stack, int rhs, int opt, int lhs) /* graphene_rect_zero */
{
  const graphene_rect_t *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =graphene_rect_zero();
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_RECT, (gpointer) ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_rect_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

int _wrap_graphene_size_zero(Stack stack, int rhs, int opt, int lhs) /* graphene_size_zero */
{
  const graphene_size_t *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =graphene_size_zero();
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_SIZE, (gpointer) ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_size_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

int _wrap_graphene_vec2_one(Stack stack, int rhs, int opt, int lhs) /* graphene_vec2_one */
{
  const graphene_vec2_t *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =graphene_vec2_one();
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC2, (gpointer) ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_vec2_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

int _wrap_graphene_vec2_x_axis(Stack stack, int rhs, int opt, int lhs) /* graphene_vec2_x_axis */
{
  const graphene_vec2_t *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =graphene_vec2_x_axis();
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC2, (gpointer) ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_vec2_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

int _wrap_graphene_vec2_y_axis(Stack stack, int rhs, int opt, int lhs) /* graphene_vec2_y_axis */
{
  const graphene_vec2_t *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =graphene_vec2_y_axis();
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC2, (gpointer) ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_vec2_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

int _wrap_graphene_vec2_zero(Stack stack, int rhs, int opt, int lhs) /* graphene_vec2_zero */
{
  const graphene_vec2_t *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =graphene_vec2_zero();
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC2, (gpointer) ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_vec2_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

int _wrap_graphene_vec3_one(Stack stack, int rhs, int opt, int lhs) /* graphene_vec3_one */
{
  const graphene_vec3_t *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =graphene_vec3_one();
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC3, (gpointer) ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_vec3_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

int _wrap_graphene_vec3_x_axis(Stack stack, int rhs, int opt, int lhs) /* graphene_vec3_x_axis */
{
  const graphene_vec3_t *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =graphene_vec3_x_axis();
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC3, (gpointer) ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_vec3_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

int _wrap_graphene_vec3_y_axis(Stack stack, int rhs, int opt, int lhs) /* graphene_vec3_y_axis */
{
  const graphene_vec3_t *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =graphene_vec3_y_axis();
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC3, (gpointer) ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_vec3_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

int _wrap_graphene_vec3_z_axis(Stack stack, int rhs, int opt, int lhs) /* graphene_vec3_z_axis */
{
  const graphene_vec3_t *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =graphene_vec3_z_axis();
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC3, (gpointer) ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_vec3_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

int _wrap_graphene_vec3_zero(Stack stack, int rhs, int opt, int lhs) /* graphene_vec3_zero */
{
  const graphene_vec3_t *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =graphene_vec3_zero();
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC3, (gpointer) ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_vec3_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

int _wrap_graphene_vec4_one(Stack stack, int rhs, int opt, int lhs) /* graphene_vec4_one */
{
  const graphene_vec4_t *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =graphene_vec4_one();
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC4, (gpointer) ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_vec4_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

int _wrap_graphene_vec4_w_axis(Stack stack, int rhs, int opt, int lhs) /* graphene_vec4_w_axis */
{
  const graphene_vec4_t *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =graphene_vec4_w_axis();
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC4, (gpointer) ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_vec4_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

int _wrap_graphene_vec4_x_axis(Stack stack, int rhs, int opt, int lhs) /* graphene_vec4_x_axis */
{
  const graphene_vec4_t *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =graphene_vec4_x_axis();
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC4, (gpointer) ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_vec4_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

int _wrap_graphene_vec4_y_axis(Stack stack, int rhs, int opt, int lhs) /* graphene_vec4_y_axis */
{
  const graphene_vec4_t *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =graphene_vec4_y_axis();
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC4, (gpointer) ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_vec4_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

int _wrap_graphene_vec4_z_axis(Stack stack, int rhs, int opt, int lhs) /* graphene_vec4_z_axis */
{
  const graphene_vec4_t *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =graphene_vec4_z_axis();
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC4, (gpointer) ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_vec4_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

int _wrap_graphene_vec4_zero(Stack stack, int rhs, int opt, int lhs) /* graphene_vec4_zero */
{
  const graphene_vec4_t *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =graphene_vec4_zero();
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC4, (gpointer) ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_vec4_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

/*----------------------------------------------------
 * Interface 
 * i.e a set of function which are accessible at nsp level
 *----------------------------------------------------*/

static OpTab graphene_func[]={
  { "graphene_box_alloc", _wrap_graphene_box_alloc},
  { "graphene_euler_alloc", _wrap_graphene_euler_alloc},
  { "graphene_frustum_alloc", _wrap_graphene_frustum_alloc},
  { "graphene_matrix_alloc", _wrap_graphene_matrix_alloc},
  { "graphene_plane_alloc", _wrap_graphene_plane_alloc},
  { "graphene_point_alloc", _wrap_graphene_point_alloc},
  { "graphene_point3d_alloc", _wrap_graphene_point3d_alloc},
  { "graphene_quad_alloc", _wrap_graphene_quad_alloc},
  { "graphene_quaternion_alloc", _wrap_graphene_quaternion_alloc},
  { "graphene_ray_alloc", _wrap_graphene_ray_alloc},
  { "graphene_size_alloc", _wrap_graphene_size_alloc},
  { "graphene_sphere_alloc", _wrap_graphene_sphere_alloc},
  { "graphene_triangle_alloc", _wrap_graphene_triangle_alloc},
  { "graphene_vec2_alloc", _wrap_graphene_vec2_alloc},
  { "graphene_vec3_alloc", _wrap_graphene_vec3_alloc},
  { "graphene_vec4_alloc", _wrap_graphene_vec4_alloc},
  { "graphene_box_empty", _wrap_graphene_box_empty},
  { "graphene_box_infinite", _wrap_graphene_box_infinite},
  { "graphene_box_minus_one", _wrap_graphene_box_minus_one},
  { "graphene_box_one", _wrap_graphene_box_one},
  { "graphene_box_one_minus_one", _wrap_graphene_box_one_minus_one},
  { "graphene_box_zero", _wrap_graphene_box_zero},
  { "graphene_point_zero", _wrap_graphene_point_zero},
  { "graphene_point3d_zero", _wrap_graphene_point3d_zero},
  { "graphene_rect_alloc", _wrap_graphene_rect_alloc},
  { "graphene_rect_zero", _wrap_graphene_rect_zero},
  { "graphene_size_zero", _wrap_graphene_size_zero},
  { "graphene_vec2_one", _wrap_graphene_vec2_one},
  { "graphene_vec2_x_axis", _wrap_graphene_vec2_x_axis},
  { "graphene_vec2_y_axis", _wrap_graphene_vec2_y_axis},
  { "graphene_vec2_zero", _wrap_graphene_vec2_zero},
  { "graphene_vec3_one", _wrap_graphene_vec3_one},
  { "graphene_vec3_x_axis", _wrap_graphene_vec3_x_axis},
  { "graphene_vec3_y_axis", _wrap_graphene_vec3_y_axis},
  { "graphene_vec3_z_axis", _wrap_graphene_vec3_z_axis},
  { "graphene_vec3_zero", _wrap_graphene_vec3_zero},
  { "graphene_vec4_one", _wrap_graphene_vec4_one},
  { "graphene_vec4_w_axis", _wrap_graphene_vec4_w_axis},
  { "graphene_vec4_x_axis", _wrap_graphene_vec4_x_axis},
  { "graphene_vec4_y_axis", _wrap_graphene_vec4_y_axis},
  { "graphene_vec4_z_axis", _wrap_graphene_vec4_z_axis},
  { "graphene_vec4_zero", _wrap_graphene_vec4_zero},
  { NULL, NULL}
};

/* call ith function in the graphene interface */

int graphene_Interf(int i, Stack stack, int rhs, int opt, int lhs)
{
  return (*(graphene_func[i].fonc))(stack,rhs,opt,lhs);
}

/* used to walk through the interface table 
    (for adding or removing functions) */

void graphene_Interf_Info(int i, char **fname, function ( **f))
{
  *fname = graphene_func[i].name;
  *f = graphene_func[i].fonc;
}

/* ----------- enums and flags ----------- */

void
graphene_add_constants(NspObject *module, const gchar *strip_prefix)
{
/* enum or flags without typecode: graphene_euler_order_t */
/* enum or flags without typecode: graphene_ray_intersection_kind_t */
}

void nsp_initialize_graphene_types(void)
{
  new_type_graphene_box_t(T_BASE);
  new_type_graphene_euler_t(T_BASE);
  new_type_graphene_frustum_t(T_BASE);
  new_type_graphene_matrix_t(T_BASE);
  new_type_graphene_plane_t(T_BASE);
  new_type_graphene_point_t(T_BASE);
  new_type_graphene_point3d_t(T_BASE);
  new_type_graphene_quad_t(T_BASE);
  new_type_graphene_quaternion_t(T_BASE);
  new_type_graphene_ray_t(T_BASE);
  new_type_graphene_rect_t(T_BASE);
  new_type_graphene_size_t(T_BASE);
  new_type_graphene_sphere_t(T_BASE);
  new_type_graphene_triangle_t(T_BASE);
  new_type_graphene_vec2_t(T_BASE);
  new_type_graphene_vec3_t(T_BASE);
  new_type_graphene_vec4_t(T_BASE);
}

#line 10470 "graphene.c"
