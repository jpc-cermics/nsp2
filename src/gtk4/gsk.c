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





#line 4 "codegen-4.0/gsk.override"
#include <gtk/gtk.h>
#include <graphene-gobject.h>
#include <cairo/cairo.h>
#include <cairo/cairo-gobject.h>
#include <nsp/nsp.h>
#include <nsp/none.h>
#include <nsp/gtk/gboxed.h>
#include <nsp/gtk/gobject.h>
#include <nsp/gtk/gobject-util.h>
#include <nsp/gtk/cairo_t.h>
#include <nsp/gtk/cairo_surface_t.h>
#include <nsp/gtk/cairo_region_t.h>
#line 41 "gsk.c"
/* ---------- types from other modules ---------- */
#include <nsp/gtk/gobject.h>
#include <nsp/gtk/gdkdisplay.h>
#include <nsp/gtk/gdksurface.h>
#include <nsp/gtk/gdktexture.h>
#include <nsp/gtk/graphene_matrix_t.h>
#include <nsp/gtk/graphene_point3d_t.h>
#include <nsp/gtk/graphene_point_t.h>
#include <nsp/gtk/graphene_rect_t.h>
#include <nsp/gtk/graphene_vec2_t.h>
#include <nsp/gtk/graphene_vec3_t.h>
#include <nsp/gtk/graphene_vec4_t.h>
#include <nsp/gtk/pangofont.h>
#include <nsp/gtk/pangolayout.h>
/* ---------- forward type declarations ---------- */
#include <nsp/gtk/gskcomponenttransfer.h>
#include <nsp/gtk/gskpath.h>
#include <nsp/gtk/gskpathbuilder.h>
#include <nsp/gtk/gskpathmeasure.h>
#include <nsp/gtk/gskpathpoint.h>
#include <nsp/gtk/gskrenderreplay.h>
#include <nsp/gtk/gskshaderargsbuilder.h>
#include <nsp/gtk/gskstroke.h>
#include <nsp/gtk/gsktransform.h>
#include <nsp/gtk/gskcairorenderer.h>
#include <nsp/gtk/gskglrenderer.h>
#include <nsp/gtk/gskglshader.h>
#include <nsp/gtk/gskrenderer.h>
#include <nsp/gtk/gskvulkanrenderer.h>


/* -----------NspGskComponentTransfer ----------- */


#define  NspGskComponentTransfer_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gskcomponenttransfer.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGskComponentTransfer inherits from GBoxed 
 */

int nsp_type_gskcomponenttransfer_id=0;
NspTypeGskComponentTransfer *nsp_type_gskcomponenttransfer=NULL;

/*
 * Type object for NspGskComponentTransfer 
 * all the instance of NspTypeGskComponentTransfer share the same id. 
 * nsp_type_gskcomponenttransfer: is an instance of NspTypeGskComponentTransfer 
 *    used for objects of NspGskComponentTransfer type (i.e built with new_gskcomponenttransfer) 
 * other instances are used for derived classes 
 */
NspTypeGskComponentTransfer *new_type_gskcomponenttransfer(type_mode mode)
{
  NspTypeGskComponentTransfer *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gskcomponenttransfer != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gskcomponenttransfer;
    }
  if (( type =  malloc(sizeof(NspTypeGBoxed))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gboxed(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gskcomponenttransfer_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gskcomponenttransfer_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gskcomponenttransfer;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gskcomponenttransfer */ 

  top->s_type =  (s_type_func *) nsp_gskcomponenttransfer_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gskcomponenttransfer_type_short_string;
  /* top->create = (create_func*) int_gskcomponenttransfer_create;*/

  /* specific methods for gskcomponenttransfer */

  type->init = (init_func *) init_gskcomponenttransfer;

  /* 
   * NspGskComponentTransfer interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gskcomponenttransfer_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGskComponentTransfer called nsp_type_gskcomponenttransfer
       */
      type->id =  nsp_type_gskcomponenttransfer_id = nsp_new_type_id();
      nsp_type_gskcomponenttransfer = type;
      if ( nsp_register_type(nsp_type_gskcomponenttransfer) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gskcomponenttransfer, GSK_TYPE_COMPONENT_TRANSFER);
      return ( mode == T_BASE ) ? type : new_type_gskcomponenttransfer(mode);
    }
  else 
    {
      type->id = nsp_type_gskcomponenttransfer_id;
      return type;
    }
}

/*
 * initialize NspGskComponentTransfer instances 
 * locally and by calling initializer on parent class 
 */

static int init_gskcomponenttransfer(NspGskComponentTransfer *Obj,NspTypeGskComponentTransfer *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGskComponentTransfer 
 */

NspGskComponentTransfer *new_gskcomponenttransfer() 
{
  NspGskComponentTransfer *loc;
  /* type must exists */
  nsp_type_gskcomponenttransfer = new_type_gskcomponenttransfer(T_BASE);
  if ( (loc = malloc(sizeof(NspGskComponentTransfer)))== NULLGSKCOMPONENTTRANSFER) return loc;
  /* initialize object */
  if ( init_gskcomponenttransfer(loc,nsp_type_gskcomponenttransfer) == FAIL) return NULLGSKCOMPONENTTRANSFER;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGskComponentTransfer 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gskcomponenttransfer_type_name[]="GskComponentTransfer";
static char gskcomponenttransfer_short_type_name[]="GskComponentTransfer";

static char *nsp_gskcomponenttransfer_type_as_string(void)
{
  return(gskcomponenttransfer_type_name);
}

static char *nsp_gskcomponenttransfer_type_short_string(NspObject *v)
{
  return(gskcomponenttransfer_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGskComponentTransfer objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGskComponentTransfer   *nsp_gskcomponenttransfer_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gskcomponenttransfer_id)  == TRUE  ) return ((NspGskComponentTransfer *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gskcomponenttransfer));
  return NULL;
}

int IsGskComponentTransferObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gskcomponenttransfer_id);
}

int IsGskComponentTransfer(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gskcomponenttransfer_id);
}

NspGskComponentTransfer  *GetGskComponentTransferCopy(Stack stack, int i)
{
  if (  GetGskComponentTransfer(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGskComponentTransfer  *GetGskComponentTransfer(Stack stack, int i)
{
  NspGskComponentTransfer *M;
  if (( M = nsp_gskcomponenttransfer_object(NthObj(i))) == NULLGSKCOMPONENTTRANSFER)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for boxed 
 */

NspGskComponentTransfer *gskcomponenttransfer_copy(NspGskComponentTransfer *self)
{
  return gboxed_create(NVOID,((NspGBoxed *) self)->gtype,((NspGBoxed *) self)->boxed, TRUE, TRUE,
                              (NspTypeBase *) nsp_type_gskcomponenttransfer);
}

/*-------------------------------------------------------------------
 * wrappers for the GskComponentTransfer
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int
_wrap_gsk_component_transfer_new_linear (Stack stack, int rhs, int opt, int lhs)
{
  int_types T[] = {s_double,s_double, t_end};
  double m, b;
  GObject *ret; NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&m, &b) == FAIL) return RET_BUG;
  if ((ret = (GObject *)gsk_component_transfer_new_linear(m,b))== NULL) return RET_BUG;

  nsp_type_gskcomponenttransfer = new_type_gskcomponenttransfer(T_BASE);
  nsp_ret = (NspObject *) gboxed_create(NVOID,GSK_TYPE_COMPONENT_TRANSFER, ret,TRUE,TRUE,(NspTypeBase *) nsp_type_gskcomponenttransfer);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int
_wrap_gsk_component_transfer_new_levels (Stack stack, int rhs, int opt, int lhs)
{
  int_types T[] = {s_double, t_end};
  double n;
  GObject *ret; NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&n) == FAIL) return RET_BUG;
  if ((ret = (GObject *)gsk_component_transfer_new_levels(n))== NULL) return RET_BUG;

  nsp_type_gskcomponenttransfer = new_type_gskcomponenttransfer(T_BASE);
  nsp_ret = (NspObject *) gboxed_create(NVOID,GSK_TYPE_COMPONENT_TRANSFER, ret,TRUE,TRUE,(NspTypeBase *) nsp_type_gskcomponenttransfer);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int
_wrap_gsk_component_transfer_new_identity (Stack stack, int rhs, int opt, int lhs)
{
  GObject *ret; NspObject *nsp_ret;
  CheckRhs(0,0);
  if ((ret = (GObject *)gsk_component_transfer_new_identity())== NULL) return RET_BUG;

  nsp_type_gskcomponenttransfer = new_type_gskcomponenttransfer(T_BASE);
  nsp_ret = (NspObject *) gboxed_create(NVOID,GSK_TYPE_COMPONENT_TRANSFER, ret,TRUE,TRUE,(NspTypeBase *) nsp_type_gskcomponenttransfer);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int
_wrap_gsk_component_transfer_new_gamma (Stack stack, int rhs, int opt, int lhs)
{
  int_types T[] = {s_double,s_double,s_double, t_end};
  double amp, exp, ofs;
  GObject *ret; NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&amp, &exp, &ofs) == FAIL) return RET_BUG;
  if ((ret = (GObject *)gsk_component_transfer_new_gamma(amp,exp,ofs))== NULL) return RET_BUG;

  nsp_type_gskcomponenttransfer = new_type_gskcomponenttransfer(T_BASE);
  nsp_ret = (NspObject *) gboxed_create(NVOID,GSK_TYPE_COMPONENT_TRANSFER, ret,TRUE,TRUE,(NspTypeBase *) nsp_type_gskcomponenttransfer);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gsk_component_transfer_copy(NspGskComponentTransfer *self,Stack stack,int rhs,int opt,int lhs)
{
  GskComponentTransfer *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
  ret =gsk_component_transfer_copy(NSP_GBOXED_GET(self, GskComponentTransfer));
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GSK_TYPE_COMPONENT_TRANSFER, ret, FALSE, TRUE,
                                             (NspTypeBase *) nsp_type_gskcomponenttransfer))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gsk_component_transfer_free(NspGskComponentTransfer *self,Stack stack,int rhs,int opt,int lhs)
{
  CheckRhs(0,0);
  gsk_component_transfer_free(NSP_GBOXED_GET(self, GskComponentTransfer));
  return 0;
}

static NspMethods gskcomponenttransfer_methods[] = {
  {"copy",(nsp_method *) _wrap_gsk_component_transfer_copy},
  {"free",(nsp_method *) _wrap_gsk_component_transfer_free},
  { NULL, NULL}
};

static NspMethods *gskcomponenttransfer_get_methods(void) { return gskcomponenttransfer_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gskcomponenttransfer_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGskPath ----------- */


#define  NspGskPath_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gskpath.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGskPath inherits from GBoxed 
 */

int nsp_type_gskpath_id=0;
NspTypeGskPath *nsp_type_gskpath=NULL;

/*
 * Type object for NspGskPath 
 * all the instance of NspTypeGskPath share the same id. 
 * nsp_type_gskpath: is an instance of NspTypeGskPath 
 *    used for objects of NspGskPath type (i.e built with new_gskpath) 
 * other instances are used for derived classes 
 */
NspTypeGskPath *new_type_gskpath(type_mode mode)
{
  NspTypeGskPath *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gskpath != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gskpath;
    }
  if (( type =  malloc(sizeof(NspTypeGBoxed))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gboxed(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gskpath_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gskpath_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gskpath;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gskpath */ 

  top->s_type =  (s_type_func *) nsp_gskpath_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gskpath_type_short_string;
  /* top->create = (create_func*) int_gskpath_create;*/

  /* specific methods for gskpath */

  type->init = (init_func *) init_gskpath;

  /* 
   * NspGskPath interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gskpath_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGskPath called nsp_type_gskpath
       */
      type->id =  nsp_type_gskpath_id = nsp_new_type_id();
      nsp_type_gskpath = type;
      if ( nsp_register_type(nsp_type_gskpath) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gskpath, GSK_TYPE_PATH);
      return ( mode == T_BASE ) ? type : new_type_gskpath(mode);
    }
  else 
    {
      type->id = nsp_type_gskpath_id;
      return type;
    }
}

/*
 * initialize NspGskPath instances 
 * locally and by calling initializer on parent class 
 */

static int init_gskpath(NspGskPath *Obj,NspTypeGskPath *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGskPath 
 */

NspGskPath *new_gskpath() 
{
  NspGskPath *loc;
  /* type must exists */
  nsp_type_gskpath = new_type_gskpath(T_BASE);
  if ( (loc = malloc(sizeof(NspGskPath)))== NULLGSKPATH) return loc;
  /* initialize object */
  if ( init_gskpath(loc,nsp_type_gskpath) == FAIL) return NULLGSKPATH;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGskPath 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gskpath_type_name[]="GskPath";
static char gskpath_short_type_name[]="GskPath";

static char *nsp_gskpath_type_as_string(void)
{
  return(gskpath_type_name);
}

static char *nsp_gskpath_type_short_string(NspObject *v)
{
  return(gskpath_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGskPath objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGskPath   *nsp_gskpath_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gskpath_id)  == TRUE  ) return ((NspGskPath *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gskpath));
  return NULL;
}

int IsGskPathObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gskpath_id);
}

int IsGskPath(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gskpath_id);
}

NspGskPath  *GetGskPathCopy(Stack stack, int i)
{
  if (  GetGskPath(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGskPath  *GetGskPath(Stack stack, int i)
{
  NspGskPath *M;
  if (( M = nsp_gskpath_object(NthObj(i))) == NULLGSKPATH)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for boxed 
 */

NspGskPath *gskpath_copy(NspGskPath *self)
{
  return gboxed_create(NVOID,((NspGBoxed *) self)->gtype,((NspGBoxed *) self)->boxed, TRUE, TRUE,
                              (NspTypeBase *) nsp_type_gskpath);
}

/*-------------------------------------------------------------------
 * wrappers for the GskPath
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int _wrap_gsk_path_equal(NspGskPath *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  GskPath *path2 = NULL;
  NspObject *nsp_path2 = NULL;
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_path2) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_path2, GSK_TYPE_PATH))
      path2 = nspg_boxed_get(nsp_path2, GskPath);
  else {
      Scierror( "Error: path2 should be a GskPath\n");
      return RET_BUG;
  }
  ret =gsk_path_equal(NSP_GBOXED_GET(self, GskPath),path2);
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

#line 6 "codegen-4.0/gsk.override"
#line 7 "codegen-4.0/gsk-gen.override"
static int
_wrap_gsk_path_get_bounds(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  NspObject *nsp_o = NULL;
  graphene_rect_t p_bounds;
  gboolean ret;
  CheckLhs(0,2);
  CheckRhs(0,0);
  ret = gsk_path_get_bounds(NSP_GBOXED_GET(self, GskPath), &p_bounds);
  if ( nsp_move_boolean(stack,1,ret) == FAIL) return RET_BUG;
  if ( lhs >= 2 )
    {
    nsp_type_graphene_rect_t = new_type_graphene_rect_t(T_BASE);
    if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_RECT,&p_bounds,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_rect_t)) == NULL) return RET_BUG;
    MoveObj(stack,2,nsp_o);
    }
  return Max(lhs,1);
}

#line 591 "gsk.c"


#line 29 "codegen-4.0/gsk.override"
#line 30 "codegen-4.0/gsk-gen.override"
static int
_wrap_gsk_path_get_closest_point(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check,s_double, t_end};
  NspObject *nsp_o = NULL;
  NspGBoxed *p_point;
  double p_threshold;
  GskPathPoint p_result;
  float p_distance = 0;
  gboolean ret;
  CheckLhs(0,3);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_graphene_point_t, &p_point, &p_threshold) == FAIL) return RET_BUG;
  ret = gsk_path_get_closest_point(NSP_GBOXED_GET(self, GskPath), NSP_GBOXED_GET(p_point, graphene_point_t), p_threshold, &p_result, &p_distance);
  if ( nsp_move_boolean(stack,1,ret) == FAIL) return RET_BUG;
  if ( lhs >= 2 )
    {
    nsp_type_gskpathpoint = new_type_gskpathpoint(T_BASE);
    if ((nsp_o = (NspObject *) gboxed_create(NVOID,GSK_TYPE_PATH_POINT,&p_result,TRUE,TRUE,(NspTypeBase *) nsp_type_gskpathpoint)) == NULL) return RET_BUG;
    MoveObj(stack,2,nsp_o);
    }
  if ( lhs >= 3 )
    {
    if ( nsp_move_double(stack,3,(double) p_distance) == FAIL) return RET_BUG;
    }
  return Max(lhs,1);
}

#line 624 "gsk.c"


#line 60 "codegen-4.0/gsk.override"
#line 61 "codegen-4.0/gsk-gen.override"
static int
_wrap_gsk_path_get_end_point(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  NspObject *nsp_o = NULL;
  GskPathPoint p_result;
  gboolean ret;
  CheckLhs(0,2);
  CheckRhs(0,0);
  ret = gsk_path_get_end_point(NSP_GBOXED_GET(self, GskPath), &p_result);
  if ( nsp_move_boolean(stack,1,ret) == FAIL) return RET_BUG;
  if ( lhs >= 2 )
    {
    nsp_type_gskpathpoint = new_type_gskpathpoint(T_BASE);
    if ((nsp_o = (NspObject *) gboxed_create(NVOID,GSK_TYPE_PATH_POINT,&p_result,TRUE,TRUE,(NspTypeBase *) nsp_type_gskpathpoint)) == NULL) return RET_BUG;
    MoveObj(stack,2,nsp_o);
    }
  return Max(lhs,1);
}

#line 649 "gsk.c"


#line 83 "codegen-4.0/gsk.override"
#line 84 "codegen-4.0/gsk-gen.override"
static int
_wrap_gsk_path_get_next(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check, t_end};
  NspGBoxed *p_point;
  gboolean ret;
  CheckLhs(0,1);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gskpathpoint, &p_point) == FAIL) return RET_BUG;
  ret = gsk_path_get_next(NSP_GBOXED_GET(self, GskPath), NSP_GBOXED_GET(p_point, GskPathPoint));
  if ( nsp_move_boolean(stack,1,ret) == FAIL) return RET_BUG;
  return Max(lhs,1);
}

#line 668 "gsk.c"


#line 100 "codegen-4.0/gsk.override"
#line 101 "codegen-4.0/gsk-gen.override"
static int
_wrap_gsk_path_get_previous(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check, t_end};
  NspGBoxed *p_point;
  gboolean ret;
  CheckLhs(0,1);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gskpathpoint, &p_point) == FAIL) return RET_BUG;
  ret = gsk_path_get_previous(NSP_GBOXED_GET(self, GskPath), NSP_GBOXED_GET(p_point, GskPathPoint));
  if ( nsp_move_boolean(stack,1,ret) == FAIL) return RET_BUG;
  return Max(lhs,1);
}

#line 687 "gsk.c"


#line 117 "codegen-4.0/gsk.override"
#line 118 "codegen-4.0/gsk-gen.override"
static int
_wrap_gsk_path_get_start_point(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  NspObject *nsp_o = NULL;
  GskPathPoint p_result;
  gboolean ret;
  CheckLhs(0,2);
  CheckRhs(0,0);
  ret = gsk_path_get_start_point(NSP_GBOXED_GET(self, GskPath), &p_result);
  if ( nsp_move_boolean(stack,1,ret) == FAIL) return RET_BUG;
  if ( lhs >= 2 )
    {
    nsp_type_gskpathpoint = new_type_gskpathpoint(T_BASE);
    if ((nsp_o = (NspObject *) gboxed_create(NVOID,GSK_TYPE_PATH_POINT,&p_result,TRUE,TRUE,(NspTypeBase *) nsp_type_gskpathpoint)) == NULL) return RET_BUG;
    MoveObj(stack,2,nsp_o);
    }
  return Max(lhs,1);
}

#line 712 "gsk.c"


#line 140 "codegen-4.0/gsk.override"
#line 141 "codegen-4.0/gsk-gen.override"
static int
_wrap_gsk_path_get_stroke_bounds(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check, t_end};
  NspObject *nsp_o = NULL;
  NspGBoxed *p_stroke;
  graphene_rect_t p_bounds;
  gboolean ret;
  CheckLhs(0,2);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gskstroke, &p_stroke) == FAIL) return RET_BUG;
  ret = gsk_path_get_stroke_bounds(NSP_GBOXED_GET(self, GskPath), NSP_GBOXED_GET(p_stroke, GskStroke), &p_bounds);
  if ( nsp_move_boolean(stack,1,ret) == FAIL) return RET_BUG;
  if ( lhs >= 2 )
    {
    nsp_type_graphene_rect_t = new_type_graphene_rect_t(T_BASE);
    if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_RECT,&p_bounds,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_rect_t)) == NULL) return RET_BUG;
    MoveObj(stack,2,nsp_o);
    }
  return Max(lhs,1);
}

#line 739 "gsk.c"


#line 165 "codegen-4.0/gsk.override"
#line 166 "codegen-4.0/gsk-gen.override"
static int
_wrap_gsk_path_get_tight_bounds(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  NspObject *nsp_o = NULL;
  graphene_rect_t p_bounds;
  gboolean ret;
  CheckLhs(0,2);
  CheckRhs(0,0);
  ret = gsk_path_get_tight_bounds(NSP_GBOXED_GET(self, GskPath), &p_bounds);
  if ( nsp_move_boolean(stack,1,ret) == FAIL) return RET_BUG;
  if ( lhs >= 2 )
    {
    nsp_type_graphene_rect_t = new_type_graphene_rect_t(T_BASE);
    if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_RECT,&p_bounds,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_rect_t)) == NULL) return RET_BUG;
    MoveObj(stack,2,nsp_o);
    }
  return Max(lhs,1);
}

#line 764 "gsk.c"


static int _wrap_gsk_path_in_fill(NspGskPath *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj,obj, t_end};
  graphene_point_t *point = NULL;
  NspObject *nsp_point = NULL, *nsp_fill_rule = NULL;
  GskFillRule fill_rule;
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_point, &nsp_fill_rule) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_point, GRAPHENE_TYPE_POINT))
      point = nspg_boxed_get(nsp_point, graphene_point_t);
  else {
      Scierror( "Error: point should be a graphene_point_t\n");
      return RET_BUG;
  }
  if (nspg_enum_get_value(GSK_TYPE_FILL_RULE, nsp_fill_rule, &fill_rule)== FAIL)
      return RET_BUG;
  ret =gsk_path_in_fill(NSP_GBOXED_GET(self, GskPath),point,fill_rule);
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gsk_path_is_closed(NspGskPath *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
  ret =gsk_path_is_closed(NSP_GBOXED_GET(self, GskPath));
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gsk_path_is_empty(NspGskPath *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
  ret =gsk_path_is_empty(NSP_GBOXED_GET(self, GskPath));
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gsk_path_to_cairo(NspGskPath *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  cairo_t *cr = NULL;
  NspObject *nsp_cr = NULL;
  if ( GetArgs(stack,rhs,opt,T,&nsp_cr) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_cr, CAIRO_GOBJECT_TYPE_CONTEXT))
      cr = nspg_boxed_get(nsp_cr, cairo_t);
  else {
      Scierror( "Error: cr should be a cairo_t\n");
      return RET_BUG;
  }
  gsk_path_to_cairo(NSP_GBOXED_GET(self, GskPath),cr);
  return 0;
}

static int _wrap_gsk_path_to_string(NspGskPath *self,Stack stack,int rhs,int opt,int lhs)
{
  gchar *ret;
  CheckRhs(0,0);
  ret =gsk_path_to_string(NSP_GBOXED_GET(self, GskPath));
  if ( nsp_move_string(stack,1,(ret) ? ret: "",-1)== FAIL) return RET_BUG;
  g_free(ret);
  return 1;
}

static NspMethods gskpath_methods[] = {
  {"equal",(nsp_method *) _wrap_gsk_path_equal},
  {"get_bounds",(nsp_method *) _wrap_gsk_path_get_bounds},
  {"get_closest_point",(nsp_method *) _wrap_gsk_path_get_closest_point},
  {"get_end_point",(nsp_method *) _wrap_gsk_path_get_end_point},
  {"get_next",(nsp_method *) _wrap_gsk_path_get_next},
  {"get_previous",(nsp_method *) _wrap_gsk_path_get_previous},
  {"get_start_point",(nsp_method *) _wrap_gsk_path_get_start_point},
  {"get_stroke_bounds",(nsp_method *) _wrap_gsk_path_get_stroke_bounds},
  {"get_tight_bounds",(nsp_method *) _wrap_gsk_path_get_tight_bounds},
  {"in_fill",(nsp_method *) _wrap_gsk_path_in_fill},
  {"is_closed",(nsp_method *) _wrap_gsk_path_is_closed},
  {"is_empty",(nsp_method *) _wrap_gsk_path_is_empty},
  {"to_cairo",(nsp_method *) _wrap_gsk_path_to_cairo},
  {"to_string",(nsp_method *) _wrap_gsk_path_to_string},
  { NULL, NULL}
};

static NspMethods *gskpath_get_methods(void) { return gskpath_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gskpath_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGskPathBuilder ----------- */


#define  NspGskPathBuilder_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gskpathbuilder.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGskPathBuilder inherits from GBoxed 
 */

int nsp_type_gskpathbuilder_id=0;
NspTypeGskPathBuilder *nsp_type_gskpathbuilder=NULL;

/*
 * Type object for NspGskPathBuilder 
 * all the instance of NspTypeGskPathBuilder share the same id. 
 * nsp_type_gskpathbuilder: is an instance of NspTypeGskPathBuilder 
 *    used for objects of NspGskPathBuilder type (i.e built with new_gskpathbuilder) 
 * other instances are used for derived classes 
 */
NspTypeGskPathBuilder *new_type_gskpathbuilder(type_mode mode)
{
  NspTypeGskPathBuilder *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gskpathbuilder != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gskpathbuilder;
    }
  if (( type =  malloc(sizeof(NspTypeGBoxed))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gboxed(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gskpathbuilder_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gskpathbuilder_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gskpathbuilder;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gskpathbuilder */ 

  top->s_type =  (s_type_func *) nsp_gskpathbuilder_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gskpathbuilder_type_short_string;
  /* top->create = (create_func*) int_gskpathbuilder_create;*/

  /* specific methods for gskpathbuilder */

  type->init = (init_func *) init_gskpathbuilder;

  /* 
   * NspGskPathBuilder interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gskpathbuilder_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGskPathBuilder called nsp_type_gskpathbuilder
       */
      type->id =  nsp_type_gskpathbuilder_id = nsp_new_type_id();
      nsp_type_gskpathbuilder = type;
      if ( nsp_register_type(nsp_type_gskpathbuilder) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gskpathbuilder, GSK_TYPE_PATH_BUILDER);
      return ( mode == T_BASE ) ? type : new_type_gskpathbuilder(mode);
    }
  else 
    {
      type->id = nsp_type_gskpathbuilder_id;
      return type;
    }
}

/*
 * initialize NspGskPathBuilder instances 
 * locally and by calling initializer on parent class 
 */

static int init_gskpathbuilder(NspGskPathBuilder *Obj,NspTypeGskPathBuilder *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGskPathBuilder 
 */

NspGskPathBuilder *new_gskpathbuilder() 
{
  NspGskPathBuilder *loc;
  /* type must exists */
  nsp_type_gskpathbuilder = new_type_gskpathbuilder(T_BASE);
  if ( (loc = malloc(sizeof(NspGskPathBuilder)))== NULLGSKPATHBUILDER) return loc;
  /* initialize object */
  if ( init_gskpathbuilder(loc,nsp_type_gskpathbuilder) == FAIL) return NULLGSKPATHBUILDER;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGskPathBuilder 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gskpathbuilder_type_name[]="GskPathBuilder";
static char gskpathbuilder_short_type_name[]="GskPathBuilder";

static char *nsp_gskpathbuilder_type_as_string(void)
{
  return(gskpathbuilder_type_name);
}

static char *nsp_gskpathbuilder_type_short_string(NspObject *v)
{
  return(gskpathbuilder_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGskPathBuilder objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGskPathBuilder   *nsp_gskpathbuilder_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gskpathbuilder_id)  == TRUE  ) return ((NspGskPathBuilder *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gskpathbuilder));
  return NULL;
}

int IsGskPathBuilderObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gskpathbuilder_id);
}

int IsGskPathBuilder(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gskpathbuilder_id);
}

NspGskPathBuilder  *GetGskPathBuilderCopy(Stack stack, int i)
{
  if (  GetGskPathBuilder(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGskPathBuilder  *GetGskPathBuilder(Stack stack, int i)
{
  NspGskPathBuilder *M;
  if (( M = nsp_gskpathbuilder_object(NthObj(i))) == NULLGSKPATHBUILDER)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for boxed 
 */

NspGskPathBuilder *gskpathbuilder_copy(NspGskPathBuilder *self)
{
  return gboxed_create(NVOID,((NspGBoxed *) self)->gtype,((NspGBoxed *) self)->boxed, TRUE, TRUE,
                              (NspTypeBase *) nsp_type_gskpathbuilder);
}

/*-------------------------------------------------------------------
 * wrappers for the GskPathBuilder
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int
_wrap_gsk_path_builder_new (Stack stack, int rhs, int opt, int lhs)
{
  GObject *ret; NspObject *nsp_ret;
  CheckRhs(0,0);
  if ((ret = (GObject *)gsk_path_builder_new())== NULL) return RET_BUG;

  nsp_type_gskpathbuilder = new_type_gskpathbuilder(T_BASE);
  nsp_ret = (NspObject *) gboxed_create(NVOID,GSK_TYPE_PATH_BUILDER, ret,TRUE,TRUE,(NspTypeBase *) nsp_type_gskpathbuilder);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gsk_path_builder_add_circle(NspGskPathBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj,s_double, t_end};
  graphene_point_t *center = NULL;
  NspObject *nsp_center = NULL;
  double radius;
  if ( GetArgs(stack,rhs,opt,T,&nsp_center, &radius) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_center, GRAPHENE_TYPE_POINT))
      center = nspg_boxed_get(nsp_center, graphene_point_t);
  else {
      Scierror( "Error: center should be a graphene_point_t\n");
      return RET_BUG;
  }
  gsk_path_builder_add_circle(NSP_GBOXED_GET(self, GskPathBuilder),center,radius);
  return 0;
}

static int _wrap_gsk_path_builder_add_layout(NspGskPathBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *layout;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_pangolayout, &layout) == FAIL) return RET_BUG;
  gsk_path_builder_add_layout(NSP_GBOXED_GET(self, GskPathBuilder),PANGO_LAYOUT(layout->obj));
  return 0;
}

static int _wrap_gsk_path_builder_add_path(NspGskPathBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  GskPath *path = NULL;
  NspObject *nsp_path = NULL;
  if ( GetArgs(stack,rhs,opt,T,&nsp_path) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_path, GSK_TYPE_PATH))
      path = nspg_boxed_get(nsp_path, GskPath);
  else {
      Scierror( "Error: path should be a GskPath\n");
      return RET_BUG;
  }
  gsk_path_builder_add_path(NSP_GBOXED_GET(self, GskPathBuilder),path);
  return 0;
}

static int _wrap_gsk_path_builder_add_rect(NspGskPathBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  graphene_rect_t *rect = NULL;
  NspObject *nsp_rect = NULL;
  if ( GetArgs(stack,rhs,opt,T,&nsp_rect) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_rect, GRAPHENE_TYPE_RECT))
      rect = nspg_boxed_get(nsp_rect, graphene_rect_t);
  else {
      Scierror( "Error: rect should be a graphene_rect_t\n");
      return RET_BUG;
  }
  gsk_path_builder_add_rect(NSP_GBOXED_GET(self, GskPathBuilder),rect);
  return 0;
}

static int _wrap_gsk_path_builder_add_reverse_path(NspGskPathBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  GskPath *path = NULL;
  NspObject *nsp_path = NULL;
  if ( GetArgs(stack,rhs,opt,T,&nsp_path) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_path, GSK_TYPE_PATH))
      path = nspg_boxed_get(nsp_path, GskPath);
  else {
      Scierror( "Error: path should be a GskPath\n");
      return RET_BUG;
  }
  gsk_path_builder_add_reverse_path(NSP_GBOXED_GET(self, GskPathBuilder),path);
  return 0;
}

static int _wrap_gsk_path_builder_add_segment(NspGskPathBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj,obj,obj, t_end};
  GskPath *path = NULL;
  NspObject *nsp_path = NULL, *nsp_start = NULL, *nsp_end = NULL;
  GskPathPoint *start = NULL, *end = NULL;
  if ( GetArgs(stack,rhs,opt,T,&nsp_path, &nsp_start, &nsp_end) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_path, GSK_TYPE_PATH))
      path = nspg_boxed_get(nsp_path, GskPath);
  else {
      Scierror( "Error: path should be a GskPath\n");
      return RET_BUG;
  }
  if (nspg_boxed_check(nsp_start, GSK_TYPE_PATH_POINT))
      start = nspg_boxed_get(nsp_start, GskPathPoint);
  else {
      Scierror( "Error: start should be a GskPathPoint\n");
      return RET_BUG;
  }
  if (nspg_boxed_check(nsp_end, GSK_TYPE_PATH_POINT))
      end = nspg_boxed_get(nsp_end, GskPathPoint);
  else {
      Scierror( "Error: end should be a GskPathPoint\n");
      return RET_BUG;
  }
  gsk_path_builder_add_segment(NSP_GBOXED_GET(self, GskPathBuilder),path,start,end);
  return 0;
}

static int _wrap_gsk_path_builder_arc_to(NspGskPathBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_double,s_double,s_double,s_double, t_end};
  double x1, y1, x2, y2;
  if ( GetArgs(stack,rhs,opt,T,&x1, &y1, &x2, &y2) == FAIL) return RET_BUG;
  gsk_path_builder_arc_to(NSP_GBOXED_GET(self, GskPathBuilder),x1,y1,x2,y2);
  return 0;
}

static int _wrap_gsk_path_builder_close(NspGskPathBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  CheckRhs(0,0);
  gsk_path_builder_close(NSP_GBOXED_GET(self, GskPathBuilder));
  return 0;
}

static int _wrap_gsk_path_builder_conic_to(NspGskPathBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_double,s_double,s_double,s_double,s_double, t_end};
  double x1, y1, x2, y2, weight;
  if ( GetArgs(stack,rhs,opt,T,&x1, &y1, &x2, &y2, &weight) == FAIL) return RET_BUG;
  gsk_path_builder_conic_to(NSP_GBOXED_GET(self, GskPathBuilder),x1,y1,x2,y2,weight);
  return 0;
}

static int _wrap_gsk_path_builder_cubic_to(NspGskPathBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_double,s_double,s_double,s_double,s_double,s_double, t_end};
  double x1, y1, x2, y2, x3, y3;
  if ( GetArgs(stack,rhs,opt,T,&x1, &y1, &x2, &y2, &x3, &y3) == FAIL) return RET_BUG;
  gsk_path_builder_cubic_to(NSP_GBOXED_GET(self, GskPathBuilder),x1,y1,x2,y2,x3,y3);
  return 0;
}

static int _wrap_gsk_path_builder_free_to_path(NspGskPathBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  GskPath *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
  ret =gsk_path_builder_free_to_path(NSP_GBOXED_GET(self, GskPathBuilder));
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GSK_TYPE_PATH, ret, FALSE, TRUE,
                                             (NspTypeBase *) nsp_type_gskpath))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gsk_path_builder_get_current_point(NspGskPathBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  const graphene_point_t *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
  ret =gsk_path_builder_get_current_point(NSP_GBOXED_GET(self, GskPathBuilder));
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_POINT, (gpointer) ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_graphene_point_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gsk_path_builder_html_arc_to(NspGskPathBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_double,s_double,s_double,s_double,s_double, t_end};
  double x1, y1, x2, y2, radius;
  if ( GetArgs(stack,rhs,opt,T,&x1, &y1, &x2, &y2, &radius) == FAIL) return RET_BUG;
  gsk_path_builder_html_arc_to(NSP_GBOXED_GET(self, GskPathBuilder),x1,y1,x2,y2,radius);
  return 0;
}

static int _wrap_gsk_path_builder_line_to(NspGskPathBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_double,s_double, t_end};
  double x, y;
  if ( GetArgs(stack,rhs,opt,T,&x, &y) == FAIL) return RET_BUG;
  gsk_path_builder_line_to(NSP_GBOXED_GET(self, GskPathBuilder),x,y);
  return 0;
}

static int _wrap_gsk_path_builder_move_to(NspGskPathBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_double,s_double, t_end};
  double x, y;
  if ( GetArgs(stack,rhs,opt,T,&x, &y) == FAIL) return RET_BUG;
  gsk_path_builder_move_to(NSP_GBOXED_GET(self, GskPathBuilder),x,y);
  return 0;
}

static int _wrap_gsk_path_builder_quad_to(NspGskPathBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_double,s_double,s_double,s_double, t_end};
  double x1, y1, x2, y2;
  if ( GetArgs(stack,rhs,opt,T,&x1, &y1, &x2, &y2) == FAIL) return RET_BUG;
  gsk_path_builder_quad_to(NSP_GBOXED_GET(self, GskPathBuilder),x1,y1,x2,y2);
  return 0;
}

static int _wrap_gsk_path_builder_rel_arc_to(NspGskPathBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_double,s_double,s_double,s_double, t_end};
  double x1, y1, x2, y2;
  if ( GetArgs(stack,rhs,opt,T,&x1, &y1, &x2, &y2) == FAIL) return RET_BUG;
  gsk_path_builder_rel_arc_to(NSP_GBOXED_GET(self, GskPathBuilder),x1,y1,x2,y2);
  return 0;
}

static int _wrap_gsk_path_builder_rel_conic_to(NspGskPathBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_double,s_double,s_double,s_double,s_double, t_end};
  double x1, y1, x2, y2, weight;
  if ( GetArgs(stack,rhs,opt,T,&x1, &y1, &x2, &y2, &weight) == FAIL) return RET_BUG;
  gsk_path_builder_rel_conic_to(NSP_GBOXED_GET(self, GskPathBuilder),x1,y1,x2,y2,weight);
  return 0;
}

static int _wrap_gsk_path_builder_rel_cubic_to(NspGskPathBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_double,s_double,s_double,s_double,s_double,s_double, t_end};
  double x1, y1, x2, y2, x3, y3;
  if ( GetArgs(stack,rhs,opt,T,&x1, &y1, &x2, &y2, &x3, &y3) == FAIL) return RET_BUG;
  gsk_path_builder_rel_cubic_to(NSP_GBOXED_GET(self, GskPathBuilder),x1,y1,x2,y2,x3,y3);
  return 0;
}

static int _wrap_gsk_path_builder_rel_html_arc_to(NspGskPathBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_double,s_double,s_double,s_double,s_double, t_end};
  double x1, y1, x2, y2, radius;
  if ( GetArgs(stack,rhs,opt,T,&x1, &y1, &x2, &y2, &radius) == FAIL) return RET_BUG;
  gsk_path_builder_rel_html_arc_to(NSP_GBOXED_GET(self, GskPathBuilder),x1,y1,x2,y2,radius);
  return 0;
}

static int _wrap_gsk_path_builder_rel_line_to(NspGskPathBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_double,s_double, t_end};
  double x, y;
  if ( GetArgs(stack,rhs,opt,T,&x, &y) == FAIL) return RET_BUG;
  gsk_path_builder_rel_line_to(NSP_GBOXED_GET(self, GskPathBuilder),x,y);
  return 0;
}

static int _wrap_gsk_path_builder_rel_move_to(NspGskPathBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_double,s_double, t_end};
  double x, y;
  if ( GetArgs(stack,rhs,opt,T,&x, &y) == FAIL) return RET_BUG;
  gsk_path_builder_rel_move_to(NSP_GBOXED_GET(self, GskPathBuilder),x,y);
  return 0;
}

static int _wrap_gsk_path_builder_rel_quad_to(NspGskPathBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_double,s_double,s_double,s_double, t_end};
  double x1, y1, x2, y2;
  if ( GetArgs(stack,rhs,opt,T,&x1, &y1, &x2, &y2) == FAIL) return RET_BUG;
  gsk_path_builder_rel_quad_to(NSP_GBOXED_GET(self, GskPathBuilder),x1,y1,x2,y2);
  return 0;
}

static int _wrap_gsk_path_builder_rel_svg_arc_to(NspGskPathBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_double,s_double,s_double,s_bool,s_bool,s_double,s_double, t_end};
  double rx, ry, x_axis_rotation, x, y;
  int large_arc, positive_sweep;
  if ( GetArgs(stack,rhs,opt,T,&rx, &ry, &x_axis_rotation, &large_arc, &positive_sweep, &x, &y) == FAIL) return RET_BUG;
  gsk_path_builder_rel_svg_arc_to(NSP_GBOXED_GET(self, GskPathBuilder),rx,ry,x_axis_rotation,large_arc,positive_sweep,x,y);
  return 0;
}

static int _wrap_gsk_path_builder_svg_arc_to(NspGskPathBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_double,s_double,s_double,s_bool,s_bool,s_double,s_double, t_end};
  double rx, ry, x_axis_rotation, x, y;
  int large_arc, positive_sweep;
  if ( GetArgs(stack,rhs,opt,T,&rx, &ry, &x_axis_rotation, &large_arc, &positive_sweep, &x, &y) == FAIL) return RET_BUG;
  gsk_path_builder_svg_arc_to(NSP_GBOXED_GET(self, GskPathBuilder),rx,ry,x_axis_rotation,large_arc,positive_sweep,x,y);
  return 0;
}

static int _wrap_gsk_path_builder_to_path(NspGskPathBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  GskPath *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
  ret =gsk_path_builder_to_path(NSP_GBOXED_GET(self, GskPathBuilder));
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GSK_TYPE_PATH, ret, FALSE, TRUE,
                                             (NspTypeBase *) nsp_type_gskpath))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static NspMethods gskpathbuilder_methods[] = {
  {"add_circle",(nsp_method *) _wrap_gsk_path_builder_add_circle},
  {"add_layout",(nsp_method *) _wrap_gsk_path_builder_add_layout},
  {"add_path",(nsp_method *) _wrap_gsk_path_builder_add_path},
  {"add_rect",(nsp_method *) _wrap_gsk_path_builder_add_rect},
  {"add_reverse_path",(nsp_method *) _wrap_gsk_path_builder_add_reverse_path},
  {"add_segment",(nsp_method *) _wrap_gsk_path_builder_add_segment},
  {"arc_to",(nsp_method *) _wrap_gsk_path_builder_arc_to},
  {"close",(nsp_method *) _wrap_gsk_path_builder_close},
  {"conic_to",(nsp_method *) _wrap_gsk_path_builder_conic_to},
  {"cubic_to",(nsp_method *) _wrap_gsk_path_builder_cubic_to},
  {"free_to_path",(nsp_method *) _wrap_gsk_path_builder_free_to_path},
  {"get_current_point",(nsp_method *) _wrap_gsk_path_builder_get_current_point},
  {"html_arc_to",(nsp_method *) _wrap_gsk_path_builder_html_arc_to},
  {"line_to",(nsp_method *) _wrap_gsk_path_builder_line_to},
  {"move_to",(nsp_method *) _wrap_gsk_path_builder_move_to},
  {"quad_to",(nsp_method *) _wrap_gsk_path_builder_quad_to},
  {"rel_arc_to",(nsp_method *) _wrap_gsk_path_builder_rel_arc_to},
  {"rel_conic_to",(nsp_method *) _wrap_gsk_path_builder_rel_conic_to},
  {"rel_cubic_to",(nsp_method *) _wrap_gsk_path_builder_rel_cubic_to},
  {"rel_html_arc_to",(nsp_method *) _wrap_gsk_path_builder_rel_html_arc_to},
  {"rel_line_to",(nsp_method *) _wrap_gsk_path_builder_rel_line_to},
  {"rel_move_to",(nsp_method *) _wrap_gsk_path_builder_rel_move_to},
  {"rel_quad_to",(nsp_method *) _wrap_gsk_path_builder_rel_quad_to},
  {"rel_svg_arc_to",(nsp_method *) _wrap_gsk_path_builder_rel_svg_arc_to},
  {"svg_arc_to",(nsp_method *) _wrap_gsk_path_builder_svg_arc_to},
  {"to_path",(nsp_method *) _wrap_gsk_path_builder_to_path},
  { NULL, NULL}
};

static NspMethods *gskpathbuilder_get_methods(void) { return gskpathbuilder_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gskpathbuilder_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGskPathMeasure ----------- */


#define  NspGskPathMeasure_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gskpathmeasure.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGskPathMeasure inherits from GBoxed 
 */

int nsp_type_gskpathmeasure_id=0;
NspTypeGskPathMeasure *nsp_type_gskpathmeasure=NULL;

/*
 * Type object for NspGskPathMeasure 
 * all the instance of NspTypeGskPathMeasure share the same id. 
 * nsp_type_gskpathmeasure: is an instance of NspTypeGskPathMeasure 
 *    used for objects of NspGskPathMeasure type (i.e built with new_gskpathmeasure) 
 * other instances are used for derived classes 
 */
NspTypeGskPathMeasure *new_type_gskpathmeasure(type_mode mode)
{
  NspTypeGskPathMeasure *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gskpathmeasure != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gskpathmeasure;
    }
  if (( type =  malloc(sizeof(NspTypeGBoxed))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gboxed(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gskpathmeasure_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gskpathmeasure_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gskpathmeasure;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gskpathmeasure */ 

  top->s_type =  (s_type_func *) nsp_gskpathmeasure_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gskpathmeasure_type_short_string;
  /* top->create = (create_func*) int_gskpathmeasure_create;*/

  /* specific methods for gskpathmeasure */

  type->init = (init_func *) init_gskpathmeasure;

  /* 
   * NspGskPathMeasure interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gskpathmeasure_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGskPathMeasure called nsp_type_gskpathmeasure
       */
      type->id =  nsp_type_gskpathmeasure_id = nsp_new_type_id();
      nsp_type_gskpathmeasure = type;
      if ( nsp_register_type(nsp_type_gskpathmeasure) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gskpathmeasure, GSK_TYPE_PATH_MEASURE);
      return ( mode == T_BASE ) ? type : new_type_gskpathmeasure(mode);
    }
  else 
    {
      type->id = nsp_type_gskpathmeasure_id;
      return type;
    }
}

/*
 * initialize NspGskPathMeasure instances 
 * locally and by calling initializer on parent class 
 */

static int init_gskpathmeasure(NspGskPathMeasure *Obj,NspTypeGskPathMeasure *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGskPathMeasure 
 */

NspGskPathMeasure *new_gskpathmeasure() 
{
  NspGskPathMeasure *loc;
  /* type must exists */
  nsp_type_gskpathmeasure = new_type_gskpathmeasure(T_BASE);
  if ( (loc = malloc(sizeof(NspGskPathMeasure)))== NULLGSKPATHMEASURE) return loc;
  /* initialize object */
  if ( init_gskpathmeasure(loc,nsp_type_gskpathmeasure) == FAIL) return NULLGSKPATHMEASURE;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGskPathMeasure 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gskpathmeasure_type_name[]="GskPathMeasure";
static char gskpathmeasure_short_type_name[]="GskPathMeasure";

static char *nsp_gskpathmeasure_type_as_string(void)
{
  return(gskpathmeasure_type_name);
}

static char *nsp_gskpathmeasure_type_short_string(NspObject *v)
{
  return(gskpathmeasure_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGskPathMeasure objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGskPathMeasure   *nsp_gskpathmeasure_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gskpathmeasure_id)  == TRUE  ) return ((NspGskPathMeasure *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gskpathmeasure));
  return NULL;
}

int IsGskPathMeasureObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gskpathmeasure_id);
}

int IsGskPathMeasure(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gskpathmeasure_id);
}

NspGskPathMeasure  *GetGskPathMeasureCopy(Stack stack, int i)
{
  if (  GetGskPathMeasure(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGskPathMeasure  *GetGskPathMeasure(Stack stack, int i)
{
  NspGskPathMeasure *M;
  if (( M = nsp_gskpathmeasure_object(NthObj(i))) == NULLGSKPATHMEASURE)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for boxed 
 */

NspGskPathMeasure *gskpathmeasure_copy(NspGskPathMeasure *self)
{
  return gboxed_create(NVOID,((NspGBoxed *) self)->gtype,((NspGBoxed *) self)->boxed, TRUE, TRUE,
                              (NspTypeBase *) nsp_type_gskpathmeasure);
}

/*-------------------------------------------------------------------
 * wrappers for the GskPathMeasure
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int
_wrap_gsk_path_measure_new_with_tolerance (Stack stack, int rhs, int opt, int lhs)
{
  int_types T[] = {obj,s_double, t_end};
  GskPath *path = NULL;
  NspObject *nsp_path = NULL;
  double tolerance;
  GObject *ret; NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_path, &tolerance) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_path, GSK_TYPE_PATH))
      path = nspg_boxed_get(nsp_path, GskPath);
  else {
      Scierror( "Error: path should be a GskPath\n");
      return RET_BUG;
  }
  if ((ret = (GObject *)gsk_path_measure_new_with_tolerance(path,tolerance))== NULL) return RET_BUG;

  nsp_type_gskpathmeasure = new_type_gskpathmeasure(T_BASE);
  nsp_ret = (NspObject *) gboxed_create(NVOID,GSK_TYPE_PATH_MEASURE, ret,TRUE,TRUE,(NspTypeBase *) nsp_type_gskpathmeasure);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int
_wrap_gsk_path_measure_new (Stack stack, int rhs, int opt, int lhs)
{
  int_types T[] = {obj, t_end};
  GskPath *path = NULL;
  NspObject *nsp_path = NULL;
  GObject *ret; NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_path) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_path, GSK_TYPE_PATH))
      path = nspg_boxed_get(nsp_path, GskPath);
  else {
      Scierror( "Error: path should be a GskPath\n");
      return RET_BUG;
  }
  if ((ret = (GObject *)gsk_path_measure_new(path))== NULL) return RET_BUG;

  nsp_type_gskpathmeasure = new_type_gskpathmeasure(T_BASE);
  nsp_ret = (NspObject *) gboxed_create(NVOID,GSK_TYPE_PATH_MEASURE, ret,TRUE,TRUE,(NspTypeBase *) nsp_type_gskpathmeasure);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gsk_path_measure_get_length(NspGskPathMeasure *self,Stack stack,int rhs,int opt,int lhs)
{
  double ret;
  CheckRhs(0,0);
  ret =gsk_path_measure_get_length(NSP_GBOXED_GET(self, GskPathMeasure));
  if ( nsp_move_double(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gsk_path_measure_get_path(NspGskPathMeasure *self,Stack stack,int rhs,int opt,int lhs)
{
  GskPath *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
  ret =gsk_path_measure_get_path(NSP_GBOXED_GET(self, GskPathMeasure));
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GSK_TYPE_PATH, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_gskpath))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

#line 188 "codegen-4.0/gsk.override"
#line 189 "codegen-4.0/gsk-gen.override"
static int
_wrap_gsk_path_measure_get_point(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {s_double, t_end};
  NspObject *nsp_o = NULL;
  double p_distance;
  GskPathPoint p_result;
  gboolean ret;
  CheckLhs(0,2);
  if ( GetArgs(stack,rhs,opt,T,&p_distance) == FAIL) return RET_BUG;
  ret = gsk_path_measure_get_point(NSP_GBOXED_GET(self, GskPathMeasure), p_distance, &p_result);
  if ( nsp_move_boolean(stack,1,ret) == FAIL) return RET_BUG;
  if ( lhs >= 2 )
    {
    nsp_type_gskpathpoint = new_type_gskpathpoint(T_BASE);
    if ((nsp_o = (NspObject *) gboxed_create(NVOID,GSK_TYPE_PATH_POINT,&p_result,TRUE,TRUE,(NspTypeBase *) nsp_type_gskpathpoint)) == NULL) return RET_BUG;
    MoveObj(stack,2,nsp_o);
    }
  return Max(lhs,1);
}

#line 1680 "gsk.c"


static int _wrap_gsk_path_measure_get_tolerance(NspGskPathMeasure *self,Stack stack,int rhs,int opt,int lhs)
{
  double ret;
  CheckRhs(0,0);
  ret =gsk_path_measure_get_tolerance(NSP_GBOXED_GET(self, GskPathMeasure));
  if ( nsp_move_double(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static NspMethods gskpathmeasure_methods[] = {
  {"get_length",(nsp_method *) _wrap_gsk_path_measure_get_length},
  {"get_path",(nsp_method *) _wrap_gsk_path_measure_get_path},
  {"get_point",(nsp_method *) _wrap_gsk_path_measure_get_point},
  {"get_tolerance",(nsp_method *) _wrap_gsk_path_measure_get_tolerance},
  { NULL, NULL}
};

static NspMethods *gskpathmeasure_get_methods(void) { return gskpathmeasure_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gskpathmeasure_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGskPathPoint ----------- */


#define  NspGskPathPoint_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gskpathpoint.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGskPathPoint inherits from GBoxed 
 */

int nsp_type_gskpathpoint_id=0;
NspTypeGskPathPoint *nsp_type_gskpathpoint=NULL;

/*
 * Type object for NspGskPathPoint 
 * all the instance of NspTypeGskPathPoint share the same id. 
 * nsp_type_gskpathpoint: is an instance of NspTypeGskPathPoint 
 *    used for objects of NspGskPathPoint type (i.e built with new_gskpathpoint) 
 * other instances are used for derived classes 
 */
NspTypeGskPathPoint *new_type_gskpathpoint(type_mode mode)
{
  NspTypeGskPathPoint *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gskpathpoint != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gskpathpoint;
    }
  if (( type =  malloc(sizeof(NspTypeGBoxed))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gboxed(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gskpathpoint_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gskpathpoint_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gskpathpoint;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gskpathpoint */ 

  top->s_type =  (s_type_func *) nsp_gskpathpoint_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gskpathpoint_type_short_string;
  /* top->create = (create_func*) int_gskpathpoint_create;*/

  /* specific methods for gskpathpoint */

  type->init = (init_func *) init_gskpathpoint;

  /* 
   * NspGskPathPoint interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gskpathpoint_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGskPathPoint called nsp_type_gskpathpoint
       */
      type->id =  nsp_type_gskpathpoint_id = nsp_new_type_id();
      nsp_type_gskpathpoint = type;
      if ( nsp_register_type(nsp_type_gskpathpoint) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gskpathpoint, GSK_TYPE_PATH_POINT);
      return ( mode == T_BASE ) ? type : new_type_gskpathpoint(mode);
    }
  else 
    {
      type->id = nsp_type_gskpathpoint_id;
      return type;
    }
}

/*
 * initialize NspGskPathPoint instances 
 * locally and by calling initializer on parent class 
 */

static int init_gskpathpoint(NspGskPathPoint *Obj,NspTypeGskPathPoint *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGskPathPoint 
 */

NspGskPathPoint *new_gskpathpoint() 
{
  NspGskPathPoint *loc;
  /* type must exists */
  nsp_type_gskpathpoint = new_type_gskpathpoint(T_BASE);
  if ( (loc = malloc(sizeof(NspGskPathPoint)))== NULLGSKPATHPOINT) return loc;
  /* initialize object */
  if ( init_gskpathpoint(loc,nsp_type_gskpathpoint) == FAIL) return NULLGSKPATHPOINT;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGskPathPoint 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gskpathpoint_type_name[]="GskPathPoint";
static char gskpathpoint_short_type_name[]="GskPathPoint";

static char *nsp_gskpathpoint_type_as_string(void)
{
  return(gskpathpoint_type_name);
}

static char *nsp_gskpathpoint_type_short_string(NspObject *v)
{
  return(gskpathpoint_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGskPathPoint objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGskPathPoint   *nsp_gskpathpoint_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gskpathpoint_id)  == TRUE  ) return ((NspGskPathPoint *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gskpathpoint));
  return NULL;
}

int IsGskPathPointObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gskpathpoint_id);
}

int IsGskPathPoint(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gskpathpoint_id);
}

NspGskPathPoint  *GetGskPathPointCopy(Stack stack, int i)
{
  if (  GetGskPathPoint(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGskPathPoint  *GetGskPathPoint(Stack stack, int i)
{
  NspGskPathPoint *M;
  if (( M = nsp_gskpathpoint_object(NthObj(i))) == NULLGSKPATHPOINT)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for boxed 
 */

NspGskPathPoint *gskpathpoint_copy(NspGskPathPoint *self)
{
  return gboxed_create(NVOID,((NspGBoxed *) self)->gtype,((NspGBoxed *) self)->boxed, TRUE, TRUE,
                              (NspTypeBase *) nsp_type_gskpathpoint);
}

/*-------------------------------------------------------------------
 * wrappers for the GskPathPoint
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int _wrap_gsk_path_point_compare(NspGskPathPoint *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  GskPathPoint *point2 = NULL;
  NspObject *nsp_point2 = NULL;
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_point2) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_point2, GSK_TYPE_PATH_POINT))
      point2 = nspg_boxed_get(nsp_point2, GskPathPoint);
  else {
      Scierror( "Error: point2 should be a GskPathPoint\n");
      return RET_BUG;
  }
  ret =gsk_path_point_compare(NSP_GBOXED_GET(self, GskPathPoint),point2);
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gsk_path_point_copy(NspGskPathPoint *self,Stack stack,int rhs,int opt,int lhs)
{
  GskPathPoint *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
  ret =gsk_path_point_copy(NSP_GBOXED_GET(self, GskPathPoint));
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GSK_TYPE_PATH_POINT, ret, FALSE, TRUE,
                                             (NspTypeBase *) nsp_type_gskpathpoint))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gsk_path_point_equal(NspGskPathPoint *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  GskPathPoint *point2 = NULL;
  NspObject *nsp_point2 = NULL;
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_point2) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_point2, GSK_TYPE_PATH_POINT))
      point2 = nspg_boxed_get(nsp_point2, GskPathPoint);
  else {
      Scierror( "Error: point2 should be a GskPathPoint\n");
      return RET_BUG;
  }
  ret =gsk_path_point_equal(NSP_GBOXED_GET(self, GskPathPoint),point2);
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gsk_path_point_free(NspGskPathPoint *self,Stack stack,int rhs,int opt,int lhs)
{
  CheckRhs(0,0);
  gsk_path_point_free(NSP_GBOXED_GET(self, GskPathPoint));
  return 0;
}

#line 213 "codegen-4.0/gsk.override"
#line 214 "codegen-4.0/gsk-gen.override"
static int
_wrap_gsk_path_point_get_curvature(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check,obj, t_end};
  NspObject *nsp_o = NULL;
  NspGBoxed *p_path;
  GskPathDirection p_direction;
  NspObject *nsp_p_direction = NULL;
  graphene_point_t p_center;
  float ret;
  CheckLhs(0,2);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gskpath, &p_path, &nsp_p_direction) == FAIL) return RET_BUG;
  if (nspg_enum_get_value(GSK_TYPE_PATH_DIRECTION, nsp_p_direction, &p_direction) == FAIL) return RET_BUG;
  ret = gsk_path_point_get_curvature(NSP_GBOXED_GET(self, GskPathPoint), NSP_GBOXED_GET(p_path, GskPath), p_direction, &p_center);
  if ( nsp_move_double(stack,1,(double) ret) == FAIL) return RET_BUG;
  if ( lhs >= 2 )
    {
    nsp_type_graphene_point_t = new_type_graphene_point_t(T_BASE);
    if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_POINT,&p_center,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_point_t)) == NULL) return RET_BUG;
    MoveObj(stack,2,nsp_o);
    }
  return Max(lhs,1);
}

#line 1982 "gsk.c"


static int _wrap_gsk_path_point_get_distance(NspGskPathPoint *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  GskPathMeasure *measure = NULL;
  NspObject *nsp_measure = NULL;
  double ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_measure) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_measure, GSK_TYPE_PATH_MEASURE))
      measure = nspg_boxed_get(nsp_measure, GskPathMeasure);
  else {
      Scierror( "Error: measure should be a GskPathMeasure\n");
      return RET_BUG;
  }
  ret =gsk_path_point_get_distance(NSP_GBOXED_GET(self, GskPathPoint),measure);
  if ( nsp_move_double(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

#line 241 "codegen-4.0/gsk.override"
#line 242 "codegen-4.0/gsk-gen.override"
static int
_wrap_gsk_path_point_get_position(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check, t_end};
  NspObject *nsp_o = NULL;
  NspGBoxed *p_path;
  graphene_point_t p_position;
  CheckLhs(0,1);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gskpath, &p_path) == FAIL) return RET_BUG;
  gsk_path_point_get_position(NSP_GBOXED_GET(self, GskPathPoint), NSP_GBOXED_GET(p_path, GskPath), &p_position);
  nsp_type_graphene_point_t = new_type_graphene_point_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_POINT,&p_position,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_point_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 2022 "gsk.c"


static int _wrap_gsk_path_point_get_rotation(NspGskPathPoint *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj,obj, t_end};
  GskPath *path = NULL;
  NspObject *nsp_path = NULL, *nsp_direction = NULL;
  GskPathDirection direction;
  double ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_path, &nsp_direction) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_path, GSK_TYPE_PATH))
      path = nspg_boxed_get(nsp_path, GskPath);
  else {
      Scierror( "Error: path should be a GskPath\n");
      return RET_BUG;
  }
  if (nspg_enum_get_value(GSK_TYPE_PATH_DIRECTION, nsp_direction, &direction)== FAIL)
      return RET_BUG;
  ret =gsk_path_point_get_rotation(NSP_GBOXED_GET(self, GskPathPoint),path,direction);
  if ( nsp_move_double(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

#line 261 "codegen-4.0/gsk.override"
#line 262 "codegen-4.0/gsk-gen.override"
static int
_wrap_gsk_path_point_get_tangent(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check,obj, t_end};
  NspObject *nsp_o = NULL;
  NspGBoxed *p_path;
  GskPathDirection p_direction;
  NspObject *nsp_p_direction = NULL;
  graphene_vec2_t p_tangent;
  CheckLhs(0,1);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gskpath, &p_path, &nsp_p_direction) == FAIL) return RET_BUG;
  if (nspg_enum_get_value(GSK_TYPE_PATH_DIRECTION, nsp_p_direction, &p_direction) == FAIL) return RET_BUG;
  gsk_path_point_get_tangent(NSP_GBOXED_GET(self, GskPathPoint), NSP_GBOXED_GET(p_path, GskPath), p_direction, &p_tangent);
  nsp_type_graphene_vec2_t = new_type_graphene_vec2_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_VEC2,&p_tangent,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_vec2_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 2068 "gsk.c"


static NspMethods gskpathpoint_methods[] = {
  {"compare",(nsp_method *) _wrap_gsk_path_point_compare},
  {"copy",(nsp_method *) _wrap_gsk_path_point_copy},
  {"equal",(nsp_method *) _wrap_gsk_path_point_equal},
  {"free",(nsp_method *) _wrap_gsk_path_point_free},
  {"get_curvature",(nsp_method *) _wrap_gsk_path_point_get_curvature},
  {"get_distance",(nsp_method *) _wrap_gsk_path_point_get_distance},
  {"get_position",(nsp_method *) _wrap_gsk_path_point_get_position},
  {"get_rotation",(nsp_method *) _wrap_gsk_path_point_get_rotation},
  {"get_tangent",(nsp_method *) _wrap_gsk_path_point_get_tangent},
  { NULL, NULL}
};

static NspMethods *gskpathpoint_get_methods(void) { return gskpathpoint_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gskpathpoint_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGskRenderReplay ----------- */


#define  NspGskRenderReplay_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gskrenderreplay.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGskRenderReplay inherits from GBoxed 
 */

int nsp_type_gskrenderreplay_id=0;
NspTypeGskRenderReplay *nsp_type_gskrenderreplay=NULL;

/*
 * Type object for NspGskRenderReplay 
 * all the instance of NspTypeGskRenderReplay share the same id. 
 * nsp_type_gskrenderreplay: is an instance of NspTypeGskRenderReplay 
 *    used for objects of NspGskRenderReplay type (i.e built with new_gskrenderreplay) 
 * other instances are used for derived classes 
 */
NspTypeGskRenderReplay *new_type_gskrenderreplay(type_mode mode)
{
  NspTypeGskRenderReplay *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gskrenderreplay != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gskrenderreplay;
    }
  if (( type =  malloc(sizeof(NspTypeGBoxed))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gboxed(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gskrenderreplay_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gskrenderreplay_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gskrenderreplay;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gskrenderreplay */ 

  top->s_type =  (s_type_func *) nsp_gskrenderreplay_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gskrenderreplay_type_short_string;
  /* top->create = (create_func*) int_gskrenderreplay_create;*/

  /* specific methods for gskrenderreplay */

  type->init = (init_func *) init_gskrenderreplay;

  /* 
   * NspGskRenderReplay interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gskrenderreplay_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGskRenderReplay called nsp_type_gskrenderreplay
       */
      type->id =  nsp_type_gskrenderreplay_id = nsp_new_type_id();
      nsp_type_gskrenderreplay = type;
      if ( nsp_register_type(nsp_type_gskrenderreplay) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gskrenderreplay, gsk_render_replay_get_type ());
      return ( mode == T_BASE ) ? type : new_type_gskrenderreplay(mode);
    }
  else 
    {
      type->id = nsp_type_gskrenderreplay_id;
      return type;
    }
}

/*
 * initialize NspGskRenderReplay instances 
 * locally and by calling initializer on parent class 
 */

static int init_gskrenderreplay(NspGskRenderReplay *Obj,NspTypeGskRenderReplay *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGskRenderReplay 
 */

NspGskRenderReplay *new_gskrenderreplay() 
{
  NspGskRenderReplay *loc;
  /* type must exists */
  nsp_type_gskrenderreplay = new_type_gskrenderreplay(T_BASE);
  if ( (loc = malloc(sizeof(NspGskRenderReplay)))== NULLGSKRENDERREPLAY) return loc;
  /* initialize object */
  if ( init_gskrenderreplay(loc,nsp_type_gskrenderreplay) == FAIL) return NULLGSKRENDERREPLAY;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGskRenderReplay 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gskrenderreplay_type_name[]="GskRenderReplay";
static char gskrenderreplay_short_type_name[]="GskRenderReplay";

static char *nsp_gskrenderreplay_type_as_string(void)
{
  return(gskrenderreplay_type_name);
}

static char *nsp_gskrenderreplay_type_short_string(NspObject *v)
{
  return(gskrenderreplay_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGskRenderReplay objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGskRenderReplay   *nsp_gskrenderreplay_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gskrenderreplay_id)  == TRUE  ) return ((NspGskRenderReplay *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gskrenderreplay));
  return NULL;
}

int IsGskRenderReplayObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gskrenderreplay_id);
}

int IsGskRenderReplay(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gskrenderreplay_id);
}

NspGskRenderReplay  *GetGskRenderReplayCopy(Stack stack, int i)
{
  if (  GetGskRenderReplay(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGskRenderReplay  *GetGskRenderReplay(Stack stack, int i)
{
  NspGskRenderReplay *M;
  if (( M = nsp_gskrenderreplay_object(NthObj(i))) == NULLGSKRENDERREPLAY)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for boxed 
 */

NspGskRenderReplay *gskrenderreplay_copy(NspGskRenderReplay *self)
{
  return gboxed_create(NVOID,((NspGBoxed *) self)->gtype,((NspGBoxed *) self)->boxed, TRUE, TRUE,
                              (NspTypeBase *) nsp_type_gskrenderreplay);
}

/*-------------------------------------------------------------------
 * wrappers for the GskRenderReplay
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int
_wrap_gsk_render_replay_new (Stack stack, int rhs, int opt, int lhs)
{
  GObject *ret; NspObject *nsp_ret;
  CheckRhs(0,0);
  if ((ret = (GObject *)gsk_render_replay_new())== NULL) return RET_BUG;

  nsp_type_gskrenderreplay = new_type_gskrenderreplay(T_BASE);
  nsp_ret = (NspObject *) gboxed_create(NVOID,gsk_render_replay_get_type (), ret,TRUE,TRUE,(NspTypeBase *) nsp_type_gskrenderreplay);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gsk_render_replay_filter_font(NspGskRenderReplay *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *font;
  PangoFont *ret;
  NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_pangofont, &font) == FAIL) return RET_BUG;
  ret =gsk_render_replay_filter_font(NSP_GBOXED_GET(self, GskRenderReplay),PANGO_FONT(font->obj));
  nsp_type_pangofont = new_type_pangofont(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_pangofont))== NULL) return RET_BUG;
  if (ret != NULL) g_object_unref(ret);
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gsk_render_replay_filter_texture(NspGskRenderReplay *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *texture;
  GdkTexture *ret;
  NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gdktexture, &texture) == FAIL) return RET_BUG;
  ret =gsk_render_replay_filter_texture(NSP_GBOXED_GET(self, GskRenderReplay),GDK_TEXTURE(texture->obj));
  nsp_type_gdktexture = new_type_gdktexture(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdktexture))== NULL) return RET_BUG;
  if (ret != NULL) g_object_unref(ret);
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gsk_render_replay_free(NspGskRenderReplay *self,Stack stack,int rhs,int opt,int lhs)
{
  CheckRhs(0,0);
  gsk_render_replay_free(NSP_GBOXED_GET(self, GskRenderReplay));
  return 0;
}

static NspMethods gskrenderreplay_methods[] = {
  {"filter_font",(nsp_method *) _wrap_gsk_render_replay_filter_font},
  {"filter_texture",(nsp_method *) _wrap_gsk_render_replay_filter_texture},
  {"free",(nsp_method *) _wrap_gsk_render_replay_free},
  { NULL, NULL}
};

static NspMethods *gskrenderreplay_get_methods(void) { return gskrenderreplay_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gskrenderreplay_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGskShaderArgsBuilder ----------- */


#define  NspGskShaderArgsBuilder_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gskshaderargsbuilder.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGskShaderArgsBuilder inherits from GBoxed 
 */

int nsp_type_gskshaderargsbuilder_id=0;
NspTypeGskShaderArgsBuilder *nsp_type_gskshaderargsbuilder=NULL;

/*
 * Type object for NspGskShaderArgsBuilder 
 * all the instance of NspTypeGskShaderArgsBuilder share the same id. 
 * nsp_type_gskshaderargsbuilder: is an instance of NspTypeGskShaderArgsBuilder 
 *    used for objects of NspGskShaderArgsBuilder type (i.e built with new_gskshaderargsbuilder) 
 * other instances are used for derived classes 
 */
NspTypeGskShaderArgsBuilder *new_type_gskshaderargsbuilder(type_mode mode)
{
  NspTypeGskShaderArgsBuilder *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gskshaderargsbuilder != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gskshaderargsbuilder;
    }
  if (( type =  malloc(sizeof(NspTypeGBoxed))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gboxed(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gskshaderargsbuilder_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gskshaderargsbuilder_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gskshaderargsbuilder;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gskshaderargsbuilder */ 

  top->s_type =  (s_type_func *) nsp_gskshaderargsbuilder_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gskshaderargsbuilder_type_short_string;
  /* top->create = (create_func*) int_gskshaderargsbuilder_create;*/

  /* specific methods for gskshaderargsbuilder */

  type->init = (init_func *) init_gskshaderargsbuilder;

  /* 
   * NspGskShaderArgsBuilder interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gskshaderargsbuilder_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGskShaderArgsBuilder called nsp_type_gskshaderargsbuilder
       */
      type->id =  nsp_type_gskshaderargsbuilder_id = nsp_new_type_id();
      nsp_type_gskshaderargsbuilder = type;
      if ( nsp_register_type(nsp_type_gskshaderargsbuilder) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gskshaderargsbuilder, GSK_TYPE_SHADER_ARGS_BUILDER);
      return ( mode == T_BASE ) ? type : new_type_gskshaderargsbuilder(mode);
    }
  else 
    {
      type->id = nsp_type_gskshaderargsbuilder_id;
      return type;
    }
}

/*
 * initialize NspGskShaderArgsBuilder instances 
 * locally and by calling initializer on parent class 
 */

static int init_gskshaderargsbuilder(NspGskShaderArgsBuilder *Obj,NspTypeGskShaderArgsBuilder *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGskShaderArgsBuilder 
 */

NspGskShaderArgsBuilder *new_gskshaderargsbuilder() 
{
  NspGskShaderArgsBuilder *loc;
  /* type must exists */
  nsp_type_gskshaderargsbuilder = new_type_gskshaderargsbuilder(T_BASE);
  if ( (loc = malloc(sizeof(NspGskShaderArgsBuilder)))== NULLGSKSHADERARGSBUILDER) return loc;
  /* initialize object */
  if ( init_gskshaderargsbuilder(loc,nsp_type_gskshaderargsbuilder) == FAIL) return NULLGSKSHADERARGSBUILDER;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGskShaderArgsBuilder 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gskshaderargsbuilder_type_name[]="GskShaderArgsBuilder";
static char gskshaderargsbuilder_short_type_name[]="GskShaderArgsBuilder";

static char *nsp_gskshaderargsbuilder_type_as_string(void)
{
  return(gskshaderargsbuilder_type_name);
}

static char *nsp_gskshaderargsbuilder_type_short_string(NspObject *v)
{
  return(gskshaderargsbuilder_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGskShaderArgsBuilder objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGskShaderArgsBuilder   *nsp_gskshaderargsbuilder_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gskshaderargsbuilder_id)  == TRUE  ) return ((NspGskShaderArgsBuilder *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gskshaderargsbuilder));
  return NULL;
}

int IsGskShaderArgsBuilderObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gskshaderargsbuilder_id);
}

int IsGskShaderArgsBuilder(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gskshaderargsbuilder_id);
}

NspGskShaderArgsBuilder  *GetGskShaderArgsBuilderCopy(Stack stack, int i)
{
  if (  GetGskShaderArgsBuilder(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGskShaderArgsBuilder  *GetGskShaderArgsBuilder(Stack stack, int i)
{
  NspGskShaderArgsBuilder *M;
  if (( M = nsp_gskshaderargsbuilder_object(NthObj(i))) == NULLGSKSHADERARGSBUILDER)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for boxed 
 */

NspGskShaderArgsBuilder *gskshaderargsbuilder_copy(NspGskShaderArgsBuilder *self)
{
  return gboxed_create(NVOID,((NspGBoxed *) self)->gtype,((NspGBoxed *) self)->boxed, TRUE, TRUE,
                              (NspTypeBase *) nsp_type_gskshaderargsbuilder);
}

/*-------------------------------------------------------------------
 * wrappers for the GskShaderArgsBuilder
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int _wrap_gsk_shader_args_builder_set_bool(NspGskShaderArgsBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_int,s_bool, t_end};
  int idx, value;
  if ( GetArgs(stack,rhs,opt,T,&idx, &value) == FAIL) return RET_BUG;
  gsk_shader_args_builder_set_bool(NSP_GBOXED_GET(self, GskShaderArgsBuilder),idx,value);
  return 0;
}

static int _wrap_gsk_shader_args_builder_set_float(NspGskShaderArgsBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_int,s_double, t_end};
  int idx;
  double value;
  if ( GetArgs(stack,rhs,opt,T,&idx, &value) == FAIL) return RET_BUG;
  gsk_shader_args_builder_set_float(NSP_GBOXED_GET(self, GskShaderArgsBuilder),idx,value);
  return 0;
}

static int _wrap_gsk_shader_args_builder_set_int(NspGskShaderArgsBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_int,s_int, t_end};
  int idx, value;
  if ( GetArgs(stack,rhs,opt,T,&idx, &value) == FAIL) return RET_BUG;
  gsk_shader_args_builder_set_int(NSP_GBOXED_GET(self, GskShaderArgsBuilder),idx,value);
  return 0;
}

static int _wrap_gsk_shader_args_builder_set_uint(NspGskShaderArgsBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_int,s_int, t_end};
  int idx;
  gulong value;
  if ( GetArgs(stack,rhs,opt,T,&idx, &value) == FAIL) return RET_BUG;
  gsk_shader_args_builder_set_uint(NSP_GBOXED_GET(self, GskShaderArgsBuilder),idx,value);
  return 0;
}

static int _wrap_gsk_shader_args_builder_set_vec2(NspGskShaderArgsBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_int,obj, t_end};
  int idx;
  graphene_vec2_t *value = NULL;
  NspObject *nsp_value = NULL;
  if ( GetArgs(stack,rhs,opt,T,&idx, &nsp_value) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_value, GRAPHENE_TYPE_VEC2))
      value = nspg_boxed_get(nsp_value, graphene_vec2_t);
  else {
      Scierror( "Error: value should be a graphene_vec2_t\n");
      return RET_BUG;
  }
  gsk_shader_args_builder_set_vec2(NSP_GBOXED_GET(self, GskShaderArgsBuilder),idx,value);
  return 0;
}

static int _wrap_gsk_shader_args_builder_set_vec3(NspGskShaderArgsBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_int,obj, t_end};
  int idx;
  graphene_vec3_t *value = NULL;
  NspObject *nsp_value = NULL;
  if ( GetArgs(stack,rhs,opt,T,&idx, &nsp_value) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_value, GRAPHENE_TYPE_VEC3))
      value = nspg_boxed_get(nsp_value, graphene_vec3_t);
  else {
      Scierror( "Error: value should be a graphene_vec3_t\n");
      return RET_BUG;
  }
  gsk_shader_args_builder_set_vec3(NSP_GBOXED_GET(self, GskShaderArgsBuilder),idx,value);
  return 0;
}

static int _wrap_gsk_shader_args_builder_set_vec4(NspGskShaderArgsBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_int,obj, t_end};
  int idx;
  graphene_vec4_t *value = NULL;
  NspObject *nsp_value = NULL;
  if ( GetArgs(stack,rhs,opt,T,&idx, &nsp_value) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_value, GRAPHENE_TYPE_VEC4))
      value = nspg_boxed_get(nsp_value, graphene_vec4_t);
  else {
      Scierror( "Error: value should be a graphene_vec4_t\n");
      return RET_BUG;
  }
  gsk_shader_args_builder_set_vec4(NSP_GBOXED_GET(self, GskShaderArgsBuilder),idx,value);
  return 0;
}

static NspMethods gskshaderargsbuilder_methods[] = {
  {"set_bool",(nsp_method *) _wrap_gsk_shader_args_builder_set_bool},
  {"set_float",(nsp_method *) _wrap_gsk_shader_args_builder_set_float},
  {"set_int",(nsp_method *) _wrap_gsk_shader_args_builder_set_int},
  {"set_uint",(nsp_method *) _wrap_gsk_shader_args_builder_set_uint},
  {"set_vec2",(nsp_method *) _wrap_gsk_shader_args_builder_set_vec2},
  {"set_vec3",(nsp_method *) _wrap_gsk_shader_args_builder_set_vec3},
  {"set_vec4",(nsp_method *) _wrap_gsk_shader_args_builder_set_vec4},
  { NULL, NULL}
};

static NspMethods *gskshaderargsbuilder_get_methods(void) { return gskshaderargsbuilder_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gskshaderargsbuilder_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGskStroke ----------- */


#define  NspGskStroke_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gskstroke.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGskStroke inherits from GBoxed 
 */

int nsp_type_gskstroke_id=0;
NspTypeGskStroke *nsp_type_gskstroke=NULL;

/*
 * Type object for NspGskStroke 
 * all the instance of NspTypeGskStroke share the same id. 
 * nsp_type_gskstroke: is an instance of NspTypeGskStroke 
 *    used for objects of NspGskStroke type (i.e built with new_gskstroke) 
 * other instances are used for derived classes 
 */
NspTypeGskStroke *new_type_gskstroke(type_mode mode)
{
  NspTypeGskStroke *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gskstroke != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gskstroke;
    }
  if (( type =  malloc(sizeof(NspTypeGBoxed))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gboxed(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gskstroke_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gskstroke_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gskstroke;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gskstroke */ 

  top->s_type =  (s_type_func *) nsp_gskstroke_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gskstroke_type_short_string;
  /* top->create = (create_func*) int_gskstroke_create;*/

  /* specific methods for gskstroke */

  type->init = (init_func *) init_gskstroke;

  /* 
   * NspGskStroke interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gskstroke_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGskStroke called nsp_type_gskstroke
       */
      type->id =  nsp_type_gskstroke_id = nsp_new_type_id();
      nsp_type_gskstroke = type;
      if ( nsp_register_type(nsp_type_gskstroke) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gskstroke, GSK_TYPE_STROKE);
      return ( mode == T_BASE ) ? type : new_type_gskstroke(mode);
    }
  else 
    {
      type->id = nsp_type_gskstroke_id;
      return type;
    }
}

/*
 * initialize NspGskStroke instances 
 * locally and by calling initializer on parent class 
 */

static int init_gskstroke(NspGskStroke *Obj,NspTypeGskStroke *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGskStroke 
 */

NspGskStroke *new_gskstroke() 
{
  NspGskStroke *loc;
  /* type must exists */
  nsp_type_gskstroke = new_type_gskstroke(T_BASE);
  if ( (loc = malloc(sizeof(NspGskStroke)))== NULLGSKSTROKE) return loc;
  /* initialize object */
  if ( init_gskstroke(loc,nsp_type_gskstroke) == FAIL) return NULLGSKSTROKE;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGskStroke 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gskstroke_type_name[]="GskStroke";
static char gskstroke_short_type_name[]="GskStroke";

static char *nsp_gskstroke_type_as_string(void)
{
  return(gskstroke_type_name);
}

static char *nsp_gskstroke_type_short_string(NspObject *v)
{
  return(gskstroke_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGskStroke objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGskStroke   *nsp_gskstroke_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gskstroke_id)  == TRUE  ) return ((NspGskStroke *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gskstroke));
  return NULL;
}

int IsGskStrokeObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gskstroke_id);
}

int IsGskStroke(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gskstroke_id);
}

NspGskStroke  *GetGskStrokeCopy(Stack stack, int i)
{
  if (  GetGskStroke(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGskStroke  *GetGskStroke(Stack stack, int i)
{
  NspGskStroke *M;
  if (( M = nsp_gskstroke_object(NthObj(i))) == NULLGSKSTROKE)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for boxed 
 */

NspGskStroke *gskstroke_copy(NspGskStroke *self)
{
  return gboxed_create(NVOID,((NspGBoxed *) self)->gtype,((NspGBoxed *) self)->boxed, TRUE, TRUE,
                              (NspTypeBase *) nsp_type_gskstroke);
}

/*-------------------------------------------------------------------
 * wrappers for the GskStroke
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int
_wrap_gsk_stroke_new (Stack stack, int rhs, int opt, int lhs)
{
  int_types T[] = {s_double, t_end};
  double line_width;
  GObject *ret; NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&line_width) == FAIL) return RET_BUG;
  if ((ret = (GObject *)gsk_stroke_new(line_width))== NULL) return RET_BUG;

  nsp_type_gskstroke = new_type_gskstroke(T_BASE);
  nsp_ret = (NspObject *) gboxed_create(NVOID,GSK_TYPE_STROKE, ret,TRUE,TRUE,(NspTypeBase *) nsp_type_gskstroke);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gsk_stroke_copy(NspGskStroke *self,Stack stack,int rhs,int opt,int lhs)
{
  GskStroke *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
  ret =gsk_stroke_copy(NSP_GBOXED_GET(self, GskStroke));
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GSK_TYPE_STROKE, ret, FALSE, TRUE,
                                             (NspTypeBase *) nsp_type_gskstroke))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gsk_stroke_free(NspGskStroke *self,Stack stack,int rhs,int opt,int lhs)
{
  CheckRhs(0,0);
  gsk_stroke_free(NSP_GBOXED_GET(self, GskStroke));
  return 0;
}

static int _wrap_gsk_stroke_get_dash_offset(NspGskStroke *self,Stack stack,int rhs,int opt,int lhs)
{
  double ret;
  CheckRhs(0,0);
  ret =gsk_stroke_get_dash_offset(NSP_GBOXED_GET(self, GskStroke));
  if ( nsp_move_double(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gsk_stroke_get_line_cap(NspGskStroke *self,Stack stack,int rhs,int opt,int lhs)
{
  gint ret;
  CheckRhs(0,0);
  ret =gsk_stroke_get_line_cap(NSP_GBOXED_GET(self, GskStroke));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gsk_stroke_get_line_join(NspGskStroke *self,Stack stack,int rhs,int opt,int lhs)
{
  gint ret;
  CheckRhs(0,0);
  ret =gsk_stroke_get_line_join(NSP_GBOXED_GET(self, GskStroke));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gsk_stroke_get_line_width(NspGskStroke *self,Stack stack,int rhs,int opt,int lhs)
{
  double ret;
  CheckRhs(0,0);
  ret =gsk_stroke_get_line_width(NSP_GBOXED_GET(self, GskStroke));
  if ( nsp_move_double(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gsk_stroke_get_miter_limit(NspGskStroke *self,Stack stack,int rhs,int opt,int lhs)
{
  double ret;
  CheckRhs(0,0);
  ret =gsk_stroke_get_miter_limit(NSP_GBOXED_GET(self, GskStroke));
  if ( nsp_move_double(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gsk_stroke_set_dash_offset(NspGskStroke *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_double, t_end};
  double offset;
  if ( GetArgs(stack,rhs,opt,T,&offset) == FAIL) return RET_BUG;
  gsk_stroke_set_dash_offset(NSP_GBOXED_GET(self, GskStroke),offset);
  return 0;
}

static int _wrap_gsk_stroke_set_line_cap(NspGskStroke *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  GskLineCap line_cap;
  NspObject *nsp_line_cap = NULL;
  if ( GetArgs(stack,rhs,opt,T,&nsp_line_cap) == FAIL) return RET_BUG;
  if (nspg_enum_get_value(GSK_TYPE_LINE_CAP, nsp_line_cap, &line_cap)== FAIL)
      return RET_BUG;
  gsk_stroke_set_line_cap(NSP_GBOXED_GET(self, GskStroke),line_cap);
  return 0;
}

static int _wrap_gsk_stroke_set_line_join(NspGskStroke *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  GskLineJoin line_join;
  NspObject *nsp_line_join = NULL;
  if ( GetArgs(stack,rhs,opt,T,&nsp_line_join) == FAIL) return RET_BUG;
  if (nspg_enum_get_value(GSK_TYPE_LINE_JOIN, nsp_line_join, &line_join)== FAIL)
      return RET_BUG;
  gsk_stroke_set_line_join(NSP_GBOXED_GET(self, GskStroke),line_join);
  return 0;
}

static int _wrap_gsk_stroke_set_line_width(NspGskStroke *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_double, t_end};
  double line_width;
  if ( GetArgs(stack,rhs,opt,T,&line_width) == FAIL) return RET_BUG;
  gsk_stroke_set_line_width(NSP_GBOXED_GET(self, GskStroke),line_width);
  return 0;
}

static int _wrap_gsk_stroke_set_miter_limit(NspGskStroke *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_double, t_end};
  double limit;
  if ( GetArgs(stack,rhs,opt,T,&limit) == FAIL) return RET_BUG;
  gsk_stroke_set_miter_limit(NSP_GBOXED_GET(self, GskStroke),limit);
  return 0;
}

static int _wrap_gsk_stroke_to_cairo(NspGskStroke *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  cairo_t *cr = NULL;
  NspObject *nsp_cr = NULL;
  if ( GetArgs(stack,rhs,opt,T,&nsp_cr) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_cr, CAIRO_GOBJECT_TYPE_CONTEXT))
      cr = nspg_boxed_get(nsp_cr, cairo_t);
  else {
      Scierror( "Error: cr should be a cairo_t\n");
      return RET_BUG;
  }
  gsk_stroke_to_cairo(NSP_GBOXED_GET(self, GskStroke),cr);
  return 0;
}

static NspMethods gskstroke_methods[] = {
  {"copy",(nsp_method *) _wrap_gsk_stroke_copy},
  {"free",(nsp_method *) _wrap_gsk_stroke_free},
  {"get_dash_offset",(nsp_method *) _wrap_gsk_stroke_get_dash_offset},
  {"get_line_cap",(nsp_method *) _wrap_gsk_stroke_get_line_cap},
  {"get_line_join",(nsp_method *) _wrap_gsk_stroke_get_line_join},
  {"get_line_width",(nsp_method *) _wrap_gsk_stroke_get_line_width},
  {"get_miter_limit",(nsp_method *) _wrap_gsk_stroke_get_miter_limit},
  {"set_dash_offset",(nsp_method *) _wrap_gsk_stroke_set_dash_offset},
  {"set_line_cap",(nsp_method *) _wrap_gsk_stroke_set_line_cap},
  {"set_line_join",(nsp_method *) _wrap_gsk_stroke_set_line_join},
  {"set_line_width",(nsp_method *) _wrap_gsk_stroke_set_line_width},
  {"set_miter_limit",(nsp_method *) _wrap_gsk_stroke_set_miter_limit},
  {"to_cairo",(nsp_method *) _wrap_gsk_stroke_to_cairo},
  { NULL, NULL}
};

static NspMethods *gskstroke_get_methods(void) { return gskstroke_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gskstroke_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGskTransform ----------- */


#define  NspGskTransform_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gsktransform.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGskTransform inherits from GBoxed 
 */

int nsp_type_gsktransform_id=0;
NspTypeGskTransform *nsp_type_gsktransform=NULL;

/*
 * Type object for NspGskTransform 
 * all the instance of NspTypeGskTransform share the same id. 
 * nsp_type_gsktransform: is an instance of NspTypeGskTransform 
 *    used for objects of NspGskTransform type (i.e built with new_gsktransform) 
 * other instances are used for derived classes 
 */
NspTypeGskTransform *new_type_gsktransform(type_mode mode)
{
  NspTypeGskTransform *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gsktransform != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gsktransform;
    }
  if (( type =  malloc(sizeof(NspTypeGBoxed))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gboxed(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gsktransform_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gsktransform_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gsktransform;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gsktransform */ 

  top->s_type =  (s_type_func *) nsp_gsktransform_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gsktransform_type_short_string;
  /* top->create = (create_func*) int_gsktransform_create;*/

  /* specific methods for gsktransform */

  type->init = (init_func *) init_gsktransform;

  /* 
   * NspGskTransform interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gsktransform_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGskTransform called nsp_type_gsktransform
       */
      type->id =  nsp_type_gsktransform_id = nsp_new_type_id();
      nsp_type_gsktransform = type;
      if ( nsp_register_type(nsp_type_gsktransform) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gsktransform, GSK_TYPE_TRANSFORM);
      return ( mode == T_BASE ) ? type : new_type_gsktransform(mode);
    }
  else 
    {
      type->id = nsp_type_gsktransform_id;
      return type;
    }
}

/*
 * initialize NspGskTransform instances 
 * locally and by calling initializer on parent class 
 */

static int init_gsktransform(NspGskTransform *Obj,NspTypeGskTransform *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGskTransform 
 */

NspGskTransform *new_gsktransform() 
{
  NspGskTransform *loc;
  /* type must exists */
  nsp_type_gsktransform = new_type_gsktransform(T_BASE);
  if ( (loc = malloc(sizeof(NspGskTransform)))== NULLGSKTRANSFORM) return loc;
  /* initialize object */
  if ( init_gsktransform(loc,nsp_type_gsktransform) == FAIL) return NULLGSKTRANSFORM;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGskTransform 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gsktransform_type_name[]="GskTransform";
static char gsktransform_short_type_name[]="GskTransform";

static char *nsp_gsktransform_type_as_string(void)
{
  return(gsktransform_type_name);
}

static char *nsp_gsktransform_type_short_string(NspObject *v)
{
  return(gsktransform_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGskTransform objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGskTransform   *nsp_gsktransform_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gsktransform_id)  == TRUE  ) return ((NspGskTransform *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gsktransform));
  return NULL;
}

int IsGskTransformObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gsktransform_id);
}

int IsGskTransform(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gsktransform_id);
}

NspGskTransform  *GetGskTransformCopy(Stack stack, int i)
{
  if (  GetGskTransform(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGskTransform  *GetGskTransform(Stack stack, int i)
{
  NspGskTransform *M;
  if (( M = nsp_gsktransform_object(NthObj(i))) == NULLGSKTRANSFORM)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for boxed 
 */

NspGskTransform *gsktransform_copy(NspGskTransform *self)
{
  return gboxed_create(NVOID,((NspGBoxed *) self)->gtype,((NspGBoxed *) self)->boxed, TRUE, TRUE,
                              (NspTypeBase *) nsp_type_gsktransform);
}

/*-------------------------------------------------------------------
 * wrappers for the GskTransform
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int
_wrap_gsk_transform_new (Stack stack, int rhs, int opt, int lhs)
{
  GObject *ret; NspObject *nsp_ret;
  CheckRhs(0,0);
  if ((ret = (GObject *)gsk_transform_new())== NULL) return RET_BUG;

  nsp_type_gsktransform = new_type_gsktransform(T_BASE);
  nsp_ret = (NspObject *) gboxed_create(NVOID,GSK_TYPE_TRANSFORM, ret,TRUE,TRUE,(NspTypeBase *) nsp_type_gsktransform);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gsk_transform_equal(NspGskTransform *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  GskTransform *second = NULL;
  NspObject *nsp_second = NULL;
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_second) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_second, GSK_TYPE_TRANSFORM))
      second = nspg_boxed_get(nsp_second, GskTransform);
  else {
      Scierror( "Error: second should be a GskTransform\n");
      return RET_BUG;
  }
  ret =gsk_transform_equal(NSP_GBOXED_GET(self, GskTransform),second);
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gsk_transform_get_category(NspGskTransform *self,Stack stack,int rhs,int opt,int lhs)
{
  gint ret;
  CheckRhs(0,0);
  ret =gsk_transform_get_category(NSP_GBOXED_GET(self, GskTransform));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gsk_transform_invert(NspGskTransform *self,Stack stack,int rhs,int opt,int lhs)
{
  GskTransform *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
  ret =gsk_transform_invert(NSP_GBOXED_GET(self, GskTransform));
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GSK_TYPE_TRANSFORM, ret, FALSE, TRUE,
                                             (NspTypeBase *) nsp_type_gsktransform))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gsk_transform_matrix(NspGskTransform *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  graphene_matrix_t *matrix = NULL;
  NspObject *nsp_matrix = NULL, *nsp_ret;
  GskTransform *ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_matrix) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_matrix, GRAPHENE_TYPE_MATRIX))
      matrix = nspg_boxed_get(nsp_matrix, graphene_matrix_t);
  else {
      Scierror( "Error: matrix should be a graphene_matrix_t\n");
      return RET_BUG;
  }
  ret =gsk_transform_matrix(NSP_GBOXED_GET(self, GskTransform),matrix);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GSK_TYPE_TRANSFORM, ret, FALSE, TRUE,
                                             (NspTypeBase *) nsp_type_gsktransform))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gsk_transform_matrix_2d(NspGskTransform *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_double,s_double,s_double,s_double,s_double,s_double, t_end};
  double xx, yx, xy, yy, dx, dy;
  GskTransform *ret;
  NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&xx, &yx, &xy, &yy, &dx, &dy) == FAIL) return RET_BUG;
  ret =gsk_transform_matrix_2d(NSP_GBOXED_GET(self, GskTransform),xx,yx,xy,yy,dx,dy);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GSK_TYPE_TRANSFORM, ret, FALSE, TRUE,
                                             (NspTypeBase *) nsp_type_gsktransform))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gsk_transform_perspective(NspGskTransform *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_double, t_end};
  double depth;
  GskTransform *ret;
  NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&depth) == FAIL) return RET_BUG;
  ret =gsk_transform_perspective(NSP_GBOXED_GET(self, GskTransform),depth);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GSK_TYPE_TRANSFORM, ret, FALSE, TRUE,
                                             (NspTypeBase *) nsp_type_gsktransform))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gsk_transform_rotate(NspGskTransform *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_double, t_end};
  double angle;
  GskTransform *ret;
  NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&angle) == FAIL) return RET_BUG;
  ret =gsk_transform_rotate(NSP_GBOXED_GET(self, GskTransform),angle);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GSK_TYPE_TRANSFORM, ret, FALSE, TRUE,
                                             (NspTypeBase *) nsp_type_gsktransform))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gsk_transform_rotate_3d(NspGskTransform *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_double,obj, t_end};
  double angle;
  graphene_vec3_t *axis = NULL;
  NspObject *nsp_axis = NULL, *nsp_ret;
  GskTransform *ret;
  if ( GetArgs(stack,rhs,opt,T,&angle, &nsp_axis) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_axis, GRAPHENE_TYPE_VEC3))
      axis = nspg_boxed_get(nsp_axis, graphene_vec3_t);
  else {
      Scierror( "Error: axis should be a graphene_vec3_t\n");
      return RET_BUG;
  }
  ret =gsk_transform_rotate_3d(NSP_GBOXED_GET(self, GskTransform),angle,axis);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GSK_TYPE_TRANSFORM, ret, FALSE, TRUE,
                                             (NspTypeBase *) nsp_type_gsktransform))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gsk_transform_scale(NspGskTransform *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_double,s_double, t_end};
  double factor_x, factor_y;
  GskTransform *ret;
  NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&factor_x, &factor_y) == FAIL) return RET_BUG;
  ret =gsk_transform_scale(NSP_GBOXED_GET(self, GskTransform),factor_x,factor_y);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GSK_TYPE_TRANSFORM, ret, FALSE, TRUE,
                                             (NspTypeBase *) nsp_type_gsktransform))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gsk_transform_scale_3d(NspGskTransform *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_double,s_double,s_double, t_end};
  double factor_x, factor_y, factor_z;
  GskTransform *ret;
  NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&factor_x, &factor_y, &factor_z) == FAIL) return RET_BUG;
  ret =gsk_transform_scale_3d(NSP_GBOXED_GET(self, GskTransform),factor_x,factor_y,factor_z);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GSK_TYPE_TRANSFORM, ret, FALSE, TRUE,
                                             (NspTypeBase *) nsp_type_gsktransform))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gsk_transform_skew(NspGskTransform *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_double,s_double, t_end};
  double skew_x, skew_y;
  GskTransform *ret;
  NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&skew_x, &skew_y) == FAIL) return RET_BUG;
  ret =gsk_transform_skew(NSP_GBOXED_GET(self, GskTransform),skew_x,skew_y);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GSK_TYPE_TRANSFORM, ret, FALSE, TRUE,
                                             (NspTypeBase *) nsp_type_gsktransform))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

#line 284 "codegen-4.0/gsk.override"
#line 285 "codegen-4.0/gsk-gen.override"
static int
_wrap_gsk_transform_to_2d(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  float p_out_xx = 0;
  float p_out_yx = 0;
  float p_out_xy = 0;
  float p_out_yy = 0;
  float p_out_dx = 0;
  float p_out_dy = 0;
  CheckLhs(0,6);
  CheckRhs(0,0);
  gsk_transform_to_2d(NSP_GBOXED_GET(self, GskTransform), &p_out_xx, &p_out_yx, &p_out_xy, &p_out_yy, &p_out_dx, &p_out_dy);
  if ( nsp_move_double(stack,1,(double) p_out_xx) == FAIL) return RET_BUG;
  if ( lhs >= 2 )
    {
    if ( nsp_move_double(stack,2,(double) p_out_yx) == FAIL) return RET_BUG;
    }
  if ( lhs >= 3 )
    {
    if ( nsp_move_double(stack,3,(double) p_out_xy) == FAIL) return RET_BUG;
    }
  if ( lhs >= 4 )
    {
    if ( nsp_move_double(stack,4,(double) p_out_yy) == FAIL) return RET_BUG;
    }
  if ( lhs >= 5 )
    {
    if ( nsp_move_double(stack,5,(double) p_out_dx) == FAIL) return RET_BUG;
    }
  if ( lhs >= 6 )
    {
    if ( nsp_move_double(stack,6,(double) p_out_dy) == FAIL) return RET_BUG;
    }
  return Max(lhs,1);
}

#line 3429 "gsk.c"


#line 324 "codegen-4.0/gsk.override"
#line 325 "codegen-4.0/gsk-gen.override"
static int
_wrap_gsk_transform_to_2d_components(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  float p_out_skew_x = 0;
  float p_out_skew_y = 0;
  float p_out_scale_x = 0;
  float p_out_scale_y = 0;
  float p_out_angle = 0;
  float p_out_dx = 0;
  float p_out_dy = 0;
  CheckLhs(0,7);
  CheckRhs(0,0);
  gsk_transform_to_2d_components(NSP_GBOXED_GET(self, GskTransform), &p_out_skew_x, &p_out_skew_y, &p_out_scale_x, &p_out_scale_y, &p_out_angle, &p_out_dx, &p_out_dy);
  if ( nsp_move_double(stack,1,(double) p_out_skew_x) == FAIL) return RET_BUG;
  if ( lhs >= 2 )
    {
    if ( nsp_move_double(stack,2,(double) p_out_skew_y) == FAIL) return RET_BUG;
    }
  if ( lhs >= 3 )
    {
    if ( nsp_move_double(stack,3,(double) p_out_scale_x) == FAIL) return RET_BUG;
    }
  if ( lhs >= 4 )
    {
    if ( nsp_move_double(stack,4,(double) p_out_scale_y) == FAIL) return RET_BUG;
    }
  if ( lhs >= 5 )
    {
    if ( nsp_move_double(stack,5,(double) p_out_angle) == FAIL) return RET_BUG;
    }
  if ( lhs >= 6 )
    {
    if ( nsp_move_double(stack,6,(double) p_out_dx) == FAIL) return RET_BUG;
    }
  if ( lhs >= 7 )
    {
    if ( nsp_move_double(stack,7,(double) p_out_dy) == FAIL) return RET_BUG;
    }
  return Max(lhs,1);
}

#line 3476 "gsk.c"


#line 369 "codegen-4.0/gsk.override"
#line 370 "codegen-4.0/gsk-gen.override"
static int
_wrap_gsk_transform_to_affine(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  float p_out_scale_x = 0;
  float p_out_scale_y = 0;
  float p_out_dx = 0;
  float p_out_dy = 0;
  CheckLhs(0,4);
  CheckRhs(0,0);
  gsk_transform_to_affine(NSP_GBOXED_GET(self, GskTransform), &p_out_scale_x, &p_out_scale_y, &p_out_dx, &p_out_dy);
  if ( nsp_move_double(stack,1,(double) p_out_scale_x) == FAIL) return RET_BUG;
  if ( lhs >= 2 )
    {
    if ( nsp_move_double(stack,2,(double) p_out_scale_y) == FAIL) return RET_BUG;
    }
  if ( lhs >= 3 )
    {
    if ( nsp_move_double(stack,3,(double) p_out_dx) == FAIL) return RET_BUG;
    }
  if ( lhs >= 4 )
    {
    if ( nsp_move_double(stack,4,(double) p_out_dy) == FAIL) return RET_BUG;
    }
  return Max(lhs,1);
}

#line 3508 "gsk.c"


#line 399 "codegen-4.0/gsk.override"
#line 400 "codegen-4.0/gsk-gen.override"
static int
_wrap_gsk_transform_to_matrix(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  NspObject *nsp_o = NULL;
  graphene_matrix_t p_out_matrix;
  CheckLhs(0,1);
  CheckRhs(0,0);
  gsk_transform_to_matrix(NSP_GBOXED_GET(self, GskTransform), &p_out_matrix);
  nsp_type_graphene_matrix_t = new_type_graphene_matrix_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_MATRIX,&p_out_matrix,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_matrix_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 3528 "gsk.c"


static int _wrap_gsk_transform_to_string(NspGskTransform *self,Stack stack,int rhs,int opt,int lhs)
{
  gchar *ret;
  CheckRhs(0,0);
  ret =gsk_transform_to_string(NSP_GBOXED_GET(self, GskTransform));
  if ( nsp_move_string(stack,1,(ret) ? ret: "",-1)== FAIL) return RET_BUG;
  g_free(ret);
  return 1;
}

#line 417 "codegen-4.0/gsk.override"
#line 418 "codegen-4.0/gsk-gen.override"
static int
_wrap_gsk_transform_to_translate(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  float p_out_dx = 0;
  float p_out_dy = 0;
  CheckLhs(0,2);
  CheckRhs(0,0);
  gsk_transform_to_translate(NSP_GBOXED_GET(self, GskTransform), &p_out_dx, &p_out_dy);
  if ( nsp_move_double(stack,1,(double) p_out_dx) == FAIL) return RET_BUG;
  if ( lhs >= 2 )
    {
    if ( nsp_move_double(stack,2,(double) p_out_dy) == FAIL) return RET_BUG;
    }
  return Max(lhs,1);
}

#line 3560 "gsk.c"


static int _wrap_gsk_transform_transform(NspGskTransform *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  GskTransform *other = NULL, *ret;
  NspObject *nsp_other = NULL, *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_other) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_other, GSK_TYPE_TRANSFORM))
      other = nspg_boxed_get(nsp_other, GskTransform);
  else {
      Scierror( "Error: other should be a GskTransform\n");
      return RET_BUG;
  }
  ret =gsk_transform_transform(NSP_GBOXED_GET(self, GskTransform),other);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GSK_TYPE_TRANSFORM, ret, FALSE, TRUE,
                                             (NspTypeBase *) nsp_type_gsktransform))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

#line 437 "codegen-4.0/gsk.override"
#line 438 "codegen-4.0/gsk-gen.override"
static int
_wrap_gsk_transform_transform_bounds(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check, t_end};
  NspObject *nsp_o = NULL;
  NspGBoxed *p_rect;
  graphene_rect_t p_out_rect;
  CheckLhs(0,1);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_graphene_rect_t, &p_rect) == FAIL) return RET_BUG;
  gsk_transform_transform_bounds(NSP_GBOXED_GET(self, GskTransform), NSP_GBOXED_GET(p_rect, graphene_rect_t), &p_out_rect);
  nsp_type_graphene_rect_t = new_type_graphene_rect_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_RECT,&p_out_rect,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_rect_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 3602 "gsk.c"


#line 457 "codegen-4.0/gsk.override"
#line 458 "codegen-4.0/gsk-gen.override"
static int
_wrap_gsk_transform_transform_point(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check, t_end};
  NspObject *nsp_o = NULL;
  NspGBoxed *p_point;
  graphene_point_t p_out_point;
  CheckLhs(0,1);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_graphene_point_t, &p_point) == FAIL) return RET_BUG;
  gsk_transform_transform_point(NSP_GBOXED_GET(self, GskTransform), NSP_GBOXED_GET(p_point, graphene_point_t), &p_out_point);
  nsp_type_graphene_point_t = new_type_graphene_point_t(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GRAPHENE_TYPE_POINT,&p_out_point,TRUE,TRUE,(NspTypeBase *) nsp_type_graphene_point_t)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 3624 "gsk.c"


static int _wrap_gsk_transform_translate(NspGskTransform *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  graphene_point_t *point = NULL;
  NspObject *nsp_point = NULL, *nsp_ret;
  GskTransform *ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_point) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_point, GRAPHENE_TYPE_POINT))
      point = nspg_boxed_get(nsp_point, graphene_point_t);
  else {
      Scierror( "Error: point should be a graphene_point_t\n");
      return RET_BUG;
  }
  ret =gsk_transform_translate(NSP_GBOXED_GET(self, GskTransform),point);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GSK_TYPE_TRANSFORM, ret, FALSE, TRUE,
                                             (NspTypeBase *) nsp_type_gsktransform))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gsk_transform_translate_3d(NspGskTransform *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  graphene_point3d_t *point = NULL;
  NspObject *nsp_point = NULL, *nsp_ret;
  GskTransform *ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_point) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_point, GRAPHENE_TYPE_POINT3D))
      point = nspg_boxed_get(nsp_point, graphene_point3d_t);
  else {
      Scierror( "Error: point should be a graphene_point3d_t\n");
      return RET_BUG;
  }
  ret =gsk_transform_translate_3d(NSP_GBOXED_GET(self, GskTransform),point);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GSK_TYPE_TRANSFORM, ret, FALSE, TRUE,
                                             (NspTypeBase *) nsp_type_gsktransform))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static NspMethods gsktransform_methods[] = {
  {"equal",(nsp_method *) _wrap_gsk_transform_equal},
  {"get_category",(nsp_method *) _wrap_gsk_transform_get_category},
  {"invert",(nsp_method *) _wrap_gsk_transform_invert},
  {"matrix",(nsp_method *) _wrap_gsk_transform_matrix},
  {"matrix_2d",(nsp_method *) _wrap_gsk_transform_matrix_2d},
  {"perspective",(nsp_method *) _wrap_gsk_transform_perspective},
  {"rotate",(nsp_method *) _wrap_gsk_transform_rotate},
  {"rotate_3d",(nsp_method *) _wrap_gsk_transform_rotate_3d},
  {"scale",(nsp_method *) _wrap_gsk_transform_scale},
  {"scale_3d",(nsp_method *) _wrap_gsk_transform_scale_3d},
  {"skew",(nsp_method *) _wrap_gsk_transform_skew},
  {"to_2d",(nsp_method *) _wrap_gsk_transform_to_2d},
  {"to_2d_components",(nsp_method *) _wrap_gsk_transform_to_2d_components},
  {"to_affine",(nsp_method *) _wrap_gsk_transform_to_affine},
  {"to_matrix",(nsp_method *) _wrap_gsk_transform_to_matrix},
  {"to_string",(nsp_method *) _wrap_gsk_transform_to_string},
  {"to_translate",(nsp_method *) _wrap_gsk_transform_to_translate},
  {"transform",(nsp_method *) _wrap_gsk_transform_transform},
  {"transform_bounds",(nsp_method *) _wrap_gsk_transform_transform_bounds},
  {"transform_point",(nsp_method *) _wrap_gsk_transform_transform_point},
  {"translate",(nsp_method *) _wrap_gsk_transform_translate},
  {"translate_3d",(nsp_method *) _wrap_gsk_transform_translate_3d},
  { NULL, NULL}
};

static NspMethods *gsktransform_get_methods(void) { return gsktransform_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gsktransform_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGskCairoRenderer ----------- */


#define  NspGskCairoRenderer_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gskcairorenderer.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGskCairoRenderer inherits from GskRenderer 
 */

int nsp_type_gskcairorenderer_id=0;
NspTypeGskCairoRenderer *nsp_type_gskcairorenderer=NULL;

/*
 * Type object for NspGskCairoRenderer 
 * all the instance of NspTypeGskCairoRenderer share the same id. 
 * nsp_type_gskcairorenderer: is an instance of NspTypeGskCairoRenderer 
 *    used for objects of NspGskCairoRenderer type (i.e built with new_gskcairorenderer) 
 * other instances are used for derived classes 
 */
NspTypeGskCairoRenderer *new_type_gskcairorenderer(type_mode mode)
{
  NspTypeGskCairoRenderer *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gskcairorenderer != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gskcairorenderer;
    }
  if (( type =  malloc(sizeof(NspTypeGskRenderer))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gskrenderer(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gskcairorenderer_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gskcairorenderer_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gskcairorenderer;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gskcairorenderer */ 

  top->s_type =  (s_type_func *) nsp_gskcairorenderer_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gskcairorenderer_type_short_string;
  /* top->create = (create_func*) int_gskcairorenderer_create;*/

  /* specific methods for gskcairorenderer */

  type->init = (init_func *) init_gskcairorenderer;

  /* 
   * NspGskCairoRenderer interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gskcairorenderer_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGskCairoRenderer called nsp_type_gskcairorenderer
       */
      type->id =  nsp_type_gskcairorenderer_id = nsp_new_type_id();
      nsp_type_gskcairorenderer = type;
      if ( nsp_register_type(nsp_type_gskcairorenderer) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gskcairorenderer, GSK_TYPE_CAIRO_RENDERER);
      return ( mode == T_BASE ) ? type : new_type_gskcairorenderer(mode);
    }
  else 
    {
      type->id = nsp_type_gskcairorenderer_id;
      return type;
    }
}

/*
 * initialize NspGskCairoRenderer instances 
 * locally and by calling initializer on parent class 
 */

static int init_gskcairorenderer(NspGskCairoRenderer *Obj,NspTypeGskCairoRenderer *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGskCairoRenderer 
 */

NspGskCairoRenderer *new_gskcairorenderer() 
{
  NspGskCairoRenderer *loc;
  /* type must exists */
  nsp_type_gskcairorenderer = new_type_gskcairorenderer(T_BASE);
  if ( (loc = malloc(sizeof(NspGskCairoRenderer)))== NULLGSKCAIRORENDERER) return loc;
  /* initialize object */
  if ( init_gskcairorenderer(loc,nsp_type_gskcairorenderer) == FAIL) return NULLGSKCAIRORENDERER;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGskCairoRenderer 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gskcairorenderer_type_name[]="GskCairoRenderer";
static char gskcairorenderer_short_type_name[]="GskCairoRenderer";

static char *nsp_gskcairorenderer_type_as_string(void)
{
  return(gskcairorenderer_type_name);
}

static char *nsp_gskcairorenderer_type_short_string(NspObject *v)
{
  return(gskcairorenderer_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGskCairoRenderer objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGskCairoRenderer   *nsp_gskcairorenderer_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gskcairorenderer_id)  == TRUE  ) return ((NspGskCairoRenderer *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gskcairorenderer));
  return NULL;
}

int IsGskCairoRendererObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gskcairorenderer_id);
}

int IsGskCairoRenderer(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gskcairorenderer_id);
}

NspGskCairoRenderer  *GetGskCairoRendererCopy(Stack stack, int i)
{
  if (  GetGskCairoRenderer(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGskCairoRenderer  *GetGskCairoRenderer(Stack stack, int i)
{
  NspGskCairoRenderer *M;
  if (( M = nsp_gskcairorenderer_object(NthObj(i))) == NULLGSKCAIRORENDERER)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGskCairoRenderer *gskcairorenderer_copy(NspGskCairoRenderer *self)
{
  /* return gskrenderer_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gskcairorenderer);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gskcairorenderer);
}

/*-------------------------------------------------------------------
 * wrappers for the GskCairoRenderer
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int
_wrap_gsk_cairo_renderer_new (Stack stack, int rhs, int opt, int lhs)
{
  GObject *ret; NspObject *nsp_ret;
  CheckRhs(0,0);
  if ((ret = (GObject *)gsk_cairo_renderer_new())== NULL) return RET_BUG;

  nsp_type_gskcairorenderer = new_type_gskcairorenderer(T_BASE);
  nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gskcairorenderer);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static NspMethods *gskcairorenderer_get_methods(void) { return NULL;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gskcairorenderer_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGskGLRenderer ----------- */


#define  NspGskGLRenderer_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gskglrenderer.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGskGLRenderer inherits from GskRenderer 
 */

int nsp_type_gskglrenderer_id=0;
NspTypeGskGLRenderer *nsp_type_gskglrenderer=NULL;

/*
 * Type object for NspGskGLRenderer 
 * all the instance of NspTypeGskGLRenderer share the same id. 
 * nsp_type_gskglrenderer: is an instance of NspTypeGskGLRenderer 
 *    used for objects of NspGskGLRenderer type (i.e built with new_gskglrenderer) 
 * other instances are used for derived classes 
 */
NspTypeGskGLRenderer *new_type_gskglrenderer(type_mode mode)
{
  NspTypeGskGLRenderer *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gskglrenderer != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gskglrenderer;
    }
  if (( type =  malloc(sizeof(NspTypeGskRenderer))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gskrenderer(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gskglrenderer_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gskglrenderer_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gskglrenderer;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gskglrenderer */ 

  top->s_type =  (s_type_func *) nsp_gskglrenderer_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gskglrenderer_type_short_string;
  /* top->create = (create_func*) int_gskglrenderer_create;*/

  /* specific methods for gskglrenderer */

  type->init = (init_func *) init_gskglrenderer;

  /* 
   * NspGskGLRenderer interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gskglrenderer_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGskGLRenderer called nsp_type_gskglrenderer
       */
      type->id =  nsp_type_gskglrenderer_id = nsp_new_type_id();
      nsp_type_gskglrenderer = type;
      if ( nsp_register_type(nsp_type_gskglrenderer) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gskglrenderer, GSK_TYPE_GL_RENDERER);
      return ( mode == T_BASE ) ? type : new_type_gskglrenderer(mode);
    }
  else 
    {
      type->id = nsp_type_gskglrenderer_id;
      return type;
    }
}

/*
 * initialize NspGskGLRenderer instances 
 * locally and by calling initializer on parent class 
 */

static int init_gskglrenderer(NspGskGLRenderer *Obj,NspTypeGskGLRenderer *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGskGLRenderer 
 */

NspGskGLRenderer *new_gskglrenderer() 
{
  NspGskGLRenderer *loc;
  /* type must exists */
  nsp_type_gskglrenderer = new_type_gskglrenderer(T_BASE);
  if ( (loc = malloc(sizeof(NspGskGLRenderer)))== NULLGSKGLRENDERER) return loc;
  /* initialize object */
  if ( init_gskglrenderer(loc,nsp_type_gskglrenderer) == FAIL) return NULLGSKGLRENDERER;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGskGLRenderer 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gskglrenderer_type_name[]="GskGLRenderer";
static char gskglrenderer_short_type_name[]="GskGLRenderer";

static char *nsp_gskglrenderer_type_as_string(void)
{
  return(gskglrenderer_type_name);
}

static char *nsp_gskglrenderer_type_short_string(NspObject *v)
{
  return(gskglrenderer_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGskGLRenderer objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGskGLRenderer   *nsp_gskglrenderer_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gskglrenderer_id)  == TRUE  ) return ((NspGskGLRenderer *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gskglrenderer));
  return NULL;
}

int IsGskGLRendererObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gskglrenderer_id);
}

int IsGskGLRenderer(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gskglrenderer_id);
}

NspGskGLRenderer  *GetGskGLRendererCopy(Stack stack, int i)
{
  if (  GetGskGLRenderer(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGskGLRenderer  *GetGskGLRenderer(Stack stack, int i)
{
  NspGskGLRenderer *M;
  if (( M = nsp_gskglrenderer_object(NthObj(i))) == NULLGSKGLRENDERER)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGskGLRenderer *gskglrenderer_copy(NspGskGLRenderer *self)
{
  /* return gskrenderer_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gskglrenderer);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gskglrenderer);
}

/*-------------------------------------------------------------------
 * wrappers for the GskGLRenderer
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int
_wrap_gsk_gl_renderer_new (Stack stack, int rhs, int opt, int lhs)
{
  GObject *ret; NspObject *nsp_ret;
  CheckRhs(0,0);
  if ((ret = (GObject *)gsk_gl_renderer_new())== NULL) return RET_BUG;

  nsp_type_gskglrenderer = new_type_gskglrenderer(T_BASE);
  nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gskglrenderer);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static NspMethods *gskglrenderer_get_methods(void) { return NULL;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gskglrenderer_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGskGLShader ----------- */


#define  NspGskGLShader_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gskglshader.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGskGLShader inherits from GObject 
 */

int nsp_type_gskglshader_id=0;
NspTypeGskGLShader *nsp_type_gskglshader=NULL;

/*
 * Type object for NspGskGLShader 
 * all the instance of NspTypeGskGLShader share the same id. 
 * nsp_type_gskglshader: is an instance of NspTypeGskGLShader 
 *    used for objects of NspGskGLShader type (i.e built with new_gskglshader) 
 * other instances are used for derived classes 
 */
NspTypeGskGLShader *new_type_gskglshader(type_mode mode)
{
  NspTypeGskGLShader *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gskglshader != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gskglshader;
    }
  if (( type =  malloc(sizeof(NspTypeGObject))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gobject(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gskglshader_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gskglshader_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gskglshader;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gskglshader */ 

  top->s_type =  (s_type_func *) nsp_gskglshader_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gskglshader_type_short_string;
  /* top->create = (create_func*) int_gskglshader_create;*/

  /* specific methods for gskglshader */

  type->init = (init_func *) init_gskglshader;

  /* 
   * NspGskGLShader interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gskglshader_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGskGLShader called nsp_type_gskglshader
       */
      type->id =  nsp_type_gskglshader_id = nsp_new_type_id();
      nsp_type_gskglshader = type;
      if ( nsp_register_type(nsp_type_gskglshader) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gskglshader, GSK_TYPE_GL_SHADER);
      return ( mode == T_BASE ) ? type : new_type_gskglshader(mode);
    }
  else 
    {
      type->id = nsp_type_gskglshader_id;
      return type;
    }
}

/*
 * initialize NspGskGLShader instances 
 * locally and by calling initializer on parent class 
 */

static int init_gskglshader(NspGskGLShader *Obj,NspTypeGskGLShader *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGskGLShader 
 */

NspGskGLShader *new_gskglshader() 
{
  NspGskGLShader *loc;
  /* type must exists */
  nsp_type_gskglshader = new_type_gskglshader(T_BASE);
  if ( (loc = malloc(sizeof(NspGskGLShader)))== NULLGSKGLSHADER) return loc;
  /* initialize object */
  if ( init_gskglshader(loc,nsp_type_gskglshader) == FAIL) return NULLGSKGLSHADER;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGskGLShader 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gskglshader_type_name[]="GskGLShader";
static char gskglshader_short_type_name[]="GskGLShader";

static char *nsp_gskglshader_type_as_string(void)
{
  return(gskglshader_type_name);
}

static char *nsp_gskglshader_type_short_string(NspObject *v)
{
  return(gskglshader_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGskGLShader objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGskGLShader   *nsp_gskglshader_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gskglshader_id)  == TRUE  ) return ((NspGskGLShader *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gskglshader));
  return NULL;
}

int IsGskGLShaderObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gskglshader_id);
}

int IsGskGLShader(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gskglshader_id);
}

NspGskGLShader  *GetGskGLShaderCopy(Stack stack, int i)
{
  if (  GetGskGLShader(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGskGLShader  *GetGskGLShader(Stack stack, int i)
{
  NspGskGLShader *M;
  if (( M = nsp_gskglshader_object(NthObj(i))) == NULLGSKGLSHADER)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGskGLShader *gskglshader_copy(NspGskGLShader *self)
{
  /* return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gskglshader);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gskglshader);
}

/*-------------------------------------------------------------------
 * wrappers for the GskGLShader
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int
_wrap_gsk_gl_shader_new_from_resource (Stack stack, int rhs, int opt, int lhs)
{
  int_types T[] = {string, t_end};
  char *resource_path;
  GObject *ret; NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&resource_path) == FAIL) return RET_BUG;
  if ((ret = (GObject *)gsk_gl_shader_new_from_resource(resource_path))== NULL) return RET_BUG;

  nsp_type_gskglshader = new_type_gskglshader(T_BASE);
  nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gskglshader);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gsk_gl_shader_compile(NspGskGLShader *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *renderer;
  GError *error = NULL;
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gskrenderer, &renderer) == FAIL) return RET_BUG;
    ret =gsk_gl_shader_compile(GSK_GL_SHADER(self->obj),GSK_RENDERER(renderer->obj),&error);
  if ( error != NULL ) {
    Scierror("%s: gtk error\n%s\n",NspFname(stack),error->message);
    return RET_BUG;
  }
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gsk_gl_shader_find_uniform_by_name(NspGskGLShader *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {string, t_end};
  char *name;
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&name) == FAIL) return RET_BUG;
    ret =gsk_gl_shader_find_uniform_by_name(GSK_GL_SHADER(self->obj),name);
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gsk_gl_shader_get_args_size(NspGskGLShader *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gsk_gl_shader_get_args_size(GSK_GL_SHADER(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gsk_gl_shader_get_n_textures(NspGskGLShader *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gsk_gl_shader_get_n_textures(GSK_GL_SHADER(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gsk_gl_shader_get_n_uniforms(NspGskGLShader *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gsk_gl_shader_get_n_uniforms(GSK_GL_SHADER(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gsk_gl_shader_get_resource(NspGskGLShader *self,Stack stack,int rhs,int opt,int lhs)
{
  const gchar *ret;
  CheckRhs(0,0);
    ret =gsk_gl_shader_get_resource(GSK_GL_SHADER(self->obj));
  if ( nsp_move_string(stack,1,(ret) ? ret: "",-1)== FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gsk_gl_shader_get_uniform_name(NspGskGLShader *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_int, t_end};
  int idx;
  const gchar *ret;
  if ( GetArgs(stack,rhs,opt,T,&idx) == FAIL) return RET_BUG;
    ret =gsk_gl_shader_get_uniform_name(GSK_GL_SHADER(self->obj),idx);
  if ( nsp_move_string(stack,1,(ret) ? ret: "",-1)== FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gsk_gl_shader_get_uniform_offset(NspGskGLShader *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_int, t_end};
  int idx, ret;
  if ( GetArgs(stack,rhs,opt,T,&idx) == FAIL) return RET_BUG;
    ret =gsk_gl_shader_get_uniform_offset(GSK_GL_SHADER(self->obj),idx);
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gsk_gl_shader_get_uniform_type(NspGskGLShader *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_int, t_end};
  int idx;
  gint ret;
  if ( GetArgs(stack,rhs,opt,T,&idx) == FAIL) return RET_BUG;
    ret =gsk_gl_shader_get_uniform_type(GSK_GL_SHADER(self->obj),idx);
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static NspMethods gskglshader_methods[] = {
  {"compile",(nsp_method *) _wrap_gsk_gl_shader_compile},
  {"find_uniform_by_name",(nsp_method *) _wrap_gsk_gl_shader_find_uniform_by_name},
  {"get_args_size",(nsp_method *) _wrap_gsk_gl_shader_get_args_size},
  {"get_n_textures",(nsp_method *) _wrap_gsk_gl_shader_get_n_textures},
  {"get_n_uniforms",(nsp_method *) _wrap_gsk_gl_shader_get_n_uniforms},
  {"get_resource",(nsp_method *) _wrap_gsk_gl_shader_get_resource},
  {"get_uniform_name",(nsp_method *) _wrap_gsk_gl_shader_get_uniform_name},
  {"get_uniform_offset",(nsp_method *) _wrap_gsk_gl_shader_get_uniform_offset},
  {"get_uniform_type",(nsp_method *) _wrap_gsk_gl_shader_get_uniform_type},
  { NULL, NULL}
};

static NspMethods *gskglshader_get_methods(void) { return gskglshader_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gskglshader_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGskRenderer ----------- */


#define  NspGskRenderer_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gskrenderer.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGskRenderer inherits from GObject 
 */

int nsp_type_gskrenderer_id=0;
NspTypeGskRenderer *nsp_type_gskrenderer=NULL;

/*
 * Type object for NspGskRenderer 
 * all the instance of NspTypeGskRenderer share the same id. 
 * nsp_type_gskrenderer: is an instance of NspTypeGskRenderer 
 *    used for objects of NspGskRenderer type (i.e built with new_gskrenderer) 
 * other instances are used for derived classes 
 */
NspTypeGskRenderer *new_type_gskrenderer(type_mode mode)
{
  NspTypeGskRenderer *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gskrenderer != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gskrenderer;
    }
  if (( type =  malloc(sizeof(NspTypeGObject))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gobject(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gskrenderer_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gskrenderer_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gskrenderer;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gskrenderer */ 

  top->s_type =  (s_type_func *) nsp_gskrenderer_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gskrenderer_type_short_string;
  /* top->create = (create_func*) int_gskrenderer_create;*/

  /* specific methods for gskrenderer */

  type->init = (init_func *) init_gskrenderer;

  /* 
   * NspGskRenderer interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gskrenderer_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGskRenderer called nsp_type_gskrenderer
       */
      type->id =  nsp_type_gskrenderer_id = nsp_new_type_id();
      nsp_type_gskrenderer = type;
      if ( nsp_register_type(nsp_type_gskrenderer) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gskrenderer, GSK_TYPE_RENDERER);
      return ( mode == T_BASE ) ? type : new_type_gskrenderer(mode);
    }
  else 
    {
      type->id = nsp_type_gskrenderer_id;
      return type;
    }
}

/*
 * initialize NspGskRenderer instances 
 * locally and by calling initializer on parent class 
 */

static int init_gskrenderer(NspGskRenderer *Obj,NspTypeGskRenderer *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGskRenderer 
 */

NspGskRenderer *new_gskrenderer() 
{
  NspGskRenderer *loc;
  /* type must exists */
  nsp_type_gskrenderer = new_type_gskrenderer(T_BASE);
  if ( (loc = malloc(sizeof(NspGskRenderer)))== NULLGSKRENDERER) return loc;
  /* initialize object */
  if ( init_gskrenderer(loc,nsp_type_gskrenderer) == FAIL) return NULLGSKRENDERER;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGskRenderer 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gskrenderer_type_name[]="GskRenderer";
static char gskrenderer_short_type_name[]="GskRenderer";

static char *nsp_gskrenderer_type_as_string(void)
{
  return(gskrenderer_type_name);
}

static char *nsp_gskrenderer_type_short_string(NspObject *v)
{
  return(gskrenderer_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGskRenderer objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGskRenderer   *nsp_gskrenderer_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gskrenderer_id)  == TRUE  ) return ((NspGskRenderer *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gskrenderer));
  return NULL;
}

int IsGskRendererObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gskrenderer_id);
}

int IsGskRenderer(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gskrenderer_id);
}

NspGskRenderer  *GetGskRendererCopy(Stack stack, int i)
{
  if (  GetGskRenderer(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGskRenderer  *GetGskRenderer(Stack stack, int i)
{
  NspGskRenderer *M;
  if (( M = nsp_gskrenderer_object(NthObj(i))) == NULLGSKRENDERER)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGskRenderer *gskrenderer_copy(NspGskRenderer *self)
{
  /* return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gskrenderer);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gskrenderer);
}

/*-------------------------------------------------------------------
 * wrappers for the GskRenderer
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int
_wrap_gsk_renderer_new_for_surface (Stack stack, int rhs, int opt, int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *surface;
  GObject *ret; NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gdksurface, &surface) == FAIL) return RET_BUG;
  if ((ret = (GObject *)gsk_renderer_new_for_surface(GDK_SURFACE(surface->obj)))== NULL) return RET_BUG;

  nsp_type_gskrenderer = new_type_gskrenderer(T_BASE);
  nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gskrenderer);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gsk_renderer_get_surface(NspGskRenderer *self,Stack stack,int rhs,int opt,int lhs)
{
  GdkSurface *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gsk_renderer_get_surface(GSK_RENDERER(self->obj));
  nsp_type_gdksurface = new_type_gdksurface(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdksurface))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gsk_renderer_is_realized(NspGskRenderer *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gsk_renderer_is_realized(GSK_RENDERER(self->obj));
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gsk_renderer_realize(NspGskRenderer *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *surface;
  GError *error = NULL;
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gdksurface, &surface) == FAIL) return RET_BUG;
    ret =gsk_renderer_realize(GSK_RENDERER(self->obj),GDK_SURFACE(surface->obj),&error);
  if ( error != NULL ) {
    Scierror("%s: gtk error\n%s\n",NspFname(stack),error->message);
    return RET_BUG;
  }
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gsk_renderer_realize_for_display(NspGskRenderer *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *display;
  GError *error = NULL;
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gdkdisplay, &display) == FAIL) return RET_BUG;
    ret =gsk_renderer_realize_for_display(GSK_RENDERER(self->obj),GDK_DISPLAY(display->obj),&error);
  if ( error != NULL ) {
    Scierror("%s: gtk error\n%s\n",NspFname(stack),error->message);
    return RET_BUG;
  }
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gsk_renderer_unrealize(NspGskRenderer *self,Stack stack,int rhs,int opt,int lhs)
{
  CheckRhs(0,0);
    gsk_renderer_unrealize(GSK_RENDERER(self->obj));
  return 0;
}

static NspMethods gskrenderer_methods[] = {
  {"get_surface",(nsp_method *) _wrap_gsk_renderer_get_surface},
  {"is_realized",(nsp_method *) _wrap_gsk_renderer_is_realized},
  {"realize",(nsp_method *) _wrap_gsk_renderer_realize},
  {"realize_for_display",(nsp_method *) _wrap_gsk_renderer_realize_for_display},
  {"unrealize",(nsp_method *) _wrap_gsk_renderer_unrealize},
  { NULL, NULL}
};

static NspMethods *gskrenderer_get_methods(void) { return gskrenderer_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gskrenderer_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGskVulkanRenderer ----------- */


#define  NspGskVulkanRenderer_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gskvulkanrenderer.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGskVulkanRenderer inherits from GskRenderer 
 */

int nsp_type_gskvulkanrenderer_id=0;
NspTypeGskVulkanRenderer *nsp_type_gskvulkanrenderer=NULL;

/*
 * Type object for NspGskVulkanRenderer 
 * all the instance of NspTypeGskVulkanRenderer share the same id. 
 * nsp_type_gskvulkanrenderer: is an instance of NspTypeGskVulkanRenderer 
 *    used for objects of NspGskVulkanRenderer type (i.e built with new_gskvulkanrenderer) 
 * other instances are used for derived classes 
 */
NspTypeGskVulkanRenderer *new_type_gskvulkanrenderer(type_mode mode)
{
  NspTypeGskVulkanRenderer *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gskvulkanrenderer != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gskvulkanrenderer;
    }
  if (( type =  malloc(sizeof(NspTypeGskRenderer))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gskrenderer(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gskvulkanrenderer_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gskvulkanrenderer_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gskvulkanrenderer;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gskvulkanrenderer */ 

  top->s_type =  (s_type_func *) nsp_gskvulkanrenderer_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gskvulkanrenderer_type_short_string;
  /* top->create = (create_func*) int_gskvulkanrenderer_create;*/

  /* specific methods for gskvulkanrenderer */

  type->init = (init_func *) init_gskvulkanrenderer;

  /* 
   * NspGskVulkanRenderer interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gskvulkanrenderer_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGskVulkanRenderer called nsp_type_gskvulkanrenderer
       */
      type->id =  nsp_type_gskvulkanrenderer_id = nsp_new_type_id();
      nsp_type_gskvulkanrenderer = type;
      if ( nsp_register_type(nsp_type_gskvulkanrenderer) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gskvulkanrenderer, GSK_TYPE_VULKAN_RENDERER);
      return ( mode == T_BASE ) ? type : new_type_gskvulkanrenderer(mode);
    }
  else 
    {
      type->id = nsp_type_gskvulkanrenderer_id;
      return type;
    }
}

/*
 * initialize NspGskVulkanRenderer instances 
 * locally and by calling initializer on parent class 
 */

static int init_gskvulkanrenderer(NspGskVulkanRenderer *Obj,NspTypeGskVulkanRenderer *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGskVulkanRenderer 
 */

NspGskVulkanRenderer *new_gskvulkanrenderer() 
{
  NspGskVulkanRenderer *loc;
  /* type must exists */
  nsp_type_gskvulkanrenderer = new_type_gskvulkanrenderer(T_BASE);
  if ( (loc = malloc(sizeof(NspGskVulkanRenderer)))== NULLGSKVULKANRENDERER) return loc;
  /* initialize object */
  if ( init_gskvulkanrenderer(loc,nsp_type_gskvulkanrenderer) == FAIL) return NULLGSKVULKANRENDERER;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGskVulkanRenderer 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gskvulkanrenderer_type_name[]="GskVulkanRenderer";
static char gskvulkanrenderer_short_type_name[]="GskVulkanRenderer";

static char *nsp_gskvulkanrenderer_type_as_string(void)
{
  return(gskvulkanrenderer_type_name);
}

static char *nsp_gskvulkanrenderer_type_short_string(NspObject *v)
{
  return(gskvulkanrenderer_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGskVulkanRenderer objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGskVulkanRenderer   *nsp_gskvulkanrenderer_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gskvulkanrenderer_id)  == TRUE  ) return ((NspGskVulkanRenderer *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gskvulkanrenderer));
  return NULL;
}

int IsGskVulkanRendererObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gskvulkanrenderer_id);
}

int IsGskVulkanRenderer(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gskvulkanrenderer_id);
}

NspGskVulkanRenderer  *GetGskVulkanRendererCopy(Stack stack, int i)
{
  if (  GetGskVulkanRenderer(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGskVulkanRenderer  *GetGskVulkanRenderer(Stack stack, int i)
{
  NspGskVulkanRenderer *M;
  if (( M = nsp_gskvulkanrenderer_object(NthObj(i))) == NULLGSKVULKANRENDERER)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGskVulkanRenderer *gskvulkanrenderer_copy(NspGskVulkanRenderer *self)
{
  /* return gskrenderer_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gskvulkanrenderer);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gskvulkanrenderer);
}

/*-------------------------------------------------------------------
 * wrappers for the GskVulkanRenderer
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int
_wrap_gsk_vulkan_renderer_new (Stack stack, int rhs, int opt, int lhs)
{
  GObject *ret; NspObject *nsp_ret;
  CheckRhs(0,0);
  if ((ret = (GObject *)gsk_vulkan_renderer_new())== NULL) return RET_BUG;

  nsp_type_gskvulkanrenderer = new_type_gskvulkanrenderer(T_BASE);
  nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gskvulkanrenderer);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static NspMethods *gskvulkanrenderer_get_methods(void) { return NULL;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gskvulkanrenderer_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;

/*-------------------------------------------
 * functions 
 *-------------------------------------------*/
int _wrap_gsk_path_parse(Stack stack, int rhs, int opt, int lhs) /* gsk_path_parse */
{
  int_types T[] = {string, t_end};
  char *string;
  GskPath *ret;
  NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&string) == FAIL) return RET_BUG;
    ret =gsk_path_parse(string);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GSK_TYPE_PATH, ret, FALSE, TRUE,
                                             (NspTypeBase *) nsp_type_gskpath))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

#line 477 "codegen-4.0/gsk.override"
#line 478 "codegen-4.0/gsk-gen.override"
static int
_wrap_gsk_transform_parse(Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {string, t_end};
  NspObject *nsp_o = NULL;
  char *p_string;
  GskTransform *p_out_transform = NULL;
  gboolean ret;
  CheckLhs(0,2);
  if ( GetArgs(stack,rhs,opt,T,&p_string) == FAIL) return RET_BUG;
  ret = gsk_transform_parse(p_string, &p_out_transform);
  if ( nsp_move_boolean(stack,1,ret) == FAIL) return RET_BUG;
  if ( lhs >= 2 )
    {
    nsp_type_gsktransform = new_type_gsktransform(T_BASE);
    if ( p_out_transform == NULL )
      { if ((nsp_o = (NspObject *) nsp_none_create(NVOID,NULL)) == NULL) return RET_BUG;}
    else if ((nsp_o = (NspObject *) gboxed_create(NVOID,GSK_TYPE_TRANSFORM,p_out_transform,FALSE,TRUE,(NspTypeBase *) nsp_type_gsktransform)) == NULL) return RET_BUG;
    MoveObj(stack,2,nsp_o);
    }
  else
    {
      if ( p_out_transform != NULL) g_boxed_free(GSK_TYPE_TRANSFORM,p_out_transform);
    }
  return Max(lhs,1);
}
#line 4995 "gsk.c"


/*----------------------------------------------------
 * Interface 
 * i.e a set of function which are accessible at nsp level
 *----------------------------------------------------*/

static OpTab gsk_func[]={
 /* gskcomponenttransfer_new gsk_component_transfer_new_discrete */
  { "gsk_component_transfer_new_gamma", _wrap_gsk_component_transfer_new_gamma},
  { "gsk_component_transfer_new_identity", _wrap_gsk_component_transfer_new_identity},
  { "gsk_component_transfer_new_levels", _wrap_gsk_component_transfer_new_levels},
  { "gsk_component_transfer_new_linear", _wrap_gsk_component_transfer_new_linear},
 /* gskcomponenttransfer_new gsk_component_transfer_new_table */
  { "gsk_path_builder_new", _wrap_gsk_path_builder_new},
  { "gskpathbuilder_new", _wrap_gsk_path_builder_new},
  { "gsk_path_measure_new", _wrap_gsk_path_measure_new},
  { "gskpathmeasure_new", _wrap_gsk_path_measure_new},
  { "gsk_path_measure_new_with_tolerance", _wrap_gsk_path_measure_new_with_tolerance},
  { "gsk_render_replay_new", _wrap_gsk_render_replay_new},
  { "gskrenderreplay_new", _wrap_gsk_render_replay_new},
 /* gskshaderargsbuilder_new gsk_shader_args_builder_new */
  { "gsk_stroke_new", _wrap_gsk_stroke_new},
  { "gskstroke_new", _wrap_gsk_stroke_new},
  { "gsk_transform_new", _wrap_gsk_transform_new},
  { "gsktransform_new", _wrap_gsk_transform_new},
  { "gsk_cairo_renderer_new", _wrap_gsk_cairo_renderer_new},
  { "gskcairorenderer_new", _wrap_gsk_cairo_renderer_new},
  { "gsk_gl_renderer_new", _wrap_gsk_gl_renderer_new},
  { "gskglrenderer_new", _wrap_gsk_gl_renderer_new},
 /* gskglshader_new gsk_gl_shader_new_from_bytes */
  { "gsk_gl_shader_new_from_resource", _wrap_gsk_gl_shader_new_from_resource},
  { "gsk_renderer_new_for_surface", _wrap_gsk_renderer_new_for_surface},
  { "gsk_vulkan_renderer_new", _wrap_gsk_vulkan_renderer_new},
  { "gskvulkanrenderer_new", _wrap_gsk_vulkan_renderer_new},
  { "gsk_path_parse", _wrap_gsk_path_parse},
  { "gsk_transform_parse", _wrap_gsk_transform_parse},
  { NULL, NULL}
};

/* call ith function in the gsk interface */

int gsk_Interf(int i, Stack stack, int rhs, int opt, int lhs)
{
  return (*(gsk_func[i].fonc))(stack,rhs,opt,lhs);
}

/* used to walk through the interface table 
    (for adding or removing functions) */

void gsk_Interf_Info(int i, char **fname, function ( **f))
{
  *fname = gsk_func[i].name;
  *f = gsk_func[i].fonc;
}

/* ----------- enums and flags ----------- */

void
gsk_add_constants(NspObject *module, const gchar *strip_prefix)
{
  nsp_enum_add_constants((NspHash  * ) module, GSK_TYPE_BLEND_MODE, strip_prefix);
  nsp_enum_add_constants((NspHash  * ) module, GSK_TYPE_CORNER, strip_prefix);
  nsp_enum_add_constants((NspHash  * ) module, GSK_TYPE_FILL_RULE, strip_prefix);
  nsp_enum_add_constants((NspHash  * ) module, GSK_TYPE_GL_UNIFORM_TYPE, strip_prefix);
  nsp_enum_add_constants((NspHash  * ) module, GSK_TYPE_LINE_CAP, strip_prefix);
  nsp_enum_add_constants((NspHash  * ) module, GSK_TYPE_LINE_JOIN, strip_prefix);
  nsp_enum_add_constants((NspHash  * ) module, GSK_TYPE_MASK_MODE, strip_prefix);
  nsp_enum_add_constants((NspHash  * ) module, GSK_TYPE_PATH_DIRECTION, strip_prefix);
  nsp_enum_add_constants((NspHash  * ) module, GSK_TYPE_PATH_INTERSECTION, strip_prefix);
  nsp_enum_add_constants((NspHash  * ) module, GSK_TYPE_PATH_OPERATION, strip_prefix);
  nsp_enum_add_constants((NspHash  * ) module, GSK_TYPE_PORTER_DUFF, strip_prefix);
  nsp_enum_add_constants((NspHash  * ) module, GSK_TYPE_RENDER_NODE_TYPE, strip_prefix);
  nsp_enum_add_constants((NspHash  * ) module, GSK_TYPE_SCALING_FILTER, strip_prefix);
  nsp_enum_add_constants((NspHash  * ) module, GSK_TYPE_SERIALIZATION_ERROR, strip_prefix);
  nsp_enum_add_constants((NspHash  * ) module, GSK_TYPE_TRANSFORM_CATEGORY, strip_prefix);
  nsp_flags_add_constants((NspHash * ) module, GSK_TYPE_ISOLATION, strip_prefix);
  nsp_flags_add_constants((NspHash * ) module, GSK_TYPE_PATH_FOREACH_FLAGS, strip_prefix);
}

void nsp_initialize_gsk_types(void)
{
  new_type_gskcomponenttransfer(T_BASE);
  new_type_gskpath(T_BASE);
  new_type_gskpathbuilder(T_BASE);
  new_type_gskpathmeasure(T_BASE);
  new_type_gskpathpoint(T_BASE);
  new_type_gskrenderreplay(T_BASE);
  new_type_gskshaderargsbuilder(T_BASE);
  new_type_gskstroke(T_BASE);
  new_type_gsktransform(T_BASE);
  new_type_gskcairorenderer(T_BASE);
  new_type_gskglrenderer(T_BASE);
  new_type_gskglshader(T_BASE);
  new_type_gskrenderer(T_BASE);
  new_type_gskvulkanrenderer(T_BASE);
}

#line 5094 "gsk.c"
