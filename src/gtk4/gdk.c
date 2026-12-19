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





#line 4 "codegen-4.0/gdk.override"

#include <gtk/gtk.h>
#include <gdk-pixbuf/gdk-pixbuf.h>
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
#include <nsp/gtk/cairo_pattern_t.h>
#include <nsp/gtk/gasyncresult.h>
#include <nsp/gtk/gcancellable.h>
#include <nsp/gtk/ginputstream.h>
#include <nsp/gtk/goutputstream.h>
#include <nsp/gtk/gicon.h>
#include <nsp/gtk/gloadableicon.h>
#include <nsp/gtk/gfile.h>
#include <nsp/gtk/gapplaunchcontext.h>
#include <nsp/gtk/glistmodel.h>

#line 54 "gdk.c"
/* ---------- types from other modules ---------- */
#include <nsp/gtk/gobject.h>
#include <nsp/gtk/pangocontext.h>
#include <nsp/gtk/pangofont.h>
#include <nsp/gtk/pangolayout.h>
#include <nsp/gtk/gtkwidget.h>
/* ---------- forward type declarations ---------- */
#include <nsp/gtk/gdkcolorstate.h>
#include <nsp/gtk/gdkcontentformats.h>
#include <nsp/gtk/gdkcontentformatsbuilder.h>
#include <nsp/gtk/gdkdmabufformats.h>
#include <nsp/gtk/gdkdragsurfacesize.h>
#include <nsp/gtk/gdkeventsequence.h>
#include <nsp/gtk/gdkfilelist.h>
#include <nsp/gtk/gdkframetimings.h>
#include <nsp/gtk/gdkpopuplayout.h>
#include <nsp/gtk/gdkrgba.h>
#include <nsp/gtk/gdkrectangle.h>
#include <nsp/gtk/gdktexturedownloader.h>
#include <nsp/gtk/gdktoplevellayout.h>
#include <nsp/gtk/gdktoplevelsize.h>
#include <nsp/gtk/gdkapplaunchcontext.h>
#include <nsp/gtk/gdkcairocontext.h>
#include <nsp/gtk/gdkcicpparams.h>
#include <nsp/gtk/gdkclipboard.h>
#include <nsp/gtk/gdkcontentdeserializer.h>
#include <nsp/gtk/gdkcontentprovider.h>
#include <nsp/gtk/gdkcontentserializer.h>
#include <nsp/gtk/gdkcursor.h>
#include <nsp/gtk/gdkdevice.h>
#include <nsp/gtk/gdkdevicetool.h>
#include <nsp/gtk/gdkdisplay.h>
#include <nsp/gtk/gdkdisplaymanager.h>
#include <nsp/gtk/gdkdmabuftexture.h>
#include <nsp/gtk/gdkdmabuftexturebuilder.h>
#include <nsp/gtk/gdkdrag.h>
#include <nsp/gtk/gdkdrawcontext.h>
#include <nsp/gtk/gdkdrop.h>
#include <nsp/gtk/gdkframeclock.h>
#include <nsp/gtk/gdkglcontext.h>
#include <nsp/gtk/gdkgltexture.h>
#include <nsp/gtk/gdkgltexturebuilder.h>
#include <nsp/gtk/gdkmemorytexture.h>
#include <nsp/gtk/gdkmemorytexturebuilder.h>
#include <nsp/gtk/gdkmonitor.h>
#include <nsp/gtk/gdkseat.h>
#include <nsp/gtk/gdksnapshot.h>
#include <nsp/gtk/gdksurface.h>
#include <nsp/gtk/gdktexture.h>
#include <nsp/gtk/gdkvulkancontext.h>
#include <nsp/gtk/gdkpixbuf.h>
#include <nsp/gtk/gdkpixbufanimation.h>
#include <nsp/gtk/gdkpixbufanimationiter.h>
#include <nsp/gtk/gdkpixbufloader.h>
#include <nsp/gtk/gdkdevicepad.h>
#include <nsp/gtk/gdkdragsurface.h>
#include <nsp/gtk/gdkpaintable.h>
#include <nsp/gtk/gdkpopup.h>
#include <nsp/gtk/gdktoplevel.h>


/* -----------NspGdkColorState ----------- */


#define  NspGdkColorState_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gdkcolorstate.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGdkColorState inherits from GBoxed 
 */

int nsp_type_gdkcolorstate_id=0;
NspTypeGdkColorState *nsp_type_gdkcolorstate=NULL;

/*
 * Type object for NspGdkColorState 
 * all the instance of NspTypeGdkColorState share the same id. 
 * nsp_type_gdkcolorstate: is an instance of NspTypeGdkColorState 
 *    used for objects of NspGdkColorState type (i.e built with new_gdkcolorstate) 
 * other instances are used for derived classes 
 */
NspTypeGdkColorState *new_type_gdkcolorstate(type_mode mode)
{
  NspTypeGdkColorState *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gdkcolorstate != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gdkcolorstate;
    }
  if (( type =  malloc(sizeof(NspTypeGBoxed))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gboxed(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gdkcolorstate_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gdkcolorstate_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gdkcolorstate;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gdkcolorstate */ 

  top->s_type =  (s_type_func *) nsp_gdkcolorstate_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gdkcolorstate_type_short_string;
  /* top->create = (create_func*) int_gdkcolorstate_create;*/

  /* specific methods for gdkcolorstate */

  type->init = (init_func *) init_gdkcolorstate;

  /* 
   * NspGdkColorState interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gdkcolorstate_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGdkColorState called nsp_type_gdkcolorstate
       */
      type->id =  nsp_type_gdkcolorstate_id = nsp_new_type_id();
      nsp_type_gdkcolorstate = type;
      if ( nsp_register_type(nsp_type_gdkcolorstate) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gdkcolorstate, GDK_TYPE_COLOR_STATE);
      return ( mode == T_BASE ) ? type : new_type_gdkcolorstate(mode);
    }
  else 
    {
      type->id = nsp_type_gdkcolorstate_id;
      return type;
    }
}

/*
 * initialize NspGdkColorState instances 
 * locally and by calling initializer on parent class 
 */

static int init_gdkcolorstate(NspGdkColorState *Obj,NspTypeGdkColorState *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGdkColorState 
 */

NspGdkColorState *new_gdkcolorstate() 
{
  NspGdkColorState *loc;
  /* type must exists */
  nsp_type_gdkcolorstate = new_type_gdkcolorstate(T_BASE);
  if ( (loc = malloc(sizeof(NspGdkColorState)))== NULLGDKCOLORSTATE) return loc;
  /* initialize object */
  if ( init_gdkcolorstate(loc,nsp_type_gdkcolorstate) == FAIL) return NULLGDKCOLORSTATE;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGdkColorState 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gdkcolorstate_type_name[]="GdkColorState";
static char gdkcolorstate_short_type_name[]="GdkColorState";

static char *nsp_gdkcolorstate_type_as_string(void)
{
  return(gdkcolorstate_type_name);
}

static char *nsp_gdkcolorstate_type_short_string(NspObject *v)
{
  return(gdkcolorstate_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGdkColorState objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGdkColorState   *nsp_gdkcolorstate_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gdkcolorstate_id)  == TRUE  ) return ((NspGdkColorState *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gdkcolorstate));
  return NULL;
}

int IsGdkColorStateObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gdkcolorstate_id);
}

int IsGdkColorState(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gdkcolorstate_id);
}

NspGdkColorState  *GetGdkColorStateCopy(Stack stack, int i)
{
  if (  GetGdkColorState(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGdkColorState  *GetGdkColorState(Stack stack, int i)
{
  NspGdkColorState *M;
  if (( M = nsp_gdkcolorstate_object(NthObj(i))) == NULLGDKCOLORSTATE)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for boxed 
 */

NspGdkColorState *gdkcolorstate_copy(NspGdkColorState *self)
{
  return gboxed_create(NVOID,((NspGBoxed *) self)->gtype,((NspGBoxed *) self)->boxed, TRUE, TRUE,
                              (NspTypeBase *) nsp_type_gdkcolorstate);
}

/*-------------------------------------------------------------------
 * wrappers for the GdkColorState
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int _wrap_gdk_color_state_create_cicp_params(NspGdkColorState *self,Stack stack,int rhs,int opt,int lhs)
{
  GdkCicpParams *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
  ret =gdk_color_state_create_cicp_params(NSP_GBOXED_GET(self, GdkColorState));
  nsp_type_gdkcicpparams = new_type_gdkcicpparams(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkcicpparams))== NULL) return RET_BUG;
  if (ret != NULL) g_object_unref(ret);
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_color_state_equal(NspGdkColorState *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  GdkColorState *other = NULL;
  NspObject *nsp_other = NULL;
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_other) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_other, GDK_TYPE_COLOR_STATE))
      other = nspg_boxed_get(nsp_other, GdkColorState);
  else {
      Scierror( "Error: other should be a GdkColorState\n");
      return RET_BUG;
  }
  ret =gdk_color_state_equal(NSP_GBOXED_GET(self, GdkColorState),other);
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_color_state_equivalent(NspGdkColorState *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  GdkColorState *other = NULL;
  NspObject *nsp_other = NULL;
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_other) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_other, GDK_TYPE_COLOR_STATE))
      other = nspg_boxed_get(nsp_other, GdkColorState);
  else {
      Scierror( "Error: other should be a GdkColorState\n");
      return RET_BUG;
  }
  ret =gdk_color_state_equivalent(NSP_GBOXED_GET(self, GdkColorState),other);
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static NspMethods gdkcolorstate_methods[] = {
  {"create_cicp_params",(nsp_method *) _wrap_gdk_color_state_create_cicp_params},
  {"equal",(nsp_method *) _wrap_gdk_color_state_equal},
  {"equivalent",(nsp_method *) _wrap_gdk_color_state_equivalent},
  { NULL, NULL}
};

static NspMethods *gdkcolorstate_get_methods(void) { return gdkcolorstate_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gdkcolorstate_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGdkContentFormats ----------- */


#define  NspGdkContentFormats_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gdkcontentformats.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGdkContentFormats inherits from GBoxed 
 */

int nsp_type_gdkcontentformats_id=0;
NspTypeGdkContentFormats *nsp_type_gdkcontentformats=NULL;

/*
 * Type object for NspGdkContentFormats 
 * all the instance of NspTypeGdkContentFormats share the same id. 
 * nsp_type_gdkcontentformats: is an instance of NspTypeGdkContentFormats 
 *    used for objects of NspGdkContentFormats type (i.e built with new_gdkcontentformats) 
 * other instances are used for derived classes 
 */
NspTypeGdkContentFormats *new_type_gdkcontentformats(type_mode mode)
{
  NspTypeGdkContentFormats *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gdkcontentformats != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gdkcontentformats;
    }
  if (( type =  malloc(sizeof(NspTypeGBoxed))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gboxed(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gdkcontentformats_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gdkcontentformats_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gdkcontentformats;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gdkcontentformats */ 

  top->s_type =  (s_type_func *) nsp_gdkcontentformats_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gdkcontentformats_type_short_string;
  /* top->create = (create_func*) int_gdkcontentformats_create;*/

  /* specific methods for gdkcontentformats */

  type->init = (init_func *) init_gdkcontentformats;

  /* 
   * NspGdkContentFormats interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gdkcontentformats_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGdkContentFormats called nsp_type_gdkcontentformats
       */
      type->id =  nsp_type_gdkcontentformats_id = nsp_new_type_id();
      nsp_type_gdkcontentformats = type;
      if ( nsp_register_type(nsp_type_gdkcontentformats) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gdkcontentformats, GDK_TYPE_CONTENT_FORMATS);
      return ( mode == T_BASE ) ? type : new_type_gdkcontentformats(mode);
    }
  else 
    {
      type->id = nsp_type_gdkcontentformats_id;
      return type;
    }
}

/*
 * initialize NspGdkContentFormats instances 
 * locally and by calling initializer on parent class 
 */

static int init_gdkcontentformats(NspGdkContentFormats *Obj,NspTypeGdkContentFormats *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGdkContentFormats 
 */

NspGdkContentFormats *new_gdkcontentformats() 
{
  NspGdkContentFormats *loc;
  /* type must exists */
  nsp_type_gdkcontentformats = new_type_gdkcontentformats(T_BASE);
  if ( (loc = malloc(sizeof(NspGdkContentFormats)))== NULLGDKCONTENTFORMATS) return loc;
  /* initialize object */
  if ( init_gdkcontentformats(loc,nsp_type_gdkcontentformats) == FAIL) return NULLGDKCONTENTFORMATS;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGdkContentFormats 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gdkcontentformats_type_name[]="GdkContentFormats";
static char gdkcontentformats_short_type_name[]="GdkContentFormats";

static char *nsp_gdkcontentformats_type_as_string(void)
{
  return(gdkcontentformats_type_name);
}

static char *nsp_gdkcontentformats_type_short_string(NspObject *v)
{
  return(gdkcontentformats_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGdkContentFormats objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGdkContentFormats   *nsp_gdkcontentformats_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gdkcontentformats_id)  == TRUE  ) return ((NspGdkContentFormats *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gdkcontentformats));
  return NULL;
}

int IsGdkContentFormatsObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gdkcontentformats_id);
}

int IsGdkContentFormats(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gdkcontentformats_id);
}

NspGdkContentFormats  *GetGdkContentFormatsCopy(Stack stack, int i)
{
  if (  GetGdkContentFormats(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGdkContentFormats  *GetGdkContentFormats(Stack stack, int i)
{
  NspGdkContentFormats *M;
  if (( M = nsp_gdkcontentformats_object(NthObj(i))) == NULLGDKCONTENTFORMATS)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for boxed 
 */

NspGdkContentFormats *gdkcontentformats_copy(NspGdkContentFormats *self)
{
  return gboxed_create(NVOID,((NspGBoxed *) self)->gtype,((NspGBoxed *) self)->boxed, TRUE, TRUE,
                              (NspTypeBase *) nsp_type_gdkcontentformats);
}

/*-------------------------------------------------------------------
 * wrappers for the GdkContentFormats
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int
_wrap_gdk_content_formats_new_for_gtype (Stack stack, int rhs, int opt, int lhs)
{
  int_types T[] = {obj, t_end};
  GType type;
  NspObject *nsp_type = NULL;
  GObject *ret; NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type) == FAIL) return RET_BUG;
  if ((type = nspg_type_from_object(nsp_type)) == FAIL)
      return RET_BUG;
  if ((ret = (GObject *)gdk_content_formats_new_for_gtype(type))== NULL) return RET_BUG;

  nsp_type_gdkcontentformats = new_type_gdkcontentformats(T_BASE);
  nsp_ret = (NspObject *) gboxed_create(NVOID,GDK_TYPE_CONTENT_FORMATS, ret,TRUE,TRUE,(NspTypeBase *) nsp_type_gdkcontentformats);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int
_wrap_gdk_content_formats_new (Stack stack, int rhs, int opt, int lhs)
{
  int_types T[] = {obj,s_int, t_end};
  const gchar **mime_types = NULL;
  NspObject *nsp_mime_types = NULL;
  int n_mime_types;
  GObject *ret; NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_mime_types, &n_mime_types) == FAIL) return RET_BUG;
  if ( IsSMat(nsp_mime_types))
    { mime_types = (const gchar **) ((NspSMatrix *) nsp_mime_types)->S;}
  else
    {
      Scierror("Error: mime_types should be of type SMat\n");
      return RET_BUG;
    }
  if ((ret = (GObject *)gdk_content_formats_new(mime_types,n_mime_types))== NULL) return RET_BUG;

  nsp_type_gdkcontentformats = new_type_gdkcontentformats(T_BASE);
  nsp_ret = (NspObject *) gboxed_create(NVOID,GDK_TYPE_CONTENT_FORMATS, ret,TRUE,TRUE,(NspTypeBase *) nsp_type_gdkcontentformats);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_content_formats_contain_gtype(NspGdkContentFormats *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  GType type;
  NspObject *nsp_type = NULL;
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type) == FAIL) return RET_BUG;
  if ((type = nspg_type_from_object(nsp_type)) == FAIL)
      return RET_BUG;
  ret =gdk_content_formats_contain_gtype(NSP_GBOXED_GET(self, GdkContentFormats),type);
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_content_formats_contain_mime_type(NspGdkContentFormats *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {string, t_end};
  char *mime_type;
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&mime_type) == FAIL) return RET_BUG;
  ret =gdk_content_formats_contain_mime_type(NSP_GBOXED_GET(self, GdkContentFormats),mime_type);
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_content_formats_is_empty(NspGdkContentFormats *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
  ret =gdk_content_formats_is_empty(NSP_GBOXED_GET(self, GdkContentFormats));
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_content_formats_match(NspGdkContentFormats *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  GdkContentFormats *second = NULL;
  NspObject *nsp_second = NULL;
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_second) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_second, GDK_TYPE_CONTENT_FORMATS))
      second = nspg_boxed_get(nsp_second, GdkContentFormats);
  else {
      Scierror( "Error: second should be a GdkContentFormats\n");
      return RET_BUG;
  }
  ret =gdk_content_formats_match(NSP_GBOXED_GET(self, GdkContentFormats),second);
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_content_formats_match_gtype(NspGdkContentFormats *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  GdkContentFormats *second = NULL;
  NspObject *nsp_second = NULL;
  GType ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_second) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_second, GDK_TYPE_CONTENT_FORMATS))
      second = nspg_boxed_get(nsp_second, GdkContentFormats);
  else {
      Scierror( "Error: second should be a GdkContentFormats\n");
      return RET_BUG;
  }
  ret =gdk_content_formats_match_gtype(NSP_GBOXED_GET(self, GdkContentFormats),second);
  return nspg_type_wrapper_new(ret);
}

static int _wrap_gdk_content_formats_match_mime_type(NspGdkContentFormats *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  GdkContentFormats *second = NULL;
  NspObject *nsp_second = NULL;
  const gchar *ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_second) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_second, GDK_TYPE_CONTENT_FORMATS))
      second = nspg_boxed_get(nsp_second, GdkContentFormats);
  else {
      Scierror( "Error: second should be a GdkContentFormats\n");
      return RET_BUG;
  }
  ret =gdk_content_formats_match_mime_type(NSP_GBOXED_GET(self, GdkContentFormats),second);
  if ( nsp_move_string(stack,1,(ret) ? ret: "",-1)== FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_content_formats_to_string(NspGdkContentFormats *self,Stack stack,int rhs,int opt,int lhs)
{
  gchar *ret;
  CheckRhs(0,0);
  ret =gdk_content_formats_to_string(NSP_GBOXED_GET(self, GdkContentFormats));
  if ( nsp_move_string(stack,1,(ret) ? ret: "",-1)== FAIL) return RET_BUG;
  g_free(ret);
  return 1;
}

static int _wrap_gdk_content_formats_union(NspGdkContentFormats *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  GdkContentFormats *second = NULL, *ret;
  NspObject *nsp_second = NULL, *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_second) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_second, GDK_TYPE_CONTENT_FORMATS))
      second = nspg_boxed_get(nsp_second, GdkContentFormats);
  else {
      Scierror( "Error: second should be a GdkContentFormats\n");
      return RET_BUG;
  }
  ret =gdk_content_formats_union(NSP_GBOXED_GET(self, GdkContentFormats),second);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GDK_TYPE_CONTENT_FORMATS, ret, FALSE, TRUE,
                                             (NspTypeBase *) nsp_type_gdkcontentformats))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_content_formats_union_deserialize_gtypes(NspGdkContentFormats *self,Stack stack,int rhs,int opt,int lhs)
{
  GdkContentFormats *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
  ret =gdk_content_formats_union_deserialize_gtypes(NSP_GBOXED_GET(self, GdkContentFormats));
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GDK_TYPE_CONTENT_FORMATS, ret, FALSE, TRUE,
                                             (NspTypeBase *) nsp_type_gdkcontentformats))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_content_formats_union_deserialize_mime_types(NspGdkContentFormats *self,Stack stack,int rhs,int opt,int lhs)
{
  GdkContentFormats *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
  ret =gdk_content_formats_union_deserialize_mime_types(NSP_GBOXED_GET(self, GdkContentFormats));
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GDK_TYPE_CONTENT_FORMATS, ret, FALSE, TRUE,
                                             (NspTypeBase *) nsp_type_gdkcontentformats))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_content_formats_union_serialize_gtypes(NspGdkContentFormats *self,Stack stack,int rhs,int opt,int lhs)
{
  GdkContentFormats *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
  ret =gdk_content_formats_union_serialize_gtypes(NSP_GBOXED_GET(self, GdkContentFormats));
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GDK_TYPE_CONTENT_FORMATS, ret, FALSE, TRUE,
                                             (NspTypeBase *) nsp_type_gdkcontentformats))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_content_formats_union_serialize_mime_types(NspGdkContentFormats *self,Stack stack,int rhs,int opt,int lhs)
{
  GdkContentFormats *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
  ret =gdk_content_formats_union_serialize_mime_types(NSP_GBOXED_GET(self, GdkContentFormats));
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GDK_TYPE_CONTENT_FORMATS, ret, FALSE, TRUE,
                                             (NspTypeBase *) nsp_type_gdkcontentformats))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static NspMethods gdkcontentformats_methods[] = {
  {"contain_gtype",(nsp_method *) _wrap_gdk_content_formats_contain_gtype},
  {"contain_mime_type",(nsp_method *) _wrap_gdk_content_formats_contain_mime_type},
  {"is_empty",(nsp_method *) _wrap_gdk_content_formats_is_empty},
  {"match",(nsp_method *) _wrap_gdk_content_formats_match},
  {"match_gtype",(nsp_method *) _wrap_gdk_content_formats_match_gtype},
  {"match_mime_type",(nsp_method *) _wrap_gdk_content_formats_match_mime_type},
  {"to_string",(nsp_method *) _wrap_gdk_content_formats_to_string},
  {"union",(nsp_method *) _wrap_gdk_content_formats_union},
  {"union_deserialize_gtypes",(nsp_method *) _wrap_gdk_content_formats_union_deserialize_gtypes},
  {"union_deserialize_mime_types",(nsp_method *) _wrap_gdk_content_formats_union_deserialize_mime_types},
  {"union_serialize_gtypes",(nsp_method *) _wrap_gdk_content_formats_union_serialize_gtypes},
  {"union_serialize_mime_types",(nsp_method *) _wrap_gdk_content_formats_union_serialize_mime_types},
  { NULL, NULL}
};

static NspMethods *gdkcontentformats_get_methods(void) { return gdkcontentformats_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gdkcontentformats_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGdkContentFormatsBuilder ----------- */


#define  NspGdkContentFormatsBuilder_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gdkcontentformatsbuilder.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGdkContentFormatsBuilder inherits from GBoxed 
 */

int nsp_type_gdkcontentformatsbuilder_id=0;
NspTypeGdkContentFormatsBuilder *nsp_type_gdkcontentformatsbuilder=NULL;

/*
 * Type object for NspGdkContentFormatsBuilder 
 * all the instance of NspTypeGdkContentFormatsBuilder share the same id. 
 * nsp_type_gdkcontentformatsbuilder: is an instance of NspTypeGdkContentFormatsBuilder 
 *    used for objects of NspGdkContentFormatsBuilder type (i.e built with new_gdkcontentformatsbuilder) 
 * other instances are used for derived classes 
 */
NspTypeGdkContentFormatsBuilder *new_type_gdkcontentformatsbuilder(type_mode mode)
{
  NspTypeGdkContentFormatsBuilder *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gdkcontentformatsbuilder != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gdkcontentformatsbuilder;
    }
  if (( type =  malloc(sizeof(NspTypeGBoxed))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gboxed(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gdkcontentformatsbuilder_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gdkcontentformatsbuilder_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gdkcontentformatsbuilder;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gdkcontentformatsbuilder */ 

  top->s_type =  (s_type_func *) nsp_gdkcontentformatsbuilder_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gdkcontentformatsbuilder_type_short_string;
  /* top->create = (create_func*) int_gdkcontentformatsbuilder_create;*/

  /* specific methods for gdkcontentformatsbuilder */

  type->init = (init_func *) init_gdkcontentformatsbuilder;

  /* 
   * NspGdkContentFormatsBuilder interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gdkcontentformatsbuilder_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGdkContentFormatsBuilder called nsp_type_gdkcontentformatsbuilder
       */
      type->id =  nsp_type_gdkcontentformatsbuilder_id = nsp_new_type_id();
      nsp_type_gdkcontentformatsbuilder = type;
      if ( nsp_register_type(nsp_type_gdkcontentformatsbuilder) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gdkcontentformatsbuilder, GDK_TYPE_CONTENT_FORMATS_BUILDER);
      return ( mode == T_BASE ) ? type : new_type_gdkcontentformatsbuilder(mode);
    }
  else 
    {
      type->id = nsp_type_gdkcontentformatsbuilder_id;
      return type;
    }
}

/*
 * initialize NspGdkContentFormatsBuilder instances 
 * locally and by calling initializer on parent class 
 */

static int init_gdkcontentformatsbuilder(NspGdkContentFormatsBuilder *Obj,NspTypeGdkContentFormatsBuilder *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGdkContentFormatsBuilder 
 */

NspGdkContentFormatsBuilder *new_gdkcontentformatsbuilder() 
{
  NspGdkContentFormatsBuilder *loc;
  /* type must exists */
  nsp_type_gdkcontentformatsbuilder = new_type_gdkcontentformatsbuilder(T_BASE);
  if ( (loc = malloc(sizeof(NspGdkContentFormatsBuilder)))== NULLGDKCONTENTFORMATSBUILDER) return loc;
  /* initialize object */
  if ( init_gdkcontentformatsbuilder(loc,nsp_type_gdkcontentformatsbuilder) == FAIL) return NULLGDKCONTENTFORMATSBUILDER;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGdkContentFormatsBuilder 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gdkcontentformatsbuilder_type_name[]="GdkContentFormatsBuilder";
static char gdkcontentformatsbuilder_short_type_name[]="GdkContentFormatsBuilder";

static char *nsp_gdkcontentformatsbuilder_type_as_string(void)
{
  return(gdkcontentformatsbuilder_type_name);
}

static char *nsp_gdkcontentformatsbuilder_type_short_string(NspObject *v)
{
  return(gdkcontentformatsbuilder_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGdkContentFormatsBuilder objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGdkContentFormatsBuilder   *nsp_gdkcontentformatsbuilder_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gdkcontentformatsbuilder_id)  == TRUE  ) return ((NspGdkContentFormatsBuilder *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gdkcontentformatsbuilder));
  return NULL;
}

int IsGdkContentFormatsBuilderObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gdkcontentformatsbuilder_id);
}

int IsGdkContentFormatsBuilder(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gdkcontentformatsbuilder_id);
}

NspGdkContentFormatsBuilder  *GetGdkContentFormatsBuilderCopy(Stack stack, int i)
{
  if (  GetGdkContentFormatsBuilder(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGdkContentFormatsBuilder  *GetGdkContentFormatsBuilder(Stack stack, int i)
{
  NspGdkContentFormatsBuilder *M;
  if (( M = nsp_gdkcontentformatsbuilder_object(NthObj(i))) == NULLGDKCONTENTFORMATSBUILDER)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for boxed 
 */

NspGdkContentFormatsBuilder *gdkcontentformatsbuilder_copy(NspGdkContentFormatsBuilder *self)
{
  return gboxed_create(NVOID,((NspGBoxed *) self)->gtype,((NspGBoxed *) self)->boxed, TRUE, TRUE,
                              (NspTypeBase *) nsp_type_gdkcontentformatsbuilder);
}

/*-------------------------------------------------------------------
 * wrappers for the GdkContentFormatsBuilder
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int
_wrap_gdk_content_formats_builder_new (Stack stack, int rhs, int opt, int lhs)
{
  GObject *ret; NspObject *nsp_ret;
  CheckRhs(0,0);
  if ((ret = (GObject *)gdk_content_formats_builder_new())== NULL) return RET_BUG;

  nsp_type_gdkcontentformatsbuilder = new_type_gdkcontentformatsbuilder(T_BASE);
  nsp_ret = (NspObject *) gboxed_create(NVOID,GDK_TYPE_CONTENT_FORMATS_BUILDER, ret,TRUE,TRUE,(NspTypeBase *) nsp_type_gdkcontentformatsbuilder);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_content_formats_builder_add_formats(NspGdkContentFormatsBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  GdkContentFormats *formats = NULL;
  NspObject *nsp_formats = NULL;
  if ( GetArgs(stack,rhs,opt,T,&nsp_formats) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_formats, GDK_TYPE_CONTENT_FORMATS))
      formats = nspg_boxed_get(nsp_formats, GdkContentFormats);
  else {
      Scierror( "Error: formats should be a GdkContentFormats\n");
      return RET_BUG;
  }
  gdk_content_formats_builder_add_formats(NSP_GBOXED_GET(self, GdkContentFormatsBuilder),formats);
  return 0;
}

static int _wrap_gdk_content_formats_builder_add_gtype(NspGdkContentFormatsBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  GType type;
  NspObject *nsp_type = NULL;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type) == FAIL) return RET_BUG;
  if ((type = nspg_type_from_object(nsp_type)) == FAIL)
      return RET_BUG;
  gdk_content_formats_builder_add_gtype(NSP_GBOXED_GET(self, GdkContentFormatsBuilder),type);
  return 0;
}

static int _wrap_gdk_content_formats_builder_add_mime_type(NspGdkContentFormatsBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {string, t_end};
  char *mime_type;
  if ( GetArgs(stack,rhs,opt,T,&mime_type) == FAIL) return RET_BUG;
  gdk_content_formats_builder_add_mime_type(NSP_GBOXED_GET(self, GdkContentFormatsBuilder),mime_type);
  return 0;
}

static int _wrap_gdk_content_formats_builder_free_to_formats(NspGdkContentFormatsBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  GdkContentFormats *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
  ret =gdk_content_formats_builder_free_to_formats(NSP_GBOXED_GET(self, GdkContentFormatsBuilder));
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GDK_TYPE_CONTENT_FORMATS, ret, FALSE, TRUE,
                                             (NspTypeBase *) nsp_type_gdkcontentformats))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_content_formats_builder_to_formats(NspGdkContentFormatsBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  GdkContentFormats *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
  ret =gdk_content_formats_builder_to_formats(NSP_GBOXED_GET(self, GdkContentFormatsBuilder));
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GDK_TYPE_CONTENT_FORMATS, ret, FALSE, TRUE,
                                             (NspTypeBase *) nsp_type_gdkcontentformats))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static NspMethods gdkcontentformatsbuilder_methods[] = {
  {"add_formats",(nsp_method *) _wrap_gdk_content_formats_builder_add_formats},
  {"add_gtype",(nsp_method *) _wrap_gdk_content_formats_builder_add_gtype},
  {"add_mime_type",(nsp_method *) _wrap_gdk_content_formats_builder_add_mime_type},
  {"free_to_formats",(nsp_method *) _wrap_gdk_content_formats_builder_free_to_formats},
  {"to_formats",(nsp_method *) _wrap_gdk_content_formats_builder_to_formats},
  { NULL, NULL}
};

static NspMethods *gdkcontentformatsbuilder_get_methods(void) { return gdkcontentformatsbuilder_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gdkcontentformatsbuilder_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGdkDmabufFormats ----------- */


#define  NspGdkDmabufFormats_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gdkdmabufformats.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGdkDmabufFormats inherits from GBoxed 
 */

int nsp_type_gdkdmabufformats_id=0;
NspTypeGdkDmabufFormats *nsp_type_gdkdmabufformats=NULL;

/*
 * Type object for NspGdkDmabufFormats 
 * all the instance of NspTypeGdkDmabufFormats share the same id. 
 * nsp_type_gdkdmabufformats: is an instance of NspTypeGdkDmabufFormats 
 *    used for objects of NspGdkDmabufFormats type (i.e built with new_gdkdmabufformats) 
 * other instances are used for derived classes 
 */
NspTypeGdkDmabufFormats *new_type_gdkdmabufformats(type_mode mode)
{
  NspTypeGdkDmabufFormats *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gdkdmabufformats != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gdkdmabufformats;
    }
  if (( type =  malloc(sizeof(NspTypeGBoxed))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gboxed(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gdkdmabufformats_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gdkdmabufformats_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gdkdmabufformats;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gdkdmabufformats */ 

  top->s_type =  (s_type_func *) nsp_gdkdmabufformats_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gdkdmabufformats_type_short_string;
  /* top->create = (create_func*) int_gdkdmabufformats_create;*/

  /* specific methods for gdkdmabufformats */

  type->init = (init_func *) init_gdkdmabufformats;

  /* 
   * NspGdkDmabufFormats interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gdkdmabufformats_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGdkDmabufFormats called nsp_type_gdkdmabufformats
       */
      type->id =  nsp_type_gdkdmabufformats_id = nsp_new_type_id();
      nsp_type_gdkdmabufformats = type;
      if ( nsp_register_type(nsp_type_gdkdmabufformats) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gdkdmabufformats, GDK_TYPE_DMABUF_FORMATS);
      return ( mode == T_BASE ) ? type : new_type_gdkdmabufformats(mode);
    }
  else 
    {
      type->id = nsp_type_gdkdmabufformats_id;
      return type;
    }
}

/*
 * initialize NspGdkDmabufFormats instances 
 * locally and by calling initializer on parent class 
 */

static int init_gdkdmabufformats(NspGdkDmabufFormats *Obj,NspTypeGdkDmabufFormats *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGdkDmabufFormats 
 */

NspGdkDmabufFormats *new_gdkdmabufformats() 
{
  NspGdkDmabufFormats *loc;
  /* type must exists */
  nsp_type_gdkdmabufformats = new_type_gdkdmabufformats(T_BASE);
  if ( (loc = malloc(sizeof(NspGdkDmabufFormats)))== NULLGDKDMABUFFORMATS) return loc;
  /* initialize object */
  if ( init_gdkdmabufformats(loc,nsp_type_gdkdmabufformats) == FAIL) return NULLGDKDMABUFFORMATS;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGdkDmabufFormats 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gdkdmabufformats_type_name[]="GdkDmabufFormats";
static char gdkdmabufformats_short_type_name[]="GdkDmabufFormats";

static char *nsp_gdkdmabufformats_type_as_string(void)
{
  return(gdkdmabufformats_type_name);
}

static char *nsp_gdkdmabufformats_type_short_string(NspObject *v)
{
  return(gdkdmabufformats_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGdkDmabufFormats objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGdkDmabufFormats   *nsp_gdkdmabufformats_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gdkdmabufformats_id)  == TRUE  ) return ((NspGdkDmabufFormats *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gdkdmabufformats));
  return NULL;
}

int IsGdkDmabufFormatsObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gdkdmabufformats_id);
}

int IsGdkDmabufFormats(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gdkdmabufformats_id);
}

NspGdkDmabufFormats  *GetGdkDmabufFormatsCopy(Stack stack, int i)
{
  if (  GetGdkDmabufFormats(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGdkDmabufFormats  *GetGdkDmabufFormats(Stack stack, int i)
{
  NspGdkDmabufFormats *M;
  if (( M = nsp_gdkdmabufformats_object(NthObj(i))) == NULLGDKDMABUFFORMATS)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for boxed 
 */

NspGdkDmabufFormats *gdkdmabufformats_copy(NspGdkDmabufFormats *self)
{
  return gboxed_create(NVOID,((NspGBoxed *) self)->gtype,((NspGBoxed *) self)->boxed, TRUE, TRUE,
                              (NspTypeBase *) nsp_type_gdkdmabufformats);
}

/*-------------------------------------------------------------------
 * wrappers for the GdkDmabufFormats
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int _wrap_gdk_dmabuf_formats_contains(NspGdkDmabufFormats *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_int,obj_check, t_end};
  gulong fourcc;
  guint64 modifier;
  NspObject *nsp_modifier = NULL;
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&fourcc, &nsp_type_imatrix, &nsp_modifier) == FAIL) return RET_BUG;
  modifier = nsp_int_to_uint64(nsp_modifier);
  ret =gdk_dmabuf_formats_contains(NSP_GBOXED_GET(self, GdkDmabufFormats),fourcc,modifier);
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_dmabuf_formats_equal(NspGdkDmabufFormats *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  GdkDmabufFormats *formats2 = NULL;
  NspObject *nsp_formats2 = NULL;
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_formats2) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_formats2, GDK_TYPE_DMABUF_FORMATS))
      formats2 = nspg_boxed_get(nsp_formats2, GdkDmabufFormats);
  else {
      Scierror( "Error: formats2 should be a GdkDmabufFormats\n");
      return RET_BUG;
  }
  ret =gdk_dmabuf_formats_equal(NSP_GBOXED_GET(self, GdkDmabufFormats),formats2);
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

#line 315 "codegen-4.0/gdk.override"
#line 316 "codegen-4.0/gdk-gen.override"
static int
_wrap_gdk_dmabuf_formats_get_format(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {s_int, t_end};
  int p_idx;
  guint32 p_fourcc = 0;
  guint64 p_modifier = 0;
  CheckLhs(0,2);
  if ( GetArgs(stack,rhs,opt,T,&p_idx) == FAIL) return RET_BUG;
  gdk_dmabuf_formats_get_format(NSP_GBOXED_GET(self, GdkDmabufFormats), p_idx, &p_fourcc, &p_modifier);
  if ( nsp_move_double(stack,1,(double) p_fourcc) == FAIL) return RET_BUG;
  if ( lhs >= 2 )
    {
    if ( nsp_move_double(stack,2,(double) p_modifier) == FAIL) return RET_BUG;
    }
  return Max(lhs,1);
}

#line 1328 "gdk.c"


static int _wrap_gdk_dmabuf_formats_get_n_formats(NspGdkDmabufFormats *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
  ret =gdk_dmabuf_formats_get_n_formats(NSP_GBOXED_GET(self, GdkDmabufFormats));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static NspMethods gdkdmabufformats_methods[] = {
  {"contains",(nsp_method *) _wrap_gdk_dmabuf_formats_contains},
  {"equal",(nsp_method *) _wrap_gdk_dmabuf_formats_equal},
  {"get_format",(nsp_method *) _wrap_gdk_dmabuf_formats_get_format},
  {"get_n_formats",(nsp_method *) _wrap_gdk_dmabuf_formats_get_n_formats},
  { NULL, NULL}
};

static NspMethods *gdkdmabufformats_get_methods(void) { return gdkdmabufformats_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gdkdmabufformats_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGdkDragSurfaceSize ----------- */


#define  NspGdkDragSurfaceSize_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gdkdragsurfacesize.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGdkDragSurfaceSize inherits from GBoxed 
 */

int nsp_type_gdkdragsurfacesize_id=0;
NspTypeGdkDragSurfaceSize *nsp_type_gdkdragsurfacesize=NULL;

/*
 * Type object for NspGdkDragSurfaceSize 
 * all the instance of NspTypeGdkDragSurfaceSize share the same id. 
 * nsp_type_gdkdragsurfacesize: is an instance of NspTypeGdkDragSurfaceSize 
 *    used for objects of NspGdkDragSurfaceSize type (i.e built with new_gdkdragsurfacesize) 
 * other instances are used for derived classes 
 */
NspTypeGdkDragSurfaceSize *new_type_gdkdragsurfacesize(type_mode mode)
{
  NspTypeGdkDragSurfaceSize *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gdkdragsurfacesize != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gdkdragsurfacesize;
    }
  if (( type =  malloc(sizeof(NspTypeGBoxed))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gboxed(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gdkdragsurfacesize_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gdkdragsurfacesize_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gdkdragsurfacesize;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gdkdragsurfacesize */ 

  top->s_type =  (s_type_func *) nsp_gdkdragsurfacesize_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gdkdragsurfacesize_type_short_string;
  /* top->create = (create_func*) int_gdkdragsurfacesize_create;*/

  /* specific methods for gdkdragsurfacesize */

  type->init = (init_func *) init_gdkdragsurfacesize;

  /* 
   * NspGdkDragSurfaceSize interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gdkdragsurfacesize_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGdkDragSurfaceSize called nsp_type_gdkdragsurfacesize
       */
      type->id =  nsp_type_gdkdragsurfacesize_id = nsp_new_type_id();
      nsp_type_gdkdragsurfacesize = type;
      if ( nsp_register_type(nsp_type_gdkdragsurfacesize) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gdkdragsurfacesize, GDK_TYPE_DRAG_SURFACE_SIZE);
      return ( mode == T_BASE ) ? type : new_type_gdkdragsurfacesize(mode);
    }
  else 
    {
      type->id = nsp_type_gdkdragsurfacesize_id;
      return type;
    }
}

/*
 * initialize NspGdkDragSurfaceSize instances 
 * locally and by calling initializer on parent class 
 */

static int init_gdkdragsurfacesize(NspGdkDragSurfaceSize *Obj,NspTypeGdkDragSurfaceSize *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGdkDragSurfaceSize 
 */

NspGdkDragSurfaceSize *new_gdkdragsurfacesize() 
{
  NspGdkDragSurfaceSize *loc;
  /* type must exists */
  nsp_type_gdkdragsurfacesize = new_type_gdkdragsurfacesize(T_BASE);
  if ( (loc = malloc(sizeof(NspGdkDragSurfaceSize)))== NULLGDKDRAGSURFACESIZE) return loc;
  /* initialize object */
  if ( init_gdkdragsurfacesize(loc,nsp_type_gdkdragsurfacesize) == FAIL) return NULLGDKDRAGSURFACESIZE;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGdkDragSurfaceSize 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gdkdragsurfacesize_type_name[]="GdkDragSurfaceSize";
static char gdkdragsurfacesize_short_type_name[]="GdkDragSurfaceSize";

static char *nsp_gdkdragsurfacesize_type_as_string(void)
{
  return(gdkdragsurfacesize_type_name);
}

static char *nsp_gdkdragsurfacesize_type_short_string(NspObject *v)
{
  return(gdkdragsurfacesize_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGdkDragSurfaceSize objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGdkDragSurfaceSize   *nsp_gdkdragsurfacesize_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gdkdragsurfacesize_id)  == TRUE  ) return ((NspGdkDragSurfaceSize *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gdkdragsurfacesize));
  return NULL;
}

int IsGdkDragSurfaceSizeObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gdkdragsurfacesize_id);
}

int IsGdkDragSurfaceSize(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gdkdragsurfacesize_id);
}

NspGdkDragSurfaceSize  *GetGdkDragSurfaceSizeCopy(Stack stack, int i)
{
  if (  GetGdkDragSurfaceSize(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGdkDragSurfaceSize  *GetGdkDragSurfaceSize(Stack stack, int i)
{
  NspGdkDragSurfaceSize *M;
  if (( M = nsp_gdkdragsurfacesize_object(NthObj(i))) == NULLGDKDRAGSURFACESIZE)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for boxed 
 */

NspGdkDragSurfaceSize *gdkdragsurfacesize_copy(NspGdkDragSurfaceSize *self)
{
  return gboxed_create(NVOID,((NspGBoxed *) self)->gtype,((NspGBoxed *) self)->boxed, TRUE, TRUE,
                              (NspTypeBase *) nsp_type_gdkdragsurfacesize);
}

/*-------------------------------------------------------------------
 * wrappers for the GdkDragSurfaceSize
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int _wrap_gdk_drag_surface_size_set_size(NspGdkDragSurfaceSize *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_int,s_int, t_end};
  int width, height;
  if ( GetArgs(stack,rhs,opt,T,&width, &height) == FAIL) return RET_BUG;
  gdk_drag_surface_size_set_size(NSP_GBOXED_GET(self, GdkDragSurfaceSize),width,height);
  return 0;
}

static NspMethods gdkdragsurfacesize_methods[] = {
  {"set_size",(nsp_method *) _wrap_gdk_drag_surface_size_set_size},
  { NULL, NULL}
};

static NspMethods *gdkdragsurfacesize_get_methods(void) { return gdkdragsurfacesize_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gdkdragsurfacesize_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGdkEventSequence ----------- */


#define  NspGdkEventSequence_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gdkeventsequence.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGdkEventSequence inherits from GBoxed 
 */

int nsp_type_gdkeventsequence_id=0;
NspTypeGdkEventSequence *nsp_type_gdkeventsequence=NULL;

/*
 * Type object for NspGdkEventSequence 
 * all the instance of NspTypeGdkEventSequence share the same id. 
 * nsp_type_gdkeventsequence: is an instance of NspTypeGdkEventSequence 
 *    used for objects of NspGdkEventSequence type (i.e built with new_gdkeventsequence) 
 * other instances are used for derived classes 
 */
NspTypeGdkEventSequence *new_type_gdkeventsequence(type_mode mode)
{
  NspTypeGdkEventSequence *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gdkeventsequence != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gdkeventsequence;
    }
  if (( type =  malloc(sizeof(NspTypeGBoxed))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gboxed(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gdkeventsequence_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gdkeventsequence_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gdkeventsequence;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gdkeventsequence */ 

  top->s_type =  (s_type_func *) nsp_gdkeventsequence_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gdkeventsequence_type_short_string;
  /* top->create = (create_func*) int_gdkeventsequence_create;*/

  /* specific methods for gdkeventsequence */

  type->init = (init_func *) init_gdkeventsequence;

  /* 
   * NspGdkEventSequence interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gdkeventsequence_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGdkEventSequence called nsp_type_gdkeventsequence
       */
      type->id =  nsp_type_gdkeventsequence_id = nsp_new_type_id();
      nsp_type_gdkeventsequence = type;
      if ( nsp_register_type(nsp_type_gdkeventsequence) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gdkeventsequence, GDK_TYPE_EVENT_SEQUENCE);
      return ( mode == T_BASE ) ? type : new_type_gdkeventsequence(mode);
    }
  else 
    {
      type->id = nsp_type_gdkeventsequence_id;
      return type;
    }
}

/*
 * initialize NspGdkEventSequence instances 
 * locally and by calling initializer on parent class 
 */

static int init_gdkeventsequence(NspGdkEventSequence *Obj,NspTypeGdkEventSequence *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGdkEventSequence 
 */

NspGdkEventSequence *new_gdkeventsequence() 
{
  NspGdkEventSequence *loc;
  /* type must exists */
  nsp_type_gdkeventsequence = new_type_gdkeventsequence(T_BASE);
  if ( (loc = malloc(sizeof(NspGdkEventSequence)))== NULLGDKEVENTSEQUENCE) return loc;
  /* initialize object */
  if ( init_gdkeventsequence(loc,nsp_type_gdkeventsequence) == FAIL) return NULLGDKEVENTSEQUENCE;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGdkEventSequence 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gdkeventsequence_type_name[]="GdkEventSequence";
static char gdkeventsequence_short_type_name[]="GdkEventSequence";

static char *nsp_gdkeventsequence_type_as_string(void)
{
  return(gdkeventsequence_type_name);
}

static char *nsp_gdkeventsequence_type_short_string(NspObject *v)
{
  return(gdkeventsequence_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGdkEventSequence objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGdkEventSequence   *nsp_gdkeventsequence_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gdkeventsequence_id)  == TRUE  ) return ((NspGdkEventSequence *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gdkeventsequence));
  return NULL;
}

int IsGdkEventSequenceObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gdkeventsequence_id);
}

int IsGdkEventSequence(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gdkeventsequence_id);
}

NspGdkEventSequence  *GetGdkEventSequenceCopy(Stack stack, int i)
{
  if (  GetGdkEventSequence(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGdkEventSequence  *GetGdkEventSequence(Stack stack, int i)
{
  NspGdkEventSequence *M;
  if (( M = nsp_gdkeventsequence_object(NthObj(i))) == NULLGDKEVENTSEQUENCE)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for boxed 
 */

NspGdkEventSequence *gdkeventsequence_copy(NspGdkEventSequence *self)
{
  return gboxed_create(NVOID,((NspGBoxed *) self)->gtype,((NspGBoxed *) self)->boxed, TRUE, TRUE,
                              (NspTypeBase *) nsp_type_gdkeventsequence);
}

/*-------------------------------------------------------------------
 * wrappers for the GdkEventSequence
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static NspMethods *gdkeventsequence_get_methods(void) { return NULL;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gdkeventsequence_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGdkFileList ----------- */


#define  NspGdkFileList_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gdkfilelist.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGdkFileList inherits from GBoxed 
 */

int nsp_type_gdkfilelist_id=0;
NspTypeGdkFileList *nsp_type_gdkfilelist=NULL;

/*
 * Type object for NspGdkFileList 
 * all the instance of NspTypeGdkFileList share the same id. 
 * nsp_type_gdkfilelist: is an instance of NspTypeGdkFileList 
 *    used for objects of NspGdkFileList type (i.e built with new_gdkfilelist) 
 * other instances are used for derived classes 
 */
NspTypeGdkFileList *new_type_gdkfilelist(type_mode mode)
{
  NspTypeGdkFileList *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gdkfilelist != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gdkfilelist;
    }
  if (( type =  malloc(sizeof(NspTypeGBoxed))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gboxed(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gdkfilelist_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gdkfilelist_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gdkfilelist;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gdkfilelist */ 

  top->s_type =  (s_type_func *) nsp_gdkfilelist_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gdkfilelist_type_short_string;
  /* top->create = (create_func*) int_gdkfilelist_create;*/

  /* specific methods for gdkfilelist */

  type->init = (init_func *) init_gdkfilelist;

  /* 
   * NspGdkFileList interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gdkfilelist_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGdkFileList called nsp_type_gdkfilelist
       */
      type->id =  nsp_type_gdkfilelist_id = nsp_new_type_id();
      nsp_type_gdkfilelist = type;
      if ( nsp_register_type(nsp_type_gdkfilelist) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gdkfilelist, GDK_TYPE_FILE_LIST);
      return ( mode == T_BASE ) ? type : new_type_gdkfilelist(mode);
    }
  else 
    {
      type->id = nsp_type_gdkfilelist_id;
      return type;
    }
}

/*
 * initialize NspGdkFileList instances 
 * locally and by calling initializer on parent class 
 */

static int init_gdkfilelist(NspGdkFileList *Obj,NspTypeGdkFileList *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGdkFileList 
 */

NspGdkFileList *new_gdkfilelist() 
{
  NspGdkFileList *loc;
  /* type must exists */
  nsp_type_gdkfilelist = new_type_gdkfilelist(T_BASE);
  if ( (loc = malloc(sizeof(NspGdkFileList)))== NULLGDKFILELIST) return loc;
  /* initialize object */
  if ( init_gdkfilelist(loc,nsp_type_gdkfilelist) == FAIL) return NULLGDKFILELIST;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGdkFileList 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gdkfilelist_type_name[]="GdkFileList";
static char gdkfilelist_short_type_name[]="GdkFileList";

static char *nsp_gdkfilelist_type_as_string(void)
{
  return(gdkfilelist_type_name);
}

static char *nsp_gdkfilelist_type_short_string(NspObject *v)
{
  return(gdkfilelist_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGdkFileList objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGdkFileList   *nsp_gdkfilelist_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gdkfilelist_id)  == TRUE  ) return ((NspGdkFileList *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gdkfilelist));
  return NULL;
}

int IsGdkFileListObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gdkfilelist_id);
}

int IsGdkFileList(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gdkfilelist_id);
}

NspGdkFileList  *GetGdkFileListCopy(Stack stack, int i)
{
  if (  GetGdkFileList(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGdkFileList  *GetGdkFileList(Stack stack, int i)
{
  NspGdkFileList *M;
  if (( M = nsp_gdkfilelist_object(NthObj(i))) == NULLGDKFILELIST)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for boxed 
 */

NspGdkFileList *gdkfilelist_copy(NspGdkFileList *self)
{
  return gboxed_create(NVOID,((NspGBoxed *) self)->gtype,((NspGBoxed *) self)->boxed, TRUE, TRUE,
                              (NspTypeBase *) nsp_type_gdkfilelist);
}

/*-------------------------------------------------------------------
 * wrappers for the GdkFileList
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int
_wrap_gdk_file_list_new_from_list (Stack stack, int rhs, int opt, int lhs)
{
  int_types T[] = {list, t_end};
  NspList *nsp_files;
  GSList *files;
  GObject *ret; NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_files) == FAIL) return RET_BUG;
  files=nsp_gslist_from_nsplist(stack,nsp_files);
  if (files== NULL) return RET_BUG;
  if ((ret = (GObject *)gdk_file_list_new_from_list(files))== NULL) return RET_BUG;

  nsp_type_gdkfilelist = new_type_gdkfilelist(T_BASE);
  nsp_ret = (NspObject *) gboxed_create(NVOID,GDK_TYPE_FILE_LIST, ret,TRUE,TRUE,(NspTypeBase *) nsp_type_gdkfilelist);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_file_list_get_files(NspGdkFileList *self,Stack stack,int rhs,int opt,int lhs)
{
  GSList *ret, *tmp;
  NspList *nsp_list;
  CheckRhs(0,0);
  ret =gdk_file_list_get_files(NSP_GBOXED_GET(self, GdkFileList));
  NSP_LIST_FROM_GLIST(ret,nspgobject_new("lel",(GObject *)tmp->data),g_slist_free);

}

static NspMethods gdkfilelist_methods[] = {
  {"get_files",(nsp_method *) _wrap_gdk_file_list_get_files},
  { NULL, NULL}
};

static NspMethods *gdkfilelist_get_methods(void) { return gdkfilelist_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gdkfilelist_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGdkFrameTimings ----------- */


#define  NspGdkFrameTimings_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gdkframetimings.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGdkFrameTimings inherits from GBoxed 
 */

int nsp_type_gdkframetimings_id=0;
NspTypeGdkFrameTimings *nsp_type_gdkframetimings=NULL;

/*
 * Type object for NspGdkFrameTimings 
 * all the instance of NspTypeGdkFrameTimings share the same id. 
 * nsp_type_gdkframetimings: is an instance of NspTypeGdkFrameTimings 
 *    used for objects of NspGdkFrameTimings type (i.e built with new_gdkframetimings) 
 * other instances are used for derived classes 
 */
NspTypeGdkFrameTimings *new_type_gdkframetimings(type_mode mode)
{
  NspTypeGdkFrameTimings *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gdkframetimings != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gdkframetimings;
    }
  if (( type =  malloc(sizeof(NspTypeGBoxed))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gboxed(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gdkframetimings_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gdkframetimings_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gdkframetimings;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gdkframetimings */ 

  top->s_type =  (s_type_func *) nsp_gdkframetimings_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gdkframetimings_type_short_string;
  /* top->create = (create_func*) int_gdkframetimings_create;*/

  /* specific methods for gdkframetimings */

  type->init = (init_func *) init_gdkframetimings;

  /* 
   * NspGdkFrameTimings interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gdkframetimings_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGdkFrameTimings called nsp_type_gdkframetimings
       */
      type->id =  nsp_type_gdkframetimings_id = nsp_new_type_id();
      nsp_type_gdkframetimings = type;
      if ( nsp_register_type(nsp_type_gdkframetimings) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gdkframetimings, gdk_frame_timings_get_type ());
      return ( mode == T_BASE ) ? type : new_type_gdkframetimings(mode);
    }
  else 
    {
      type->id = nsp_type_gdkframetimings_id;
      return type;
    }
}

/*
 * initialize NspGdkFrameTimings instances 
 * locally and by calling initializer on parent class 
 */

static int init_gdkframetimings(NspGdkFrameTimings *Obj,NspTypeGdkFrameTimings *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGdkFrameTimings 
 */

NspGdkFrameTimings *new_gdkframetimings() 
{
  NspGdkFrameTimings *loc;
  /* type must exists */
  nsp_type_gdkframetimings = new_type_gdkframetimings(T_BASE);
  if ( (loc = malloc(sizeof(NspGdkFrameTimings)))== NULLGDKFRAMETIMINGS) return loc;
  /* initialize object */
  if ( init_gdkframetimings(loc,nsp_type_gdkframetimings) == FAIL) return NULLGDKFRAMETIMINGS;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGdkFrameTimings 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gdkframetimings_type_name[]="GdkFrameTimings";
static char gdkframetimings_short_type_name[]="GdkFrameTimings";

static char *nsp_gdkframetimings_type_as_string(void)
{
  return(gdkframetimings_type_name);
}

static char *nsp_gdkframetimings_type_short_string(NspObject *v)
{
  return(gdkframetimings_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGdkFrameTimings objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGdkFrameTimings   *nsp_gdkframetimings_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gdkframetimings_id)  == TRUE  ) return ((NspGdkFrameTimings *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gdkframetimings));
  return NULL;
}

int IsGdkFrameTimingsObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gdkframetimings_id);
}

int IsGdkFrameTimings(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gdkframetimings_id);
}

NspGdkFrameTimings  *GetGdkFrameTimingsCopy(Stack stack, int i)
{
  if (  GetGdkFrameTimings(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGdkFrameTimings  *GetGdkFrameTimings(Stack stack, int i)
{
  NspGdkFrameTimings *M;
  if (( M = nsp_gdkframetimings_object(NthObj(i))) == NULLGDKFRAMETIMINGS)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for boxed 
 */

NspGdkFrameTimings *gdkframetimings_copy(NspGdkFrameTimings *self)
{
  return gboxed_create(NVOID,((NspGBoxed *) self)->gtype,((NspGBoxed *) self)->boxed, TRUE, TRUE,
                              (NspTypeBase *) nsp_type_gdkframetimings);
}

/*-------------------------------------------------------------------
 * wrappers for the GdkFrameTimings
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int _wrap_gdk_frame_timings_get_complete(NspGdkFrameTimings *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
  ret =gdk_frame_timings_get_complete(NSP_GBOXED_GET(self, GdkFrameTimings));
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_frame_timings_get_frame_counter(NspGdkFrameTimings *self,Stack stack,int rhs,int opt,int lhs)
{
  gint64 ret;
  CheckRhs(0,0);
  ret =gdk_frame_timings_get_frame_counter(NSP_GBOXED_GET(self, GdkFrameTimings));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_frame_timings_get_frame_time(NspGdkFrameTimings *self,Stack stack,int rhs,int opt,int lhs)
{
  gint64 ret;
  CheckRhs(0,0);
  ret =gdk_frame_timings_get_frame_time(NSP_GBOXED_GET(self, GdkFrameTimings));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_frame_timings_get_predicted_presentation_time(NspGdkFrameTimings *self,Stack stack,int rhs,int opt,int lhs)
{
  gint64 ret;
  CheckRhs(0,0);
  ret =gdk_frame_timings_get_predicted_presentation_time(NSP_GBOXED_GET(self, GdkFrameTimings));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_frame_timings_get_presentation_time(NspGdkFrameTimings *self,Stack stack,int rhs,int opt,int lhs)
{
  gint64 ret;
  CheckRhs(0,0);
  ret =gdk_frame_timings_get_presentation_time(NSP_GBOXED_GET(self, GdkFrameTimings));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_frame_timings_get_refresh_interval(NspGdkFrameTimings *self,Stack stack,int rhs,int opt,int lhs)
{
  gint64 ret;
  CheckRhs(0,0);
  ret =gdk_frame_timings_get_refresh_interval(NSP_GBOXED_GET(self, GdkFrameTimings));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static NspMethods gdkframetimings_methods[] = {
  {"get_complete",(nsp_method *) _wrap_gdk_frame_timings_get_complete},
  {"get_frame_counter",(nsp_method *) _wrap_gdk_frame_timings_get_frame_counter},
  {"get_frame_time",(nsp_method *) _wrap_gdk_frame_timings_get_frame_time},
  {"get_predicted_presentation_time",(nsp_method *) _wrap_gdk_frame_timings_get_predicted_presentation_time},
  {"get_presentation_time",(nsp_method *) _wrap_gdk_frame_timings_get_presentation_time},
  {"get_refresh_interval",(nsp_method *) _wrap_gdk_frame_timings_get_refresh_interval},
  { NULL, NULL}
};

static NspMethods *gdkframetimings_get_methods(void) { return gdkframetimings_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gdkframetimings_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGdkPopupLayout ----------- */


#define  NspGdkPopupLayout_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gdkpopuplayout.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGdkPopupLayout inherits from GBoxed 
 */

int nsp_type_gdkpopuplayout_id=0;
NspTypeGdkPopupLayout *nsp_type_gdkpopuplayout=NULL;

/*
 * Type object for NspGdkPopupLayout 
 * all the instance of NspTypeGdkPopupLayout share the same id. 
 * nsp_type_gdkpopuplayout: is an instance of NspTypeGdkPopupLayout 
 *    used for objects of NspGdkPopupLayout type (i.e built with new_gdkpopuplayout) 
 * other instances are used for derived classes 
 */
NspTypeGdkPopupLayout *new_type_gdkpopuplayout(type_mode mode)
{
  NspTypeGdkPopupLayout *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gdkpopuplayout != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gdkpopuplayout;
    }
  if (( type =  malloc(sizeof(NspTypeGBoxed))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gboxed(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gdkpopuplayout_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gdkpopuplayout_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gdkpopuplayout;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gdkpopuplayout */ 

  top->s_type =  (s_type_func *) nsp_gdkpopuplayout_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gdkpopuplayout_type_short_string;
  /* top->create = (create_func*) int_gdkpopuplayout_create;*/

  /* specific methods for gdkpopuplayout */

  type->init = (init_func *) init_gdkpopuplayout;

  /* 
   * NspGdkPopupLayout interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gdkpopuplayout_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGdkPopupLayout called nsp_type_gdkpopuplayout
       */
      type->id =  nsp_type_gdkpopuplayout_id = nsp_new_type_id();
      nsp_type_gdkpopuplayout = type;
      if ( nsp_register_type(nsp_type_gdkpopuplayout) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gdkpopuplayout, GDK_TYPE_POPUP_LAYOUT);
      return ( mode == T_BASE ) ? type : new_type_gdkpopuplayout(mode);
    }
  else 
    {
      type->id = nsp_type_gdkpopuplayout_id;
      return type;
    }
}

/*
 * initialize NspGdkPopupLayout instances 
 * locally and by calling initializer on parent class 
 */

static int init_gdkpopuplayout(NspGdkPopupLayout *Obj,NspTypeGdkPopupLayout *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGdkPopupLayout 
 */

NspGdkPopupLayout *new_gdkpopuplayout() 
{
  NspGdkPopupLayout *loc;
  /* type must exists */
  nsp_type_gdkpopuplayout = new_type_gdkpopuplayout(T_BASE);
  if ( (loc = malloc(sizeof(NspGdkPopupLayout)))== NULLGDKPOPUPLAYOUT) return loc;
  /* initialize object */
  if ( init_gdkpopuplayout(loc,nsp_type_gdkpopuplayout) == FAIL) return NULLGDKPOPUPLAYOUT;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGdkPopupLayout 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gdkpopuplayout_type_name[]="GdkPopupLayout";
static char gdkpopuplayout_short_type_name[]="GdkPopupLayout";

static char *nsp_gdkpopuplayout_type_as_string(void)
{
  return(gdkpopuplayout_type_name);
}

static char *nsp_gdkpopuplayout_type_short_string(NspObject *v)
{
  return(gdkpopuplayout_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGdkPopupLayout objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGdkPopupLayout   *nsp_gdkpopuplayout_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gdkpopuplayout_id)  == TRUE  ) return ((NspGdkPopupLayout *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gdkpopuplayout));
  return NULL;
}

int IsGdkPopupLayoutObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gdkpopuplayout_id);
}

int IsGdkPopupLayout(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gdkpopuplayout_id);
}

NspGdkPopupLayout  *GetGdkPopupLayoutCopy(Stack stack, int i)
{
  if (  GetGdkPopupLayout(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGdkPopupLayout  *GetGdkPopupLayout(Stack stack, int i)
{
  NspGdkPopupLayout *M;
  if (( M = nsp_gdkpopuplayout_object(NthObj(i))) == NULLGDKPOPUPLAYOUT)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for boxed 
 */

NspGdkPopupLayout *gdkpopuplayout_copy(NspGdkPopupLayout *self)
{
  return gboxed_create(NVOID,((NspGBoxed *) self)->gtype,((NspGBoxed *) self)->boxed, TRUE, TRUE,
                              (NspTypeBase *) nsp_type_gdkpopuplayout);
}

/*-------------------------------------------------------------------
 * wrappers for the GdkPopupLayout
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int
_wrap_gdk_popup_layout_new (Stack stack, int rhs, int opt, int lhs)
{
  int_types T[] = {obj,obj,obj, t_end};
  GdkRectangle anchor_rect = { 0, 0, 0, 0 };
  NspObject *nsp_anchor_rect, *nsp_rect_anchor = NULL, *nsp_surface_anchor = NULL;
  GdkGravity rect_anchor, surface_anchor;
  GObject *ret; NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_anchor_rect, &nsp_rect_anchor, &nsp_surface_anchor) == FAIL) return RET_BUG;
  if (!nsp_gdk_rectangle_from_object(nsp_anchor_rect, &anchor_rect))
      return RET_BUG;
  if (nspg_enum_get_value(GDK_TYPE_GRAVITY, nsp_rect_anchor, &rect_anchor)== FAIL)
      return RET_BUG;
  if (nspg_enum_get_value(GDK_TYPE_GRAVITY, nsp_surface_anchor, &surface_anchor)== FAIL)
      return RET_BUG;
  if ((ret = (GObject *)gdk_popup_layout_new(&anchor_rect,rect_anchor,surface_anchor))== NULL) return RET_BUG;

  nsp_type_gdkpopuplayout = new_type_gdkpopuplayout(T_BASE);
  nsp_ret = (NspObject *) gboxed_create(NVOID,GDK_TYPE_POPUP_LAYOUT, ret,TRUE,TRUE,(NspTypeBase *) nsp_type_gdkpopuplayout);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_popup_layout_copy(NspGdkPopupLayout *self,Stack stack,int rhs,int opt,int lhs)
{
  GdkPopupLayout *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
  ret =gdk_popup_layout_copy(NSP_GBOXED_GET(self, GdkPopupLayout));
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GDK_TYPE_POPUP_LAYOUT, ret, FALSE, TRUE,
                                             (NspTypeBase *) nsp_type_gdkpopuplayout))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_popup_layout_equal(NspGdkPopupLayout *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  GdkPopupLayout *other = NULL;
  NspObject *nsp_other = NULL;
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_other) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_other, GDK_TYPE_POPUP_LAYOUT))
      other = nspg_boxed_get(nsp_other, GdkPopupLayout);
  else {
      Scierror( "Error: other should be a GdkPopupLayout\n");
      return RET_BUG;
  }
  ret =gdk_popup_layout_equal(NSP_GBOXED_GET(self, GdkPopupLayout),other);
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_popup_layout_get_anchor_hints(NspGdkPopupLayout *self,Stack stack,int rhs,int opt,int lhs)
{
  guint ret;
  CheckRhs(0,0);
  ret =gdk_popup_layout_get_anchor_hints(NSP_GBOXED_GET(self, GdkPopupLayout));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_popup_layout_get_anchor_rect(NspGdkPopupLayout *self,Stack stack,int rhs,int opt,int lhs)
{
  const GdkRectangle *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
  ret =gdk_popup_layout_get_anchor_rect(NSP_GBOXED_GET(self, GdkPopupLayout));
  if (ret == NULL) { nsp_move_boolean(stack,1,FALSE); return 1;}
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GDK_TYPE_RECTANGLE,(gpointer) ret, TRUE, TRUE,NULL))==NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

#line 337 "codegen-4.0/gdk.override"
#line 338 "codegen-4.0/gdk-gen.override"
static int
_wrap_gdk_popup_layout_get_offset(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int p_dx = 0;
  int p_dy = 0;
  CheckLhs(0,2);
  CheckRhs(0,0);
  gdk_popup_layout_get_offset(NSP_GBOXED_GET(self, GdkPopupLayout), &p_dx, &p_dy);
  if ( nsp_move_double(stack,1,(double) p_dx) == FAIL) return RET_BUG;
  if ( lhs >= 2 )
    {
    if ( nsp_move_double(stack,2,(double) p_dy) == FAIL) return RET_BUG;
    }
  return Max(lhs,1);
}

#line 2551 "gdk.c"


static int _wrap_gdk_popup_layout_get_rect_anchor(NspGdkPopupLayout *self,Stack stack,int rhs,int opt,int lhs)
{
  gint ret;
  CheckRhs(0,0);
  ret =gdk_popup_layout_get_rect_anchor(NSP_GBOXED_GET(self, GdkPopupLayout));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

#line 357 "codegen-4.0/gdk.override"
#line 358 "codegen-4.0/gdk-gen.override"
static int
_wrap_gdk_popup_layout_get_shadow_width(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int p_left = 0;
  int p_right = 0;
  int p_top = 0;
  int p_bottom = 0;
  CheckLhs(0,4);
  CheckRhs(0,0);
  gdk_popup_layout_get_shadow_width(NSP_GBOXED_GET(self, GdkPopupLayout), &p_left, &p_right, &p_top, &p_bottom);
  if ( nsp_move_double(stack,1,(double) p_left) == FAIL) return RET_BUG;
  if ( lhs >= 2 )
    {
    if ( nsp_move_double(stack,2,(double) p_right) == FAIL) return RET_BUG;
    }
  if ( lhs >= 3 )
    {
    if ( nsp_move_double(stack,3,(double) p_top) == FAIL) return RET_BUG;
    }
  if ( lhs >= 4 )
    {
    if ( nsp_move_double(stack,4,(double) p_bottom) == FAIL) return RET_BUG;
    }
  return Max(lhs,1);
}

#line 2592 "gdk.c"


static int _wrap_gdk_popup_layout_get_surface_anchor(NspGdkPopupLayout *self,Stack stack,int rhs,int opt,int lhs)
{
  gint ret;
  CheckRhs(0,0);
  ret =gdk_popup_layout_get_surface_anchor(NSP_GBOXED_GET(self, GdkPopupLayout));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_popup_layout_set_anchor_hints(NspGdkPopupLayout *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  GdkAnchorHints anchor_hints;
  NspObject *nsp_anchor_hints = NULL;
  if ( GetArgs(stack,rhs,opt,T,&nsp_anchor_hints) == FAIL) return RET_BUG;
  if (nspg_flags_get_value(GDK_TYPE_ANCHOR_HINTS, nsp_anchor_hints, &anchor_hints)==FAIL)
      return RET_BUG;
  gdk_popup_layout_set_anchor_hints(NSP_GBOXED_GET(self, GdkPopupLayout),anchor_hints);
  return 0;
}

static int _wrap_gdk_popup_layout_set_anchor_rect(NspGdkPopupLayout *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  GdkRectangle anchor_rect = { 0, 0, 0, 0 };
  NspObject *nsp_anchor_rect;
  if ( GetArgs(stack,rhs,opt,T,&nsp_anchor_rect) == FAIL) return RET_BUG;
  if (!nsp_gdk_rectangle_from_object(nsp_anchor_rect, &anchor_rect))
      return RET_BUG;
  gdk_popup_layout_set_anchor_rect(NSP_GBOXED_GET(self, GdkPopupLayout),&anchor_rect);
  return 0;
}

static int _wrap_gdk_popup_layout_set_offset(NspGdkPopupLayout *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_int,s_int, t_end};
  int dx, dy;
  if ( GetArgs(stack,rhs,opt,T,&dx, &dy) == FAIL) return RET_BUG;
  gdk_popup_layout_set_offset(NSP_GBOXED_GET(self, GdkPopupLayout),dx,dy);
  return 0;
}

static int _wrap_gdk_popup_layout_set_rect_anchor(NspGdkPopupLayout *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  GdkGravity anchor;
  NspObject *nsp_anchor = NULL;
  if ( GetArgs(stack,rhs,opt,T,&nsp_anchor) == FAIL) return RET_BUG;
  if (nspg_enum_get_value(GDK_TYPE_GRAVITY, nsp_anchor, &anchor)== FAIL)
      return RET_BUG;
  gdk_popup_layout_set_rect_anchor(NSP_GBOXED_GET(self, GdkPopupLayout),anchor);
  return 0;
}

static int _wrap_gdk_popup_layout_set_shadow_width(NspGdkPopupLayout *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_int,s_int,s_int,s_int, t_end};
  int left, right, top, bottom;
  if ( GetArgs(stack,rhs,opt,T,&left, &right, &top, &bottom) == FAIL) return RET_BUG;
  gdk_popup_layout_set_shadow_width(NSP_GBOXED_GET(self, GdkPopupLayout),left,right,top,bottom);
  return 0;
}

static int _wrap_gdk_popup_layout_set_surface_anchor(NspGdkPopupLayout *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  GdkGravity anchor;
  NspObject *nsp_anchor = NULL;
  if ( GetArgs(stack,rhs,opt,T,&nsp_anchor) == FAIL) return RET_BUG;
  if (nspg_enum_get_value(GDK_TYPE_GRAVITY, nsp_anchor, &anchor)== FAIL)
      return RET_BUG;
  gdk_popup_layout_set_surface_anchor(NSP_GBOXED_GET(self, GdkPopupLayout),anchor);
  return 0;
}

static NspMethods gdkpopuplayout_methods[] = {
  {"copy",(nsp_method *) _wrap_gdk_popup_layout_copy},
  {"equal",(nsp_method *) _wrap_gdk_popup_layout_equal},
  {"get_anchor_hints",(nsp_method *) _wrap_gdk_popup_layout_get_anchor_hints},
  {"get_anchor_rect",(nsp_method *) _wrap_gdk_popup_layout_get_anchor_rect},
  {"get_offset",(nsp_method *) _wrap_gdk_popup_layout_get_offset},
  {"get_rect_anchor",(nsp_method *) _wrap_gdk_popup_layout_get_rect_anchor},
  {"get_shadow_width",(nsp_method *) _wrap_gdk_popup_layout_get_shadow_width},
  {"get_surface_anchor",(nsp_method *) _wrap_gdk_popup_layout_get_surface_anchor},
  {"set_anchor_hints",(nsp_method *) _wrap_gdk_popup_layout_set_anchor_hints},
  {"set_anchor_rect",(nsp_method *) _wrap_gdk_popup_layout_set_anchor_rect},
  {"set_offset",(nsp_method *) _wrap_gdk_popup_layout_set_offset},
  {"set_rect_anchor",(nsp_method *) _wrap_gdk_popup_layout_set_rect_anchor},
  {"set_shadow_width",(nsp_method *) _wrap_gdk_popup_layout_set_shadow_width},
  {"set_surface_anchor",(nsp_method *) _wrap_gdk_popup_layout_set_surface_anchor},
  { NULL, NULL}
};

static NspMethods *gdkpopuplayout_get_methods(void) { return gdkpopuplayout_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gdkpopuplayout_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGdkRGBA ----------- */


#define  NspGdkRGBA_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gdkrgba.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGdkRGBA inherits from GBoxed 
 */

int nsp_type_gdkrgba_id=0;
NspTypeGdkRGBA *nsp_type_gdkrgba=NULL;

/*
 * Type object for NspGdkRGBA 
 * all the instance of NspTypeGdkRGBA share the same id. 
 * nsp_type_gdkrgba: is an instance of NspTypeGdkRGBA 
 *    used for objects of NspGdkRGBA type (i.e built with new_gdkrgba) 
 * other instances are used for derived classes 
 */
NspTypeGdkRGBA *new_type_gdkrgba(type_mode mode)
{
  NspTypeGdkRGBA *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gdkrgba != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gdkrgba;
    }
  if (( type =  malloc(sizeof(NspTypeGBoxed))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gboxed(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gdkrgba_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gdkrgba_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gdkrgba;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gdkrgba */ 

  top->s_type =  (s_type_func *) nsp_gdkrgba_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gdkrgba_type_short_string;
  /* top->create = (create_func*) int_gdkrgba_create;*/

  /* specific methods for gdkrgba */

  type->init = (init_func *) init_gdkrgba;

  /* 
   * NspGdkRGBA interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gdkrgba_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGdkRGBA called nsp_type_gdkrgba
       */
      type->id =  nsp_type_gdkrgba_id = nsp_new_type_id();
      nsp_type_gdkrgba = type;
      if ( nsp_register_type(nsp_type_gdkrgba) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gdkrgba, GDK_TYPE_RGBA);
      return ( mode == T_BASE ) ? type : new_type_gdkrgba(mode);
    }
  else 
    {
      type->id = nsp_type_gdkrgba_id;
      return type;
    }
}

/*
 * initialize NspGdkRGBA instances 
 * locally and by calling initializer on parent class 
 */

static int init_gdkrgba(NspGdkRGBA *Obj,NspTypeGdkRGBA *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGdkRGBA 
 */

NspGdkRGBA *new_gdkrgba() 
{
  NspGdkRGBA *loc;
  /* type must exists */
  nsp_type_gdkrgba = new_type_gdkrgba(T_BASE);
  if ( (loc = malloc(sizeof(NspGdkRGBA)))== NULLGDKRGBA) return loc;
  /* initialize object */
  if ( init_gdkrgba(loc,nsp_type_gdkrgba) == FAIL) return NULLGDKRGBA;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGdkRGBA 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gdkrgba_type_name[]="GdkRGBA";
static char gdkrgba_short_type_name[]="GdkRGBA";

static char *nsp_gdkrgba_type_as_string(void)
{
  return(gdkrgba_type_name);
}

static char *nsp_gdkrgba_type_short_string(NspObject *v)
{
  return(gdkrgba_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGdkRGBA objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGdkRGBA   *nsp_gdkrgba_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gdkrgba_id)  == TRUE  ) return ((NspGdkRGBA *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gdkrgba));
  return NULL;
}

int IsGdkRGBAObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gdkrgba_id);
}

int IsGdkRGBA(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gdkrgba_id);
}

NspGdkRGBA  *GetGdkRGBACopy(Stack stack, int i)
{
  if (  GetGdkRGBA(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGdkRGBA  *GetGdkRGBA(Stack stack, int i)
{
  NspGdkRGBA *M;
  if (( M = nsp_gdkrgba_object(NthObj(i))) == NULLGDKRGBA)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for boxed 
 */

NspGdkRGBA *gdkrgba_copy(NspGdkRGBA *self)
{
  return gboxed_create(NVOID,((NspGBoxed *) self)->gtype,((NspGBoxed *) self)->boxed, TRUE, TRUE,
                              (NspTypeBase *) nsp_type_gdkrgba);
}

/*-------------------------------------------------------------------
 * wrappers for the GdkRGBA
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
#line 292 "codegen-4.0/gdk.override"

int _wrap_gdk_rgba_new(Stack stack, int rhs, int opt, int lhs) /* gdk_rgba_new */
{
  GdkRGBA ret={0,0,0,0};
  int_types T[] = {string, t_end};
  char *spec;
  NspObject *nsp_ret;
  CheckLhs(0,1);
  if ( rhs != 0)
    {
      if ( GetArgs(stack,rhs,opt,T,&spec) == FAIL) return RET_BUG;
      if ( gdk_rgba_parse (&ret,spec) == FALSE) return RET_BUG;
    }
  /* create a boxed with a copy of ret */
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GDK_TYPE_RGBA, &ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_gdkrgba))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

#line 2909 "gdk.c"


static int _wrap_gdk_rgba_copy(NspGdkRGBA *self,Stack stack,int rhs,int opt,int lhs)
{
  GdkRGBA *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
  ret =gdk_rgba_copy(NSP_GBOXED_GET(self, GdkRGBA));
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GDK_TYPE_RGBA, ret, FALSE, TRUE,
                                             (NspTypeBase *) nsp_type_gdkrgba))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_rgba_free(NspGdkRGBA *self,Stack stack,int rhs,int opt,int lhs)
{
  CheckRhs(0,0);
  gdk_rgba_free(NSP_GBOXED_GET(self, GdkRGBA));
  return 0;
}

static int _wrap_gdk_rgba_hash(NspGdkRGBA *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
  ret =gdk_rgba_hash(NSP_GBOXED_GET(self, GdkRGBA));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_rgba_is_clear(NspGdkRGBA *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
  ret =gdk_rgba_is_clear(NSP_GBOXED_GET(self, GdkRGBA));
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_rgba_is_opaque(NspGdkRGBA *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
  ret =gdk_rgba_is_opaque(NSP_GBOXED_GET(self, GdkRGBA));
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_rgba_parse(NspGdkRGBA *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {string, t_end};
  char *spec;
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&spec) == FAIL) return RET_BUG;
  ret =gdk_rgba_parse(NSP_GBOXED_GET(self, GdkRGBA),spec);
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_rgba_to_string(NspGdkRGBA *self,Stack stack,int rhs,int opt,int lhs)
{
  gchar *ret;
  CheckRhs(0,0);
  ret =gdk_rgba_to_string(NSP_GBOXED_GET(self, GdkRGBA));
  if ( nsp_move_string(stack,1,(ret) ? ret: "",-1)== FAIL) return RET_BUG;
  g_free(ret);
  return 1;
}

static NspMethods gdkrgba_methods[] = {
  {"copy",(nsp_method *) _wrap_gdk_rgba_copy},
  {"free",(nsp_method *) _wrap_gdk_rgba_free},
  {"hash",(nsp_method *) _wrap_gdk_rgba_hash},
  {"is_clear",(nsp_method *) _wrap_gdk_rgba_is_clear},
  {"is_opaque",(nsp_method *) _wrap_gdk_rgba_is_opaque},
  {"parse",(nsp_method *) _wrap_gdk_rgba_parse},
  {"to_string",(nsp_method *) _wrap_gdk_rgba_to_string},
  { NULL, NULL}
};

static NspMethods *gdkrgba_get_methods(void) { return gdkrgba_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static NspObject *_wrap_gdk_rgba__get_red(NspObject *self,char *attr)
{
  double ret;
  NspObject *nsp_ret;
  ret = NSP_GBOXED_GET(self, GdkRGBA)->red;
  nsp_ret=nsp_create_object_from_double(NVOID,(double) ret);
  return nsp_ret;
}

static NspObject *_wrap_gdk_rgba__get_green(NspObject *self,char *attr)
{
  double ret;
  NspObject *nsp_ret;
  ret = NSP_GBOXED_GET(self, GdkRGBA)->green;
  nsp_ret=nsp_create_object_from_double(NVOID,(double) ret);
  return nsp_ret;
}

static NspObject *_wrap_gdk_rgba__get_blue(NspObject *self,char *attr)
{
  double ret;
  NspObject *nsp_ret;
  ret = NSP_GBOXED_GET(self, GdkRGBA)->blue;
  nsp_ret=nsp_create_object_from_double(NVOID,(double) ret);
  return nsp_ret;
}

static NspObject *_wrap_gdk_rgba__get_alpha(NspObject *self,char *attr)
{
  double ret;
  NspObject *nsp_ret;
  ret = NSP_GBOXED_GET(self, GdkRGBA)->alpha;
  nsp_ret=nsp_create_object_from_double(NVOID,(double) ret);
  return nsp_ret;
}

static AttrTab gdkrgba_attrs[] = {
  { "red", (attr_get_function * )_wrap_gdk_rgba__get_red, (attr_set_function * )int_set_failed, (attr_get_object_function * )int_get_object_failed, NULL },
  { "green", (attr_get_function * )_wrap_gdk_rgba__get_green, (attr_set_function * )int_set_failed, (attr_get_object_function * )int_get_object_failed, NULL },
  { "blue", (attr_get_function * )_wrap_gdk_rgba__get_blue, (attr_set_function * )int_set_failed, (attr_get_object_function * )int_get_object_failed, NULL },
  { "alpha", (attr_get_function * )_wrap_gdk_rgba__get_alpha, (attr_set_function * )int_set_failed, (attr_get_object_function * )int_get_object_failed, NULL },
  { NULL,NULL,NULL,NULL,NULL },
};



/* -----------NspGdkRectangle ----------- */


#define  NspGdkRectangle_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gdkrectangle.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGdkRectangle inherits from GBoxed 
 */

int nsp_type_gdkrectangle_id=0;
NspTypeGdkRectangle *nsp_type_gdkrectangle=NULL;

/*
 * Type object for NspGdkRectangle 
 * all the instance of NspTypeGdkRectangle share the same id. 
 * nsp_type_gdkrectangle: is an instance of NspTypeGdkRectangle 
 *    used for objects of NspGdkRectangle type (i.e built with new_gdkrectangle) 
 * other instances are used for derived classes 
 */
NspTypeGdkRectangle *new_type_gdkrectangle(type_mode mode)
{
  NspTypeGdkRectangle *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gdkrectangle != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gdkrectangle;
    }
  if (( type =  malloc(sizeof(NspTypeGBoxed))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gboxed(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gdkrectangle_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gdkrectangle_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gdkrectangle;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gdkrectangle */ 

  top->s_type =  (s_type_func *) nsp_gdkrectangle_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gdkrectangle_type_short_string;
  /* top->create = (create_func*) int_gdkrectangle_create;*/

  /* specific methods for gdkrectangle */

  type->init = (init_func *) init_gdkrectangle;

  /* 
   * NspGdkRectangle interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gdkrectangle_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGdkRectangle called nsp_type_gdkrectangle
       */
      type->id =  nsp_type_gdkrectangle_id = nsp_new_type_id();
      nsp_type_gdkrectangle = type;
      if ( nsp_register_type(nsp_type_gdkrectangle) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gdkrectangle, GDK_TYPE_RECTANGLE);
      return ( mode == T_BASE ) ? type : new_type_gdkrectangle(mode);
    }
  else 
    {
      type->id = nsp_type_gdkrectangle_id;
      return type;
    }
}

/*
 * initialize NspGdkRectangle instances 
 * locally and by calling initializer on parent class 
 */

static int init_gdkrectangle(NspGdkRectangle *Obj,NspTypeGdkRectangle *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGdkRectangle 
 */

NspGdkRectangle *new_gdkrectangle() 
{
  NspGdkRectangle *loc;
  /* type must exists */
  nsp_type_gdkrectangle = new_type_gdkrectangle(T_BASE);
  if ( (loc = malloc(sizeof(NspGdkRectangle)))== NULLGDKRECTANGLE) return loc;
  /* initialize object */
  if ( init_gdkrectangle(loc,nsp_type_gdkrectangle) == FAIL) return NULLGDKRECTANGLE;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGdkRectangle 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gdkrectangle_type_name[]="GdkRectangle";
static char gdkrectangle_short_type_name[]="GdkRectangle";

static char *nsp_gdkrectangle_type_as_string(void)
{
  return(gdkrectangle_type_name);
}

static char *nsp_gdkrectangle_type_short_string(NspObject *v)
{
  return(gdkrectangle_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGdkRectangle objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGdkRectangle   *nsp_gdkrectangle_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gdkrectangle_id)  == TRUE  ) return ((NspGdkRectangle *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gdkrectangle));
  return NULL;
}

int IsGdkRectangleObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gdkrectangle_id);
}

int IsGdkRectangle(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gdkrectangle_id);
}

NspGdkRectangle  *GetGdkRectangleCopy(Stack stack, int i)
{
  if (  GetGdkRectangle(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGdkRectangle  *GetGdkRectangle(Stack stack, int i)
{
  NspGdkRectangle *M;
  if (( M = nsp_gdkrectangle_object(NthObj(i))) == NULLGDKRECTANGLE)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for boxed 
 */

NspGdkRectangle *gdkrectangle_copy(NspGdkRectangle *self)
{
  return gboxed_create(NVOID,((NspGBoxed *) self)->gtype,((NspGBoxed *) self)->boxed, TRUE, TRUE,
                              (NspTypeBase *) nsp_type_gdkrectangle);
}

/*-------------------------------------------------------------------
 * wrappers for the GdkRectangle
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
#line 212 "codegen-4.0/gdk.override"
static int
_wrap_gdk_rectangle_new(Stack stack,int rhs,int opt,int lhs)
{
  GdkRectangle re;
  NspGBoxed *H;
  if (rhs == 1 )
    {
      NspMatrix *r;
      if (( r = GetRealMat(stack,1))== NULLMAT) return RET_BUG;
      CheckLength(NspFname(stack),1,r,4);
      re.x = r->R[0];
      re.y = r->R[1];
      re.width = r->R[2];
      re.height  = r->R[3];
    }
  else if ( rhs == 4)
    {
      int val;
      if (GetScalarInt(stack,1,&val) == FAIL) return RET_BUG;
      re.x = val;
      if (GetScalarInt(stack,2,&val) == FAIL) return RET_BUG;
      re.y = val;
      if (GetScalarInt(stack,3,&val) == FAIL) return RET_BUG;
      re.width = val;
      if (GetScalarInt(stack,4,&val) == FAIL) return RET_BUG;
      re.height = val;
    }
  else
    {
      Scierror("%s: rhs should be 1 or 4 \n",NspFname(stack));
      return RET_BUG;
    }
  if(( H = gboxed_create(NVOID,GDK_TYPE_RECTANGLE, &re, TRUE, TRUE,
			 nsp_type_gdkrectangle)) == NULLGBOXED)
    return RET_BUG;
  MoveObj(stack,1,(NspObject  *) H);
  return 1;
}
#line 3272 "gdk.c"


static int _wrap_gdk_rectangle_contains_point(NspGdkRectangle *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_int,s_int, t_end};
  int x, y, ret;
  if ( GetArgs(stack,rhs,opt,T,&x, &y) == FAIL) return RET_BUG;
  ret =gdk_rectangle_contains_point(NSP_GBOXED_GET(self, GdkRectangle),x,y);
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_rectangle_equal(NspGdkRectangle *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  GdkRectangle rect2 = { 0, 0, 0, 0 };
  NspObject *nsp_rect2;
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_rect2) == FAIL) return RET_BUG;
  if (!nsp_gdk_rectangle_from_object(nsp_rect2, &rect2))
      return RET_BUG;
  ret =gdk_rectangle_equal(NSP_GBOXED_GET(self, GdkRectangle),&rect2);
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

#line 252 "codegen-4.0/gdk.override"
static int
_wrap_gdk_rectangle_intersect(NspGObject *self, Stack stack,int rhs,int opt,int lhs)
{
  gboolean ret;
  GdkRectangle intersect ={0,0,0,0};
  NspObject *nsp_src;
  int_types T[] = { obj_check ,t_end};
  CheckLhs(0,2);
  GdkRectangle *r = nspg_boxed_get(self, GdkRectangle);
  if (GetArgs(stack,rhs,opt,T,&nsp_type_gdkrectangle,&nsp_src) == FAIL )
    return RET_BUG;
  ret = gdk_rectangle_intersect(r, nspg_boxed_get(nsp_src, GdkRectangle), &intersect);
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  if ( lhs == 2 )
    {
      NspObject *nsp_intersect = NULL;
      if (( nsp_intersect = (NspObject *) gboxed_create(NVOID,GDK_TYPE_RECTANGLE, &intersect, TRUE, TRUE,(NspTypeBase *) nsp_type_gdkrectangle)) == NULL)
	return RET_BUG;
      MoveObj(stack,2, nsp_intersect);
    }
  return Max(lhs,1);
}

#line 3323 "gdk.c"


#line 277 "codegen-4.0/gdk.override"
static int
_wrap_gdk_rectangle_union(NspGObject *self, Stack stack,int rhs,int opt,int lhs)
{
  NspObject *nsp_src;
  int_types T[] = { obj_check ,t_end};
  GdkRectangle *r = nspg_boxed_get(self, GdkRectangle);
  if (GetArgs(stack,rhs,opt,T,&nsp_type_gdkrectangle,&nsp_src) == FAIL )
    return RET_BUG;

  gdk_rectangle_union(r,nspg_boxed_get(nsp_src, GdkRectangle),r);
  NthObj(1)->ret_pos = 1;
  return 1;
}
#line 3340 "gdk.c"


static NspMethods gdkrectangle_methods[] = {
  {"contains_point",(nsp_method *) _wrap_gdk_rectangle_contains_point},
  {"equal",(nsp_method *) _wrap_gdk_rectangle_equal},
  {"intersect",(nsp_method *) _wrap_gdk_rectangle_intersect},
  {"union",(nsp_method *) _wrap_gdk_rectangle_union},
  { NULL, NULL}
};

static NspMethods *gdkrectangle_get_methods(void) { return gdkrectangle_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static NspObject *_wrap_gdk_rectangle__get_x(NspObject *self,char *attr)
{
  int ret;
  ret = NSP_GBOXED_GET(self, GdkRectangle)->x;
  return nsp_new_double_obj((double) ret);
}

static NspObject *_wrap_gdk_rectangle__get_y(NspObject *self,char *attr)
{
  int ret;
  ret = NSP_GBOXED_GET(self, GdkRectangle)->y;
  return nsp_new_double_obj((double) ret);
}

static NspObject *_wrap_gdk_rectangle__get_width(NspObject *self,char *attr)
{
  int ret;
  ret = NSP_GBOXED_GET(self, GdkRectangle)->width;
  return nsp_new_double_obj((double) ret);
}

static NspObject *_wrap_gdk_rectangle__get_height(NspObject *self,char *attr)
{
  int ret;
  ret = NSP_GBOXED_GET(self, GdkRectangle)->height;
  return nsp_new_double_obj((double) ret);
}

static AttrTab gdkrectangle_attrs[] = {
  { "x", (attr_get_function * )_wrap_gdk_rectangle__get_x, (attr_set_function * )int_set_failed, (attr_get_object_function * )int_get_object_failed, NULL },
  { "y", (attr_get_function * )_wrap_gdk_rectangle__get_y, (attr_set_function * )int_set_failed, (attr_get_object_function * )int_get_object_failed, NULL },
  { "width", (attr_get_function * )_wrap_gdk_rectangle__get_width, (attr_set_function * )int_set_failed, (attr_get_object_function * )int_get_object_failed, NULL },
  { "height", (attr_get_function * )_wrap_gdk_rectangle__get_height, (attr_set_function * )int_set_failed, (attr_get_object_function * )int_get_object_failed, NULL },
  { NULL,NULL,NULL,NULL,NULL },
};



/* -----------NspGdkTextureDownloader ----------- */


#define  NspGdkTextureDownloader_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gdktexturedownloader.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGdkTextureDownloader inherits from GBoxed 
 */

int nsp_type_gdktexturedownloader_id=0;
NspTypeGdkTextureDownloader *nsp_type_gdktexturedownloader=NULL;

/*
 * Type object for NspGdkTextureDownloader 
 * all the instance of NspTypeGdkTextureDownloader share the same id. 
 * nsp_type_gdktexturedownloader: is an instance of NspTypeGdkTextureDownloader 
 *    used for objects of NspGdkTextureDownloader type (i.e built with new_gdktexturedownloader) 
 * other instances are used for derived classes 
 */
NspTypeGdkTextureDownloader *new_type_gdktexturedownloader(type_mode mode)
{
  NspTypeGdkTextureDownloader *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gdktexturedownloader != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gdktexturedownloader;
    }
  if (( type =  malloc(sizeof(NspTypeGBoxed))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gboxed(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gdktexturedownloader_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gdktexturedownloader_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gdktexturedownloader;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gdktexturedownloader */ 

  top->s_type =  (s_type_func *) nsp_gdktexturedownloader_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gdktexturedownloader_type_short_string;
  /* top->create = (create_func*) int_gdktexturedownloader_create;*/

  /* specific methods for gdktexturedownloader */

  type->init = (init_func *) init_gdktexturedownloader;

  /* 
   * NspGdkTextureDownloader interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gdktexturedownloader_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGdkTextureDownloader called nsp_type_gdktexturedownloader
       */
      type->id =  nsp_type_gdktexturedownloader_id = nsp_new_type_id();
      nsp_type_gdktexturedownloader = type;
      if ( nsp_register_type(nsp_type_gdktexturedownloader) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gdktexturedownloader, GDK_TYPE_TEXTURE_DOWNLOADER);
      return ( mode == T_BASE ) ? type : new_type_gdktexturedownloader(mode);
    }
  else 
    {
      type->id = nsp_type_gdktexturedownloader_id;
      return type;
    }
}

/*
 * initialize NspGdkTextureDownloader instances 
 * locally and by calling initializer on parent class 
 */

static int init_gdktexturedownloader(NspGdkTextureDownloader *Obj,NspTypeGdkTextureDownloader *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGdkTextureDownloader 
 */

NspGdkTextureDownloader *new_gdktexturedownloader() 
{
  NspGdkTextureDownloader *loc;
  /* type must exists */
  nsp_type_gdktexturedownloader = new_type_gdktexturedownloader(T_BASE);
  if ( (loc = malloc(sizeof(NspGdkTextureDownloader)))== NULLGDKTEXTUREDOWNLOADER) return loc;
  /* initialize object */
  if ( init_gdktexturedownloader(loc,nsp_type_gdktexturedownloader) == FAIL) return NULLGDKTEXTUREDOWNLOADER;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGdkTextureDownloader 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gdktexturedownloader_type_name[]="GdkTextureDownloader";
static char gdktexturedownloader_short_type_name[]="GdkTextureDownloader";

static char *nsp_gdktexturedownloader_type_as_string(void)
{
  return(gdktexturedownloader_type_name);
}

static char *nsp_gdktexturedownloader_type_short_string(NspObject *v)
{
  return(gdktexturedownloader_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGdkTextureDownloader objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGdkTextureDownloader   *nsp_gdktexturedownloader_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gdktexturedownloader_id)  == TRUE  ) return ((NspGdkTextureDownloader *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gdktexturedownloader));
  return NULL;
}

int IsGdkTextureDownloaderObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gdktexturedownloader_id);
}

int IsGdkTextureDownloader(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gdktexturedownloader_id);
}

NspGdkTextureDownloader  *GetGdkTextureDownloaderCopy(Stack stack, int i)
{
  if (  GetGdkTextureDownloader(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGdkTextureDownloader  *GetGdkTextureDownloader(Stack stack, int i)
{
  NspGdkTextureDownloader *M;
  if (( M = nsp_gdktexturedownloader_object(NthObj(i))) == NULLGDKTEXTUREDOWNLOADER)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for boxed 
 */

NspGdkTextureDownloader *gdktexturedownloader_copy(NspGdkTextureDownloader *self)
{
  return gboxed_create(NVOID,((NspGBoxed *) self)->gtype,((NspGBoxed *) self)->boxed, TRUE, TRUE,
                              (NspTypeBase *) nsp_type_gdktexturedownloader);
}

/*-------------------------------------------------------------------
 * wrappers for the GdkTextureDownloader
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int
_wrap_gdk_texture_downloader_new (Stack stack, int rhs, int opt, int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *texture;
  GObject *ret; NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gdktexture, &texture) == FAIL) return RET_BUG;
  if ((ret = (GObject *)gdk_texture_downloader_new(GDK_TEXTURE(texture->obj)))== NULL) return RET_BUG;

  nsp_type_gdktexturedownloader = new_type_gdktexturedownloader(T_BASE);
  nsp_ret = (NspObject *) gboxed_create(NVOID,GDK_TYPE_TEXTURE_DOWNLOADER, ret,TRUE,TRUE,(NspTypeBase *) nsp_type_gdktexturedownloader);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_texture_downloader_copy(NspGdkTextureDownloader *self,Stack stack,int rhs,int opt,int lhs)
{
  GdkTextureDownloader *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
  ret =gdk_texture_downloader_copy(NSP_GBOXED_GET(self, GdkTextureDownloader));
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GDK_TYPE_TEXTURE_DOWNLOADER, ret, FALSE, TRUE,
                                             (NspTypeBase *) nsp_type_gdktexturedownloader))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_texture_downloader_download_into(NspGdkTextureDownloader *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {string,s_int, t_end};
  guchar *data;
  int stride;
  if ( GetArgs(stack,rhs,opt,T,&data, &stride) == FAIL) return RET_BUG;
  gdk_texture_downloader_download_into(NSP_GBOXED_GET(self, GdkTextureDownloader),data,stride);
  return 0;
}

static int _wrap_gdk_texture_downloader_free(NspGdkTextureDownloader *self,Stack stack,int rhs,int opt,int lhs)
{
  CheckRhs(0,0);
  gdk_texture_downloader_free(NSP_GBOXED_GET(self, GdkTextureDownloader));
  return 0;
}

static int _wrap_gdk_texture_downloader_get_color_state(NspGdkTextureDownloader *self,Stack stack,int rhs,int opt,int lhs)
{
  GdkColorState *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
  ret =gdk_texture_downloader_get_color_state(NSP_GBOXED_GET(self, GdkTextureDownloader));
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GDK_TYPE_COLOR_STATE, ret, FALSE, TRUE,
                                             (NspTypeBase *) nsp_type_gdkcolorstate))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_texture_downloader_get_format(NspGdkTextureDownloader *self,Stack stack,int rhs,int opt,int lhs)
{
  gint ret;
  CheckRhs(0,0);
  ret =gdk_texture_downloader_get_format(NSP_GBOXED_GET(self, GdkTextureDownloader));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_texture_downloader_get_texture(NspGdkTextureDownloader *self,Stack stack,int rhs,int opt,int lhs)
{
  GdkTexture *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
  ret =gdk_texture_downloader_get_texture(NSP_GBOXED_GET(self, GdkTextureDownloader));
  nsp_type_gdktexture = new_type_gdktexture(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdktexture))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_texture_downloader_set_color_state(NspGdkTextureDownloader *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  GdkColorState *color_state = NULL;
  NspObject *nsp_color_state = NULL;
  if ( GetArgs(stack,rhs,opt,T,&nsp_color_state) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_color_state, GDK_TYPE_COLOR_STATE))
      color_state = nspg_boxed_get(nsp_color_state, GdkColorState);
  else {
      Scierror( "Error: color_state should be a GdkColorState\n");
      return RET_BUG;
  }
  gdk_texture_downloader_set_color_state(NSP_GBOXED_GET(self, GdkTextureDownloader),color_state);
  return 0;
}

static int _wrap_gdk_texture_downloader_set_format(NspGdkTextureDownloader *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  GdkMemoryFormat format;
  NspObject *nsp_format = NULL;
  if ( GetArgs(stack,rhs,opt,T,&nsp_format) == FAIL) return RET_BUG;
  if (nspg_enum_get_value(GDK_TYPE_MEMORY_FORMAT, nsp_format, &format)== FAIL)
      return RET_BUG;
  gdk_texture_downloader_set_format(NSP_GBOXED_GET(self, GdkTextureDownloader),format);
  return 0;
}

static int _wrap_gdk_texture_downloader_set_texture(NspGdkTextureDownloader *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *texture;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gdktexture, &texture) == FAIL) return RET_BUG;
  gdk_texture_downloader_set_texture(NSP_GBOXED_GET(self, GdkTextureDownloader),GDK_TEXTURE(texture->obj));
  return 0;
}

static NspMethods gdktexturedownloader_methods[] = {
  {"copy",(nsp_method *) _wrap_gdk_texture_downloader_copy},
  {"download_into",(nsp_method *) _wrap_gdk_texture_downloader_download_into},
  {"free",(nsp_method *) _wrap_gdk_texture_downloader_free},
  {"get_color_state",(nsp_method *) _wrap_gdk_texture_downloader_get_color_state},
  {"get_format",(nsp_method *) _wrap_gdk_texture_downloader_get_format},
  {"get_texture",(nsp_method *) _wrap_gdk_texture_downloader_get_texture},
  {"set_color_state",(nsp_method *) _wrap_gdk_texture_downloader_set_color_state},
  {"set_format",(nsp_method *) _wrap_gdk_texture_downloader_set_format},
  {"set_texture",(nsp_method *) _wrap_gdk_texture_downloader_set_texture},
  { NULL, NULL}
};

static NspMethods *gdktexturedownloader_get_methods(void) { return gdktexturedownloader_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gdktexturedownloader_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGdkToplevelLayout ----------- */


#define  NspGdkToplevelLayout_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gdktoplevellayout.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGdkToplevelLayout inherits from GBoxed 
 */

int nsp_type_gdktoplevellayout_id=0;
NspTypeGdkToplevelLayout *nsp_type_gdktoplevellayout=NULL;

/*
 * Type object for NspGdkToplevelLayout 
 * all the instance of NspTypeGdkToplevelLayout share the same id. 
 * nsp_type_gdktoplevellayout: is an instance of NspTypeGdkToplevelLayout 
 *    used for objects of NspGdkToplevelLayout type (i.e built with new_gdktoplevellayout) 
 * other instances are used for derived classes 
 */
NspTypeGdkToplevelLayout *new_type_gdktoplevellayout(type_mode mode)
{
  NspTypeGdkToplevelLayout *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gdktoplevellayout != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gdktoplevellayout;
    }
  if (( type =  malloc(sizeof(NspTypeGBoxed))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gboxed(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gdktoplevellayout_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gdktoplevellayout_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gdktoplevellayout;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gdktoplevellayout */ 

  top->s_type =  (s_type_func *) nsp_gdktoplevellayout_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gdktoplevellayout_type_short_string;
  /* top->create = (create_func*) int_gdktoplevellayout_create;*/

  /* specific methods for gdktoplevellayout */

  type->init = (init_func *) init_gdktoplevellayout;

  /* 
   * NspGdkToplevelLayout interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gdktoplevellayout_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGdkToplevelLayout called nsp_type_gdktoplevellayout
       */
      type->id =  nsp_type_gdktoplevellayout_id = nsp_new_type_id();
      nsp_type_gdktoplevellayout = type;
      if ( nsp_register_type(nsp_type_gdktoplevellayout) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gdktoplevellayout, GDK_TYPE_TOPLEVEL_LAYOUT);
      return ( mode == T_BASE ) ? type : new_type_gdktoplevellayout(mode);
    }
  else 
    {
      type->id = nsp_type_gdktoplevellayout_id;
      return type;
    }
}

/*
 * initialize NspGdkToplevelLayout instances 
 * locally and by calling initializer on parent class 
 */

static int init_gdktoplevellayout(NspGdkToplevelLayout *Obj,NspTypeGdkToplevelLayout *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGdkToplevelLayout 
 */

NspGdkToplevelLayout *new_gdktoplevellayout() 
{
  NspGdkToplevelLayout *loc;
  /* type must exists */
  nsp_type_gdktoplevellayout = new_type_gdktoplevellayout(T_BASE);
  if ( (loc = malloc(sizeof(NspGdkToplevelLayout)))== NULLGDKTOPLEVELLAYOUT) return loc;
  /* initialize object */
  if ( init_gdktoplevellayout(loc,nsp_type_gdktoplevellayout) == FAIL) return NULLGDKTOPLEVELLAYOUT;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGdkToplevelLayout 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gdktoplevellayout_type_name[]="GdkToplevelLayout";
static char gdktoplevellayout_short_type_name[]="GdkToplevelLayout";

static char *nsp_gdktoplevellayout_type_as_string(void)
{
  return(gdktoplevellayout_type_name);
}

static char *nsp_gdktoplevellayout_type_short_string(NspObject *v)
{
  return(gdktoplevellayout_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGdkToplevelLayout objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGdkToplevelLayout   *nsp_gdktoplevellayout_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gdktoplevellayout_id)  == TRUE  ) return ((NspGdkToplevelLayout *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gdktoplevellayout));
  return NULL;
}

int IsGdkToplevelLayoutObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gdktoplevellayout_id);
}

int IsGdkToplevelLayout(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gdktoplevellayout_id);
}

NspGdkToplevelLayout  *GetGdkToplevelLayoutCopy(Stack stack, int i)
{
  if (  GetGdkToplevelLayout(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGdkToplevelLayout  *GetGdkToplevelLayout(Stack stack, int i)
{
  NspGdkToplevelLayout *M;
  if (( M = nsp_gdktoplevellayout_object(NthObj(i))) == NULLGDKTOPLEVELLAYOUT)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for boxed 
 */

NspGdkToplevelLayout *gdktoplevellayout_copy(NspGdkToplevelLayout *self)
{
  return gboxed_create(NVOID,((NspGBoxed *) self)->gtype,((NspGBoxed *) self)->boxed, TRUE, TRUE,
                              (NspTypeBase *) nsp_type_gdktoplevellayout);
}

/*-------------------------------------------------------------------
 * wrappers for the GdkToplevelLayout
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int
_wrap_gdk_toplevel_layout_new (Stack stack, int rhs, int opt, int lhs)
{
  GObject *ret; NspObject *nsp_ret;
  CheckRhs(0,0);
  if ((ret = (GObject *)gdk_toplevel_layout_new())== NULL) return RET_BUG;

  nsp_type_gdktoplevellayout = new_type_gdktoplevellayout(T_BASE);
  nsp_ret = (NspObject *) gboxed_create(NVOID,GDK_TYPE_TOPLEVEL_LAYOUT, ret,TRUE,TRUE,(NspTypeBase *) nsp_type_gdktoplevellayout);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_toplevel_layout_copy(NspGdkToplevelLayout *self,Stack stack,int rhs,int opt,int lhs)
{
  GdkToplevelLayout *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
  ret =gdk_toplevel_layout_copy(NSP_GBOXED_GET(self, GdkToplevelLayout));
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GDK_TYPE_TOPLEVEL_LAYOUT, ret, FALSE, TRUE,
                                             (NspTypeBase *) nsp_type_gdktoplevellayout))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_toplevel_layout_equal(NspGdkToplevelLayout *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  GdkToplevelLayout *other = NULL;
  NspObject *nsp_other = NULL;
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_other) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_other, GDK_TYPE_TOPLEVEL_LAYOUT))
      other = nspg_boxed_get(nsp_other, GdkToplevelLayout);
  else {
      Scierror( "Error: other should be a GdkToplevelLayout\n");
      return RET_BUG;
  }
  ret =gdk_toplevel_layout_equal(NSP_GBOXED_GET(self, GdkToplevelLayout),other);
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

#line 387 "codegen-4.0/gdk.override"
#line 388 "codegen-4.0/gdk-gen.override"
static int
_wrap_gdk_toplevel_layout_get_fullscreen(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  gboolean p_fullscreen = FALSE;
  gboolean ret;
  CheckLhs(0,2);
  CheckRhs(0,0);
  ret = gdk_toplevel_layout_get_fullscreen(NSP_GBOXED_GET(self, GdkToplevelLayout), &p_fullscreen);
  if ( nsp_move_boolean(stack,1,ret) == FAIL) return RET_BUG;
  if ( lhs >= 2 )
    {
    if ( nsp_move_boolean(stack,2,p_fullscreen) == FAIL) return RET_BUG;
    }
  return Max(lhs,1);
}

#line 3978 "gdk.c"


static int _wrap_gdk_toplevel_layout_get_fullscreen_monitor(NspGdkToplevelLayout *self,Stack stack,int rhs,int opt,int lhs)
{
  GdkMonitor *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
  ret =gdk_toplevel_layout_get_fullscreen_monitor(NSP_GBOXED_GET(self, GdkToplevelLayout));
  nsp_type_gdkmonitor = new_type_gdkmonitor(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkmonitor))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

#line 407 "codegen-4.0/gdk.override"
#line 408 "codegen-4.0/gdk-gen.override"
static int
_wrap_gdk_toplevel_layout_get_maximized(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  gboolean p_maximized = FALSE;
  gboolean ret;
  CheckLhs(0,2);
  CheckRhs(0,0);
  ret = gdk_toplevel_layout_get_maximized(NSP_GBOXED_GET(self, GdkToplevelLayout), &p_maximized);
  if ( nsp_move_boolean(stack,1,ret) == FAIL) return RET_BUG;
  if ( lhs >= 2 )
    {
    if ( nsp_move_boolean(stack,2,p_maximized) == FAIL) return RET_BUG;
    }
  return Max(lhs,1);
}

#line 4012 "gdk.c"


static int _wrap_gdk_toplevel_layout_get_resizable(NspGdkToplevelLayout *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
  ret =gdk_toplevel_layout_get_resizable(NSP_GBOXED_GET(self, GdkToplevelLayout));
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_toplevel_layout_set_fullscreen(NspGdkToplevelLayout *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_bool,obj_check, t_end};
  int fullscreen;
  NspGObject *monitor;
  if ( GetArgs(stack,rhs,opt,T,&fullscreen, &nsp_type_gdkmonitor, &monitor) == FAIL) return RET_BUG;
  gdk_toplevel_layout_set_fullscreen(NSP_GBOXED_GET(self, GdkToplevelLayout),fullscreen,GDK_MONITOR(monitor->obj));
  return 0;
}

static int _wrap_gdk_toplevel_layout_set_maximized(NspGdkToplevelLayout *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_bool, t_end};
  int maximized;
  if ( GetArgs(stack,rhs,opt,T,&maximized) == FAIL) return RET_BUG;
  gdk_toplevel_layout_set_maximized(NSP_GBOXED_GET(self, GdkToplevelLayout),maximized);
  return 0;
}

static int _wrap_gdk_toplevel_layout_set_resizable(NspGdkToplevelLayout *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_bool, t_end};
  int resizable;
  if ( GetArgs(stack,rhs,opt,T,&resizable) == FAIL) return RET_BUG;
  gdk_toplevel_layout_set_resizable(NSP_GBOXED_GET(self, GdkToplevelLayout),resizable);
  return 0;
}

static NspMethods gdktoplevellayout_methods[] = {
  {"copy",(nsp_method *) _wrap_gdk_toplevel_layout_copy},
  {"equal",(nsp_method *) _wrap_gdk_toplevel_layout_equal},
  {"get_fullscreen",(nsp_method *) _wrap_gdk_toplevel_layout_get_fullscreen},
  {"get_fullscreen_monitor",(nsp_method *) _wrap_gdk_toplevel_layout_get_fullscreen_monitor},
  {"get_maximized",(nsp_method *) _wrap_gdk_toplevel_layout_get_maximized},
  {"get_resizable",(nsp_method *) _wrap_gdk_toplevel_layout_get_resizable},
  {"set_fullscreen",(nsp_method *) _wrap_gdk_toplevel_layout_set_fullscreen},
  {"set_maximized",(nsp_method *) _wrap_gdk_toplevel_layout_set_maximized},
  {"set_resizable",(nsp_method *) _wrap_gdk_toplevel_layout_set_resizable},
  { NULL, NULL}
};

static NspMethods *gdktoplevellayout_get_methods(void) { return gdktoplevellayout_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gdktoplevellayout_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGdkToplevelSize ----------- */


#define  NspGdkToplevelSize_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gdktoplevelsize.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGdkToplevelSize inherits from GBoxed 
 */

int nsp_type_gdktoplevelsize_id=0;
NspTypeGdkToplevelSize *nsp_type_gdktoplevelsize=NULL;

/*
 * Type object for NspGdkToplevelSize 
 * all the instance of NspTypeGdkToplevelSize share the same id. 
 * nsp_type_gdktoplevelsize: is an instance of NspTypeGdkToplevelSize 
 *    used for objects of NspGdkToplevelSize type (i.e built with new_gdktoplevelsize) 
 * other instances are used for derived classes 
 */
NspTypeGdkToplevelSize *new_type_gdktoplevelsize(type_mode mode)
{
  NspTypeGdkToplevelSize *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gdktoplevelsize != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gdktoplevelsize;
    }
  if (( type =  malloc(sizeof(NspTypeGBoxed))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gboxed(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gdktoplevelsize_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gdktoplevelsize_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gdktoplevelsize;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gdktoplevelsize */ 

  top->s_type =  (s_type_func *) nsp_gdktoplevelsize_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gdktoplevelsize_type_short_string;
  /* top->create = (create_func*) int_gdktoplevelsize_create;*/

  /* specific methods for gdktoplevelsize */

  type->init = (init_func *) init_gdktoplevelsize;

  /* 
   * NspGdkToplevelSize interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gdktoplevelsize_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGdkToplevelSize called nsp_type_gdktoplevelsize
       */
      type->id =  nsp_type_gdktoplevelsize_id = nsp_new_type_id();
      nsp_type_gdktoplevelsize = type;
      if ( nsp_register_type(nsp_type_gdktoplevelsize) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gdktoplevelsize, GDK_TYPE_TOPLEVEL_SIZE);
      return ( mode == T_BASE ) ? type : new_type_gdktoplevelsize(mode);
    }
  else 
    {
      type->id = nsp_type_gdktoplevelsize_id;
      return type;
    }
}

/*
 * initialize NspGdkToplevelSize instances 
 * locally and by calling initializer on parent class 
 */

static int init_gdktoplevelsize(NspGdkToplevelSize *Obj,NspTypeGdkToplevelSize *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGdkToplevelSize 
 */

NspGdkToplevelSize *new_gdktoplevelsize() 
{
  NspGdkToplevelSize *loc;
  /* type must exists */
  nsp_type_gdktoplevelsize = new_type_gdktoplevelsize(T_BASE);
  if ( (loc = malloc(sizeof(NspGdkToplevelSize)))== NULLGDKTOPLEVELSIZE) return loc;
  /* initialize object */
  if ( init_gdktoplevelsize(loc,nsp_type_gdktoplevelsize) == FAIL) return NULLGDKTOPLEVELSIZE;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGdkToplevelSize 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gdktoplevelsize_type_name[]="GdkToplevelSize";
static char gdktoplevelsize_short_type_name[]="GdkToplevelSize";

static char *nsp_gdktoplevelsize_type_as_string(void)
{
  return(gdktoplevelsize_type_name);
}

static char *nsp_gdktoplevelsize_type_short_string(NspObject *v)
{
  return(gdktoplevelsize_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGdkToplevelSize objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGdkToplevelSize   *nsp_gdktoplevelsize_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gdktoplevelsize_id)  == TRUE  ) return ((NspGdkToplevelSize *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gdktoplevelsize));
  return NULL;
}

int IsGdkToplevelSizeObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gdktoplevelsize_id);
}

int IsGdkToplevelSize(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gdktoplevelsize_id);
}

NspGdkToplevelSize  *GetGdkToplevelSizeCopy(Stack stack, int i)
{
  if (  GetGdkToplevelSize(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGdkToplevelSize  *GetGdkToplevelSize(Stack stack, int i)
{
  NspGdkToplevelSize *M;
  if (( M = nsp_gdktoplevelsize_object(NthObj(i))) == NULLGDKTOPLEVELSIZE)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for boxed 
 */

NspGdkToplevelSize *gdktoplevelsize_copy(NspGdkToplevelSize *self)
{
  return gboxed_create(NVOID,((NspGBoxed *) self)->gtype,((NspGBoxed *) self)->boxed, TRUE, TRUE,
                              (NspTypeBase *) nsp_type_gdktoplevelsize);
}

/*-------------------------------------------------------------------
 * wrappers for the GdkToplevelSize
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
#line 427 "codegen-4.0/gdk.override"
#line 428 "codegen-4.0/gdk-gen.override"
static int
_wrap_gdk_toplevel_size_get_bounds(NspGBoxed *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int p_bounds_width = 0;
  int p_bounds_height = 0;
  CheckLhs(0,2);
  CheckRhs(0,0);
  gdk_toplevel_size_get_bounds(NSP_GBOXED_GET(self, GdkToplevelSize), &p_bounds_width, &p_bounds_height);
  if ( nsp_move_double(stack,1,(double) p_bounds_width) == FAIL) return RET_BUG;
  if ( lhs >= 2 )
    {
    if ( nsp_move_double(stack,2,(double) p_bounds_height) == FAIL) return RET_BUG;
    }
  return Max(lhs,1);
}

#line 4283 "gdk.c"


static int _wrap_gdk_toplevel_size_set_min_size(NspGdkToplevelSize *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_int,s_int, t_end};
  int min_width, min_height;
  if ( GetArgs(stack,rhs,opt,T,&min_width, &min_height) == FAIL) return RET_BUG;
  gdk_toplevel_size_set_min_size(NSP_GBOXED_GET(self, GdkToplevelSize),min_width,min_height);
  return 0;
}

static int _wrap_gdk_toplevel_size_set_shadow_width(NspGdkToplevelSize *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_int,s_int,s_int,s_int, t_end};
  int left, right, top, bottom;
  if ( GetArgs(stack,rhs,opt,T,&left, &right, &top, &bottom) == FAIL) return RET_BUG;
  gdk_toplevel_size_set_shadow_width(NSP_GBOXED_GET(self, GdkToplevelSize),left,right,top,bottom);
  return 0;
}

static int _wrap_gdk_toplevel_size_set_size(NspGdkToplevelSize *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_int,s_int, t_end};
  int width, height;
  if ( GetArgs(stack,rhs,opt,T,&width, &height) == FAIL) return RET_BUG;
  gdk_toplevel_size_set_size(NSP_GBOXED_GET(self, GdkToplevelSize),width,height);
  return 0;
}

static NspMethods gdktoplevelsize_methods[] = {
  {"get_bounds",(nsp_method *) _wrap_gdk_toplevel_size_get_bounds},
  {"set_min_size",(nsp_method *) _wrap_gdk_toplevel_size_set_min_size},
  {"set_shadow_width",(nsp_method *) _wrap_gdk_toplevel_size_set_shadow_width},
  {"set_size",(nsp_method *) _wrap_gdk_toplevel_size_set_size},
  { NULL, NULL}
};

static NspMethods *gdktoplevelsize_get_methods(void) { return gdktoplevelsize_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gdktoplevelsize_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGdkDevicePad ----------- */


#define  NspGdkDevicePad_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gdkdevicepad.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGdkDevicePad inherits from GObject 
 */

int nsp_type_gdkdevicepad_id=0;
NspTypeGdkDevicePad *nsp_type_gdkdevicepad=NULL;

/*
 * Type object for NspGdkDevicePad 
 * all the instance of NspTypeGdkDevicePad share the same id. 
 * nsp_type_gdkdevicepad: is an instance of NspTypeGdkDevicePad 
 *    used for objects of NspGdkDevicePad type (i.e built with new_gdkdevicepad) 
 * other instances are used for derived classes 
 */
NspTypeGdkDevicePad *new_type_gdkdevicepad(type_mode mode)
{
  NspTypeGdkDevicePad *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gdkdevicepad != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gdkdevicepad;
    }
  if (( type =  malloc(sizeof(NspTypeGObject))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gobject(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gdkdevicepad_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gdkdevicepad_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gdkdevicepad;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gdkdevicepad */ 

  top->s_type =  (s_type_func *) nsp_gdkdevicepad_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gdkdevicepad_type_short_string;
  /* top->create = (create_func*) int_gdkdevicepad_create;*/

  /* specific methods for gdkdevicepad */

  type->init = (init_func *) init_gdkdevicepad;

  /* 
   * NspGdkDevicePad interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gdkdevicepad_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGdkDevicePad called nsp_type_gdkdevicepad
       */
      type->id =  nsp_type_gdkdevicepad_id = nsp_new_type_id();
      nsp_type_gdkdevicepad = type;
      if ( nsp_register_type(nsp_type_gdkdevicepad) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gdkdevicepad, GDK_TYPE_DEVICE_PAD);
      return ( mode == T_BASE ) ? type : new_type_gdkdevicepad(mode);
    }
  else 
    {
      type->id = nsp_type_gdkdevicepad_id;
      return type;
    }
}

/*
 * initialize NspGdkDevicePad instances 
 * locally and by calling initializer on parent class 
 */

static int init_gdkdevicepad(NspGdkDevicePad *Obj,NspTypeGdkDevicePad *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGdkDevicePad 
 */

NspGdkDevicePad *new_gdkdevicepad() 
{
  NspGdkDevicePad *loc;
  /* type must exists */
  nsp_type_gdkdevicepad = new_type_gdkdevicepad(T_BASE);
  if ( (loc = malloc(sizeof(NspGdkDevicePad)))== NULLGDKDEVICEPAD) return loc;
  /* initialize object */
  if ( init_gdkdevicepad(loc,nsp_type_gdkdevicepad) == FAIL) return NULLGDKDEVICEPAD;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGdkDevicePad 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gdkdevicepad_type_name[]="GdkDevicePad";
static char gdkdevicepad_short_type_name[]="GdkDevicePad";

static char *nsp_gdkdevicepad_type_as_string(void)
{
  return(gdkdevicepad_type_name);
}

static char *nsp_gdkdevicepad_type_short_string(NspObject *v)
{
  return(gdkdevicepad_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGdkDevicePad objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGdkDevicePad   *nsp_gdkdevicepad_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_implements (O,nsp_type_gdkdevicepad_id)   ) return ((NspGdkDevicePad *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gdkdevicepad));
  return NULL;
}

int IsGdkDevicePadObj(Stack stack, int i)
{
  return nsp_object_implements(NthObj(i),nsp_type_gdkdevicepad_id);
}

int IsGdkDevicePad(NspObject *O)
{
  return nsp_object_implements(O,nsp_type_gdkdevicepad_id);
}

NspGdkDevicePad  *GetGdkDevicePadCopy(Stack stack, int i)
{
  if (  GetGdkDevicePad(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGdkDevicePad  *GetGdkDevicePad(Stack stack, int i)
{
  NspGdkDevicePad *M;
  if (( M = nsp_gdkdevicepad_object(NthObj(i))) == NULLGDKDEVICEPAD)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGdkDevicePad *gdkdevicepad_copy(NspGdkDevicePad *self)
{
  /* return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gdkdevicepad);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gdkdevicepad);
}

/*-------------------------------------------------------------------
 * wrappers for the GdkDevicePad
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int _wrap_gdk_device_pad_get_feature_group(NspGdkDevicePad *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj,s_int, t_end};
  GdkDevicePadFeature feature;
  NspObject *nsp_feature = NULL;
  int feature_idx, ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_feature, &feature_idx) == FAIL) return RET_BUG;
  if (nspg_enum_get_value(GDK_TYPE_DEVICE_PAD_FEATURE, nsp_feature, &feature)== FAIL)
      return RET_BUG;
    ret =gdk_device_pad_get_feature_group(GDK_DEVICE_PAD(self->obj),feature,feature_idx);
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_device_pad_get_group_n_modes(NspGdkDevicePad *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_int, t_end};
  int group_idx, ret;
  if ( GetArgs(stack,rhs,opt,T,&group_idx) == FAIL) return RET_BUG;
    ret =gdk_device_pad_get_group_n_modes(GDK_DEVICE_PAD(self->obj),group_idx);
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_device_pad_get_n_features(NspGdkDevicePad *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  GdkDevicePadFeature feature;
  NspObject *nsp_feature = NULL;
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_feature) == FAIL) return RET_BUG;
  if (nspg_enum_get_value(GDK_TYPE_DEVICE_PAD_FEATURE, nsp_feature, &feature)== FAIL)
      return RET_BUG;
    ret =gdk_device_pad_get_n_features(GDK_DEVICE_PAD(self->obj),feature);
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_device_pad_get_n_groups(NspGdkDevicePad *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gdk_device_pad_get_n_groups(GDK_DEVICE_PAD(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static NspMethods gdkdevicepad_methods[] = {
  {"get_feature_group",(nsp_method *) _wrap_gdk_device_pad_get_feature_group},
  {"get_group_n_modes",(nsp_method *) _wrap_gdk_device_pad_get_group_n_modes},
  {"get_n_features",(nsp_method *) _wrap_gdk_device_pad_get_n_features},
  {"get_n_groups",(nsp_method *) _wrap_gdk_device_pad_get_n_groups},
  { NULL, NULL}
};

static NspMethods *gdkdevicepad_get_methods(void) { return gdkdevicepad_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gdkdevicepad_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGdkDragSurface ----------- */


#define  NspGdkDragSurface_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gdkdragsurface.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGdkDragSurface inherits from GObject 
 */

int nsp_type_gdkdragsurface_id=0;
NspTypeGdkDragSurface *nsp_type_gdkdragsurface=NULL;

/*
 * Type object for NspGdkDragSurface 
 * all the instance of NspTypeGdkDragSurface share the same id. 
 * nsp_type_gdkdragsurface: is an instance of NspTypeGdkDragSurface 
 *    used for objects of NspGdkDragSurface type (i.e built with new_gdkdragsurface) 
 * other instances are used for derived classes 
 */
NspTypeGdkDragSurface *new_type_gdkdragsurface(type_mode mode)
{
  NspTypeGdkDragSurface *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gdkdragsurface != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gdkdragsurface;
    }
  if (( type =  malloc(sizeof(NspTypeGObject))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gobject(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gdkdragsurface_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gdkdragsurface_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gdkdragsurface;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gdkdragsurface */ 

  top->s_type =  (s_type_func *) nsp_gdkdragsurface_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gdkdragsurface_type_short_string;
  /* top->create = (create_func*) int_gdkdragsurface_create;*/

  /* specific methods for gdkdragsurface */

  type->init = (init_func *) init_gdkdragsurface;

  /* 
   * NspGdkDragSurface interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gdkdragsurface_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGdkDragSurface called nsp_type_gdkdragsurface
       */
      type->id =  nsp_type_gdkdragsurface_id = nsp_new_type_id();
      nsp_type_gdkdragsurface = type;
      if ( nsp_register_type(nsp_type_gdkdragsurface) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gdkdragsurface, GDK_TYPE_DRAG_SURFACE);
      return ( mode == T_BASE ) ? type : new_type_gdkdragsurface(mode);
    }
  else 
    {
      type->id = nsp_type_gdkdragsurface_id;
      return type;
    }
}

/*
 * initialize NspGdkDragSurface instances 
 * locally and by calling initializer on parent class 
 */

static int init_gdkdragsurface(NspGdkDragSurface *Obj,NspTypeGdkDragSurface *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGdkDragSurface 
 */

NspGdkDragSurface *new_gdkdragsurface() 
{
  NspGdkDragSurface *loc;
  /* type must exists */
  nsp_type_gdkdragsurface = new_type_gdkdragsurface(T_BASE);
  if ( (loc = malloc(sizeof(NspGdkDragSurface)))== NULLGDKDRAGSURFACE) return loc;
  /* initialize object */
  if ( init_gdkdragsurface(loc,nsp_type_gdkdragsurface) == FAIL) return NULLGDKDRAGSURFACE;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGdkDragSurface 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gdkdragsurface_type_name[]="GdkDragSurface";
static char gdkdragsurface_short_type_name[]="GdkDragSurface";

static char *nsp_gdkdragsurface_type_as_string(void)
{
  return(gdkdragsurface_type_name);
}

static char *nsp_gdkdragsurface_type_short_string(NspObject *v)
{
  return(gdkdragsurface_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGdkDragSurface objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGdkDragSurface   *nsp_gdkdragsurface_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_implements (O,nsp_type_gdkdragsurface_id)   ) return ((NspGdkDragSurface *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gdkdragsurface));
  return NULL;
}

int IsGdkDragSurfaceObj(Stack stack, int i)
{
  return nsp_object_implements(NthObj(i),nsp_type_gdkdragsurface_id);
}

int IsGdkDragSurface(NspObject *O)
{
  return nsp_object_implements(O,nsp_type_gdkdragsurface_id);
}

NspGdkDragSurface  *GetGdkDragSurfaceCopy(Stack stack, int i)
{
  if (  GetGdkDragSurface(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGdkDragSurface  *GetGdkDragSurface(Stack stack, int i)
{
  NspGdkDragSurface *M;
  if (( M = nsp_gdkdragsurface_object(NthObj(i))) == NULLGDKDRAGSURFACE)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGdkDragSurface *gdkdragsurface_copy(NspGdkDragSurface *self)
{
  /* return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gdkdragsurface);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gdkdragsurface);
}

/*-------------------------------------------------------------------
 * wrappers for the GdkDragSurface
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int _wrap_gdk_drag_surface_present(NspGdkDragSurface *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_int,s_int, t_end};
  int width, height, ret;
  if ( GetArgs(stack,rhs,opt,T,&width, &height) == FAIL) return RET_BUG;
    ret =gdk_drag_surface_present(GDK_DRAG_SURFACE(self->obj),width,height);
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static NspMethods gdkdragsurface_methods[] = {
  {"present",(nsp_method *) _wrap_gdk_drag_surface_present},
  { NULL, NULL}
};

static NspMethods *gdkdragsurface_get_methods(void) { return gdkdragsurface_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gdkdragsurface_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGdkPaintable ----------- */


#define  NspGdkPaintable_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gdkpaintable.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGdkPaintable inherits from GObject 
 */

int nsp_type_gdkpaintable_id=0;
NspTypeGdkPaintable *nsp_type_gdkpaintable=NULL;

/*
 * Type object for NspGdkPaintable 
 * all the instance of NspTypeGdkPaintable share the same id. 
 * nsp_type_gdkpaintable: is an instance of NspTypeGdkPaintable 
 *    used for objects of NspGdkPaintable type (i.e built with new_gdkpaintable) 
 * other instances are used for derived classes 
 */
NspTypeGdkPaintable *new_type_gdkpaintable(type_mode mode)
{
  NspTypeGdkPaintable *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gdkpaintable != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gdkpaintable;
    }
  if (( type =  malloc(sizeof(NspTypeGObject))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gobject(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gdkpaintable_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gdkpaintable_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gdkpaintable;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gdkpaintable */ 

  top->s_type =  (s_type_func *) nsp_gdkpaintable_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gdkpaintable_type_short_string;
  /* top->create = (create_func*) int_gdkpaintable_create;*/

  /* specific methods for gdkpaintable */

  type->init = (init_func *) init_gdkpaintable;

  /* 
   * NspGdkPaintable interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gdkpaintable_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGdkPaintable called nsp_type_gdkpaintable
       */
      type->id =  nsp_type_gdkpaintable_id = nsp_new_type_id();
      nsp_type_gdkpaintable = type;
      if ( nsp_register_type(nsp_type_gdkpaintable) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gdkpaintable, GDK_TYPE_PAINTABLE);
      return ( mode == T_BASE ) ? type : new_type_gdkpaintable(mode);
    }
  else 
    {
      type->id = nsp_type_gdkpaintable_id;
      return type;
    }
}

/*
 * initialize NspGdkPaintable instances 
 * locally and by calling initializer on parent class 
 */

static int init_gdkpaintable(NspGdkPaintable *Obj,NspTypeGdkPaintable *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGdkPaintable 
 */

NspGdkPaintable *new_gdkpaintable() 
{
  NspGdkPaintable *loc;
  /* type must exists */
  nsp_type_gdkpaintable = new_type_gdkpaintable(T_BASE);
  if ( (loc = malloc(sizeof(NspGdkPaintable)))== NULLGDKPAINTABLE) return loc;
  /* initialize object */
  if ( init_gdkpaintable(loc,nsp_type_gdkpaintable) == FAIL) return NULLGDKPAINTABLE;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGdkPaintable 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gdkpaintable_type_name[]="GdkPaintable";
static char gdkpaintable_short_type_name[]="GdkPaintable";

static char *nsp_gdkpaintable_type_as_string(void)
{
  return(gdkpaintable_type_name);
}

static char *nsp_gdkpaintable_type_short_string(NspObject *v)
{
  return(gdkpaintable_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGdkPaintable objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGdkPaintable   *nsp_gdkpaintable_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_implements (O,nsp_type_gdkpaintable_id)   ) return ((NspGdkPaintable *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gdkpaintable));
  return NULL;
}

int IsGdkPaintableObj(Stack stack, int i)
{
  return nsp_object_implements(NthObj(i),nsp_type_gdkpaintable_id);
}

int IsGdkPaintable(NspObject *O)
{
  return nsp_object_implements(O,nsp_type_gdkpaintable_id);
}

NspGdkPaintable  *GetGdkPaintableCopy(Stack stack, int i)
{
  if (  GetGdkPaintable(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGdkPaintable  *GetGdkPaintable(Stack stack, int i)
{
  NspGdkPaintable *M;
  if (( M = nsp_gdkpaintable_object(NthObj(i))) == NULLGDKPAINTABLE)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGdkPaintable *gdkpaintable_copy(NspGdkPaintable *self)
{
  /* return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gdkpaintable);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gdkpaintable);
}

/*-------------------------------------------------------------------
 * wrappers for the GdkPaintable
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
#line 290 "codegen-4.0/gdk.override"
#line 291 "codegen-4.0/gdk-gen.override"
static int
_wrap_gdk_paintable_compute_concrete_size(NspGObject *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {s_double,s_double,s_double,s_double, t_end};
  double p_specified_width;
  double p_specified_height;
  double p_default_width;
  double p_default_height;
  double p_concrete_width = 0;
  double p_concrete_height = 0;
  CheckLhs(0,2);
  if ( GetArgs(stack,rhs,opt,T,&p_specified_width, &p_specified_height, &p_default_width, &p_default_height) == FAIL) return RET_BUG;
  gdk_paintable_compute_concrete_size((GdkPaintable *) self->obj, p_specified_width, p_specified_height, p_default_width, p_default_height, &p_concrete_width, &p_concrete_height);
  if ( nsp_move_double(stack,1,(double) p_concrete_width) == FAIL) return RET_BUG;
  if ( lhs >= 2 )
    {
    if ( nsp_move_double(stack,2,(double) p_concrete_height) == FAIL) return RET_BUG;
    }
  return Max(lhs,1);
}

#line 5012 "gdk.c"


static int _wrap_gdk_paintable_get_current_image(NspGdkPaintable *self,Stack stack,int rhs,int opt,int lhs)
{
  GdkPaintable *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_paintable_get_current_image(GDK_PAINTABLE(self->obj));
  nsp_type_gdkpaintable = new_type_gdkpaintable(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkpaintable))== NULL) return RET_BUG;
  if (ret != NULL) g_object_unref(ret);
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_paintable_get_flags(NspGdkPaintable *self,Stack stack,int rhs,int opt,int lhs)
{
  guint ret;
  CheckRhs(0,0);
    ret =gdk_paintable_get_flags(GDK_PAINTABLE(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_paintable_get_intrinsic_aspect_ratio(NspGdkPaintable *self,Stack stack,int rhs,int opt,int lhs)
{
  double ret;
  CheckRhs(0,0);
    ret =gdk_paintable_get_intrinsic_aspect_ratio(GDK_PAINTABLE(self->obj));
  if ( nsp_move_double(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_paintable_get_intrinsic_height(NspGdkPaintable *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gdk_paintable_get_intrinsic_height(GDK_PAINTABLE(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_paintable_get_intrinsic_width(NspGdkPaintable *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gdk_paintable_get_intrinsic_width(GDK_PAINTABLE(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_paintable_invalidate_contents(NspGdkPaintable *self,Stack stack,int rhs,int opt,int lhs)
{
  CheckRhs(0,0);
    gdk_paintable_invalidate_contents(GDK_PAINTABLE(self->obj));
  return 0;
}

static int _wrap_gdk_paintable_invalidate_size(NspGdkPaintable *self,Stack stack,int rhs,int opt,int lhs)
{
  CheckRhs(0,0);
    gdk_paintable_invalidate_size(GDK_PAINTABLE(self->obj));
  return 0;
}

static int _wrap_gdk_paintable_snapshot(NspGdkPaintable *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check,s_double,s_double, t_end};
  NspGObject *snapshot;
  double width, height;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gdksnapshot, &snapshot, &width, &height) == FAIL) return RET_BUG;
    gdk_paintable_snapshot(GDK_PAINTABLE(self->obj),GDK_SNAPSHOT(snapshot->obj),width,height);
  return 0;
}

static NspMethods gdkpaintable_methods[] = {
  {"compute_concrete_size",(nsp_method *) _wrap_gdk_paintable_compute_concrete_size},
  {"get_current_image",(nsp_method *) _wrap_gdk_paintable_get_current_image},
  {"get_flags",(nsp_method *) _wrap_gdk_paintable_get_flags},
  {"get_intrinsic_aspect_ratio",(nsp_method *) _wrap_gdk_paintable_get_intrinsic_aspect_ratio},
  {"get_intrinsic_height",(nsp_method *) _wrap_gdk_paintable_get_intrinsic_height},
  {"get_intrinsic_width",(nsp_method *) _wrap_gdk_paintable_get_intrinsic_width},
  {"invalidate_contents",(nsp_method *) _wrap_gdk_paintable_invalidate_contents},
  {"invalidate_size",(nsp_method *) _wrap_gdk_paintable_invalidate_size},
  {"snapshot",(nsp_method *) _wrap_gdk_paintable_snapshot},
  { NULL, NULL}
};

static NspMethods *gdkpaintable_get_methods(void) { return gdkpaintable_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gdkpaintable_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGdkPopup ----------- */


#define  NspGdkPopup_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gdkpopup.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGdkPopup inherits from GObject 
 */

int nsp_type_gdkpopup_id=0;
NspTypeGdkPopup *nsp_type_gdkpopup=NULL;

/*
 * Type object for NspGdkPopup 
 * all the instance of NspTypeGdkPopup share the same id. 
 * nsp_type_gdkpopup: is an instance of NspTypeGdkPopup 
 *    used for objects of NspGdkPopup type (i.e built with new_gdkpopup) 
 * other instances are used for derived classes 
 */
NspTypeGdkPopup *new_type_gdkpopup(type_mode mode)
{
  NspTypeGdkPopup *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gdkpopup != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gdkpopup;
    }
  if (( type =  malloc(sizeof(NspTypeGObject))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gobject(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gdkpopup_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gdkpopup_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gdkpopup;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gdkpopup */ 

  top->s_type =  (s_type_func *) nsp_gdkpopup_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gdkpopup_type_short_string;
  /* top->create = (create_func*) int_gdkpopup_create;*/

  /* specific methods for gdkpopup */

  type->init = (init_func *) init_gdkpopup;

  /* 
   * NspGdkPopup interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gdkpopup_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGdkPopup called nsp_type_gdkpopup
       */
      type->id =  nsp_type_gdkpopup_id = nsp_new_type_id();
      nsp_type_gdkpopup = type;
      if ( nsp_register_type(nsp_type_gdkpopup) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gdkpopup, GDK_TYPE_POPUP);
      return ( mode == T_BASE ) ? type : new_type_gdkpopup(mode);
    }
  else 
    {
      type->id = nsp_type_gdkpopup_id;
      return type;
    }
}

/*
 * initialize NspGdkPopup instances 
 * locally and by calling initializer on parent class 
 */

static int init_gdkpopup(NspGdkPopup *Obj,NspTypeGdkPopup *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGdkPopup 
 */

NspGdkPopup *new_gdkpopup() 
{
  NspGdkPopup *loc;
  /* type must exists */
  nsp_type_gdkpopup = new_type_gdkpopup(T_BASE);
  if ( (loc = malloc(sizeof(NspGdkPopup)))== NULLGDKPOPUP) return loc;
  /* initialize object */
  if ( init_gdkpopup(loc,nsp_type_gdkpopup) == FAIL) return NULLGDKPOPUP;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGdkPopup 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gdkpopup_type_name[]="GdkPopup";
static char gdkpopup_short_type_name[]="GdkPopup";

static char *nsp_gdkpopup_type_as_string(void)
{
  return(gdkpopup_type_name);
}

static char *nsp_gdkpopup_type_short_string(NspObject *v)
{
  return(gdkpopup_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGdkPopup objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGdkPopup   *nsp_gdkpopup_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_implements (O,nsp_type_gdkpopup_id)   ) return ((NspGdkPopup *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gdkpopup));
  return NULL;
}

int IsGdkPopupObj(Stack stack, int i)
{
  return nsp_object_implements(NthObj(i),nsp_type_gdkpopup_id);
}

int IsGdkPopup(NspObject *O)
{
  return nsp_object_implements(O,nsp_type_gdkpopup_id);
}

NspGdkPopup  *GetGdkPopupCopy(Stack stack, int i)
{
  if (  GetGdkPopup(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGdkPopup  *GetGdkPopup(Stack stack, int i)
{
  NspGdkPopup *M;
  if (( M = nsp_gdkpopup_object(NthObj(i))) == NULLGDKPOPUP)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGdkPopup *gdkpopup_copy(NspGdkPopup *self)
{
  /* return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gdkpopup);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gdkpopup);
}

/*-------------------------------------------------------------------
 * wrappers for the GdkPopup
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int _wrap_gdk_popup_get_autohide(NspGdkPopup *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gdk_popup_get_autohide(GDK_POPUP(self->obj));
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_popup_get_parent(NspGdkPopup *self,Stack stack,int rhs,int opt,int lhs)
{
  GdkSurface *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_popup_get_parent(GDK_POPUP(self->obj));
  nsp_type_gdksurface = new_type_gdksurface(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdksurface))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_popup_get_position_x(NspGdkPopup *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gdk_popup_get_position_x(GDK_POPUP(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_popup_get_position_y(NspGdkPopup *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gdk_popup_get_position_y(GDK_POPUP(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_popup_get_rect_anchor(NspGdkPopup *self,Stack stack,int rhs,int opt,int lhs)
{
  gint ret;
  CheckRhs(0,0);
    ret =gdk_popup_get_rect_anchor(GDK_POPUP(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_popup_get_surface_anchor(NspGdkPopup *self,Stack stack,int rhs,int opt,int lhs)
{
  gint ret;
  CheckRhs(0,0);
    ret =gdk_popup_get_surface_anchor(GDK_POPUP(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_popup_present(NspGdkPopup *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_int,s_int,obj, t_end};
  int width, height, ret;
  GdkPopupLayout *layout = NULL;
  NspObject *nsp_layout = NULL;
  if ( GetArgs(stack,rhs,opt,T,&width, &height, &nsp_layout) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_layout, GDK_TYPE_POPUP_LAYOUT))
      layout = nspg_boxed_get(nsp_layout, GdkPopupLayout);
  else {
      Scierror( "Error: layout should be a GdkPopupLayout\n");
      return RET_BUG;
  }
    ret =gdk_popup_present(GDK_POPUP(self->obj),width,height,layout);
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static NspMethods gdkpopup_methods[] = {
  {"get_autohide",(nsp_method *) _wrap_gdk_popup_get_autohide},
  {"get_parent",(nsp_method *) _wrap_gdk_popup_get_parent},
  {"get_position_x",(nsp_method *) _wrap_gdk_popup_get_position_x},
  {"get_position_y",(nsp_method *) _wrap_gdk_popup_get_position_y},
  {"get_rect_anchor",(nsp_method *) _wrap_gdk_popup_get_rect_anchor},
  {"get_surface_anchor",(nsp_method *) _wrap_gdk_popup_get_surface_anchor},
  {"present",(nsp_method *) _wrap_gdk_popup_present},
  { NULL, NULL}
};

static NspMethods *gdkpopup_get_methods(void) { return gdkpopup_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gdkpopup_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGdkToplevel ----------- */


#define  NspGdkToplevel_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gdktoplevel.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGdkToplevel inherits from GObject 
 */

int nsp_type_gdktoplevel_id=0;
NspTypeGdkToplevel *nsp_type_gdktoplevel=NULL;

/*
 * Type object for NspGdkToplevel 
 * all the instance of NspTypeGdkToplevel share the same id. 
 * nsp_type_gdktoplevel: is an instance of NspTypeGdkToplevel 
 *    used for objects of NspGdkToplevel type (i.e built with new_gdktoplevel) 
 * other instances are used for derived classes 
 */
NspTypeGdkToplevel *new_type_gdktoplevel(type_mode mode)
{
  NspTypeGdkToplevel *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gdktoplevel != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gdktoplevel;
    }
  if (( type =  malloc(sizeof(NspTypeGObject))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gobject(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gdktoplevel_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gdktoplevel_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gdktoplevel;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gdktoplevel */ 

  top->s_type =  (s_type_func *) nsp_gdktoplevel_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gdktoplevel_type_short_string;
  /* top->create = (create_func*) int_gdktoplevel_create;*/

  /* specific methods for gdktoplevel */

  type->init = (init_func *) init_gdktoplevel;

  /* 
   * NspGdkToplevel interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gdktoplevel_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGdkToplevel called nsp_type_gdktoplevel
       */
      type->id =  nsp_type_gdktoplevel_id = nsp_new_type_id();
      nsp_type_gdktoplevel = type;
      if ( nsp_register_type(nsp_type_gdktoplevel) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gdktoplevel, GDK_TYPE_TOPLEVEL);
      return ( mode == T_BASE ) ? type : new_type_gdktoplevel(mode);
    }
  else 
    {
      type->id = nsp_type_gdktoplevel_id;
      return type;
    }
}

/*
 * initialize NspGdkToplevel instances 
 * locally and by calling initializer on parent class 
 */

static int init_gdktoplevel(NspGdkToplevel *Obj,NspTypeGdkToplevel *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGdkToplevel 
 */

NspGdkToplevel *new_gdktoplevel() 
{
  NspGdkToplevel *loc;
  /* type must exists */
  nsp_type_gdktoplevel = new_type_gdktoplevel(T_BASE);
  if ( (loc = malloc(sizeof(NspGdkToplevel)))== NULLGDKTOPLEVEL) return loc;
  /* initialize object */
  if ( init_gdktoplevel(loc,nsp_type_gdktoplevel) == FAIL) return NULLGDKTOPLEVEL;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGdkToplevel 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gdktoplevel_type_name[]="GdkToplevel";
static char gdktoplevel_short_type_name[]="GdkToplevel";

static char *nsp_gdktoplevel_type_as_string(void)
{
  return(gdktoplevel_type_name);
}

static char *nsp_gdktoplevel_type_short_string(NspObject *v)
{
  return(gdktoplevel_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGdkToplevel objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGdkToplevel   *nsp_gdktoplevel_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_implements (O,nsp_type_gdktoplevel_id)   ) return ((NspGdkToplevel *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gdktoplevel));
  return NULL;
}

int IsGdkToplevelObj(Stack stack, int i)
{
  return nsp_object_implements(NthObj(i),nsp_type_gdktoplevel_id);
}

int IsGdkToplevel(NspObject *O)
{
  return nsp_object_implements(O,nsp_type_gdktoplevel_id);
}

NspGdkToplevel  *GetGdkToplevelCopy(Stack stack, int i)
{
  if (  GetGdkToplevel(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGdkToplevel  *GetGdkToplevel(Stack stack, int i)
{
  NspGdkToplevel *M;
  if (( M = nsp_gdktoplevel_object(NthObj(i))) == NULLGDKTOPLEVEL)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGdkToplevel *gdktoplevel_copy(NspGdkToplevel *self)
{
  /* return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gdktoplevel);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gdktoplevel);
}

/*-------------------------------------------------------------------
 * wrappers for the GdkToplevel
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int _wrap_gdk_toplevel_begin_move(NspGdkToplevel *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check,s_int,s_double,s_double,s_int, t_end};
  NspGObject *device;
  int button;
  double x, y;
  gulong timestamp;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gdkdevice, &device, &button, &x, &y, &timestamp) == FAIL) return RET_BUG;
    gdk_toplevel_begin_move(GDK_TOPLEVEL(self->obj),GDK_DEVICE(device->obj),button,x,y,timestamp);
  return 0;
}

static int _wrap_gdk_toplevel_begin_resize(NspGdkToplevel *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj,obj_check,s_int,s_double,s_double,s_int, t_end};
  GdkSurfaceEdge edge;
  NspObject *nsp_edge = NULL;
  NspGObject *device;
  int button;
  double x, y;
  gulong timestamp;
  if ( GetArgs(stack,rhs,opt,T,&nsp_edge, &nsp_type_gdkdevice, &device, &button, &x, &y, &timestamp) == FAIL) return RET_BUG;
  if (nspg_enum_get_value(GDK_TYPE_SURFACE_EDGE, nsp_edge, &edge)== FAIL)
      return RET_BUG;
    gdk_toplevel_begin_resize(GDK_TOPLEVEL(self->obj),edge,GDK_DEVICE(device->obj),button,x,y,timestamp);
  return 0;
}

static int _wrap_gdk_toplevel_focus(NspGdkToplevel *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_int, t_end};
  gulong timestamp;
  if ( GetArgs(stack,rhs,opt,T,&timestamp) == FAIL) return RET_BUG;
    gdk_toplevel_focus(GDK_TOPLEVEL(self->obj),timestamp);
  return 0;
}

static int _wrap_gdk_toplevel_get_capabilities(NspGdkToplevel *self,Stack stack,int rhs,int opt,int lhs)
{
  guint ret;
  CheckRhs(0,0);
    ret =gdk_toplevel_get_capabilities(GDK_TOPLEVEL(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_toplevel_get_gravity(NspGdkToplevel *self,Stack stack,int rhs,int opt,int lhs)
{
  gint ret;
  CheckRhs(0,0);
    ret =gdk_toplevel_get_gravity(GDK_TOPLEVEL(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_toplevel_get_state(NspGdkToplevel *self,Stack stack,int rhs,int opt,int lhs)
{
  guint ret;
  CheckRhs(0,0);
    ret =gdk_toplevel_get_state(GDK_TOPLEVEL(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_toplevel_lower(NspGdkToplevel *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gdk_toplevel_lower(GDK_TOPLEVEL(self->obj));
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_toplevel_minimize(NspGdkToplevel *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gdk_toplevel_minimize(GDK_TOPLEVEL(self->obj));
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_toplevel_present(NspGdkToplevel *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  GdkToplevelLayout *layout = NULL;
  NspObject *nsp_layout = NULL;
  if ( GetArgs(stack,rhs,opt,T,&nsp_layout) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_layout, GDK_TYPE_TOPLEVEL_LAYOUT))
      layout = nspg_boxed_get(nsp_layout, GdkToplevelLayout);
  else {
      Scierror( "Error: layout should be a GdkToplevelLayout\n");
      return RET_BUG;
  }
    gdk_toplevel_present(GDK_TOPLEVEL(self->obj),layout);
  return 0;
}

static int _wrap_gdk_toplevel_restore_system_shortcuts(NspGdkToplevel *self,Stack stack,int rhs,int opt,int lhs)
{
  CheckRhs(0,0);
    gdk_toplevel_restore_system_shortcuts(GDK_TOPLEVEL(self->obj));
  return 0;
}

static int _wrap_gdk_toplevel_set_decorated(NspGdkToplevel *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_bool, t_end};
  int decorated;
  if ( GetArgs(stack,rhs,opt,T,&decorated) == FAIL) return RET_BUG;
    gdk_toplevel_set_decorated(GDK_TOPLEVEL(self->obj),decorated);
  return 0;
}

static int _wrap_gdk_toplevel_set_deletable(NspGdkToplevel *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_bool, t_end};
  int deletable;
  if ( GetArgs(stack,rhs,opt,T,&deletable) == FAIL) return RET_BUG;
    gdk_toplevel_set_deletable(GDK_TOPLEVEL(self->obj),deletable);
  return 0;
}

static int _wrap_gdk_toplevel_set_gravity(NspGdkToplevel *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  GdkGravity gravity;
  NspObject *nsp_gravity = NULL;
  if ( GetArgs(stack,rhs,opt,T,&nsp_gravity) == FAIL) return RET_BUG;
  if (nspg_enum_get_value(GDK_TYPE_GRAVITY, nsp_gravity, &gravity)== FAIL)
      return RET_BUG;
    gdk_toplevel_set_gravity(GDK_TOPLEVEL(self->obj),gravity);
  return 0;
}

static int _wrap_gdk_toplevel_set_icon_list(NspGdkToplevel *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {list, t_end};
  NspList *nsp_surfaces;
  GList *surfaces;
  if ( GetArgs(stack,rhs,opt,T,&nsp_surfaces) == FAIL) return RET_BUG;
  surfaces=nsp_glist_from_nsplist(stack,nsp_surfaces);
  if (surfaces== NULL) return RET_BUG;
    gdk_toplevel_set_icon_list(GDK_TOPLEVEL(self->obj),surfaces);
  return 0;
}

static int _wrap_gdk_toplevel_set_modal(NspGdkToplevel *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_bool, t_end};
  int modal;
  if ( GetArgs(stack,rhs,opt,T,&modal) == FAIL) return RET_BUG;
    gdk_toplevel_set_modal(GDK_TOPLEVEL(self->obj),modal);
  return 0;
}

static int _wrap_gdk_toplevel_set_startup_id(NspGdkToplevel *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {string, t_end};
  char *startup_id;
  if ( GetArgs(stack,rhs,opt,T,&startup_id) == FAIL) return RET_BUG;
    gdk_toplevel_set_startup_id(GDK_TOPLEVEL(self->obj),startup_id);
  return 0;
}

static int _wrap_gdk_toplevel_set_title(NspGdkToplevel *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {string, t_end};
  char *title;
  if ( GetArgs(stack,rhs,opt,T,&title) == FAIL) return RET_BUG;
    gdk_toplevel_set_title(GDK_TOPLEVEL(self->obj),title);
  return 0;
}

static int _wrap_gdk_toplevel_set_transient_for(NspGdkToplevel *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *parent;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gdksurface, &parent) == FAIL) return RET_BUG;
    gdk_toplevel_set_transient_for(GDK_TOPLEVEL(self->obj),GDK_SURFACE(parent->obj));
  return 0;
}

static int _wrap_gdk_toplevel_supports_edge_constraints(NspGdkToplevel *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gdk_toplevel_supports_edge_constraints(GDK_TOPLEVEL(self->obj));
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_toplevel_titlebar_gesture(NspGdkToplevel *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  GdkTitlebarGesture gesture;
  NspObject *nsp_gesture = NULL;
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_gesture) == FAIL) return RET_BUG;
  if (nspg_enum_get_value(GDK_TYPE_TITLEBAR_GESTURE, nsp_gesture, &gesture)== FAIL)
      return RET_BUG;
    ret =gdk_toplevel_titlebar_gesture(GDK_TOPLEVEL(self->obj),gesture);
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static NspMethods gdktoplevel_methods[] = {
  {"begin_move",(nsp_method *) _wrap_gdk_toplevel_begin_move},
  {"begin_resize",(nsp_method *) _wrap_gdk_toplevel_begin_resize},
  {"focus",(nsp_method *) _wrap_gdk_toplevel_focus},
  {"get_capabilities",(nsp_method *) _wrap_gdk_toplevel_get_capabilities},
  {"get_gravity",(nsp_method *) _wrap_gdk_toplevel_get_gravity},
  {"get_state",(nsp_method *) _wrap_gdk_toplevel_get_state},
  {"lower",(nsp_method *) _wrap_gdk_toplevel_lower},
  {"minimize",(nsp_method *) _wrap_gdk_toplevel_minimize},
  {"present",(nsp_method *) _wrap_gdk_toplevel_present},
  {"restore_system_shortcuts",(nsp_method *) _wrap_gdk_toplevel_restore_system_shortcuts},
  {"set_decorated",(nsp_method *) _wrap_gdk_toplevel_set_decorated},
  {"set_deletable",(nsp_method *) _wrap_gdk_toplevel_set_deletable},
  {"set_gravity",(nsp_method *) _wrap_gdk_toplevel_set_gravity},
  {"set_icon_list",(nsp_method *) _wrap_gdk_toplevel_set_icon_list},
  {"set_modal",(nsp_method *) _wrap_gdk_toplevel_set_modal},
  {"set_startup_id",(nsp_method *) _wrap_gdk_toplevel_set_startup_id},
  {"set_title",(nsp_method *) _wrap_gdk_toplevel_set_title},
  {"set_transient_for",(nsp_method *) _wrap_gdk_toplevel_set_transient_for},
  {"supports_edge_constraints",(nsp_method *) _wrap_gdk_toplevel_supports_edge_constraints},
  {"titlebar_gesture",(nsp_method *) _wrap_gdk_toplevel_titlebar_gesture},
  { NULL, NULL}
};

static NspMethods *gdktoplevel_get_methods(void) { return gdktoplevel_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gdktoplevel_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGdkAppLaunchContext ----------- */


#define  NspGdkAppLaunchContext_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gdkapplaunchcontext.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGdkAppLaunchContext inherits from GAppLaunchContext 
 */

int nsp_type_gdkapplaunchcontext_id=0;
NspTypeGdkAppLaunchContext *nsp_type_gdkapplaunchcontext=NULL;

/*
 * Type object for NspGdkAppLaunchContext 
 * all the instance of NspTypeGdkAppLaunchContext share the same id. 
 * nsp_type_gdkapplaunchcontext: is an instance of NspTypeGdkAppLaunchContext 
 *    used for objects of NspGdkAppLaunchContext type (i.e built with new_gdkapplaunchcontext) 
 * other instances are used for derived classes 
 */
NspTypeGdkAppLaunchContext *new_type_gdkapplaunchcontext(type_mode mode)
{
  NspTypeGdkAppLaunchContext *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gdkapplaunchcontext != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gdkapplaunchcontext;
    }
  if (( type =  malloc(sizeof(NspTypeGAppLaunchContext))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gapplaunchcontext(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gdkapplaunchcontext_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gdkapplaunchcontext_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gdkapplaunchcontext;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gdkapplaunchcontext */ 

  top->s_type =  (s_type_func *) nsp_gdkapplaunchcontext_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gdkapplaunchcontext_type_short_string;
  /* top->create = (create_func*) int_gdkapplaunchcontext_create;*/

  /* specific methods for gdkapplaunchcontext */

  type->init = (init_func *) init_gdkapplaunchcontext;

  /* 
   * NspGdkAppLaunchContext interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gdkapplaunchcontext_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGdkAppLaunchContext called nsp_type_gdkapplaunchcontext
       */
      type->id =  nsp_type_gdkapplaunchcontext_id = nsp_new_type_id();
      nsp_type_gdkapplaunchcontext = type;
      if ( nsp_register_type(nsp_type_gdkapplaunchcontext) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gdkapplaunchcontext, GDK_TYPE_APP_LAUNCH_CONTEXT);
      return ( mode == T_BASE ) ? type : new_type_gdkapplaunchcontext(mode);
    }
  else 
    {
      type->id = nsp_type_gdkapplaunchcontext_id;
      return type;
    }
}

/*
 * initialize NspGdkAppLaunchContext instances 
 * locally and by calling initializer on parent class 
 */

static int init_gdkapplaunchcontext(NspGdkAppLaunchContext *Obj,NspTypeGdkAppLaunchContext *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGdkAppLaunchContext 
 */

NspGdkAppLaunchContext *new_gdkapplaunchcontext() 
{
  NspGdkAppLaunchContext *loc;
  /* type must exists */
  nsp_type_gdkapplaunchcontext = new_type_gdkapplaunchcontext(T_BASE);
  if ( (loc = malloc(sizeof(NspGdkAppLaunchContext)))== NULLGDKAPPLAUNCHCONTEXT) return loc;
  /* initialize object */
  if ( init_gdkapplaunchcontext(loc,nsp_type_gdkapplaunchcontext) == FAIL) return NULLGDKAPPLAUNCHCONTEXT;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGdkAppLaunchContext 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gdkapplaunchcontext_type_name[]="GdkAppLaunchContext";
static char gdkapplaunchcontext_short_type_name[]="GdkAppLaunchContext";

static char *nsp_gdkapplaunchcontext_type_as_string(void)
{
  return(gdkapplaunchcontext_type_name);
}

static char *nsp_gdkapplaunchcontext_type_short_string(NspObject *v)
{
  return(gdkapplaunchcontext_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGdkAppLaunchContext objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGdkAppLaunchContext   *nsp_gdkapplaunchcontext_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gdkapplaunchcontext_id)  == TRUE  ) return ((NspGdkAppLaunchContext *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gdkapplaunchcontext));
  return NULL;
}

int IsGdkAppLaunchContextObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gdkapplaunchcontext_id);
}

int IsGdkAppLaunchContext(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gdkapplaunchcontext_id);
}

NspGdkAppLaunchContext  *GetGdkAppLaunchContextCopy(Stack stack, int i)
{
  if (  GetGdkAppLaunchContext(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGdkAppLaunchContext  *GetGdkAppLaunchContext(Stack stack, int i)
{
  NspGdkAppLaunchContext *M;
  if (( M = nsp_gdkapplaunchcontext_object(NthObj(i))) == NULLGDKAPPLAUNCHCONTEXT)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGdkAppLaunchContext *gdkapplaunchcontext_copy(NspGdkAppLaunchContext *self)
{
  /* return gapplaunchcontext_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gdkapplaunchcontext);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gdkapplaunchcontext);
}

/*-------------------------------------------------------------------
 * wrappers for the GdkAppLaunchContext
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int _wrap_gdk_app_launch_context_get_display(NspGdkAppLaunchContext *self,Stack stack,int rhs,int opt,int lhs)
{
  GdkDisplay *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_app_launch_context_get_display(GDK_APP_LAUNCH_CONTEXT(self->obj));
  nsp_type_gdkdisplay = new_type_gdkdisplay(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkdisplay))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_app_launch_context_set_desktop(NspGdkAppLaunchContext *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_int, t_end};
  int desktop;
  if ( GetArgs(stack,rhs,opt,T,&desktop) == FAIL) return RET_BUG;
    gdk_app_launch_context_set_desktop(GDK_APP_LAUNCH_CONTEXT(self->obj),desktop);
  return 0;
}

static int _wrap_gdk_app_launch_context_set_icon(NspGdkAppLaunchContext *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *icon;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gicon, &icon) == FAIL) return RET_BUG;
    gdk_app_launch_context_set_icon(GDK_APP_LAUNCH_CONTEXT(self->obj),G_ICON(icon->obj));
  return 0;
}

static int _wrap_gdk_app_launch_context_set_icon_name(NspGdkAppLaunchContext *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {string, t_end};
  char *icon_name;
  if ( GetArgs(stack,rhs,opt,T,&icon_name) == FAIL) return RET_BUG;
    gdk_app_launch_context_set_icon_name(GDK_APP_LAUNCH_CONTEXT(self->obj),icon_name);
  return 0;
}

static int _wrap_gdk_app_launch_context_set_timestamp(NspGdkAppLaunchContext *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_int, t_end};
  gulong timestamp;
  if ( GetArgs(stack,rhs,opt,T,&timestamp) == FAIL) return RET_BUG;
    gdk_app_launch_context_set_timestamp(GDK_APP_LAUNCH_CONTEXT(self->obj),timestamp);
  return 0;
}

static NspMethods gdkapplaunchcontext_methods[] = {
  {"get_display",(nsp_method *) _wrap_gdk_app_launch_context_get_display},
  {"set_desktop",(nsp_method *) _wrap_gdk_app_launch_context_set_desktop},
  {"set_icon",(nsp_method *) _wrap_gdk_app_launch_context_set_icon},
  {"set_icon_name",(nsp_method *) _wrap_gdk_app_launch_context_set_icon_name},
  {"set_timestamp",(nsp_method *) _wrap_gdk_app_launch_context_set_timestamp},
  { NULL, NULL}
};

static NspMethods *gdkapplaunchcontext_get_methods(void) { return gdkapplaunchcontext_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gdkapplaunchcontext_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGdkCairoContext ----------- */


#define  NspGdkCairoContext_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gdkcairocontext.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGdkCairoContext inherits from GdkDrawContext 
 */

int nsp_type_gdkcairocontext_id=0;
NspTypeGdkCairoContext *nsp_type_gdkcairocontext=NULL;

/*
 * Type object for NspGdkCairoContext 
 * all the instance of NspTypeGdkCairoContext share the same id. 
 * nsp_type_gdkcairocontext: is an instance of NspTypeGdkCairoContext 
 *    used for objects of NspGdkCairoContext type (i.e built with new_gdkcairocontext) 
 * other instances are used for derived classes 
 */
NspTypeGdkCairoContext *new_type_gdkcairocontext(type_mode mode)
{
  NspTypeGdkCairoContext *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gdkcairocontext != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gdkcairocontext;
    }
  if (( type =  malloc(sizeof(NspTypeGdkDrawContext))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gdkdrawcontext(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gdkcairocontext_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gdkcairocontext_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gdkcairocontext;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gdkcairocontext */ 

  top->s_type =  (s_type_func *) nsp_gdkcairocontext_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gdkcairocontext_type_short_string;
  /* top->create = (create_func*) int_gdkcairocontext_create;*/

  /* specific methods for gdkcairocontext */

  type->init = (init_func *) init_gdkcairocontext;

  /* 
   * NspGdkCairoContext interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gdkcairocontext_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGdkCairoContext called nsp_type_gdkcairocontext
       */
      type->id =  nsp_type_gdkcairocontext_id = nsp_new_type_id();
      nsp_type_gdkcairocontext = type;
      if ( nsp_register_type(nsp_type_gdkcairocontext) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gdkcairocontext, GDK_TYPE_CAIRO_CONTEXT);
      return ( mode == T_BASE ) ? type : new_type_gdkcairocontext(mode);
    }
  else 
    {
      type->id = nsp_type_gdkcairocontext_id;
      return type;
    }
}

/*
 * initialize NspGdkCairoContext instances 
 * locally and by calling initializer on parent class 
 */

static int init_gdkcairocontext(NspGdkCairoContext *Obj,NspTypeGdkCairoContext *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGdkCairoContext 
 */

NspGdkCairoContext *new_gdkcairocontext() 
{
  NspGdkCairoContext *loc;
  /* type must exists */
  nsp_type_gdkcairocontext = new_type_gdkcairocontext(T_BASE);
  if ( (loc = malloc(sizeof(NspGdkCairoContext)))== NULLGDKCAIROCONTEXT) return loc;
  /* initialize object */
  if ( init_gdkcairocontext(loc,nsp_type_gdkcairocontext) == FAIL) return NULLGDKCAIROCONTEXT;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGdkCairoContext 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gdkcairocontext_type_name[]="GdkCairoContext";
static char gdkcairocontext_short_type_name[]="GdkCairoContext";

static char *nsp_gdkcairocontext_type_as_string(void)
{
  return(gdkcairocontext_type_name);
}

static char *nsp_gdkcairocontext_type_short_string(NspObject *v)
{
  return(gdkcairocontext_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGdkCairoContext objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGdkCairoContext   *nsp_gdkcairocontext_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gdkcairocontext_id)  == TRUE  ) return ((NspGdkCairoContext *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gdkcairocontext));
  return NULL;
}

int IsGdkCairoContextObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gdkcairocontext_id);
}

int IsGdkCairoContext(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gdkcairocontext_id);
}

NspGdkCairoContext  *GetGdkCairoContextCopy(Stack stack, int i)
{
  if (  GetGdkCairoContext(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGdkCairoContext  *GetGdkCairoContext(Stack stack, int i)
{
  NspGdkCairoContext *M;
  if (( M = nsp_gdkcairocontext_object(NthObj(i))) == NULLGDKCAIROCONTEXT)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGdkCairoContext *gdkcairocontext_copy(NspGdkCairoContext *self)
{
  /* return gdkdrawcontext_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gdkcairocontext);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gdkcairocontext);
}

/*-------------------------------------------------------------------
 * wrappers for the GdkCairoContext
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int _wrap_gdk_cairo_context_cairo_create(NspGdkCairoContext *self,Stack stack,int rhs,int opt,int lhs)
{
  cairo_t *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_cairo_context_cairo_create(GDK_CAIRO_CONTEXT(self->obj));
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,CAIRO_GOBJECT_TYPE_CONTEXT, ret, FALSE, TRUE,
                                             (NspTypeBase *) nsp_type_cairo_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static NspMethods gdkcairocontext_methods[] = {
  {"cairo_create",(nsp_method *) _wrap_gdk_cairo_context_cairo_create},
  { NULL, NULL}
};

static NspMethods *gdkcairocontext_get_methods(void) { return gdkcairocontext_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gdkcairocontext_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGdkCicpParams ----------- */


#define  NspGdkCicpParams_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gdkcicpparams.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGdkCicpParams inherits from GObject 
 */

int nsp_type_gdkcicpparams_id=0;
NspTypeGdkCicpParams *nsp_type_gdkcicpparams=NULL;

/*
 * Type object for NspGdkCicpParams 
 * all the instance of NspTypeGdkCicpParams share the same id. 
 * nsp_type_gdkcicpparams: is an instance of NspTypeGdkCicpParams 
 *    used for objects of NspGdkCicpParams type (i.e built with new_gdkcicpparams) 
 * other instances are used for derived classes 
 */
NspTypeGdkCicpParams *new_type_gdkcicpparams(type_mode mode)
{
  NspTypeGdkCicpParams *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gdkcicpparams != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gdkcicpparams;
    }
  if (( type =  malloc(sizeof(NspTypeGObject))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gobject(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gdkcicpparams_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gdkcicpparams_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gdkcicpparams;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gdkcicpparams */ 

  top->s_type =  (s_type_func *) nsp_gdkcicpparams_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gdkcicpparams_type_short_string;
  /* top->create = (create_func*) int_gdkcicpparams_create;*/

  /* specific methods for gdkcicpparams */

  type->init = (init_func *) init_gdkcicpparams;

  /* 
   * NspGdkCicpParams interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gdkcicpparams_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGdkCicpParams called nsp_type_gdkcicpparams
       */
      type->id =  nsp_type_gdkcicpparams_id = nsp_new_type_id();
      nsp_type_gdkcicpparams = type;
      if ( nsp_register_type(nsp_type_gdkcicpparams) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gdkcicpparams, GDK_TYPE_CICP_PARAMS);
      return ( mode == T_BASE ) ? type : new_type_gdkcicpparams(mode);
    }
  else 
    {
      type->id = nsp_type_gdkcicpparams_id;
      return type;
    }
}

/*
 * initialize NspGdkCicpParams instances 
 * locally and by calling initializer on parent class 
 */

static int init_gdkcicpparams(NspGdkCicpParams *Obj,NspTypeGdkCicpParams *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGdkCicpParams 
 */

NspGdkCicpParams *new_gdkcicpparams() 
{
  NspGdkCicpParams *loc;
  /* type must exists */
  nsp_type_gdkcicpparams = new_type_gdkcicpparams(T_BASE);
  if ( (loc = malloc(sizeof(NspGdkCicpParams)))== NULLGDKCICPPARAMS) return loc;
  /* initialize object */
  if ( init_gdkcicpparams(loc,nsp_type_gdkcicpparams) == FAIL) return NULLGDKCICPPARAMS;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGdkCicpParams 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gdkcicpparams_type_name[]="GdkCicpParams";
static char gdkcicpparams_short_type_name[]="GdkCicpParams";

static char *nsp_gdkcicpparams_type_as_string(void)
{
  return(gdkcicpparams_type_name);
}

static char *nsp_gdkcicpparams_type_short_string(NspObject *v)
{
  return(gdkcicpparams_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGdkCicpParams objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGdkCicpParams   *nsp_gdkcicpparams_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gdkcicpparams_id)  == TRUE  ) return ((NspGdkCicpParams *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gdkcicpparams));
  return NULL;
}

int IsGdkCicpParamsObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gdkcicpparams_id);
}

int IsGdkCicpParams(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gdkcicpparams_id);
}

NspGdkCicpParams  *GetGdkCicpParamsCopy(Stack stack, int i)
{
  if (  GetGdkCicpParams(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGdkCicpParams  *GetGdkCicpParams(Stack stack, int i)
{
  NspGdkCicpParams *M;
  if (( M = nsp_gdkcicpparams_object(NthObj(i))) == NULLGDKCICPPARAMS)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGdkCicpParams *gdkcicpparams_copy(NspGdkCicpParams *self)
{
  /* return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gdkcicpparams);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gdkcicpparams);
}

/*-------------------------------------------------------------------
 * wrappers for the GdkCicpParams
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int
_wrap_gdk_cicp_params_new (Stack stack, int rhs, int opt, int lhs)
{
  GObject *ret; NspObject *nsp_ret;
  CheckRhs(0,0);
  if ((ret = (GObject *)gdk_cicp_params_new())== NULL) return RET_BUG;

  nsp_type_gdkcicpparams = new_type_gdkcicpparams(T_BASE);
  nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkcicpparams);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_cicp_params_build_color_state(NspGdkCicpParams *self,Stack stack,int rhs,int opt,int lhs)
{
  GError *error = NULL;
  GdkColorState *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_cicp_params_build_color_state(GDK_CICP_PARAMS(self->obj),&error);
  if ( error != NULL ) {
    Scierror("%s: gtk error\n%s\n",NspFname(stack),error->message);
    return RET_BUG;
  }
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GDK_TYPE_COLOR_STATE, ret, FALSE, TRUE,
                                             (NspTypeBase *) nsp_type_gdkcolorstate))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_cicp_params_get_color_primaries(NspGdkCicpParams *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gdk_cicp_params_get_color_primaries(GDK_CICP_PARAMS(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_cicp_params_get_matrix_coefficients(NspGdkCicpParams *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gdk_cicp_params_get_matrix_coefficients(GDK_CICP_PARAMS(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_cicp_params_get_range(NspGdkCicpParams *self,Stack stack,int rhs,int opt,int lhs)
{
  gint ret;
  CheckRhs(0,0);
    ret =gdk_cicp_params_get_range(GDK_CICP_PARAMS(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_cicp_params_get_transfer_function(NspGdkCicpParams *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gdk_cicp_params_get_transfer_function(GDK_CICP_PARAMS(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_cicp_params_set_color_primaries(NspGdkCicpParams *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_int, t_end};
  int color_primaries;
  if ( GetArgs(stack,rhs,opt,T,&color_primaries) == FAIL) return RET_BUG;
    gdk_cicp_params_set_color_primaries(GDK_CICP_PARAMS(self->obj),color_primaries);
  return 0;
}

static int _wrap_gdk_cicp_params_set_matrix_coefficients(NspGdkCicpParams *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_int, t_end};
  int matrix_coefficients;
  if ( GetArgs(stack,rhs,opt,T,&matrix_coefficients) == FAIL) return RET_BUG;
    gdk_cicp_params_set_matrix_coefficients(GDK_CICP_PARAMS(self->obj),matrix_coefficients);
  return 0;
}

static int _wrap_gdk_cicp_params_set_range(NspGdkCicpParams *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  GdkCicpRange range;
  NspObject *nsp_range = NULL;
  if ( GetArgs(stack,rhs,opt,T,&nsp_range) == FAIL) return RET_BUG;
  if (nspg_enum_get_value(GDK_TYPE_CICP_RANGE, nsp_range, &range)== FAIL)
      return RET_BUG;
    gdk_cicp_params_set_range(GDK_CICP_PARAMS(self->obj),range);
  return 0;
}

static int _wrap_gdk_cicp_params_set_transfer_function(NspGdkCicpParams *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_int, t_end};
  int transfer_function;
  if ( GetArgs(stack,rhs,opt,T,&transfer_function) == FAIL) return RET_BUG;
    gdk_cicp_params_set_transfer_function(GDK_CICP_PARAMS(self->obj),transfer_function);
  return 0;
}

static NspMethods gdkcicpparams_methods[] = {
  {"build_color_state",(nsp_method *) _wrap_gdk_cicp_params_build_color_state},
  {"get_color_primaries",(nsp_method *) _wrap_gdk_cicp_params_get_color_primaries},
  {"get_matrix_coefficients",(nsp_method *) _wrap_gdk_cicp_params_get_matrix_coefficients},
  {"get_range",(nsp_method *) _wrap_gdk_cicp_params_get_range},
  {"get_transfer_function",(nsp_method *) _wrap_gdk_cicp_params_get_transfer_function},
  {"set_color_primaries",(nsp_method *) _wrap_gdk_cicp_params_set_color_primaries},
  {"set_matrix_coefficients",(nsp_method *) _wrap_gdk_cicp_params_set_matrix_coefficients},
  {"set_range",(nsp_method *) _wrap_gdk_cicp_params_set_range},
  {"set_transfer_function",(nsp_method *) _wrap_gdk_cicp_params_set_transfer_function},
  { NULL, NULL}
};

static NspMethods *gdkcicpparams_get_methods(void) { return gdkcicpparams_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gdkcicpparams_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGdkClipboard ----------- */


#define  NspGdkClipboard_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gdkclipboard.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGdkClipboard inherits from GObject 
 */

int nsp_type_gdkclipboard_id=0;
NspTypeGdkClipboard *nsp_type_gdkclipboard=NULL;

/*
 * Type object for NspGdkClipboard 
 * all the instance of NspTypeGdkClipboard share the same id. 
 * nsp_type_gdkclipboard: is an instance of NspTypeGdkClipboard 
 *    used for objects of NspGdkClipboard type (i.e built with new_gdkclipboard) 
 * other instances are used for derived classes 
 */
NspTypeGdkClipboard *new_type_gdkclipboard(type_mode mode)
{
  NspTypeGdkClipboard *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gdkclipboard != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gdkclipboard;
    }
  if (( type =  malloc(sizeof(NspTypeGObject))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gobject(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gdkclipboard_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gdkclipboard_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gdkclipboard;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gdkclipboard */ 

  top->s_type =  (s_type_func *) nsp_gdkclipboard_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gdkclipboard_type_short_string;
  /* top->create = (create_func*) int_gdkclipboard_create;*/

  /* specific methods for gdkclipboard */

  type->init = (init_func *) init_gdkclipboard;

  /* 
   * NspGdkClipboard interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gdkclipboard_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGdkClipboard called nsp_type_gdkclipboard
       */
      type->id =  nsp_type_gdkclipboard_id = nsp_new_type_id();
      nsp_type_gdkclipboard = type;
      if ( nsp_register_type(nsp_type_gdkclipboard) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gdkclipboard, GDK_TYPE_CLIPBOARD);
      return ( mode == T_BASE ) ? type : new_type_gdkclipboard(mode);
    }
  else 
    {
      type->id = nsp_type_gdkclipboard_id;
      return type;
    }
}

/*
 * initialize NspGdkClipboard instances 
 * locally and by calling initializer on parent class 
 */

static int init_gdkclipboard(NspGdkClipboard *Obj,NspTypeGdkClipboard *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGdkClipboard 
 */

NspGdkClipboard *new_gdkclipboard() 
{
  NspGdkClipboard *loc;
  /* type must exists */
  nsp_type_gdkclipboard = new_type_gdkclipboard(T_BASE);
  if ( (loc = malloc(sizeof(NspGdkClipboard)))== NULLGDKCLIPBOARD) return loc;
  /* initialize object */
  if ( init_gdkclipboard(loc,nsp_type_gdkclipboard) == FAIL) return NULLGDKCLIPBOARD;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGdkClipboard 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gdkclipboard_type_name[]="GdkClipboard";
static char gdkclipboard_short_type_name[]="GdkClipboard";

static char *nsp_gdkclipboard_type_as_string(void)
{
  return(gdkclipboard_type_name);
}

static char *nsp_gdkclipboard_type_short_string(NspObject *v)
{
  return(gdkclipboard_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGdkClipboard objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGdkClipboard   *nsp_gdkclipboard_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gdkclipboard_id)  == TRUE  ) return ((NspGdkClipboard *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gdkclipboard));
  return NULL;
}

int IsGdkClipboardObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gdkclipboard_id);
}

int IsGdkClipboard(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gdkclipboard_id);
}

NspGdkClipboard  *GetGdkClipboardCopy(Stack stack, int i)
{
  if (  GetGdkClipboard(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGdkClipboard  *GetGdkClipboard(Stack stack, int i)
{
  NspGdkClipboard *M;
  if (( M = nsp_gdkclipboard_object(NthObj(i))) == NULLGDKCLIPBOARD)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGdkClipboard *gdkclipboard_copy(NspGdkClipboard *self)
{
  /* return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gdkclipboard);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gdkclipboard);
}

/*-------------------------------------------------------------------
 * wrappers for the GdkClipboard
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int _wrap_gdk_clipboard_get_content(NspGdkClipboard *self,Stack stack,int rhs,int opt,int lhs)
{
  GdkContentProvider *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_clipboard_get_content(GDK_CLIPBOARD(self->obj));
  nsp_type_gdkcontentprovider = new_type_gdkcontentprovider(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkcontentprovider))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_clipboard_get_display(NspGdkClipboard *self,Stack stack,int rhs,int opt,int lhs)
{
  GdkDisplay *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_clipboard_get_display(GDK_CLIPBOARD(self->obj));
  nsp_type_gdkdisplay = new_type_gdkdisplay(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkdisplay))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_clipboard_get_formats(NspGdkClipboard *self,Stack stack,int rhs,int opt,int lhs)
{
  GdkContentFormats *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_clipboard_get_formats(GDK_CLIPBOARD(self->obj));
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GDK_TYPE_CONTENT_FORMATS, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_gdkcontentformats))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_clipboard_is_local(NspGdkClipboard *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gdk_clipboard_is_local(GDK_CLIPBOARD(self->obj));
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

#line 6 "codegen-4.0/gdk.override"
#line 7 "codegen-4.0/gdk-gen.override"
static int
_wrap_gdk_clipboard_read_finish(NspGObject *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check, t_end};
  NspObject *nsp_o = NULL;
  NspGObject *p_result;
  const char* p_out_mime_type = NULL;
  GError *error = NULL;
  GInputStream* ret;
  CheckLhs(0,2);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gasyncresult, &p_result) == FAIL) return RET_BUG;
  ret = gdk_clipboard_read_finish((GdkClipboard *) self->obj, (GAsyncResult *) p_result->obj, &p_out_mime_type, &error);
  if ( error != NULL )
    {
      Scierror("%%s: %%s\n",NspFname(stack),error->message);
      g_error_free(error);
      return RET_BUG;
    }
  nsp_type_ginputstream = new_type_ginputstream(T_BASE);
  if ( ret == NULL )
    { if ((nsp_o = (NspObject *) nsp_none_create(NVOID,NULL)) == NULL) return RET_BUG;}
  else if ((nsp_o = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *) ret,(NspTypeBase *) nsp_type_ginputstream)) == NULL) return RET_BUG;
  if ( ret != NULL) g_object_unref(ret);
  MoveObj(stack,1,nsp_o);
  if ( lhs >= 2 )
    {
    if ( nsp_move_string(stack,2,(p_out_mime_type != NULL) ? p_out_mime_type : "",-1) == FAIL) return RET_BUG;
    }
  return Max(lhs,1);
}

#line 6886 "gdk.c"


static int _wrap_gdk_clipboard_read_text_finish(NspGdkClipboard *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *result;
  GError *error = NULL;
  gchar *ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gasyncresult, &result) == FAIL) return RET_BUG;
    ret =gdk_clipboard_read_text_finish(GDK_CLIPBOARD(self->obj),G_ASYNC_RESULT(result->obj),&error);
  if ( error != NULL ) {
    Scierror("%s: gtk error\n%s\n",NspFname(stack),error->message);
    return RET_BUG;
  }
  if ( nsp_move_string(stack,1,(ret) ? ret: "",-1)== FAIL) return RET_BUG;
  g_free(ret);
  return 1;
}

static int _wrap_gdk_clipboard_read_texture_finish(NspGdkClipboard *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *result;
  GError *error = NULL;
  GdkTexture *ret;
  NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gasyncresult, &result) == FAIL) return RET_BUG;
    ret =gdk_clipboard_read_texture_finish(GDK_CLIPBOARD(self->obj),G_ASYNC_RESULT(result->obj),&error);
  if ( error != NULL ) {
    Scierror("%s: gtk error\n%s\n",NspFname(stack),error->message);
    return RET_BUG;
  }
  nsp_type_gdktexture = new_type_gdktexture(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdktexture))== NULL) return RET_BUG;
  if (ret != NULL) g_object_unref(ret);
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_clipboard_set_content(NspGdkClipboard *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *provider;
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gdkcontentprovider, &provider) == FAIL) return RET_BUG;
    ret =gdk_clipboard_set_content(GDK_CLIPBOARD(self->obj),GDK_CONTENT_PROVIDER(provider->obj));
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_clipboard_set_text(NspGdkClipboard *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {string, t_end};
  char *text;
  if ( GetArgs(stack,rhs,opt,T,&text) == FAIL) return RET_BUG;
    gdk_clipboard_set_text(GDK_CLIPBOARD(self->obj),text);
  return 0;
}

static int _wrap_gdk_clipboard_set_texture(NspGdkClipboard *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *texture;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gdktexture, &texture) == FAIL) return RET_BUG;
    gdk_clipboard_set_texture(GDK_CLIPBOARD(self->obj),GDK_TEXTURE(texture->obj));
  return 0;
}

static int _wrap_gdk_clipboard_store_finish(NspGdkClipboard *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *result;
  GError *error = NULL;
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gasyncresult, &result) == FAIL) return RET_BUG;
    ret =gdk_clipboard_store_finish(GDK_CLIPBOARD(self->obj),G_ASYNC_RESULT(result->obj),&error);
  if ( error != NULL ) {
    Scierror("%s: gtk error\n%s\n",NspFname(stack),error->message);
    return RET_BUG;
  }
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static NspMethods gdkclipboard_methods[] = {
  {"get_content",(nsp_method *) _wrap_gdk_clipboard_get_content},
  {"get_display",(nsp_method *) _wrap_gdk_clipboard_get_display},
  {"get_formats",(nsp_method *) _wrap_gdk_clipboard_get_formats},
  {"is_local",(nsp_method *) _wrap_gdk_clipboard_is_local},
  {"read_finish",(nsp_method *) _wrap_gdk_clipboard_read_finish},
  {"read_text_finish",(nsp_method *) _wrap_gdk_clipboard_read_text_finish},
  {"read_texture_finish",(nsp_method *) _wrap_gdk_clipboard_read_texture_finish},
  {"set_content",(nsp_method *) _wrap_gdk_clipboard_set_content},
  {"set_text",(nsp_method *) _wrap_gdk_clipboard_set_text},
  {"set_texture",(nsp_method *) _wrap_gdk_clipboard_set_texture},
  {"store_finish",(nsp_method *) _wrap_gdk_clipboard_store_finish},
  { NULL, NULL}
};

static NspMethods *gdkclipboard_get_methods(void) { return gdkclipboard_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gdkclipboard_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGdkContentDeserializer ----------- */


#define  NspGdkContentDeserializer_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gdkcontentdeserializer.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGdkContentDeserializer inherits from GObject 
 * and implements GAsyncResult
 */

int nsp_type_gdkcontentdeserializer_id=0;
NspTypeGdkContentDeserializer *nsp_type_gdkcontentdeserializer=NULL;

/*
 * Type object for NspGdkContentDeserializer 
 * all the instance of NspTypeGdkContentDeserializer share the same id. 
 * nsp_type_gdkcontentdeserializer: is an instance of NspTypeGdkContentDeserializer 
 *    used for objects of NspGdkContentDeserializer type (i.e built with new_gdkcontentdeserializer) 
 * other instances are used for derived classes 
 */
NspTypeGdkContentDeserializer *new_type_gdkcontentdeserializer(type_mode mode)
{
  NspTypeGAsyncResult *t_gasyncresult;
  NspTypeGdkContentDeserializer *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gdkcontentdeserializer != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gdkcontentdeserializer;
    }
  if (( type =  malloc(sizeof(NspTypeGObject))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gobject(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gdkcontentdeserializer_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gdkcontentdeserializer_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gdkcontentdeserializer;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gdkcontentdeserializer */ 

  top->s_type =  (s_type_func *) nsp_gdkcontentdeserializer_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gdkcontentdeserializer_type_short_string;
  /* top->create = (create_func*) int_gdkcontentdeserializer_create;*/

  /* specific methods for gdkcontentdeserializer */

  type->init = (init_func *) init_gdkcontentdeserializer;

  /* 
   * NspGdkContentDeserializer interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  t_gasyncresult = new_type_gasyncresult(T_DERIVED);
  type->interface = (NspTypeBase * ) t_gasyncresult;
  if ( nsp_type_gdkcontentdeserializer_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGdkContentDeserializer called nsp_type_gdkcontentdeserializer
       */
      type->id =  nsp_type_gdkcontentdeserializer_id = nsp_new_type_id();
      nsp_type_gdkcontentdeserializer = type;
      if ( nsp_register_type(nsp_type_gdkcontentdeserializer) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gdkcontentdeserializer, GDK_TYPE_CONTENT_DESERIALIZER);
      return ( mode == T_BASE ) ? type : new_type_gdkcontentdeserializer(mode);
    }
  else 
    {
      type->id = nsp_type_gdkcontentdeserializer_id;
      return type;
    }
}

/*
 * initialize NspGdkContentDeserializer instances 
 * locally and by calling initializer on parent class 
 */

static int init_gdkcontentdeserializer(NspGdkContentDeserializer *Obj,NspTypeGdkContentDeserializer *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGdkContentDeserializer 
 */

NspGdkContentDeserializer *new_gdkcontentdeserializer() 
{
  NspGdkContentDeserializer *loc;
  /* type must exists */
  nsp_type_gdkcontentdeserializer = new_type_gdkcontentdeserializer(T_BASE);
  if ( (loc = malloc(sizeof(NspGdkContentDeserializer)))== NULLGDKCONTENTDESERIALIZER) return loc;
  /* initialize object */
  if ( init_gdkcontentdeserializer(loc,nsp_type_gdkcontentdeserializer) == FAIL) return NULLGDKCONTENTDESERIALIZER;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGdkContentDeserializer 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gdkcontentdeserializer_type_name[]="GdkContentDeserializer";
static char gdkcontentdeserializer_short_type_name[]="GdkContentDeserializer";

static char *nsp_gdkcontentdeserializer_type_as_string(void)
{
  return(gdkcontentdeserializer_type_name);
}

static char *nsp_gdkcontentdeserializer_type_short_string(NspObject *v)
{
  return(gdkcontentdeserializer_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGdkContentDeserializer objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGdkContentDeserializer   *nsp_gdkcontentdeserializer_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gdkcontentdeserializer_id)  == TRUE  ) return ((NspGdkContentDeserializer *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gdkcontentdeserializer));
  return NULL;
}

int IsGdkContentDeserializerObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gdkcontentdeserializer_id);
}

int IsGdkContentDeserializer(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gdkcontentdeserializer_id);
}

NspGdkContentDeserializer  *GetGdkContentDeserializerCopy(Stack stack, int i)
{
  if (  GetGdkContentDeserializer(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGdkContentDeserializer  *GetGdkContentDeserializer(Stack stack, int i)
{
  NspGdkContentDeserializer *M;
  if (( M = nsp_gdkcontentdeserializer_object(NthObj(i))) == NULLGDKCONTENTDESERIALIZER)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGdkContentDeserializer *gdkcontentdeserializer_copy(NspGdkContentDeserializer *self)
{
  /* return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gdkcontentdeserializer);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gdkcontentdeserializer);
}

/*-------------------------------------------------------------------
 * wrappers for the GdkContentDeserializer
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int _wrap_gdk_content_deserializer_get_cancellable(NspGdkContentDeserializer *self,Stack stack,int rhs,int opt,int lhs)
{
  GCancellable *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_content_deserializer_get_cancellable(GDK_CONTENT_DESERIALIZER(self->obj));
  nsp_type_gcancellable = new_type_gcancellable(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gcancellable))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_content_deserializer_get_gtype(NspGdkContentDeserializer *self,Stack stack,int rhs,int opt,int lhs)
{
  GType ret;
  CheckRhs(0,0);
    ret =gdk_content_deserializer_get_gtype(GDK_CONTENT_DESERIALIZER(self->obj));
  return nspg_type_wrapper_new(ret);
}

static int _wrap_gdk_content_deserializer_get_input_stream(NspGdkContentDeserializer *self,Stack stack,int rhs,int opt,int lhs)
{
  GInputStream *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_content_deserializer_get_input_stream(GDK_CONTENT_DESERIALIZER(self->obj));
  nsp_type_ginputstream = new_type_ginputstream(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_ginputstream))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_content_deserializer_get_mime_type(NspGdkContentDeserializer *self,Stack stack,int rhs,int opt,int lhs)
{
  const gchar *ret;
  CheckRhs(0,0);
    ret =gdk_content_deserializer_get_mime_type(GDK_CONTENT_DESERIALIZER(self->obj));
  if ( nsp_move_string(stack,1,(ret) ? ret: "",-1)== FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_content_deserializer_get_priority(NspGdkContentDeserializer *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gdk_content_deserializer_get_priority(GDK_CONTENT_DESERIALIZER(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_content_deserializer_return_error(NspGdkContentDeserializer *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  GError *error = NULL;
  NspObject *nsp_error = NULL;
  if ( GetArgs(stack,rhs,opt,T,&nsp_error) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_error, G_TYPE_ERROR))
      error = nspg_boxed_get(nsp_error, GError);
  else {
      Scierror( "Error: error should be a GError\n");
      return RET_BUG;
  }
    gdk_content_deserializer_return_error(GDK_CONTENT_DESERIALIZER(self->obj),error);
  return 0;
}

static int _wrap_gdk_content_deserializer_return_success(NspGdkContentDeserializer *self,Stack stack,int rhs,int opt,int lhs)
{
  CheckRhs(0,0);
    gdk_content_deserializer_return_success(GDK_CONTENT_DESERIALIZER(self->obj));
  return 0;
}

static NspMethods gdkcontentdeserializer_methods[] = {
  {"get_cancellable",(nsp_method *) _wrap_gdk_content_deserializer_get_cancellable},
  {"get_gtype",(nsp_method *) _wrap_gdk_content_deserializer_get_gtype},
  {"get_input_stream",(nsp_method *) _wrap_gdk_content_deserializer_get_input_stream},
  {"get_mime_type",(nsp_method *) _wrap_gdk_content_deserializer_get_mime_type},
  {"get_priority",(nsp_method *) _wrap_gdk_content_deserializer_get_priority},
  {"return_error",(nsp_method *) _wrap_gdk_content_deserializer_return_error},
  {"return_success",(nsp_method *) _wrap_gdk_content_deserializer_return_success},
  { NULL, NULL}
};

static NspMethods *gdkcontentdeserializer_get_methods(void) { return gdkcontentdeserializer_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gdkcontentdeserializer_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGdkContentProvider ----------- */


#define  NspGdkContentProvider_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gdkcontentprovider.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGdkContentProvider inherits from GObject 
 */

int nsp_type_gdkcontentprovider_id=0;
NspTypeGdkContentProvider *nsp_type_gdkcontentprovider=NULL;

/*
 * Type object for NspGdkContentProvider 
 * all the instance of NspTypeGdkContentProvider share the same id. 
 * nsp_type_gdkcontentprovider: is an instance of NspTypeGdkContentProvider 
 *    used for objects of NspGdkContentProvider type (i.e built with new_gdkcontentprovider) 
 * other instances are used for derived classes 
 */
NspTypeGdkContentProvider *new_type_gdkcontentprovider(type_mode mode)
{
  NspTypeGdkContentProvider *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gdkcontentprovider != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gdkcontentprovider;
    }
  if (( type =  malloc(sizeof(NspTypeGObject))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gobject(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gdkcontentprovider_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gdkcontentprovider_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gdkcontentprovider;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gdkcontentprovider */ 

  top->s_type =  (s_type_func *) nsp_gdkcontentprovider_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gdkcontentprovider_type_short_string;
  /* top->create = (create_func*) int_gdkcontentprovider_create;*/

  /* specific methods for gdkcontentprovider */

  type->init = (init_func *) init_gdkcontentprovider;

  /* 
   * NspGdkContentProvider interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gdkcontentprovider_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGdkContentProvider called nsp_type_gdkcontentprovider
       */
      type->id =  nsp_type_gdkcontentprovider_id = nsp_new_type_id();
      nsp_type_gdkcontentprovider = type;
      if ( nsp_register_type(nsp_type_gdkcontentprovider) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gdkcontentprovider, GDK_TYPE_CONTENT_PROVIDER);
      return ( mode == T_BASE ) ? type : new_type_gdkcontentprovider(mode);
    }
  else 
    {
      type->id = nsp_type_gdkcontentprovider_id;
      return type;
    }
}

/*
 * initialize NspGdkContentProvider instances 
 * locally and by calling initializer on parent class 
 */

static int init_gdkcontentprovider(NspGdkContentProvider *Obj,NspTypeGdkContentProvider *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGdkContentProvider 
 */

NspGdkContentProvider *new_gdkcontentprovider() 
{
  NspGdkContentProvider *loc;
  /* type must exists */
  nsp_type_gdkcontentprovider = new_type_gdkcontentprovider(T_BASE);
  if ( (loc = malloc(sizeof(NspGdkContentProvider)))== NULLGDKCONTENTPROVIDER) return loc;
  /* initialize object */
  if ( init_gdkcontentprovider(loc,nsp_type_gdkcontentprovider) == FAIL) return NULLGDKCONTENTPROVIDER;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGdkContentProvider 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gdkcontentprovider_type_name[]="GdkContentProvider";
static char gdkcontentprovider_short_type_name[]="GdkContentProvider";

static char *nsp_gdkcontentprovider_type_as_string(void)
{
  return(gdkcontentprovider_type_name);
}

static char *nsp_gdkcontentprovider_type_short_string(NspObject *v)
{
  return(gdkcontentprovider_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGdkContentProvider objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGdkContentProvider   *nsp_gdkcontentprovider_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gdkcontentprovider_id)  == TRUE  ) return ((NspGdkContentProvider *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gdkcontentprovider));
  return NULL;
}

int IsGdkContentProviderObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gdkcontentprovider_id);
}

int IsGdkContentProvider(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gdkcontentprovider_id);
}

NspGdkContentProvider  *GetGdkContentProviderCopy(Stack stack, int i)
{
  if (  GetGdkContentProvider(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGdkContentProvider  *GetGdkContentProvider(Stack stack, int i)
{
  NspGdkContentProvider *M;
  if (( M = nsp_gdkcontentprovider_object(NthObj(i))) == NULLGDKCONTENTPROVIDER)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGdkContentProvider *gdkcontentprovider_copy(NspGdkContentProvider *self)
{
  /* return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gdkcontentprovider);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gdkcontentprovider);
}

/*-------------------------------------------------------------------
 * wrappers for the GdkContentProvider
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int _wrap_gdk_content_provider_content_changed(NspGdkContentProvider *self,Stack stack,int rhs,int opt,int lhs)
{
  CheckRhs(0,0);
    gdk_content_provider_content_changed(GDK_CONTENT_PROVIDER(self->obj));
  return 0;
}

static int _wrap_gdk_content_provider_ref_formats(NspGdkContentProvider *self,Stack stack,int rhs,int opt,int lhs)
{
  GdkContentFormats *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_content_provider_ref_formats(GDK_CONTENT_PROVIDER(self->obj));
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GDK_TYPE_CONTENT_FORMATS, ret, FALSE, TRUE,
                                             (NspTypeBase *) nsp_type_gdkcontentformats))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_content_provider_ref_storable_formats(NspGdkContentProvider *self,Stack stack,int rhs,int opt,int lhs)
{
  GdkContentFormats *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_content_provider_ref_storable_formats(GDK_CONTENT_PROVIDER(self->obj));
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GDK_TYPE_CONTENT_FORMATS, ret, FALSE, TRUE,
                                             (NspTypeBase *) nsp_type_gdkcontentformats))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_content_provider_write_mime_type_finish(NspGdkContentProvider *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *result;
  GError *error = NULL;
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gasyncresult, &result) == FAIL) return RET_BUG;
    ret =gdk_content_provider_write_mime_type_finish(GDK_CONTENT_PROVIDER(self->obj),G_ASYNC_RESULT(result->obj),&error);
  if ( error != NULL ) {
    Scierror("%s: gtk error\n%s\n",NspFname(stack),error->message);
    return RET_BUG;
  }
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static NspMethods gdkcontentprovider_methods[] = {
  {"content_changed",(nsp_method *) _wrap_gdk_content_provider_content_changed},
  {"ref_formats",(nsp_method *) _wrap_gdk_content_provider_ref_formats},
  {"ref_storable_formats",(nsp_method *) _wrap_gdk_content_provider_ref_storable_formats},
  {"write_mime_type_finish",(nsp_method *) _wrap_gdk_content_provider_write_mime_type_finish},
  { NULL, NULL}
};

static NspMethods *gdkcontentprovider_get_methods(void) { return gdkcontentprovider_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gdkcontentprovider_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGdkContentSerializer ----------- */


#define  NspGdkContentSerializer_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gdkcontentserializer.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGdkContentSerializer inherits from GObject 
 * and implements GAsyncResult
 */

int nsp_type_gdkcontentserializer_id=0;
NspTypeGdkContentSerializer *nsp_type_gdkcontentserializer=NULL;

/*
 * Type object for NspGdkContentSerializer 
 * all the instance of NspTypeGdkContentSerializer share the same id. 
 * nsp_type_gdkcontentserializer: is an instance of NspTypeGdkContentSerializer 
 *    used for objects of NspGdkContentSerializer type (i.e built with new_gdkcontentserializer) 
 * other instances are used for derived classes 
 */
NspTypeGdkContentSerializer *new_type_gdkcontentserializer(type_mode mode)
{
  NspTypeGAsyncResult *t_gasyncresult;
  NspTypeGdkContentSerializer *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gdkcontentserializer != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gdkcontentserializer;
    }
  if (( type =  malloc(sizeof(NspTypeGObject))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gobject(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gdkcontentserializer_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gdkcontentserializer_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gdkcontentserializer;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gdkcontentserializer */ 

  top->s_type =  (s_type_func *) nsp_gdkcontentserializer_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gdkcontentserializer_type_short_string;
  /* top->create = (create_func*) int_gdkcontentserializer_create;*/

  /* specific methods for gdkcontentserializer */

  type->init = (init_func *) init_gdkcontentserializer;

  /* 
   * NspGdkContentSerializer interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  t_gasyncresult = new_type_gasyncresult(T_DERIVED);
  type->interface = (NspTypeBase * ) t_gasyncresult;
  if ( nsp_type_gdkcontentserializer_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGdkContentSerializer called nsp_type_gdkcontentserializer
       */
      type->id =  nsp_type_gdkcontentserializer_id = nsp_new_type_id();
      nsp_type_gdkcontentserializer = type;
      if ( nsp_register_type(nsp_type_gdkcontentserializer) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gdkcontentserializer, GDK_TYPE_CONTENT_SERIALIZER);
      return ( mode == T_BASE ) ? type : new_type_gdkcontentserializer(mode);
    }
  else 
    {
      type->id = nsp_type_gdkcontentserializer_id;
      return type;
    }
}

/*
 * initialize NspGdkContentSerializer instances 
 * locally and by calling initializer on parent class 
 */

static int init_gdkcontentserializer(NspGdkContentSerializer *Obj,NspTypeGdkContentSerializer *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGdkContentSerializer 
 */

NspGdkContentSerializer *new_gdkcontentserializer() 
{
  NspGdkContentSerializer *loc;
  /* type must exists */
  nsp_type_gdkcontentserializer = new_type_gdkcontentserializer(T_BASE);
  if ( (loc = malloc(sizeof(NspGdkContentSerializer)))== NULLGDKCONTENTSERIALIZER) return loc;
  /* initialize object */
  if ( init_gdkcontentserializer(loc,nsp_type_gdkcontentserializer) == FAIL) return NULLGDKCONTENTSERIALIZER;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGdkContentSerializer 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gdkcontentserializer_type_name[]="GdkContentSerializer";
static char gdkcontentserializer_short_type_name[]="GdkContentSerializer";

static char *nsp_gdkcontentserializer_type_as_string(void)
{
  return(gdkcontentserializer_type_name);
}

static char *nsp_gdkcontentserializer_type_short_string(NspObject *v)
{
  return(gdkcontentserializer_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGdkContentSerializer objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGdkContentSerializer   *nsp_gdkcontentserializer_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gdkcontentserializer_id)  == TRUE  ) return ((NspGdkContentSerializer *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gdkcontentserializer));
  return NULL;
}

int IsGdkContentSerializerObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gdkcontentserializer_id);
}

int IsGdkContentSerializer(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gdkcontentserializer_id);
}

NspGdkContentSerializer  *GetGdkContentSerializerCopy(Stack stack, int i)
{
  if (  GetGdkContentSerializer(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGdkContentSerializer  *GetGdkContentSerializer(Stack stack, int i)
{
  NspGdkContentSerializer *M;
  if (( M = nsp_gdkcontentserializer_object(NthObj(i))) == NULLGDKCONTENTSERIALIZER)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGdkContentSerializer *gdkcontentserializer_copy(NspGdkContentSerializer *self)
{
  /* return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gdkcontentserializer);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gdkcontentserializer);
}

/*-------------------------------------------------------------------
 * wrappers for the GdkContentSerializer
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int _wrap_gdk_content_serializer_get_cancellable(NspGdkContentSerializer *self,Stack stack,int rhs,int opt,int lhs)
{
  GCancellable *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_content_serializer_get_cancellable(GDK_CONTENT_SERIALIZER(self->obj));
  nsp_type_gcancellable = new_type_gcancellable(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gcancellable))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_content_serializer_get_gtype(NspGdkContentSerializer *self,Stack stack,int rhs,int opt,int lhs)
{
  GType ret;
  CheckRhs(0,0);
    ret =gdk_content_serializer_get_gtype(GDK_CONTENT_SERIALIZER(self->obj));
  return nspg_type_wrapper_new(ret);
}

static int _wrap_gdk_content_serializer_get_mime_type(NspGdkContentSerializer *self,Stack stack,int rhs,int opt,int lhs)
{
  const gchar *ret;
  CheckRhs(0,0);
    ret =gdk_content_serializer_get_mime_type(GDK_CONTENT_SERIALIZER(self->obj));
  if ( nsp_move_string(stack,1,(ret) ? ret: "",-1)== FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_content_serializer_get_output_stream(NspGdkContentSerializer *self,Stack stack,int rhs,int opt,int lhs)
{
  GOutputStream *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_content_serializer_get_output_stream(GDK_CONTENT_SERIALIZER(self->obj));
  nsp_type_goutputstream = new_type_goutputstream(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_goutputstream))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_content_serializer_get_priority(NspGdkContentSerializer *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gdk_content_serializer_get_priority(GDK_CONTENT_SERIALIZER(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_content_serializer_return_error(NspGdkContentSerializer *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  GError *error = NULL;
  NspObject *nsp_error = NULL;
  if ( GetArgs(stack,rhs,opt,T,&nsp_error) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_error, G_TYPE_ERROR))
      error = nspg_boxed_get(nsp_error, GError);
  else {
      Scierror( "Error: error should be a GError\n");
      return RET_BUG;
  }
    gdk_content_serializer_return_error(GDK_CONTENT_SERIALIZER(self->obj),error);
  return 0;
}

static int _wrap_gdk_content_serializer_return_success(NspGdkContentSerializer *self,Stack stack,int rhs,int opt,int lhs)
{
  CheckRhs(0,0);
    gdk_content_serializer_return_success(GDK_CONTENT_SERIALIZER(self->obj));
  return 0;
}

static NspMethods gdkcontentserializer_methods[] = {
  {"get_cancellable",(nsp_method *) _wrap_gdk_content_serializer_get_cancellable},
  {"get_gtype",(nsp_method *) _wrap_gdk_content_serializer_get_gtype},
  {"get_mime_type",(nsp_method *) _wrap_gdk_content_serializer_get_mime_type},
  {"get_output_stream",(nsp_method *) _wrap_gdk_content_serializer_get_output_stream},
  {"get_priority",(nsp_method *) _wrap_gdk_content_serializer_get_priority},
  {"return_error",(nsp_method *) _wrap_gdk_content_serializer_return_error},
  {"return_success",(nsp_method *) _wrap_gdk_content_serializer_return_success},
  { NULL, NULL}
};

static NspMethods *gdkcontentserializer_get_methods(void) { return gdkcontentserializer_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gdkcontentserializer_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGdkCursor ----------- */


#define  NspGdkCursor_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gdkcursor.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGdkCursor inherits from GObject 
 */

int nsp_type_gdkcursor_id=0;
NspTypeGdkCursor *nsp_type_gdkcursor=NULL;

/*
 * Type object for NspGdkCursor 
 * all the instance of NspTypeGdkCursor share the same id. 
 * nsp_type_gdkcursor: is an instance of NspTypeGdkCursor 
 *    used for objects of NspGdkCursor type (i.e built with new_gdkcursor) 
 * other instances are used for derived classes 
 */
NspTypeGdkCursor *new_type_gdkcursor(type_mode mode)
{
  NspTypeGdkCursor *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gdkcursor != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gdkcursor;
    }
  if (( type =  malloc(sizeof(NspTypeGObject))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gobject(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gdkcursor_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gdkcursor_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gdkcursor;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gdkcursor */ 

  top->s_type =  (s_type_func *) nsp_gdkcursor_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gdkcursor_type_short_string;
  /* top->create = (create_func*) int_gdkcursor_create;*/

  /* specific methods for gdkcursor */

  type->init = (init_func *) init_gdkcursor;

  /* 
   * NspGdkCursor interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gdkcursor_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGdkCursor called nsp_type_gdkcursor
       */
      type->id =  nsp_type_gdkcursor_id = nsp_new_type_id();
      nsp_type_gdkcursor = type;
      if ( nsp_register_type(nsp_type_gdkcursor) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gdkcursor, GDK_TYPE_CURSOR);
      return ( mode == T_BASE ) ? type : new_type_gdkcursor(mode);
    }
  else 
    {
      type->id = nsp_type_gdkcursor_id;
      return type;
    }
}

/*
 * initialize NspGdkCursor instances 
 * locally and by calling initializer on parent class 
 */

static int init_gdkcursor(NspGdkCursor *Obj,NspTypeGdkCursor *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGdkCursor 
 */

NspGdkCursor *new_gdkcursor() 
{
  NspGdkCursor *loc;
  /* type must exists */
  nsp_type_gdkcursor = new_type_gdkcursor(T_BASE);
  if ( (loc = malloc(sizeof(NspGdkCursor)))== NULLGDKCURSOR) return loc;
  /* initialize object */
  if ( init_gdkcursor(loc,nsp_type_gdkcursor) == FAIL) return NULLGDKCURSOR;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGdkCursor 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gdkcursor_type_name[]="GdkCursor";
static char gdkcursor_short_type_name[]="GdkCursor";

static char *nsp_gdkcursor_type_as_string(void)
{
  return(gdkcursor_type_name);
}

static char *nsp_gdkcursor_type_short_string(NspObject *v)
{
  return(gdkcursor_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGdkCursor objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGdkCursor   *nsp_gdkcursor_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gdkcursor_id)  == TRUE  ) return ((NspGdkCursor *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gdkcursor));
  return NULL;
}

int IsGdkCursorObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gdkcursor_id);
}

int IsGdkCursor(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gdkcursor_id);
}

NspGdkCursor  *GetGdkCursorCopy(Stack stack, int i)
{
  if (  GetGdkCursor(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGdkCursor  *GetGdkCursor(Stack stack, int i)
{
  NspGdkCursor *M;
  if (( M = nsp_gdkcursor_object(NthObj(i))) == NULLGDKCURSOR)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGdkCursor *gdkcursor_copy(NspGdkCursor *self)
{
  /* return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gdkcursor);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gdkcursor);
}

/*-------------------------------------------------------------------
 * wrappers for the GdkCursor
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int
_wrap_gdk_cursor_new_from_texture (Stack stack, int rhs, int opt, int lhs)
{
  int_types T[] = {obj_check,s_int,s_int,obj_check, t_end};
  NspGObject *texture, *fallback;
  int hotspot_x, hotspot_y;
  GObject *ret; NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gdktexture, &texture, &hotspot_x, &hotspot_y, &nsp_type_gdkcursor, &fallback) == FAIL) return RET_BUG;
  if ((ret = (GObject *)gdk_cursor_new_from_texture(GDK_TEXTURE(texture->obj),hotspot_x,hotspot_y,GDK_CURSOR(fallback->obj)))== NULL) return RET_BUG;

  nsp_type_gdkcursor = new_type_gdkcursor(T_BASE);
  nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkcursor);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int
_wrap_gdk_cursor_new_from_name (Stack stack, int rhs, int opt, int lhs)
{
  int_types T[] = {string,new_opts, t_end};
  nsp_option opts[] = {
	{"fallback",obj,NULLOBJ,-1},
	{NULL,t_end,NULLOBJ,-1} };
  char *name;
  GdkCursor *fallback = NULL;
  NspGObject *nsp_fallback = NULL;
  GObject *ret; NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&name, opts, &nsp_fallback) == FAIL) return RET_BUG;
  if ( nsp_fallback != NULL ) {
    if ( IsGdkCursor((NspObject *)nsp_fallback))
      fallback = GDK_CURSOR(nsp_fallback->obj);
    else if (! IsNone((NspObject *)nsp_fallback)) {
         Scierror( "Error: fallback should be a GdkCursor or None\n");
         return RET_BUG;
    }
  }
  if ((ret = (GObject *)gdk_cursor_new_from_name(name,fallback))== NULL) return RET_BUG;

  nsp_type_gdkcursor = new_type_gdkcursor(T_BASE);
  nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkcursor);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_cursor_get_fallback(NspGdkCursor *self,Stack stack,int rhs,int opt,int lhs)
{
  GdkCursor *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_cursor_get_fallback(GDK_CURSOR(self->obj));
  nsp_type_gdkcursor = new_type_gdkcursor(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkcursor))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_cursor_get_hotspot_x(NspGdkCursor *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gdk_cursor_get_hotspot_x(GDK_CURSOR(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_cursor_get_hotspot_y(NspGdkCursor *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gdk_cursor_get_hotspot_y(GDK_CURSOR(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_cursor_get_name(NspGdkCursor *self,Stack stack,int rhs,int opt,int lhs)
{
  const gchar *ret;
  CheckRhs(0,0);
    ret =gdk_cursor_get_name(GDK_CURSOR(self->obj));
  if ( nsp_move_string(stack,1,(ret) ? ret: "",-1)== FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_cursor_get_texture(NspGdkCursor *self,Stack stack,int rhs,int opt,int lhs)
{
  GdkTexture *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_cursor_get_texture(GDK_CURSOR(self->obj));
  nsp_type_gdktexture = new_type_gdktexture(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdktexture))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static NspMethods gdkcursor_methods[] = {
  {"get_fallback",(nsp_method *) _wrap_gdk_cursor_get_fallback},
  {"get_hotspot_x",(nsp_method *) _wrap_gdk_cursor_get_hotspot_x},
  {"get_hotspot_y",(nsp_method *) _wrap_gdk_cursor_get_hotspot_y},
  {"get_name",(nsp_method *) _wrap_gdk_cursor_get_name},
  {"get_texture",(nsp_method *) _wrap_gdk_cursor_get_texture},
  { NULL, NULL}
};

static NspMethods *gdkcursor_get_methods(void) { return gdkcursor_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gdkcursor_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGdkDevice ----------- */


#define  NspGdkDevice_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gdkdevice.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGdkDevice inherits from GObject 
 */

int nsp_type_gdkdevice_id=0;
NspTypeGdkDevice *nsp_type_gdkdevice=NULL;

/*
 * Type object for NspGdkDevice 
 * all the instance of NspTypeGdkDevice share the same id. 
 * nsp_type_gdkdevice: is an instance of NspTypeGdkDevice 
 *    used for objects of NspGdkDevice type (i.e built with new_gdkdevice) 
 * other instances are used for derived classes 
 */
NspTypeGdkDevice *new_type_gdkdevice(type_mode mode)
{
  NspTypeGdkDevice *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gdkdevice != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gdkdevice;
    }
  if (( type =  malloc(sizeof(NspTypeGObject))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gobject(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gdkdevice_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gdkdevice_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gdkdevice;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gdkdevice */ 

  top->s_type =  (s_type_func *) nsp_gdkdevice_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gdkdevice_type_short_string;
  /* top->create = (create_func*) int_gdkdevice_create;*/

  /* specific methods for gdkdevice */

  type->init = (init_func *) init_gdkdevice;

  /* 
   * NspGdkDevice interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gdkdevice_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGdkDevice called nsp_type_gdkdevice
       */
      type->id =  nsp_type_gdkdevice_id = nsp_new_type_id();
      nsp_type_gdkdevice = type;
      if ( nsp_register_type(nsp_type_gdkdevice) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gdkdevice, GDK_TYPE_DEVICE);
      return ( mode == T_BASE ) ? type : new_type_gdkdevice(mode);
    }
  else 
    {
      type->id = nsp_type_gdkdevice_id;
      return type;
    }
}

/*
 * initialize NspGdkDevice instances 
 * locally and by calling initializer on parent class 
 */

static int init_gdkdevice(NspGdkDevice *Obj,NspTypeGdkDevice *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGdkDevice 
 */

NspGdkDevice *new_gdkdevice() 
{
  NspGdkDevice *loc;
  /* type must exists */
  nsp_type_gdkdevice = new_type_gdkdevice(T_BASE);
  if ( (loc = malloc(sizeof(NspGdkDevice)))== NULLGDKDEVICE) return loc;
  /* initialize object */
  if ( init_gdkdevice(loc,nsp_type_gdkdevice) == FAIL) return NULLGDKDEVICE;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGdkDevice 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gdkdevice_type_name[]="GdkDevice";
static char gdkdevice_short_type_name[]="GdkDevice";

static char *nsp_gdkdevice_type_as_string(void)
{
  return(gdkdevice_type_name);
}

static char *nsp_gdkdevice_type_short_string(NspObject *v)
{
  return(gdkdevice_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGdkDevice objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGdkDevice   *nsp_gdkdevice_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gdkdevice_id)  == TRUE  ) return ((NspGdkDevice *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gdkdevice));
  return NULL;
}

int IsGdkDeviceObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gdkdevice_id);
}

int IsGdkDevice(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gdkdevice_id);
}

NspGdkDevice  *GetGdkDeviceCopy(Stack stack, int i)
{
  if (  GetGdkDevice(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGdkDevice  *GetGdkDevice(Stack stack, int i)
{
  NspGdkDevice *M;
  if (( M = nsp_gdkdevice_object(NthObj(i))) == NULLGDKDEVICE)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGdkDevice *gdkdevice_copy(NspGdkDevice *self)
{
  /* return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gdkdevice);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gdkdevice);
}

/*-------------------------------------------------------------------
 * wrappers for the GdkDevice
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int _wrap_gdk_device_get_active_layout_index(NspGdkDevice *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gdk_device_get_active_layout_index(GDK_DEVICE(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_device_get_caps_lock_state(NspGdkDevice *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gdk_device_get_caps_lock_state(GDK_DEVICE(self->obj));
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_device_get_device_tool(NspGdkDevice *self,Stack stack,int rhs,int opt,int lhs)
{
  GdkDeviceTool *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_device_get_device_tool(GDK_DEVICE(self->obj));
  nsp_type_gdkdevicetool = new_type_gdkdevicetool(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkdevicetool))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_device_get_direction(NspGdkDevice *self,Stack stack,int rhs,int opt,int lhs)
{
  gint ret;
  CheckRhs(0,0);
    ret =gdk_device_get_direction(GDK_DEVICE(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_device_get_display(NspGdkDevice *self,Stack stack,int rhs,int opt,int lhs)
{
  GdkDisplay *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_device_get_display(GDK_DEVICE(self->obj));
  nsp_type_gdkdisplay = new_type_gdkdisplay(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkdisplay))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_device_get_has_cursor(NspGdkDevice *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gdk_device_get_has_cursor(GDK_DEVICE(self->obj));
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_device_get_layout_names(NspGdkDevice *self,Stack stack,int rhs,int opt,int lhs)
{
  gchar **ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_device_get_layout_names(GDK_DEVICE(self->obj));
  nsp_ret = (NspObject *) nsp_smatrix_create_from_table(ret);
  g_strfreev(ret);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_device_get_modifier_state(NspGdkDevice *self,Stack stack,int rhs,int opt,int lhs)
{
  guint ret;
  CheckRhs(0,0);
    ret =gdk_device_get_modifier_state(GDK_DEVICE(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_device_get_name(NspGdkDevice *self,Stack stack,int rhs,int opt,int lhs)
{
  const gchar *ret;
  CheckRhs(0,0);
    ret =gdk_device_get_name(GDK_DEVICE(self->obj));
  if ( nsp_move_string(stack,1,(ret) ? ret: "",-1)== FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_device_get_num_lock_state(NspGdkDevice *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gdk_device_get_num_lock_state(GDK_DEVICE(self->obj));
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_device_get_num_touches(NspGdkDevice *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gdk_device_get_num_touches(GDK_DEVICE(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_device_get_product_id(NspGdkDevice *self,Stack stack,int rhs,int opt,int lhs)
{
  const gchar *ret;
  CheckRhs(0,0);
    ret =gdk_device_get_product_id(GDK_DEVICE(self->obj));
  if ( nsp_move_string(stack,1,(ret) ? ret: "",-1)== FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_device_get_scroll_lock_state(NspGdkDevice *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gdk_device_get_scroll_lock_state(GDK_DEVICE(self->obj));
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_device_get_seat(NspGdkDevice *self,Stack stack,int rhs,int opt,int lhs)
{
  GdkSeat *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_device_get_seat(GDK_DEVICE(self->obj));
  nsp_type_gdkseat = new_type_gdkseat(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkseat))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_device_get_source(NspGdkDevice *self,Stack stack,int rhs,int opt,int lhs)
{
  gint ret;
  CheckRhs(0,0);
    ret =gdk_device_get_source(GDK_DEVICE(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

#line 41 "codegen-4.0/gdk.override"
#line 42 "codegen-4.0/gdk-gen.override"
static int
_wrap_gdk_device_get_surface_at_position(NspGObject *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  NspObject *nsp_o = NULL;
  double p_win_x = 0;
  double p_win_y = 0;
  GdkSurface* ret;
  CheckLhs(0,3);
  CheckRhs(0,0);
  ret = gdk_device_get_surface_at_position((GdkDevice *) self->obj, &p_win_x, &p_win_y);
  nsp_type_gdksurface = new_type_gdksurface(T_BASE);
  if ( ret == NULL )
    { if ((nsp_o = (NspObject *) nsp_none_create(NVOID,NULL)) == NULL) return RET_BUG;}
  else if ((nsp_o = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *) ret,(NspTypeBase *) nsp_type_gdksurface)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  if ( lhs >= 2 )
    {
    if ( nsp_move_double(stack,2,(double) p_win_x) == FAIL) return RET_BUG;
    }
  if ( lhs >= 3 )
    {
    if ( nsp_move_double(stack,3,(double) p_win_y) == FAIL) return RET_BUG;
    }
  return Max(lhs,1);
}

#line 8497 "gdk.c"


static int _wrap_gdk_device_get_timestamp(NspGdkDevice *self,Stack stack,int rhs,int opt,int lhs)
{
  gulong ret;
  CheckRhs(0,0);
    ret =gdk_device_get_timestamp(GDK_DEVICE(self->obj));
 if (  nsp_move_double(stack,1,(double) ret) == FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_device_get_vendor_id(NspGdkDevice *self,Stack stack,int rhs,int opt,int lhs)
{
  const gchar *ret;
  CheckRhs(0,0);
    ret =gdk_device_get_vendor_id(GDK_DEVICE(self->obj));
  if ( nsp_move_string(stack,1,(ret) ? ret: "",-1)== FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_device_has_bidi_layouts(NspGdkDevice *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gdk_device_has_bidi_layouts(GDK_DEVICE(self->obj));
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static NspMethods gdkdevice_methods[] = {
  {"get_active_layout_index",(nsp_method *) _wrap_gdk_device_get_active_layout_index},
  {"get_caps_lock_state",(nsp_method *) _wrap_gdk_device_get_caps_lock_state},
  {"get_device_tool",(nsp_method *) _wrap_gdk_device_get_device_tool},
  {"get_direction",(nsp_method *) _wrap_gdk_device_get_direction},
  {"get_display",(nsp_method *) _wrap_gdk_device_get_display},
  {"get_has_cursor",(nsp_method *) _wrap_gdk_device_get_has_cursor},
  {"get_layout_names",(nsp_method *) _wrap_gdk_device_get_layout_names},
  {"get_modifier_state",(nsp_method *) _wrap_gdk_device_get_modifier_state},
  {"get_name",(nsp_method *) _wrap_gdk_device_get_name},
  {"get_num_lock_state",(nsp_method *) _wrap_gdk_device_get_num_lock_state},
  {"get_num_touches",(nsp_method *) _wrap_gdk_device_get_num_touches},
  {"get_product_id",(nsp_method *) _wrap_gdk_device_get_product_id},
  {"get_scroll_lock_state",(nsp_method *) _wrap_gdk_device_get_scroll_lock_state},
  {"get_seat",(nsp_method *) _wrap_gdk_device_get_seat},
  {"get_source",(nsp_method *) _wrap_gdk_device_get_source},
  {"get_surface_at_position",(nsp_method *) _wrap_gdk_device_get_surface_at_position},
  {"get_timestamp",(nsp_method *) _wrap_gdk_device_get_timestamp},
  {"get_vendor_id",(nsp_method *) _wrap_gdk_device_get_vendor_id},
  {"has_bidi_layouts",(nsp_method *) _wrap_gdk_device_has_bidi_layouts},
  { NULL, NULL}
};

static NspMethods *gdkdevice_get_methods(void) { return gdkdevice_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gdkdevice_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGdkDeviceTool ----------- */


#define  NspGdkDeviceTool_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gdkdevicetool.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGdkDeviceTool inherits from GObject 
 */

int nsp_type_gdkdevicetool_id=0;
NspTypeGdkDeviceTool *nsp_type_gdkdevicetool=NULL;

/*
 * Type object for NspGdkDeviceTool 
 * all the instance of NspTypeGdkDeviceTool share the same id. 
 * nsp_type_gdkdevicetool: is an instance of NspTypeGdkDeviceTool 
 *    used for objects of NspGdkDeviceTool type (i.e built with new_gdkdevicetool) 
 * other instances are used for derived classes 
 */
NspTypeGdkDeviceTool *new_type_gdkdevicetool(type_mode mode)
{
  NspTypeGdkDeviceTool *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gdkdevicetool != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gdkdevicetool;
    }
  if (( type =  malloc(sizeof(NspTypeGObject))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gobject(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gdkdevicetool_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gdkdevicetool_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gdkdevicetool;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gdkdevicetool */ 

  top->s_type =  (s_type_func *) nsp_gdkdevicetool_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gdkdevicetool_type_short_string;
  /* top->create = (create_func*) int_gdkdevicetool_create;*/

  /* specific methods for gdkdevicetool */

  type->init = (init_func *) init_gdkdevicetool;

  /* 
   * NspGdkDeviceTool interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gdkdevicetool_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGdkDeviceTool called nsp_type_gdkdevicetool
       */
      type->id =  nsp_type_gdkdevicetool_id = nsp_new_type_id();
      nsp_type_gdkdevicetool = type;
      if ( nsp_register_type(nsp_type_gdkdevicetool) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gdkdevicetool, GDK_TYPE_DEVICE_TOOL);
      return ( mode == T_BASE ) ? type : new_type_gdkdevicetool(mode);
    }
  else 
    {
      type->id = nsp_type_gdkdevicetool_id;
      return type;
    }
}

/*
 * initialize NspGdkDeviceTool instances 
 * locally and by calling initializer on parent class 
 */

static int init_gdkdevicetool(NspGdkDeviceTool *Obj,NspTypeGdkDeviceTool *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGdkDeviceTool 
 */

NspGdkDeviceTool *new_gdkdevicetool() 
{
  NspGdkDeviceTool *loc;
  /* type must exists */
  nsp_type_gdkdevicetool = new_type_gdkdevicetool(T_BASE);
  if ( (loc = malloc(sizeof(NspGdkDeviceTool)))== NULLGDKDEVICETOOL) return loc;
  /* initialize object */
  if ( init_gdkdevicetool(loc,nsp_type_gdkdevicetool) == FAIL) return NULLGDKDEVICETOOL;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGdkDeviceTool 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gdkdevicetool_type_name[]="GdkDeviceTool";
static char gdkdevicetool_short_type_name[]="GdkDeviceTool";

static char *nsp_gdkdevicetool_type_as_string(void)
{
  return(gdkdevicetool_type_name);
}

static char *nsp_gdkdevicetool_type_short_string(NspObject *v)
{
  return(gdkdevicetool_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGdkDeviceTool objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGdkDeviceTool   *nsp_gdkdevicetool_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gdkdevicetool_id)  == TRUE  ) return ((NspGdkDeviceTool *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gdkdevicetool));
  return NULL;
}

int IsGdkDeviceToolObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gdkdevicetool_id);
}

int IsGdkDeviceTool(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gdkdevicetool_id);
}

NspGdkDeviceTool  *GetGdkDeviceToolCopy(Stack stack, int i)
{
  if (  GetGdkDeviceTool(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGdkDeviceTool  *GetGdkDeviceTool(Stack stack, int i)
{
  NspGdkDeviceTool *M;
  if (( M = nsp_gdkdevicetool_object(NthObj(i))) == NULLGDKDEVICETOOL)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGdkDeviceTool *gdkdevicetool_copy(NspGdkDeviceTool *self)
{
  /* return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gdkdevicetool);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gdkdevicetool);
}

/*-------------------------------------------------------------------
 * wrappers for the GdkDeviceTool
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int _wrap_gdk_device_tool_get_axes(NspGdkDeviceTool *self,Stack stack,int rhs,int opt,int lhs)
{
  guint ret;
  CheckRhs(0,0);
    ret =gdk_device_tool_get_axes(GDK_DEVICE_TOOL(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_device_tool_get_hardware_id(NspGdkDeviceTool *self,Stack stack,int rhs,int opt,int lhs)
{
  guint64 ret;
  CheckRhs(0,0);
    ret =gdk_device_tool_get_hardware_id(GDK_DEVICE_TOOL(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_device_tool_get_serial(NspGdkDeviceTool *self,Stack stack,int rhs,int opt,int lhs)
{
  guint64 ret;
  CheckRhs(0,0);
    ret =gdk_device_tool_get_serial(GDK_DEVICE_TOOL(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_device_tool_get_tool_type(NspGdkDeviceTool *self,Stack stack,int rhs,int opt,int lhs)
{
  gint ret;
  CheckRhs(0,0);
    ret =gdk_device_tool_get_tool_type(GDK_DEVICE_TOOL(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static NspMethods gdkdevicetool_methods[] = {
  {"get_axes",(nsp_method *) _wrap_gdk_device_tool_get_axes},
  {"get_hardware_id",(nsp_method *) _wrap_gdk_device_tool_get_hardware_id},
  {"get_serial",(nsp_method *) _wrap_gdk_device_tool_get_serial},
  {"get_tool_type",(nsp_method *) _wrap_gdk_device_tool_get_tool_type},
  { NULL, NULL}
};

static NspMethods *gdkdevicetool_get_methods(void) { return gdkdevicetool_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gdkdevicetool_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGdkDisplay ----------- */


#define  NspGdkDisplay_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gdkdisplay.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGdkDisplay inherits from GObject 
 */

int nsp_type_gdkdisplay_id=0;
NspTypeGdkDisplay *nsp_type_gdkdisplay=NULL;

/*
 * Type object for NspGdkDisplay 
 * all the instance of NspTypeGdkDisplay share the same id. 
 * nsp_type_gdkdisplay: is an instance of NspTypeGdkDisplay 
 *    used for objects of NspGdkDisplay type (i.e built with new_gdkdisplay) 
 * other instances are used for derived classes 
 */
NspTypeGdkDisplay *new_type_gdkdisplay(type_mode mode)
{
  NspTypeGdkDisplay *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gdkdisplay != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gdkdisplay;
    }
  if (( type =  malloc(sizeof(NspTypeGObject))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gobject(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gdkdisplay_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gdkdisplay_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gdkdisplay;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gdkdisplay */ 

  top->s_type =  (s_type_func *) nsp_gdkdisplay_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gdkdisplay_type_short_string;
  /* top->create = (create_func*) int_gdkdisplay_create;*/

  /* specific methods for gdkdisplay */

  type->init = (init_func *) init_gdkdisplay;

  /* 
   * NspGdkDisplay interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gdkdisplay_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGdkDisplay called nsp_type_gdkdisplay
       */
      type->id =  nsp_type_gdkdisplay_id = nsp_new_type_id();
      nsp_type_gdkdisplay = type;
      if ( nsp_register_type(nsp_type_gdkdisplay) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gdkdisplay, GDK_TYPE_DISPLAY);
      return ( mode == T_BASE ) ? type : new_type_gdkdisplay(mode);
    }
  else 
    {
      type->id = nsp_type_gdkdisplay_id;
      return type;
    }
}

/*
 * initialize NspGdkDisplay instances 
 * locally and by calling initializer on parent class 
 */

static int init_gdkdisplay(NspGdkDisplay *Obj,NspTypeGdkDisplay *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGdkDisplay 
 */

NspGdkDisplay *new_gdkdisplay() 
{
  NspGdkDisplay *loc;
  /* type must exists */
  nsp_type_gdkdisplay = new_type_gdkdisplay(T_BASE);
  if ( (loc = malloc(sizeof(NspGdkDisplay)))== NULLGDKDISPLAY) return loc;
  /* initialize object */
  if ( init_gdkdisplay(loc,nsp_type_gdkdisplay) == FAIL) return NULLGDKDISPLAY;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGdkDisplay 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gdkdisplay_type_name[]="GdkDisplay";
static char gdkdisplay_short_type_name[]="GdkDisplay";

static char *nsp_gdkdisplay_type_as_string(void)
{
  return(gdkdisplay_type_name);
}

static char *nsp_gdkdisplay_type_short_string(NspObject *v)
{
  return(gdkdisplay_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGdkDisplay objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGdkDisplay   *nsp_gdkdisplay_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gdkdisplay_id)  == TRUE  ) return ((NspGdkDisplay *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gdkdisplay));
  return NULL;
}

int IsGdkDisplayObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gdkdisplay_id);
}

int IsGdkDisplay(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gdkdisplay_id);
}

NspGdkDisplay  *GetGdkDisplayCopy(Stack stack, int i)
{
  if (  GetGdkDisplay(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGdkDisplay  *GetGdkDisplay(Stack stack, int i)
{
  NspGdkDisplay *M;
  if (( M = nsp_gdkdisplay_object(NthObj(i))) == NULLGDKDISPLAY)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGdkDisplay *gdkdisplay_copy(NspGdkDisplay *self)
{
  /* return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gdkdisplay);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gdkdisplay);
}

/*-------------------------------------------------------------------
 * wrappers for the GdkDisplay
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int _wrap_gdk_display_beep(NspGdkDisplay *self,Stack stack,int rhs,int opt,int lhs)
{
  CheckRhs(0,0);
    gdk_display_beep(GDK_DISPLAY(self->obj));
  return 0;
}

static int _wrap_gdk_display_close(NspGdkDisplay *self,Stack stack,int rhs,int opt,int lhs)
{
  CheckRhs(0,0);
    gdk_display_close(GDK_DISPLAY(self->obj));
  return 0;
}

static int _wrap_gdk_display_create_gl_context(NspGdkDisplay *self,Stack stack,int rhs,int opt,int lhs)
{
  GError *error = NULL;
  GdkGLContext *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_display_create_gl_context(GDK_DISPLAY(self->obj),&error);
  if ( error != NULL ) {
    Scierror("%s: gtk error\n%s\n",NspFname(stack),error->message);
    return RET_BUG;
  }
  nsp_type_gdkglcontext = new_type_gdkglcontext(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkglcontext))== NULL) return RET_BUG;
  if (ret != NULL) g_object_unref(ret);
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_display_device_is_grabbed(NspGdkDisplay *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *device;
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gdkdevice, &device) == FAIL) return RET_BUG;
    ret =gdk_display_device_is_grabbed(GDK_DISPLAY(self->obj),GDK_DEVICE(device->obj));
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_display_flush(NspGdkDisplay *self,Stack stack,int rhs,int opt,int lhs)
{
  CheckRhs(0,0);
    gdk_display_flush(GDK_DISPLAY(self->obj));
  return 0;
}

static int _wrap_gdk_display_get_app_launch_context(NspGdkDisplay *self,Stack stack,int rhs,int opt,int lhs)
{
  GdkAppLaunchContext *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_display_get_app_launch_context(GDK_DISPLAY(self->obj));
  nsp_type_gdkapplaunchcontext = new_type_gdkapplaunchcontext(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkapplaunchcontext))== NULL) return RET_BUG;
  if (ret != NULL) g_object_unref(ret);
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_display_get_clipboard(NspGdkDisplay *self,Stack stack,int rhs,int opt,int lhs)
{
  GdkClipboard *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_display_get_clipboard(GDK_DISPLAY(self->obj));
  nsp_type_gdkclipboard = new_type_gdkclipboard(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkclipboard))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_display_get_default_seat(NspGdkDisplay *self,Stack stack,int rhs,int opt,int lhs)
{
  GdkSeat *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_display_get_default_seat(GDK_DISPLAY(self->obj));
  nsp_type_gdkseat = new_type_gdkseat(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkseat))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_display_get_dmabuf_formats(NspGdkDisplay *self,Stack stack,int rhs,int opt,int lhs)
{
  GdkDmabufFormats *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_display_get_dmabuf_formats(GDK_DISPLAY(self->obj));
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GDK_TYPE_DMABUF_FORMATS, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_gdkdmabufformats))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_display_get_monitor_at_surface(NspGdkDisplay *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *surface;
  GdkMonitor *ret;
  NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gdksurface, &surface) == FAIL) return RET_BUG;
    ret =gdk_display_get_monitor_at_surface(GDK_DISPLAY(self->obj),GDK_SURFACE(surface->obj));
  nsp_type_gdkmonitor = new_type_gdkmonitor(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkmonitor))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_display_get_monitors(NspGdkDisplay *self,Stack stack,int rhs,int opt,int lhs)
{
  GListModel *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_display_get_monitors(GDK_DISPLAY(self->obj));
  nsp_type_glistmodel = new_type_glistmodel(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_glistmodel))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_display_get_name(NspGdkDisplay *self,Stack stack,int rhs,int opt,int lhs)
{
  const gchar *ret;
  CheckRhs(0,0);
    ret =gdk_display_get_name(GDK_DISPLAY(self->obj));
  if ( nsp_move_string(stack,1,(ret) ? ret: "",-1)== FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_display_get_primary_clipboard(NspGdkDisplay *self,Stack stack,int rhs,int opt,int lhs)
{
  GdkClipboard *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_display_get_primary_clipboard(GDK_DISPLAY(self->obj));
  nsp_type_gdkclipboard = new_type_gdkclipboard(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkclipboard))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_display_get_startup_notification_id(NspGdkDisplay *self,Stack stack,int rhs,int opt,int lhs)
{
  const gchar *ret;
  CheckRhs(0,0);
    ret =gdk_display_get_startup_notification_id(GDK_DISPLAY(self->obj));
  if ( nsp_move_string(stack,1,(ret) ? ret: "",-1)== FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_display_is_closed(NspGdkDisplay *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gdk_display_is_closed(GDK_DISPLAY(self->obj));
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_display_is_composited(NspGdkDisplay *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gdk_display_is_composited(GDK_DISPLAY(self->obj));
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_display_is_rgba(NspGdkDisplay *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gdk_display_is_rgba(GDK_DISPLAY(self->obj));
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_display_list_seats(NspGdkDisplay *self,Stack stack,int rhs,int opt,int lhs)
{
  GList *ret, *tmp;
  NspList *nsp_list;
  CheckRhs(0,0);
    ret =gdk_display_list_seats(GDK_DISPLAY(self->obj));
  NSP_LIST_FROM_GLIST(ret,nspgobject_new("lel",(GObject *)tmp->data),g_list_free);

}

static int _wrap_gdk_display_notify_startup_complete(NspGdkDisplay *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {string, t_end};
  char *startup_id;
  if ( GetArgs(stack,rhs,opt,T,&startup_id) == FAIL) return RET_BUG;
    gdk_display_notify_startup_complete(GDK_DISPLAY(self->obj),startup_id);
  return 0;
}

static int _wrap_gdk_display_prepare_gl(NspGdkDisplay *self,Stack stack,int rhs,int opt,int lhs)
{
  GError *error = NULL;
  int ret;
  CheckRhs(0,0);
    ret =gdk_display_prepare_gl(GDK_DISPLAY(self->obj),&error);
  if ( error != NULL ) {
    Scierror("%s: gtk error\n%s\n",NspFname(stack),error->message);
    return RET_BUG;
  }
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_display_supports_input_shapes(NspGdkDisplay *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gdk_display_supports_input_shapes(GDK_DISPLAY(self->obj));
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_display_supports_shadow_width(NspGdkDisplay *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gdk_display_supports_shadow_width(GDK_DISPLAY(self->obj));
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_display_sync(NspGdkDisplay *self,Stack stack,int rhs,int opt,int lhs)
{
  CheckRhs(0,0);
    gdk_display_sync(GDK_DISPLAY(self->obj));
  return 0;
}

#line 71 "codegen-4.0/gdk.override"
#line 72 "codegen-4.0/gdk-gen.override"
static int
_wrap_gdk_display_translate_key(NspGObject *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {s_int,obj,s_int, t_end};
  int p_keycode;
  GdkModifierType p_state;
  NspObject *nsp_p_state = NULL;
  int p_group;
  guint p_keyval = 0;
  int p_effective_group = 0;
  int p_level = 0;
  GdkModifierType p_consumed = 0;
  gboolean ret;
  CheckLhs(0,5);
  if ( GetArgs(stack,rhs,opt,T,&p_keycode, &nsp_p_state, &p_group) == FAIL) return RET_BUG;
  if (nspg_flags_get_value(GDK_TYPE_MODIFIER_TYPE, nsp_p_state, &p_state) == FAIL) return RET_BUG;
  ret = gdk_display_translate_key((GdkDisplay *) self->obj, p_keycode, p_state, p_group, &p_keyval, &p_effective_group, &p_level, &p_consumed);
  if ( nsp_move_boolean(stack,1,ret) == FAIL) return RET_BUG;
  if ( lhs >= 2 )
    {
    if ( nsp_move_double(stack,2,(double) p_keyval) == FAIL) return RET_BUG;
    }
  if ( lhs >= 3 )
    {
    if ( nsp_move_double(stack,3,(double) p_effective_group) == FAIL) return RET_BUG;
    }
  if ( lhs >= 4 )
    {
    if ( nsp_move_double(stack,4,(double) p_level) == FAIL) return RET_BUG;
    }
  if ( lhs >= 5 )
    {
    if ( nsp_move_double(stack,5,(double) p_consumed) == FAIL) return RET_BUG;
    }
  return Max(lhs,1);
}

#line 9273 "gdk.c"


static NspMethods gdkdisplay_methods[] = {
  {"beep",(nsp_method *) _wrap_gdk_display_beep},
  {"close",(nsp_method *) _wrap_gdk_display_close},
  {"create_gl_context",(nsp_method *) _wrap_gdk_display_create_gl_context},
  {"device_is_grabbed",(nsp_method *) _wrap_gdk_display_device_is_grabbed},
  {"flush",(nsp_method *) _wrap_gdk_display_flush},
  {"get_app_launch_context",(nsp_method *) _wrap_gdk_display_get_app_launch_context},
  {"get_clipboard",(nsp_method *) _wrap_gdk_display_get_clipboard},
  {"get_default_seat",(nsp_method *) _wrap_gdk_display_get_default_seat},
  {"get_dmabuf_formats",(nsp_method *) _wrap_gdk_display_get_dmabuf_formats},
  {"get_monitor_at_surface",(nsp_method *) _wrap_gdk_display_get_monitor_at_surface},
  {"get_monitors",(nsp_method *) _wrap_gdk_display_get_monitors},
  {"get_name",(nsp_method *) _wrap_gdk_display_get_name},
  {"get_primary_clipboard",(nsp_method *) _wrap_gdk_display_get_primary_clipboard},
  {"get_startup_notification_id",(nsp_method *) _wrap_gdk_display_get_startup_notification_id},
  {"is_closed",(nsp_method *) _wrap_gdk_display_is_closed},
  {"is_composited",(nsp_method *) _wrap_gdk_display_is_composited},
  {"is_rgba",(nsp_method *) _wrap_gdk_display_is_rgba},
  {"list_seats",(nsp_method *) _wrap_gdk_display_list_seats},
  {"notify_startup_complete",(nsp_method *) _wrap_gdk_display_notify_startup_complete},
  {"prepare_gl",(nsp_method *) _wrap_gdk_display_prepare_gl},
  {"supports_input_shapes",(nsp_method *) _wrap_gdk_display_supports_input_shapes},
  {"supports_shadow_width",(nsp_method *) _wrap_gdk_display_supports_shadow_width},
  {"sync",(nsp_method *) _wrap_gdk_display_sync},
  {"translate_key",(nsp_method *) _wrap_gdk_display_translate_key},
  { NULL, NULL}
};

static NspMethods *gdkdisplay_get_methods(void) { return gdkdisplay_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gdkdisplay_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGdkDisplayManager ----------- */


#define  NspGdkDisplayManager_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gdkdisplaymanager.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGdkDisplayManager inherits from GObject 
 */

int nsp_type_gdkdisplaymanager_id=0;
NspTypeGdkDisplayManager *nsp_type_gdkdisplaymanager=NULL;

/*
 * Type object for NspGdkDisplayManager 
 * all the instance of NspTypeGdkDisplayManager share the same id. 
 * nsp_type_gdkdisplaymanager: is an instance of NspTypeGdkDisplayManager 
 *    used for objects of NspGdkDisplayManager type (i.e built with new_gdkdisplaymanager) 
 * other instances are used for derived classes 
 */
NspTypeGdkDisplayManager *new_type_gdkdisplaymanager(type_mode mode)
{
  NspTypeGdkDisplayManager *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gdkdisplaymanager != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gdkdisplaymanager;
    }
  if (( type =  malloc(sizeof(NspTypeGObject))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gobject(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gdkdisplaymanager_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gdkdisplaymanager_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gdkdisplaymanager;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gdkdisplaymanager */ 

  top->s_type =  (s_type_func *) nsp_gdkdisplaymanager_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gdkdisplaymanager_type_short_string;
  /* top->create = (create_func*) int_gdkdisplaymanager_create;*/

  /* specific methods for gdkdisplaymanager */

  type->init = (init_func *) init_gdkdisplaymanager;

  /* 
   * NspGdkDisplayManager interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gdkdisplaymanager_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGdkDisplayManager called nsp_type_gdkdisplaymanager
       */
      type->id =  nsp_type_gdkdisplaymanager_id = nsp_new_type_id();
      nsp_type_gdkdisplaymanager = type;
      if ( nsp_register_type(nsp_type_gdkdisplaymanager) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gdkdisplaymanager, GDK_TYPE_DISPLAY_MANAGER);
      return ( mode == T_BASE ) ? type : new_type_gdkdisplaymanager(mode);
    }
  else 
    {
      type->id = nsp_type_gdkdisplaymanager_id;
      return type;
    }
}

/*
 * initialize NspGdkDisplayManager instances 
 * locally and by calling initializer on parent class 
 */

static int init_gdkdisplaymanager(NspGdkDisplayManager *Obj,NspTypeGdkDisplayManager *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGdkDisplayManager 
 */

NspGdkDisplayManager *new_gdkdisplaymanager() 
{
  NspGdkDisplayManager *loc;
  /* type must exists */
  nsp_type_gdkdisplaymanager = new_type_gdkdisplaymanager(T_BASE);
  if ( (loc = malloc(sizeof(NspGdkDisplayManager)))== NULLGDKDISPLAYMANAGER) return loc;
  /* initialize object */
  if ( init_gdkdisplaymanager(loc,nsp_type_gdkdisplaymanager) == FAIL) return NULLGDKDISPLAYMANAGER;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGdkDisplayManager 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gdkdisplaymanager_type_name[]="GdkDisplayManager";
static char gdkdisplaymanager_short_type_name[]="GdkDisplayManager";

static char *nsp_gdkdisplaymanager_type_as_string(void)
{
  return(gdkdisplaymanager_type_name);
}

static char *nsp_gdkdisplaymanager_type_short_string(NspObject *v)
{
  return(gdkdisplaymanager_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGdkDisplayManager objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGdkDisplayManager   *nsp_gdkdisplaymanager_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gdkdisplaymanager_id)  == TRUE  ) return ((NspGdkDisplayManager *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gdkdisplaymanager));
  return NULL;
}

int IsGdkDisplayManagerObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gdkdisplaymanager_id);
}

int IsGdkDisplayManager(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gdkdisplaymanager_id);
}

NspGdkDisplayManager  *GetGdkDisplayManagerCopy(Stack stack, int i)
{
  if (  GetGdkDisplayManager(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGdkDisplayManager  *GetGdkDisplayManager(Stack stack, int i)
{
  NspGdkDisplayManager *M;
  if (( M = nsp_gdkdisplaymanager_object(NthObj(i))) == NULLGDKDISPLAYMANAGER)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGdkDisplayManager *gdkdisplaymanager_copy(NspGdkDisplayManager *self)
{
  /* return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gdkdisplaymanager);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gdkdisplaymanager);
}

/*-------------------------------------------------------------------
 * wrappers for the GdkDisplayManager
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int _wrap_gdk_display_manager_get_default_display(NspGdkDisplayManager *self,Stack stack,int rhs,int opt,int lhs)
{
  GdkDisplay *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_display_manager_get_default_display(GDK_DISPLAY_MANAGER(self->obj));
  nsp_type_gdkdisplay = new_type_gdkdisplay(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkdisplay))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_display_manager_list_displays(NspGdkDisplayManager *self,Stack stack,int rhs,int opt,int lhs)
{
  GSList *ret, *tmp;
  NspList *nsp_list;
  CheckRhs(0,0);
    ret =gdk_display_manager_list_displays(GDK_DISPLAY_MANAGER(self->obj));
  NSP_LIST_FROM_GLIST(ret,nspgobject_new("lel",(GObject *)tmp->data),g_slist_free);

}

static int _wrap_gdk_display_manager_open_display(NspGdkDisplayManager *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {string, t_end};
  char *name;
  GdkDisplay *ret;
  NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&name) == FAIL) return RET_BUG;
    ret =gdk_display_manager_open_display(GDK_DISPLAY_MANAGER(self->obj),name);
  nsp_type_gdkdisplay = new_type_gdkdisplay(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkdisplay))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_display_manager_set_default_display(NspGdkDisplayManager *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *display;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gdkdisplay, &display) == FAIL) return RET_BUG;
    gdk_display_manager_set_default_display(GDK_DISPLAY_MANAGER(self->obj),GDK_DISPLAY(display->obj));
  return 0;
}

static NspMethods gdkdisplaymanager_methods[] = {
  {"get_default_display",(nsp_method *) _wrap_gdk_display_manager_get_default_display},
  {"list_displays",(nsp_method *) _wrap_gdk_display_manager_list_displays},
  {"open_display",(nsp_method *) _wrap_gdk_display_manager_open_display},
  {"set_default_display",(nsp_method *) _wrap_gdk_display_manager_set_default_display},
  { NULL, NULL}
};

static NspMethods *gdkdisplaymanager_get_methods(void) { return gdkdisplaymanager_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gdkdisplaymanager_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGdkDmabufTexture ----------- */


#define  NspGdkDmabufTexture_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gdkdmabuftexture.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGdkDmabufTexture inherits from GdkTexture 
 * and implements GdkPaintable GIcon GLoadableIcon
 */

int nsp_type_gdkdmabuftexture_id=0;
NspTypeGdkDmabufTexture *nsp_type_gdkdmabuftexture=NULL;

/*
 * Type object for NspGdkDmabufTexture 
 * all the instance of NspTypeGdkDmabufTexture share the same id. 
 * nsp_type_gdkdmabuftexture: is an instance of NspTypeGdkDmabufTexture 
 *    used for objects of NspGdkDmabufTexture type (i.e built with new_gdkdmabuftexture) 
 * other instances are used for derived classes 
 */
NspTypeGdkDmabufTexture *new_type_gdkdmabuftexture(type_mode mode)
{
  NspTypeGdkPaintable *t_gdkpaintable;
  NspTypeGIcon *t_gicon;
  NspTypeGLoadableIcon *t_gloadableicon;
  NspTypeGdkDmabufTexture *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gdkdmabuftexture != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gdkdmabuftexture;
    }
  if (( type =  malloc(sizeof(NspTypeGdkTexture))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gdktexture(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gdkdmabuftexture_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gdkdmabuftexture_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gdkdmabuftexture;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gdkdmabuftexture */ 

  top->s_type =  (s_type_func *) nsp_gdkdmabuftexture_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gdkdmabuftexture_type_short_string;
  /* top->create = (create_func*) int_gdkdmabuftexture_create;*/

  /* specific methods for gdkdmabuftexture */

  type->init = (init_func *) init_gdkdmabuftexture;

  /* 
   * NspGdkDmabufTexture interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  t_gdkpaintable = new_type_gdkpaintable(T_DERIVED);
  type->interface = (NspTypeBase * ) t_gdkpaintable;
  t_gicon = new_type_gicon(T_DERIVED);
  type->interface->interface = (NspTypeBase * ) t_gicon;
  t_gloadableicon = new_type_gloadableicon(T_DERIVED);
  type->interface->interface->interface = (NspTypeBase * ) t_gloadableicon;
  if ( nsp_type_gdkdmabuftexture_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGdkDmabufTexture called nsp_type_gdkdmabuftexture
       */
      type->id =  nsp_type_gdkdmabuftexture_id = nsp_new_type_id();
      nsp_type_gdkdmabuftexture = type;
      if ( nsp_register_type(nsp_type_gdkdmabuftexture) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gdkdmabuftexture, GDK_TYPE_DMABUF_TEXTURE);
      return ( mode == T_BASE ) ? type : new_type_gdkdmabuftexture(mode);
    }
  else 
    {
      type->id = nsp_type_gdkdmabuftexture_id;
      return type;
    }
}

/*
 * initialize NspGdkDmabufTexture instances 
 * locally and by calling initializer on parent class 
 */

static int init_gdkdmabuftexture(NspGdkDmabufTexture *Obj,NspTypeGdkDmabufTexture *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGdkDmabufTexture 
 */

NspGdkDmabufTexture *new_gdkdmabuftexture() 
{
  NspGdkDmabufTexture *loc;
  /* type must exists */
  nsp_type_gdkdmabuftexture = new_type_gdkdmabuftexture(T_BASE);
  if ( (loc = malloc(sizeof(NspGdkDmabufTexture)))== NULLGDKDMABUFTEXTURE) return loc;
  /* initialize object */
  if ( init_gdkdmabuftexture(loc,nsp_type_gdkdmabuftexture) == FAIL) return NULLGDKDMABUFTEXTURE;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGdkDmabufTexture 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gdkdmabuftexture_type_name[]="GdkDmabufTexture";
static char gdkdmabuftexture_short_type_name[]="GdkDmabufTexture";

static char *nsp_gdkdmabuftexture_type_as_string(void)
{
  return(gdkdmabuftexture_type_name);
}

static char *nsp_gdkdmabuftexture_type_short_string(NspObject *v)
{
  return(gdkdmabuftexture_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGdkDmabufTexture objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGdkDmabufTexture   *nsp_gdkdmabuftexture_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gdkdmabuftexture_id)  == TRUE  ) return ((NspGdkDmabufTexture *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gdkdmabuftexture));
  return NULL;
}

int IsGdkDmabufTextureObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gdkdmabuftexture_id);
}

int IsGdkDmabufTexture(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gdkdmabuftexture_id);
}

NspGdkDmabufTexture  *GetGdkDmabufTextureCopy(Stack stack, int i)
{
  if (  GetGdkDmabufTexture(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGdkDmabufTexture  *GetGdkDmabufTexture(Stack stack, int i)
{
  NspGdkDmabufTexture *M;
  if (( M = nsp_gdkdmabuftexture_object(NthObj(i))) == NULLGDKDMABUFTEXTURE)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGdkDmabufTexture *gdkdmabuftexture_copy(NspGdkDmabufTexture *self)
{
  /* return gdktexture_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gdkdmabuftexture);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gdkdmabuftexture);
}

/*-------------------------------------------------------------------
 * wrappers for the GdkDmabufTexture
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static NspMethods *gdkdmabuftexture_get_methods(void) { return NULL;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gdkdmabuftexture_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGdkDmabufTextureBuilder ----------- */


#define  NspGdkDmabufTextureBuilder_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gdkdmabuftexturebuilder.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGdkDmabufTextureBuilder inherits from GObject 
 */

int nsp_type_gdkdmabuftexturebuilder_id=0;
NspTypeGdkDmabufTextureBuilder *nsp_type_gdkdmabuftexturebuilder=NULL;

/*
 * Type object for NspGdkDmabufTextureBuilder 
 * all the instance of NspTypeGdkDmabufTextureBuilder share the same id. 
 * nsp_type_gdkdmabuftexturebuilder: is an instance of NspTypeGdkDmabufTextureBuilder 
 *    used for objects of NspGdkDmabufTextureBuilder type (i.e built with new_gdkdmabuftexturebuilder) 
 * other instances are used for derived classes 
 */
NspTypeGdkDmabufTextureBuilder *new_type_gdkdmabuftexturebuilder(type_mode mode)
{
  NspTypeGdkDmabufTextureBuilder *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gdkdmabuftexturebuilder != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gdkdmabuftexturebuilder;
    }
  if (( type =  malloc(sizeof(NspTypeGObject))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gobject(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gdkdmabuftexturebuilder_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gdkdmabuftexturebuilder_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gdkdmabuftexturebuilder;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gdkdmabuftexturebuilder */ 

  top->s_type =  (s_type_func *) nsp_gdkdmabuftexturebuilder_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gdkdmabuftexturebuilder_type_short_string;
  /* top->create = (create_func*) int_gdkdmabuftexturebuilder_create;*/

  /* specific methods for gdkdmabuftexturebuilder */

  type->init = (init_func *) init_gdkdmabuftexturebuilder;

  /* 
   * NspGdkDmabufTextureBuilder interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gdkdmabuftexturebuilder_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGdkDmabufTextureBuilder called nsp_type_gdkdmabuftexturebuilder
       */
      type->id =  nsp_type_gdkdmabuftexturebuilder_id = nsp_new_type_id();
      nsp_type_gdkdmabuftexturebuilder = type;
      if ( nsp_register_type(nsp_type_gdkdmabuftexturebuilder) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gdkdmabuftexturebuilder, GDK_TYPE_DMABUF_TEXTURE_BUILDER);
      return ( mode == T_BASE ) ? type : new_type_gdkdmabuftexturebuilder(mode);
    }
  else 
    {
      type->id = nsp_type_gdkdmabuftexturebuilder_id;
      return type;
    }
}

/*
 * initialize NspGdkDmabufTextureBuilder instances 
 * locally and by calling initializer on parent class 
 */

static int init_gdkdmabuftexturebuilder(NspGdkDmabufTextureBuilder *Obj,NspTypeGdkDmabufTextureBuilder *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGdkDmabufTextureBuilder 
 */

NspGdkDmabufTextureBuilder *new_gdkdmabuftexturebuilder() 
{
  NspGdkDmabufTextureBuilder *loc;
  /* type must exists */
  nsp_type_gdkdmabuftexturebuilder = new_type_gdkdmabuftexturebuilder(T_BASE);
  if ( (loc = malloc(sizeof(NspGdkDmabufTextureBuilder)))== NULLGDKDMABUFTEXTUREBUILDER) return loc;
  /* initialize object */
  if ( init_gdkdmabuftexturebuilder(loc,nsp_type_gdkdmabuftexturebuilder) == FAIL) return NULLGDKDMABUFTEXTUREBUILDER;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGdkDmabufTextureBuilder 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gdkdmabuftexturebuilder_type_name[]="GdkDmabufTextureBuilder";
static char gdkdmabuftexturebuilder_short_type_name[]="GdkDmabufTextureBuilder";

static char *nsp_gdkdmabuftexturebuilder_type_as_string(void)
{
  return(gdkdmabuftexturebuilder_type_name);
}

static char *nsp_gdkdmabuftexturebuilder_type_short_string(NspObject *v)
{
  return(gdkdmabuftexturebuilder_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGdkDmabufTextureBuilder objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGdkDmabufTextureBuilder   *nsp_gdkdmabuftexturebuilder_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gdkdmabuftexturebuilder_id)  == TRUE  ) return ((NspGdkDmabufTextureBuilder *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gdkdmabuftexturebuilder));
  return NULL;
}

int IsGdkDmabufTextureBuilderObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gdkdmabuftexturebuilder_id);
}

int IsGdkDmabufTextureBuilder(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gdkdmabuftexturebuilder_id);
}

NspGdkDmabufTextureBuilder  *GetGdkDmabufTextureBuilderCopy(Stack stack, int i)
{
  if (  GetGdkDmabufTextureBuilder(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGdkDmabufTextureBuilder  *GetGdkDmabufTextureBuilder(Stack stack, int i)
{
  NspGdkDmabufTextureBuilder *M;
  if (( M = nsp_gdkdmabuftexturebuilder_object(NthObj(i))) == NULLGDKDMABUFTEXTUREBUILDER)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGdkDmabufTextureBuilder *gdkdmabuftexturebuilder_copy(NspGdkDmabufTextureBuilder *self)
{
  /* return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gdkdmabuftexturebuilder);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gdkdmabuftexturebuilder);
}

/*-------------------------------------------------------------------
 * wrappers for the GdkDmabufTextureBuilder
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int
_wrap_gdk_dmabuf_texture_builder_new (Stack stack, int rhs, int opt, int lhs)
{
  GObject *ret; NspObject *nsp_ret;
  CheckRhs(0,0);
  if ((ret = (GObject *)gdk_dmabuf_texture_builder_new())== NULL) return RET_BUG;

  nsp_type_gdkdmabuftexturebuilder = new_type_gdkdmabuftexturebuilder(T_BASE);
  nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkdmabuftexturebuilder);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_dmabuf_texture_builder_get_color_state(NspGdkDmabufTextureBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  GdkColorState *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_dmabuf_texture_builder_get_color_state(GDK_DMABUF_TEXTURE_BUILDER(self->obj));
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GDK_TYPE_COLOR_STATE, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_gdkcolorstate))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_dmabuf_texture_builder_get_display(NspGdkDmabufTextureBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  GdkDisplay *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_dmabuf_texture_builder_get_display(GDK_DMABUF_TEXTURE_BUILDER(self->obj));
  nsp_type_gdkdisplay = new_type_gdkdisplay(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkdisplay))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_dmabuf_texture_builder_get_fd(NspGdkDmabufTextureBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_int, t_end};
  int plane, ret;
  if ( GetArgs(stack,rhs,opt,T,&plane) == FAIL) return RET_BUG;
    ret =gdk_dmabuf_texture_builder_get_fd(GDK_DMABUF_TEXTURE_BUILDER(self->obj),plane);
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_dmabuf_texture_builder_get_fourcc(NspGdkDmabufTextureBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  gulong ret;
  CheckRhs(0,0);
    ret =gdk_dmabuf_texture_builder_get_fourcc(GDK_DMABUF_TEXTURE_BUILDER(self->obj));
 if (  nsp_move_double(stack,1,(double) ret) == FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_dmabuf_texture_builder_get_height(NspGdkDmabufTextureBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gdk_dmabuf_texture_builder_get_height(GDK_DMABUF_TEXTURE_BUILDER(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_dmabuf_texture_builder_get_modifier(NspGdkDmabufTextureBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  guint64 ret;
  CheckRhs(0,0);
    ret =gdk_dmabuf_texture_builder_get_modifier(GDK_DMABUF_TEXTURE_BUILDER(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_dmabuf_texture_builder_get_n_planes(NspGdkDmabufTextureBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gdk_dmabuf_texture_builder_get_n_planes(GDK_DMABUF_TEXTURE_BUILDER(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_dmabuf_texture_builder_get_offset(NspGdkDmabufTextureBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_int, t_end};
  int plane, ret;
  if ( GetArgs(stack,rhs,opt,T,&plane) == FAIL) return RET_BUG;
    ret =gdk_dmabuf_texture_builder_get_offset(GDK_DMABUF_TEXTURE_BUILDER(self->obj),plane);
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_dmabuf_texture_builder_get_premultiplied(NspGdkDmabufTextureBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gdk_dmabuf_texture_builder_get_premultiplied(GDK_DMABUF_TEXTURE_BUILDER(self->obj));
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_dmabuf_texture_builder_get_stride(NspGdkDmabufTextureBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_int, t_end};
  int plane, ret;
  if ( GetArgs(stack,rhs,opt,T,&plane) == FAIL) return RET_BUG;
    ret =gdk_dmabuf_texture_builder_get_stride(GDK_DMABUF_TEXTURE_BUILDER(self->obj),plane);
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_dmabuf_texture_builder_get_update_region(NspGdkDmabufTextureBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  cairo_region_t *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_dmabuf_texture_builder_get_update_region(GDK_DMABUF_TEXTURE_BUILDER(self->obj));
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,CAIRO_GOBJECT_TYPE_REGION, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_cairo_region_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_dmabuf_texture_builder_get_update_texture(NspGdkDmabufTextureBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  GdkTexture *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_dmabuf_texture_builder_get_update_texture(GDK_DMABUF_TEXTURE_BUILDER(self->obj));
  nsp_type_gdktexture = new_type_gdktexture(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdktexture))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_dmabuf_texture_builder_get_width(NspGdkDmabufTextureBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gdk_dmabuf_texture_builder_get_width(GDK_DMABUF_TEXTURE_BUILDER(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_dmabuf_texture_builder_set_color_state(NspGdkDmabufTextureBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  GdkColorState *color_state = NULL;
  NspObject *nsp_color_state = NULL;
  if ( GetArgs(stack,rhs,opt,T,&nsp_color_state) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_color_state, GDK_TYPE_COLOR_STATE))
      color_state = nspg_boxed_get(nsp_color_state, GdkColorState);
  else {
      Scierror( "Error: color_state should be a GdkColorState\n");
      return RET_BUG;
  }
    gdk_dmabuf_texture_builder_set_color_state(GDK_DMABUF_TEXTURE_BUILDER(self->obj),color_state);
  return 0;
}

static int _wrap_gdk_dmabuf_texture_builder_set_display(NspGdkDmabufTextureBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *display;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gdkdisplay, &display) == FAIL) return RET_BUG;
    gdk_dmabuf_texture_builder_set_display(GDK_DMABUF_TEXTURE_BUILDER(self->obj),GDK_DISPLAY(display->obj));
  return 0;
}

static int _wrap_gdk_dmabuf_texture_builder_set_fd(NspGdkDmabufTextureBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_int,s_int, t_end};
  int plane, fd;
  if ( GetArgs(stack,rhs,opt,T,&plane, &fd) == FAIL) return RET_BUG;
    gdk_dmabuf_texture_builder_set_fd(GDK_DMABUF_TEXTURE_BUILDER(self->obj),plane,fd);
  return 0;
}

static int _wrap_gdk_dmabuf_texture_builder_set_fourcc(NspGdkDmabufTextureBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_int, t_end};
  gulong fourcc;
  if ( GetArgs(stack,rhs,opt,T,&fourcc) == FAIL) return RET_BUG;
    gdk_dmabuf_texture_builder_set_fourcc(GDK_DMABUF_TEXTURE_BUILDER(self->obj),fourcc);
  return 0;
}

static int _wrap_gdk_dmabuf_texture_builder_set_height(NspGdkDmabufTextureBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_int, t_end};
  int height;
  if ( GetArgs(stack,rhs,opt,T,&height) == FAIL) return RET_BUG;
    gdk_dmabuf_texture_builder_set_height(GDK_DMABUF_TEXTURE_BUILDER(self->obj),height);
  return 0;
}

static int _wrap_gdk_dmabuf_texture_builder_set_modifier(NspGdkDmabufTextureBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check, t_end};
  guint64 modifier;
  NspObject *nsp_modifier = NULL;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_imatrix, &nsp_modifier) == FAIL) return RET_BUG;
  modifier = nsp_int_to_uint64(nsp_modifier);
    gdk_dmabuf_texture_builder_set_modifier(GDK_DMABUF_TEXTURE_BUILDER(self->obj),modifier);
  return 0;
}

static int _wrap_gdk_dmabuf_texture_builder_set_n_planes(NspGdkDmabufTextureBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_int, t_end};
  int n_planes;
  if ( GetArgs(stack,rhs,opt,T,&n_planes) == FAIL) return RET_BUG;
    gdk_dmabuf_texture_builder_set_n_planes(GDK_DMABUF_TEXTURE_BUILDER(self->obj),n_planes);
  return 0;
}

static int _wrap_gdk_dmabuf_texture_builder_set_offset(NspGdkDmabufTextureBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_int,s_int, t_end};
  int plane, offset;
  if ( GetArgs(stack,rhs,opt,T,&plane, &offset) == FAIL) return RET_BUG;
    gdk_dmabuf_texture_builder_set_offset(GDK_DMABUF_TEXTURE_BUILDER(self->obj),plane,offset);
  return 0;
}

static int _wrap_gdk_dmabuf_texture_builder_set_premultiplied(NspGdkDmabufTextureBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_bool, t_end};
  int premultiplied;
  if ( GetArgs(stack,rhs,opt,T,&premultiplied) == FAIL) return RET_BUG;
    gdk_dmabuf_texture_builder_set_premultiplied(GDK_DMABUF_TEXTURE_BUILDER(self->obj),premultiplied);
  return 0;
}

static int _wrap_gdk_dmabuf_texture_builder_set_stride(NspGdkDmabufTextureBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_int,s_int, t_end};
  int plane, stride;
  if ( GetArgs(stack,rhs,opt,T,&plane, &stride) == FAIL) return RET_BUG;
    gdk_dmabuf_texture_builder_set_stride(GDK_DMABUF_TEXTURE_BUILDER(self->obj),plane,stride);
  return 0;
}

static int _wrap_gdk_dmabuf_texture_builder_set_update_region(NspGdkDmabufTextureBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  cairo_region_t *region = NULL;
  NspObject *nsp_region = NULL;
  if ( GetArgs(stack,rhs,opt,T,&nsp_region) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_region, CAIRO_GOBJECT_TYPE_REGION))
      region = nspg_boxed_get(nsp_region, cairo_region_t);
  else {
      Scierror( "Error: region should be a cairo_region_t\n");
      return RET_BUG;
  }
    gdk_dmabuf_texture_builder_set_update_region(GDK_DMABUF_TEXTURE_BUILDER(self->obj),region);
  return 0;
}

static int _wrap_gdk_dmabuf_texture_builder_set_update_texture(NspGdkDmabufTextureBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *texture;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gdktexture, &texture) == FAIL) return RET_BUG;
    gdk_dmabuf_texture_builder_set_update_texture(GDK_DMABUF_TEXTURE_BUILDER(self->obj),GDK_TEXTURE(texture->obj));
  return 0;
}

static int _wrap_gdk_dmabuf_texture_builder_set_width(NspGdkDmabufTextureBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_int, t_end};
  int width;
  if ( GetArgs(stack,rhs,opt,T,&width) == FAIL) return RET_BUG;
    gdk_dmabuf_texture_builder_set_width(GDK_DMABUF_TEXTURE_BUILDER(self->obj),width);
  return 0;
}

static NspMethods gdkdmabuftexturebuilder_methods[] = {
  {"get_color_state",(nsp_method *) _wrap_gdk_dmabuf_texture_builder_get_color_state},
  {"get_display",(nsp_method *) _wrap_gdk_dmabuf_texture_builder_get_display},
  {"get_fd",(nsp_method *) _wrap_gdk_dmabuf_texture_builder_get_fd},
  {"get_fourcc",(nsp_method *) _wrap_gdk_dmabuf_texture_builder_get_fourcc},
  {"get_height",(nsp_method *) _wrap_gdk_dmabuf_texture_builder_get_height},
  {"get_modifier",(nsp_method *) _wrap_gdk_dmabuf_texture_builder_get_modifier},
  {"get_n_planes",(nsp_method *) _wrap_gdk_dmabuf_texture_builder_get_n_planes},
  {"get_offset",(nsp_method *) _wrap_gdk_dmabuf_texture_builder_get_offset},
  {"get_premultiplied",(nsp_method *) _wrap_gdk_dmabuf_texture_builder_get_premultiplied},
  {"get_stride",(nsp_method *) _wrap_gdk_dmabuf_texture_builder_get_stride},
  {"get_update_region",(nsp_method *) _wrap_gdk_dmabuf_texture_builder_get_update_region},
  {"get_update_texture",(nsp_method *) _wrap_gdk_dmabuf_texture_builder_get_update_texture},
  {"get_width",(nsp_method *) _wrap_gdk_dmabuf_texture_builder_get_width},
  {"set_color_state",(nsp_method *) _wrap_gdk_dmabuf_texture_builder_set_color_state},
  {"set_display",(nsp_method *) _wrap_gdk_dmabuf_texture_builder_set_display},
  {"set_fd",(nsp_method *) _wrap_gdk_dmabuf_texture_builder_set_fd},
  {"set_fourcc",(nsp_method *) _wrap_gdk_dmabuf_texture_builder_set_fourcc},
  {"set_height",(nsp_method *) _wrap_gdk_dmabuf_texture_builder_set_height},
  {"set_modifier",(nsp_method *) _wrap_gdk_dmabuf_texture_builder_set_modifier},
  {"set_n_planes",(nsp_method *) _wrap_gdk_dmabuf_texture_builder_set_n_planes},
  {"set_offset",(nsp_method *) _wrap_gdk_dmabuf_texture_builder_set_offset},
  {"set_premultiplied",(nsp_method *) _wrap_gdk_dmabuf_texture_builder_set_premultiplied},
  {"set_stride",(nsp_method *) _wrap_gdk_dmabuf_texture_builder_set_stride},
  {"set_update_region",(nsp_method *) _wrap_gdk_dmabuf_texture_builder_set_update_region},
  {"set_update_texture",(nsp_method *) _wrap_gdk_dmabuf_texture_builder_set_update_texture},
  {"set_width",(nsp_method *) _wrap_gdk_dmabuf_texture_builder_set_width},
  { NULL, NULL}
};

static NspMethods *gdkdmabuftexturebuilder_get_methods(void) { return gdkdmabuftexturebuilder_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gdkdmabuftexturebuilder_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGdkDrag ----------- */


#define  NspGdkDrag_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gdkdrag.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGdkDrag inherits from GObject 
 */

int nsp_type_gdkdrag_id=0;
NspTypeGdkDrag *nsp_type_gdkdrag=NULL;

/*
 * Type object for NspGdkDrag 
 * all the instance of NspTypeGdkDrag share the same id. 
 * nsp_type_gdkdrag: is an instance of NspTypeGdkDrag 
 *    used for objects of NspGdkDrag type (i.e built with new_gdkdrag) 
 * other instances are used for derived classes 
 */
NspTypeGdkDrag *new_type_gdkdrag(type_mode mode)
{
  NspTypeGdkDrag *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gdkdrag != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gdkdrag;
    }
  if (( type =  malloc(sizeof(NspTypeGObject))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gobject(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gdkdrag_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gdkdrag_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gdkdrag;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gdkdrag */ 

  top->s_type =  (s_type_func *) nsp_gdkdrag_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gdkdrag_type_short_string;
  /* top->create = (create_func*) int_gdkdrag_create;*/

  /* specific methods for gdkdrag */

  type->init = (init_func *) init_gdkdrag;

  /* 
   * NspGdkDrag interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gdkdrag_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGdkDrag called nsp_type_gdkdrag
       */
      type->id =  nsp_type_gdkdrag_id = nsp_new_type_id();
      nsp_type_gdkdrag = type;
      if ( nsp_register_type(nsp_type_gdkdrag) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gdkdrag, GDK_TYPE_DRAG);
      return ( mode == T_BASE ) ? type : new_type_gdkdrag(mode);
    }
  else 
    {
      type->id = nsp_type_gdkdrag_id;
      return type;
    }
}

/*
 * initialize NspGdkDrag instances 
 * locally and by calling initializer on parent class 
 */

static int init_gdkdrag(NspGdkDrag *Obj,NspTypeGdkDrag *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGdkDrag 
 */

NspGdkDrag *new_gdkdrag() 
{
  NspGdkDrag *loc;
  /* type must exists */
  nsp_type_gdkdrag = new_type_gdkdrag(T_BASE);
  if ( (loc = malloc(sizeof(NspGdkDrag)))== NULLGDKDRAG) return loc;
  /* initialize object */
  if ( init_gdkdrag(loc,nsp_type_gdkdrag) == FAIL) return NULLGDKDRAG;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGdkDrag 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gdkdrag_type_name[]="GdkDrag";
static char gdkdrag_short_type_name[]="GdkDrag";

static char *nsp_gdkdrag_type_as_string(void)
{
  return(gdkdrag_type_name);
}

static char *nsp_gdkdrag_type_short_string(NspObject *v)
{
  return(gdkdrag_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGdkDrag objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGdkDrag   *nsp_gdkdrag_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gdkdrag_id)  == TRUE  ) return ((NspGdkDrag *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gdkdrag));
  return NULL;
}

int IsGdkDragObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gdkdrag_id);
}

int IsGdkDrag(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gdkdrag_id);
}

NspGdkDrag  *GetGdkDragCopy(Stack stack, int i)
{
  if (  GetGdkDrag(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGdkDrag  *GetGdkDrag(Stack stack, int i)
{
  NspGdkDrag *M;
  if (( M = nsp_gdkdrag_object(NthObj(i))) == NULLGDKDRAG)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGdkDrag *gdkdrag_copy(NspGdkDrag *self)
{
  /* return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gdkdrag);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gdkdrag);
}

/*-------------------------------------------------------------------
 * wrappers for the GdkDrag
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int _wrap_gdk_drag_drop_done(NspGdkDrag *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_bool, t_end};
  int success;
  if ( GetArgs(stack,rhs,opt,T,&success) == FAIL) return RET_BUG;
    gdk_drag_drop_done(GDK_DRAG(self->obj),success);
  return 0;
}

static int _wrap_gdk_drag_get_actions(NspGdkDrag *self,Stack stack,int rhs,int opt,int lhs)
{
  guint ret;
  CheckRhs(0,0);
    ret =gdk_drag_get_actions(GDK_DRAG(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_drag_get_content(NspGdkDrag *self,Stack stack,int rhs,int opt,int lhs)
{
  GdkContentProvider *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_drag_get_content(GDK_DRAG(self->obj));
  nsp_type_gdkcontentprovider = new_type_gdkcontentprovider(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkcontentprovider))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_drag_get_device(NspGdkDrag *self,Stack stack,int rhs,int opt,int lhs)
{
  GdkDevice *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_drag_get_device(GDK_DRAG(self->obj));
  nsp_type_gdkdevice = new_type_gdkdevice(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkdevice))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_drag_get_display(NspGdkDrag *self,Stack stack,int rhs,int opt,int lhs)
{
  GdkDisplay *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_drag_get_display(GDK_DRAG(self->obj));
  nsp_type_gdkdisplay = new_type_gdkdisplay(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkdisplay))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_drag_get_drag_surface(NspGdkDrag *self,Stack stack,int rhs,int opt,int lhs)
{
  GdkSurface *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_drag_get_drag_surface(GDK_DRAG(self->obj));
  nsp_type_gdksurface = new_type_gdksurface(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdksurface))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_drag_get_formats(NspGdkDrag *self,Stack stack,int rhs,int opt,int lhs)
{
  GdkContentFormats *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_drag_get_formats(GDK_DRAG(self->obj));
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GDK_TYPE_CONTENT_FORMATS, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_gdkcontentformats))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_drag_get_selected_action(NspGdkDrag *self,Stack stack,int rhs,int opt,int lhs)
{
  guint ret;
  CheckRhs(0,0);
    ret =gdk_drag_get_selected_action(GDK_DRAG(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_drag_get_surface(NspGdkDrag *self,Stack stack,int rhs,int opt,int lhs)
{
  GdkSurface *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_drag_get_surface(GDK_DRAG(self->obj));
  nsp_type_gdksurface = new_type_gdksurface(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdksurface))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_drag_set_hotspot(NspGdkDrag *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_int,s_int, t_end};
  int hot_x, hot_y;
  if ( GetArgs(stack,rhs,opt,T,&hot_x, &hot_y) == FAIL) return RET_BUG;
    gdk_drag_set_hotspot(GDK_DRAG(self->obj),hot_x,hot_y);
  return 0;
}

static NspMethods gdkdrag_methods[] = {
  {"drop_done",(nsp_method *) _wrap_gdk_drag_drop_done},
  {"get_actions",(nsp_method *) _wrap_gdk_drag_get_actions},
  {"get_content",(nsp_method *) _wrap_gdk_drag_get_content},
  {"get_device",(nsp_method *) _wrap_gdk_drag_get_device},
  {"get_display",(nsp_method *) _wrap_gdk_drag_get_display},
  {"get_drag_surface",(nsp_method *) _wrap_gdk_drag_get_drag_surface},
  {"get_formats",(nsp_method *) _wrap_gdk_drag_get_formats},
  {"get_selected_action",(nsp_method *) _wrap_gdk_drag_get_selected_action},
  {"get_surface",(nsp_method *) _wrap_gdk_drag_get_surface},
  {"set_hotspot",(nsp_method *) _wrap_gdk_drag_set_hotspot},
  { NULL, NULL}
};

static NspMethods *gdkdrag_get_methods(void) { return gdkdrag_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gdkdrag_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGdkDrawContext ----------- */


#define  NspGdkDrawContext_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gdkdrawcontext.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGdkDrawContext inherits from GObject 
 */

int nsp_type_gdkdrawcontext_id=0;
NspTypeGdkDrawContext *nsp_type_gdkdrawcontext=NULL;

/*
 * Type object for NspGdkDrawContext 
 * all the instance of NspTypeGdkDrawContext share the same id. 
 * nsp_type_gdkdrawcontext: is an instance of NspTypeGdkDrawContext 
 *    used for objects of NspGdkDrawContext type (i.e built with new_gdkdrawcontext) 
 * other instances are used for derived classes 
 */
NspTypeGdkDrawContext *new_type_gdkdrawcontext(type_mode mode)
{
  NspTypeGdkDrawContext *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gdkdrawcontext != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gdkdrawcontext;
    }
  if (( type =  malloc(sizeof(NspTypeGObject))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gobject(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gdkdrawcontext_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gdkdrawcontext_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gdkdrawcontext;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gdkdrawcontext */ 

  top->s_type =  (s_type_func *) nsp_gdkdrawcontext_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gdkdrawcontext_type_short_string;
  /* top->create = (create_func*) int_gdkdrawcontext_create;*/

  /* specific methods for gdkdrawcontext */

  type->init = (init_func *) init_gdkdrawcontext;

  /* 
   * NspGdkDrawContext interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gdkdrawcontext_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGdkDrawContext called nsp_type_gdkdrawcontext
       */
      type->id =  nsp_type_gdkdrawcontext_id = nsp_new_type_id();
      nsp_type_gdkdrawcontext = type;
      if ( nsp_register_type(nsp_type_gdkdrawcontext) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gdkdrawcontext, GDK_TYPE_DRAW_CONTEXT);
      return ( mode == T_BASE ) ? type : new_type_gdkdrawcontext(mode);
    }
  else 
    {
      type->id = nsp_type_gdkdrawcontext_id;
      return type;
    }
}

/*
 * initialize NspGdkDrawContext instances 
 * locally and by calling initializer on parent class 
 */

static int init_gdkdrawcontext(NspGdkDrawContext *Obj,NspTypeGdkDrawContext *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGdkDrawContext 
 */

NspGdkDrawContext *new_gdkdrawcontext() 
{
  NspGdkDrawContext *loc;
  /* type must exists */
  nsp_type_gdkdrawcontext = new_type_gdkdrawcontext(T_BASE);
  if ( (loc = malloc(sizeof(NspGdkDrawContext)))== NULLGDKDRAWCONTEXT) return loc;
  /* initialize object */
  if ( init_gdkdrawcontext(loc,nsp_type_gdkdrawcontext) == FAIL) return NULLGDKDRAWCONTEXT;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGdkDrawContext 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gdkdrawcontext_type_name[]="GdkDrawContext";
static char gdkdrawcontext_short_type_name[]="GdkDrawContext";

static char *nsp_gdkdrawcontext_type_as_string(void)
{
  return(gdkdrawcontext_type_name);
}

static char *nsp_gdkdrawcontext_type_short_string(NspObject *v)
{
  return(gdkdrawcontext_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGdkDrawContext objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGdkDrawContext   *nsp_gdkdrawcontext_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gdkdrawcontext_id)  == TRUE  ) return ((NspGdkDrawContext *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gdkdrawcontext));
  return NULL;
}

int IsGdkDrawContextObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gdkdrawcontext_id);
}

int IsGdkDrawContext(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gdkdrawcontext_id);
}

NspGdkDrawContext  *GetGdkDrawContextCopy(Stack stack, int i)
{
  if (  GetGdkDrawContext(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGdkDrawContext  *GetGdkDrawContext(Stack stack, int i)
{
  NspGdkDrawContext *M;
  if (( M = nsp_gdkdrawcontext_object(NthObj(i))) == NULLGDKDRAWCONTEXT)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGdkDrawContext *gdkdrawcontext_copy(NspGdkDrawContext *self)
{
  /* return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gdkdrawcontext);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gdkdrawcontext);
}

/*-------------------------------------------------------------------
 * wrappers for the GdkDrawContext
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int _wrap_gdk_draw_context_begin_frame(NspGdkDrawContext *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  cairo_region_t *region = NULL;
  NspObject *nsp_region = NULL;
  if ( GetArgs(stack,rhs,opt,T,&nsp_region) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_region, CAIRO_GOBJECT_TYPE_REGION))
      region = nspg_boxed_get(nsp_region, cairo_region_t);
  else {
      Scierror( "Error: region should be a cairo_region_t\n");
      return RET_BUG;
  }
    gdk_draw_context_begin_frame(GDK_DRAW_CONTEXT(self->obj),region);
  return 0;
}

static int _wrap_gdk_draw_context_end_frame(NspGdkDrawContext *self,Stack stack,int rhs,int opt,int lhs)
{
  CheckRhs(0,0);
    gdk_draw_context_end_frame(GDK_DRAW_CONTEXT(self->obj));
  return 0;
}

static int _wrap_gdk_draw_context_get_display(NspGdkDrawContext *self,Stack stack,int rhs,int opt,int lhs)
{
  GdkDisplay *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_draw_context_get_display(GDK_DRAW_CONTEXT(self->obj));
  nsp_type_gdkdisplay = new_type_gdkdisplay(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkdisplay))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_draw_context_get_frame_region(NspGdkDrawContext *self,Stack stack,int rhs,int opt,int lhs)
{
  const cairo_region_t *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_draw_context_get_frame_region(GDK_DRAW_CONTEXT(self->obj));
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,CAIRO_GOBJECT_TYPE_REGION, (gpointer) ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_cairo_region_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_draw_context_get_surface(NspGdkDrawContext *self,Stack stack,int rhs,int opt,int lhs)
{
  GdkSurface *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_draw_context_get_surface(GDK_DRAW_CONTEXT(self->obj));
  nsp_type_gdksurface = new_type_gdksurface(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdksurface))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_draw_context_is_in_frame(NspGdkDrawContext *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gdk_draw_context_is_in_frame(GDK_DRAW_CONTEXT(self->obj));
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static NspMethods gdkdrawcontext_methods[] = {
  {"begin_frame",(nsp_method *) _wrap_gdk_draw_context_begin_frame},
  {"end_frame",(nsp_method *) _wrap_gdk_draw_context_end_frame},
  {"get_display",(nsp_method *) _wrap_gdk_draw_context_get_display},
  {"get_frame_region",(nsp_method *) _wrap_gdk_draw_context_get_frame_region},
  {"get_surface",(nsp_method *) _wrap_gdk_draw_context_get_surface},
  {"is_in_frame",(nsp_method *) _wrap_gdk_draw_context_is_in_frame},
  { NULL, NULL}
};

static NspMethods *gdkdrawcontext_get_methods(void) { return gdkdrawcontext_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gdkdrawcontext_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGdkDrop ----------- */


#define  NspGdkDrop_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gdkdrop.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGdkDrop inherits from GObject 
 */

int nsp_type_gdkdrop_id=0;
NspTypeGdkDrop *nsp_type_gdkdrop=NULL;

/*
 * Type object for NspGdkDrop 
 * all the instance of NspTypeGdkDrop share the same id. 
 * nsp_type_gdkdrop: is an instance of NspTypeGdkDrop 
 *    used for objects of NspGdkDrop type (i.e built with new_gdkdrop) 
 * other instances are used for derived classes 
 */
NspTypeGdkDrop *new_type_gdkdrop(type_mode mode)
{
  NspTypeGdkDrop *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gdkdrop != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gdkdrop;
    }
  if (( type =  malloc(sizeof(NspTypeGObject))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gobject(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gdkdrop_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gdkdrop_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gdkdrop;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gdkdrop */ 

  top->s_type =  (s_type_func *) nsp_gdkdrop_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gdkdrop_type_short_string;
  /* top->create = (create_func*) int_gdkdrop_create;*/

  /* specific methods for gdkdrop */

  type->init = (init_func *) init_gdkdrop;

  /* 
   * NspGdkDrop interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gdkdrop_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGdkDrop called nsp_type_gdkdrop
       */
      type->id =  nsp_type_gdkdrop_id = nsp_new_type_id();
      nsp_type_gdkdrop = type;
      if ( nsp_register_type(nsp_type_gdkdrop) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gdkdrop, GDK_TYPE_DROP);
      return ( mode == T_BASE ) ? type : new_type_gdkdrop(mode);
    }
  else 
    {
      type->id = nsp_type_gdkdrop_id;
      return type;
    }
}

/*
 * initialize NspGdkDrop instances 
 * locally and by calling initializer on parent class 
 */

static int init_gdkdrop(NspGdkDrop *Obj,NspTypeGdkDrop *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGdkDrop 
 */

NspGdkDrop *new_gdkdrop() 
{
  NspGdkDrop *loc;
  /* type must exists */
  nsp_type_gdkdrop = new_type_gdkdrop(T_BASE);
  if ( (loc = malloc(sizeof(NspGdkDrop)))== NULLGDKDROP) return loc;
  /* initialize object */
  if ( init_gdkdrop(loc,nsp_type_gdkdrop) == FAIL) return NULLGDKDROP;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGdkDrop 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gdkdrop_type_name[]="GdkDrop";
static char gdkdrop_short_type_name[]="GdkDrop";

static char *nsp_gdkdrop_type_as_string(void)
{
  return(gdkdrop_type_name);
}

static char *nsp_gdkdrop_type_short_string(NspObject *v)
{
  return(gdkdrop_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGdkDrop objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGdkDrop   *nsp_gdkdrop_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gdkdrop_id)  == TRUE  ) return ((NspGdkDrop *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gdkdrop));
  return NULL;
}

int IsGdkDropObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gdkdrop_id);
}

int IsGdkDrop(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gdkdrop_id);
}

NspGdkDrop  *GetGdkDropCopy(Stack stack, int i)
{
  if (  GetGdkDrop(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGdkDrop  *GetGdkDrop(Stack stack, int i)
{
  NspGdkDrop *M;
  if (( M = nsp_gdkdrop_object(NthObj(i))) == NULLGDKDROP)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGdkDrop *gdkdrop_copy(NspGdkDrop *self)
{
  /* return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gdkdrop);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gdkdrop);
}

/*-------------------------------------------------------------------
 * wrappers for the GdkDrop
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int _wrap_gdk_drop_finish(NspGdkDrop *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  GdkDragAction action;
  NspObject *nsp_action = NULL;
  if ( GetArgs(stack,rhs,opt,T,&nsp_action) == FAIL) return RET_BUG;
  if (nspg_flags_get_value(GDK_TYPE_DRAG_ACTION, nsp_action, &action)==FAIL)
      return RET_BUG;
    gdk_drop_finish(GDK_DROP(self->obj),action);
  return 0;
}

static int _wrap_gdk_drop_get_actions(NspGdkDrop *self,Stack stack,int rhs,int opt,int lhs)
{
  guint ret;
  CheckRhs(0,0);
    ret =gdk_drop_get_actions(GDK_DROP(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_drop_get_device(NspGdkDrop *self,Stack stack,int rhs,int opt,int lhs)
{
  GdkDevice *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_drop_get_device(GDK_DROP(self->obj));
  nsp_type_gdkdevice = new_type_gdkdevice(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkdevice))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_drop_get_display(NspGdkDrop *self,Stack stack,int rhs,int opt,int lhs)
{
  GdkDisplay *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_drop_get_display(GDK_DROP(self->obj));
  nsp_type_gdkdisplay = new_type_gdkdisplay(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkdisplay))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_drop_get_drag(NspGdkDrop *self,Stack stack,int rhs,int opt,int lhs)
{
  GdkDrag *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_drop_get_drag(GDK_DROP(self->obj));
  nsp_type_gdkdrag = new_type_gdkdrag(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkdrag))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_drop_get_formats(NspGdkDrop *self,Stack stack,int rhs,int opt,int lhs)
{
  GdkContentFormats *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_drop_get_formats(GDK_DROP(self->obj));
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GDK_TYPE_CONTENT_FORMATS, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_gdkcontentformats))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_drop_get_surface(NspGdkDrop *self,Stack stack,int rhs,int opt,int lhs)
{
  GdkSurface *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_drop_get_surface(GDK_DROP(self->obj));
  nsp_type_gdksurface = new_type_gdksurface(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdksurface))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

#line 112 "codegen-4.0/gdk.override"
#line 113 "codegen-4.0/gdk-gen.override"
static int
_wrap_gdk_drop_read_finish(NspGObject *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check, t_end};
  NspObject *nsp_o = NULL;
  NspGObject *p_result;
  const char* p_out_mime_type = NULL;
  GError *error = NULL;
  GInputStream* ret;
  CheckLhs(0,2);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gasyncresult, &p_result) == FAIL) return RET_BUG;
  ret = gdk_drop_read_finish((GdkDrop *) self->obj, (GAsyncResult *) p_result->obj, &p_out_mime_type, &error);
  if ( error != NULL )
    {
      Scierror("%%s: %%s\n",NspFname(stack),error->message);
      g_error_free(error);
      return RET_BUG;
    }
  nsp_type_ginputstream = new_type_ginputstream(T_BASE);
  if ( ret == NULL )
    { if ((nsp_o = (NspObject *) nsp_none_create(NVOID,NULL)) == NULL) return RET_BUG;}
  else if ((nsp_o = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *) ret,(NspTypeBase *) nsp_type_ginputstream)) == NULL) return RET_BUG;
  if ( ret != NULL) g_object_unref(ret);
  MoveObj(stack,1,nsp_o);
  if ( lhs >= 2 )
    {
    if ( nsp_move_string(stack,2,(p_out_mime_type != NULL) ? p_out_mime_type : "",-1) == FAIL) return RET_BUG;
    }
  return Max(lhs,1);
}

#line 11190 "gdk.c"


static int _wrap_gdk_drop_status(NspGdkDrop *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj,obj, t_end};
  GdkDragAction actions, preferred;
  NspObject *nsp_actions = NULL, *nsp_preferred = NULL;
  if ( GetArgs(stack,rhs,opt,T,&nsp_actions, &nsp_preferred) == FAIL) return RET_BUG;
  if (nspg_flags_get_value(GDK_TYPE_DRAG_ACTION, nsp_actions, &actions)==FAIL)
      return RET_BUG;
  if (nspg_flags_get_value(GDK_TYPE_DRAG_ACTION, nsp_preferred, &preferred)==FAIL)
      return RET_BUG;
    gdk_drop_status(GDK_DROP(self->obj),actions,preferred);
  return 0;
}

static NspMethods gdkdrop_methods[] = {
  {"finish",(nsp_method *) _wrap_gdk_drop_finish},
  {"get_actions",(nsp_method *) _wrap_gdk_drop_get_actions},
  {"get_device",(nsp_method *) _wrap_gdk_drop_get_device},
  {"get_display",(nsp_method *) _wrap_gdk_drop_get_display},
  {"get_drag",(nsp_method *) _wrap_gdk_drop_get_drag},
  {"get_formats",(nsp_method *) _wrap_gdk_drop_get_formats},
  {"get_surface",(nsp_method *) _wrap_gdk_drop_get_surface},
  {"read_finish",(nsp_method *) _wrap_gdk_drop_read_finish},
  {"status",(nsp_method *) _wrap_gdk_drop_status},
  { NULL, NULL}
};

static NspMethods *gdkdrop_get_methods(void) { return gdkdrop_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gdkdrop_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGdkFrameClock ----------- */


#define  NspGdkFrameClock_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gdkframeclock.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGdkFrameClock inherits from GObject 
 */

int nsp_type_gdkframeclock_id=0;
NspTypeGdkFrameClock *nsp_type_gdkframeclock=NULL;

/*
 * Type object for NspGdkFrameClock 
 * all the instance of NspTypeGdkFrameClock share the same id. 
 * nsp_type_gdkframeclock: is an instance of NspTypeGdkFrameClock 
 *    used for objects of NspGdkFrameClock type (i.e built with new_gdkframeclock) 
 * other instances are used for derived classes 
 */
NspTypeGdkFrameClock *new_type_gdkframeclock(type_mode mode)
{
  NspTypeGdkFrameClock *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gdkframeclock != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gdkframeclock;
    }
  if (( type =  malloc(sizeof(NspTypeGObject))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gobject(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gdkframeclock_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gdkframeclock_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gdkframeclock;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gdkframeclock */ 

  top->s_type =  (s_type_func *) nsp_gdkframeclock_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gdkframeclock_type_short_string;
  /* top->create = (create_func*) int_gdkframeclock_create;*/

  /* specific methods for gdkframeclock */

  type->init = (init_func *) init_gdkframeclock;

  /* 
   * NspGdkFrameClock interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gdkframeclock_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGdkFrameClock called nsp_type_gdkframeclock
       */
      type->id =  nsp_type_gdkframeclock_id = nsp_new_type_id();
      nsp_type_gdkframeclock = type;
      if ( nsp_register_type(nsp_type_gdkframeclock) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gdkframeclock, GDK_TYPE_FRAME_CLOCK);
      return ( mode == T_BASE ) ? type : new_type_gdkframeclock(mode);
    }
  else 
    {
      type->id = nsp_type_gdkframeclock_id;
      return type;
    }
}

/*
 * initialize NspGdkFrameClock instances 
 * locally and by calling initializer on parent class 
 */

static int init_gdkframeclock(NspGdkFrameClock *Obj,NspTypeGdkFrameClock *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGdkFrameClock 
 */

NspGdkFrameClock *new_gdkframeclock() 
{
  NspGdkFrameClock *loc;
  /* type must exists */
  nsp_type_gdkframeclock = new_type_gdkframeclock(T_BASE);
  if ( (loc = malloc(sizeof(NspGdkFrameClock)))== NULLGDKFRAMECLOCK) return loc;
  /* initialize object */
  if ( init_gdkframeclock(loc,nsp_type_gdkframeclock) == FAIL) return NULLGDKFRAMECLOCK;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGdkFrameClock 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gdkframeclock_type_name[]="GdkFrameClock";
static char gdkframeclock_short_type_name[]="GdkFrameClock";

static char *nsp_gdkframeclock_type_as_string(void)
{
  return(gdkframeclock_type_name);
}

static char *nsp_gdkframeclock_type_short_string(NspObject *v)
{
  return(gdkframeclock_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGdkFrameClock objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGdkFrameClock   *nsp_gdkframeclock_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gdkframeclock_id)  == TRUE  ) return ((NspGdkFrameClock *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gdkframeclock));
  return NULL;
}

int IsGdkFrameClockObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gdkframeclock_id);
}

int IsGdkFrameClock(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gdkframeclock_id);
}

NspGdkFrameClock  *GetGdkFrameClockCopy(Stack stack, int i)
{
  if (  GetGdkFrameClock(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGdkFrameClock  *GetGdkFrameClock(Stack stack, int i)
{
  NspGdkFrameClock *M;
  if (( M = nsp_gdkframeclock_object(NthObj(i))) == NULLGDKFRAMECLOCK)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGdkFrameClock *gdkframeclock_copy(NspGdkFrameClock *self)
{
  /* return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gdkframeclock);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gdkframeclock);
}

/*-------------------------------------------------------------------
 * wrappers for the GdkFrameClock
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int _wrap_gdk_frame_clock_begin_updating(NspGdkFrameClock *self,Stack stack,int rhs,int opt,int lhs)
{
  CheckRhs(0,0);
    gdk_frame_clock_begin_updating(GDK_FRAME_CLOCK(self->obj));
  return 0;
}

static int _wrap_gdk_frame_clock_end_updating(NspGdkFrameClock *self,Stack stack,int rhs,int opt,int lhs)
{
  CheckRhs(0,0);
    gdk_frame_clock_end_updating(GDK_FRAME_CLOCK(self->obj));
  return 0;
}

static int _wrap_gdk_frame_clock_get_current_timings(NspGdkFrameClock *self,Stack stack,int rhs,int opt,int lhs)
{
  GdkFrameTimings *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_frame_clock_get_current_timings(GDK_FRAME_CLOCK(self->obj));
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,gdk_frame_timings_get_type (), ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_gdkframetimings))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_frame_clock_get_fps(NspGdkFrameClock *self,Stack stack,int rhs,int opt,int lhs)
{
  double ret;
  CheckRhs(0,0);
    ret =gdk_frame_clock_get_fps(GDK_FRAME_CLOCK(self->obj));
  if ( nsp_move_double(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_frame_clock_get_frame_counter(NspGdkFrameClock *self,Stack stack,int rhs,int opt,int lhs)
{
  gint64 ret;
  CheckRhs(0,0);
    ret =gdk_frame_clock_get_frame_counter(GDK_FRAME_CLOCK(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_frame_clock_get_frame_time(NspGdkFrameClock *self,Stack stack,int rhs,int opt,int lhs)
{
  gint64 ret;
  CheckRhs(0,0);
    ret =gdk_frame_clock_get_frame_time(GDK_FRAME_CLOCK(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_frame_clock_get_history_start(NspGdkFrameClock *self,Stack stack,int rhs,int opt,int lhs)
{
  gint64 ret;
  CheckRhs(0,0);
    ret =gdk_frame_clock_get_history_start(GDK_FRAME_CLOCK(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

#line 147 "codegen-4.0/gdk.override"
#line 148 "codegen-4.0/gdk-gen.override"
static int
_wrap_gdk_frame_clock_get_refresh_info(NspGObject *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {s_int, t_end};
  int p_base_time;
  gint64 p_refresh_interval_return = 0;
  gint64 p_presentation_time_return = 0;
  CheckLhs(0,2);
  if ( GetArgs(stack,rhs,opt,T,&p_base_time) == FAIL) return RET_BUG;
  gdk_frame_clock_get_refresh_info((GdkFrameClock *) self->obj, p_base_time, &p_refresh_interval_return, &p_presentation_time_return);
  if ( nsp_move_double(stack,1,(double) p_refresh_interval_return) == FAIL) return RET_BUG;
  if ( lhs >= 2 )
    {
    if ( nsp_move_double(stack,2,(double) p_presentation_time_return) == FAIL) return RET_BUG;
    }
  return Max(lhs,1);
}

#line 11503 "gdk.c"


static int _wrap_gdk_frame_clock_get_timings(NspGdkFrameClock *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_int, t_end};
  gint64 frame_counter;
  GdkFrameTimings *ret;
  NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&frame_counter) == FAIL) return RET_BUG;
    ret =gdk_frame_clock_get_timings(GDK_FRAME_CLOCK(self->obj),frame_counter);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,gdk_frame_timings_get_type (), ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_gdkframetimings))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_frame_clock_request_phase(NspGdkFrameClock *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  GdkFrameClockPhase phase;
  NspObject *nsp_phase = NULL;
  if ( GetArgs(stack,rhs,opt,T,&nsp_phase) == FAIL) return RET_BUG;
  if (nspg_flags_get_value(GDK_TYPE_FRAME_CLOCK_PHASE, nsp_phase, &phase)==FAIL)
      return RET_BUG;
    gdk_frame_clock_request_phase(GDK_FRAME_CLOCK(self->obj),phase);
  return 0;
}

static NspMethods gdkframeclock_methods[] = {
  {"begin_updating",(nsp_method *) _wrap_gdk_frame_clock_begin_updating},
  {"end_updating",(nsp_method *) _wrap_gdk_frame_clock_end_updating},
  {"get_current_timings",(nsp_method *) _wrap_gdk_frame_clock_get_current_timings},
  {"get_fps",(nsp_method *) _wrap_gdk_frame_clock_get_fps},
  {"get_frame_counter",(nsp_method *) _wrap_gdk_frame_clock_get_frame_counter},
  {"get_frame_time",(nsp_method *) _wrap_gdk_frame_clock_get_frame_time},
  {"get_history_start",(nsp_method *) _wrap_gdk_frame_clock_get_history_start},
  {"get_refresh_info",(nsp_method *) _wrap_gdk_frame_clock_get_refresh_info},
  {"get_timings",(nsp_method *) _wrap_gdk_frame_clock_get_timings},
  {"request_phase",(nsp_method *) _wrap_gdk_frame_clock_request_phase},
  { NULL, NULL}
};

static NspMethods *gdkframeclock_get_methods(void) { return gdkframeclock_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gdkframeclock_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGdkGLContext ----------- */


#define  NspGdkGLContext_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gdkglcontext.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGdkGLContext inherits from GdkDrawContext 
 */

int nsp_type_gdkglcontext_id=0;
NspTypeGdkGLContext *nsp_type_gdkglcontext=NULL;

/*
 * Type object for NspGdkGLContext 
 * all the instance of NspTypeGdkGLContext share the same id. 
 * nsp_type_gdkglcontext: is an instance of NspTypeGdkGLContext 
 *    used for objects of NspGdkGLContext type (i.e built with new_gdkglcontext) 
 * other instances are used for derived classes 
 */
NspTypeGdkGLContext *new_type_gdkglcontext(type_mode mode)
{
  NspTypeGdkGLContext *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gdkglcontext != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gdkglcontext;
    }
  if (( type =  malloc(sizeof(NspTypeGdkDrawContext))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gdkdrawcontext(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gdkglcontext_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gdkglcontext_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gdkglcontext;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gdkglcontext */ 

  top->s_type =  (s_type_func *) nsp_gdkglcontext_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gdkglcontext_type_short_string;
  /* top->create = (create_func*) int_gdkglcontext_create;*/

  /* specific methods for gdkglcontext */

  type->init = (init_func *) init_gdkglcontext;

  /* 
   * NspGdkGLContext interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gdkglcontext_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGdkGLContext called nsp_type_gdkglcontext
       */
      type->id =  nsp_type_gdkglcontext_id = nsp_new_type_id();
      nsp_type_gdkglcontext = type;
      if ( nsp_register_type(nsp_type_gdkglcontext) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gdkglcontext, GDK_TYPE_GL_CONTEXT);
      return ( mode == T_BASE ) ? type : new_type_gdkglcontext(mode);
    }
  else 
    {
      type->id = nsp_type_gdkglcontext_id;
      return type;
    }
}

/*
 * initialize NspGdkGLContext instances 
 * locally and by calling initializer on parent class 
 */

static int init_gdkglcontext(NspGdkGLContext *Obj,NspTypeGdkGLContext *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGdkGLContext 
 */

NspGdkGLContext *new_gdkglcontext() 
{
  NspGdkGLContext *loc;
  /* type must exists */
  nsp_type_gdkglcontext = new_type_gdkglcontext(T_BASE);
  if ( (loc = malloc(sizeof(NspGdkGLContext)))== NULLGDKGLCONTEXT) return loc;
  /* initialize object */
  if ( init_gdkglcontext(loc,nsp_type_gdkglcontext) == FAIL) return NULLGDKGLCONTEXT;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGdkGLContext 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gdkglcontext_type_name[]="GdkGLContext";
static char gdkglcontext_short_type_name[]="GdkGLContext";

static char *nsp_gdkglcontext_type_as_string(void)
{
  return(gdkglcontext_type_name);
}

static char *nsp_gdkglcontext_type_short_string(NspObject *v)
{
  return(gdkglcontext_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGdkGLContext objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGdkGLContext   *nsp_gdkglcontext_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gdkglcontext_id)  == TRUE  ) return ((NspGdkGLContext *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gdkglcontext));
  return NULL;
}

int IsGdkGLContextObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gdkglcontext_id);
}

int IsGdkGLContext(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gdkglcontext_id);
}

NspGdkGLContext  *GetGdkGLContextCopy(Stack stack, int i)
{
  if (  GetGdkGLContext(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGdkGLContext  *GetGdkGLContext(Stack stack, int i)
{
  NspGdkGLContext *M;
  if (( M = nsp_gdkglcontext_object(NthObj(i))) == NULLGDKGLCONTEXT)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGdkGLContext *gdkglcontext_copy(NspGdkGLContext *self)
{
  /* return gdkdrawcontext_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gdkglcontext);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gdkglcontext);
}

/*-------------------------------------------------------------------
 * wrappers for the GdkGLContext
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int _wrap_gdk_gl_context_get_allowed_apis(NspGdkGLContext *self,Stack stack,int rhs,int opt,int lhs)
{
  guint ret;
  CheckRhs(0,0);
    ret =gdk_gl_context_get_allowed_apis(GDK_GL_CONTEXT(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_gl_context_get_api(NspGdkGLContext *self,Stack stack,int rhs,int opt,int lhs)
{
  guint ret;
  CheckRhs(0,0);
    ret =gdk_gl_context_get_api(GDK_GL_CONTEXT(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_gl_context_get_debug_enabled(NspGdkGLContext *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gdk_gl_context_get_debug_enabled(GDK_GL_CONTEXT(self->obj));
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_gl_context_get_display(NspGdkGLContext *self,Stack stack,int rhs,int opt,int lhs)
{
  GdkDisplay *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_gl_context_get_display(GDK_GL_CONTEXT(self->obj));
  nsp_type_gdkdisplay = new_type_gdkdisplay(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkdisplay))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_gl_context_get_forward_compatible(NspGdkGLContext *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gdk_gl_context_get_forward_compatible(GDK_GL_CONTEXT(self->obj));
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

#line 169 "codegen-4.0/gdk.override"
#line 170 "codegen-4.0/gdk-gen.override"
static int
_wrap_gdk_gl_context_get_required_version(NspGObject *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int p_major = 0;
  int p_minor = 0;
  CheckLhs(0,2);
  CheckRhs(0,0);
  gdk_gl_context_get_required_version((GdkGLContext *) self->obj, &p_major, &p_minor);
  if ( nsp_move_double(stack,1,(double) p_major) == FAIL) return RET_BUG;
  if ( lhs >= 2 )
    {
    if ( nsp_move_double(stack,2,(double) p_minor) == FAIL) return RET_BUG;
    }
  return Max(lhs,1);
}

#line 11813 "gdk.c"


static int _wrap_gdk_gl_context_get_shared_context(NspGdkGLContext *self,Stack stack,int rhs,int opt,int lhs)
{
  GdkGLContext *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_gl_context_get_shared_context(GDK_GL_CONTEXT(self->obj));
  nsp_type_gdkglcontext = new_type_gdkglcontext(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkglcontext))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_gl_context_get_surface(NspGdkGLContext *self,Stack stack,int rhs,int opt,int lhs)
{
  GdkSurface *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_gl_context_get_surface(GDK_GL_CONTEXT(self->obj));
  nsp_type_gdksurface = new_type_gdksurface(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdksurface))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_gl_context_get_use_es(NspGdkGLContext *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gdk_gl_context_get_use_es(GDK_GL_CONTEXT(self->obj));
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

#line 189 "codegen-4.0/gdk.override"
#line 190 "codegen-4.0/gdk-gen.override"
static int
_wrap_gdk_gl_context_get_version(NspGObject *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int p_major = 0;
  int p_minor = 0;
  CheckLhs(0,2);
  CheckRhs(0,0);
  gdk_gl_context_get_version((GdkGLContext *) self->obj, &p_major, &p_minor);
  if ( nsp_move_double(stack,1,(double) p_major) == FAIL) return RET_BUG;
  if ( lhs >= 2 )
    {
    if ( nsp_move_double(stack,2,(double) p_minor) == FAIL) return RET_BUG;
    }
  return Max(lhs,1);
}

#line 11868 "gdk.c"


static int _wrap_gdk_gl_context_is_legacy(NspGdkGLContext *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gdk_gl_context_is_legacy(GDK_GL_CONTEXT(self->obj));
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_gl_context_is_shared(NspGdkGLContext *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *other;
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gdkglcontext, &other) == FAIL) return RET_BUG;
    ret =gdk_gl_context_is_shared(GDK_GL_CONTEXT(self->obj),GDK_GL_CONTEXT(other->obj));
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_gl_context_make_current(NspGdkGLContext *self,Stack stack,int rhs,int opt,int lhs)
{
  CheckRhs(0,0);
    gdk_gl_context_make_current(GDK_GL_CONTEXT(self->obj));
  return 0;
}

static int _wrap_gdk_gl_context_realize(NspGdkGLContext *self,Stack stack,int rhs,int opt,int lhs)
{
  GError *error = NULL;
  int ret;
  CheckRhs(0,0);
    ret =gdk_gl_context_realize(GDK_GL_CONTEXT(self->obj),&error);
  if ( error != NULL ) {
    Scierror("%s: gtk error\n%s\n",NspFname(stack),error->message);
    return RET_BUG;
  }
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_gl_context_set_allowed_apis(NspGdkGLContext *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  GdkGLAPI apis;
  NspObject *nsp_apis = NULL;
  if ( GetArgs(stack,rhs,opt,T,&nsp_apis) == FAIL) return RET_BUG;
  if (nspg_flags_get_value(GDK_TYPE_GL_API, nsp_apis, &apis)==FAIL)
      return RET_BUG;
    gdk_gl_context_set_allowed_apis(GDK_GL_CONTEXT(self->obj),apis);
  return 0;
}

static int _wrap_gdk_gl_context_set_debug_enabled(NspGdkGLContext *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_bool, t_end};
  int enabled;
  if ( GetArgs(stack,rhs,opt,T,&enabled) == FAIL) return RET_BUG;
    gdk_gl_context_set_debug_enabled(GDK_GL_CONTEXT(self->obj),enabled);
  return 0;
}

static int _wrap_gdk_gl_context_set_forward_compatible(NspGdkGLContext *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_bool, t_end};
  int compatible;
  if ( GetArgs(stack,rhs,opt,T,&compatible) == FAIL) return RET_BUG;
    gdk_gl_context_set_forward_compatible(GDK_GL_CONTEXT(self->obj),compatible);
  return 0;
}

static int _wrap_gdk_gl_context_set_required_version(NspGdkGLContext *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_int,s_int, t_end};
  int major, minor;
  if ( GetArgs(stack,rhs,opt,T,&major, &minor) == FAIL) return RET_BUG;
    gdk_gl_context_set_required_version(GDK_GL_CONTEXT(self->obj),major,minor);
  return 0;
}

static int _wrap_gdk_gl_context_set_use_es(NspGdkGLContext *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_int, t_end};
  int use_es;
  if ( GetArgs(stack,rhs,opt,T,&use_es) == FAIL) return RET_BUG;
    gdk_gl_context_set_use_es(GDK_GL_CONTEXT(self->obj),use_es);
  return 0;
}

static NspMethods gdkglcontext_methods[] = {
  {"get_allowed_apis",(nsp_method *) _wrap_gdk_gl_context_get_allowed_apis},
  {"get_api",(nsp_method *) _wrap_gdk_gl_context_get_api},
  {"get_debug_enabled",(nsp_method *) _wrap_gdk_gl_context_get_debug_enabled},
  {"get_display",(nsp_method *) _wrap_gdk_gl_context_get_display},
  {"get_forward_compatible",(nsp_method *) _wrap_gdk_gl_context_get_forward_compatible},
  {"get_required_version",(nsp_method *) _wrap_gdk_gl_context_get_required_version},
  {"get_shared_context",(nsp_method *) _wrap_gdk_gl_context_get_shared_context},
  {"get_surface",(nsp_method *) _wrap_gdk_gl_context_get_surface},
  {"get_use_es",(nsp_method *) _wrap_gdk_gl_context_get_use_es},
  {"get_version",(nsp_method *) _wrap_gdk_gl_context_get_version},
  {"is_legacy",(nsp_method *) _wrap_gdk_gl_context_is_legacy},
  {"is_shared",(nsp_method *) _wrap_gdk_gl_context_is_shared},
  {"make_current",(nsp_method *) _wrap_gdk_gl_context_make_current},
  {"realize",(nsp_method *) _wrap_gdk_gl_context_realize},
  {"set_allowed_apis",(nsp_method *) _wrap_gdk_gl_context_set_allowed_apis},
  {"set_debug_enabled",(nsp_method *) _wrap_gdk_gl_context_set_debug_enabled},
  {"set_forward_compatible",(nsp_method *) _wrap_gdk_gl_context_set_forward_compatible},
  {"set_required_version",(nsp_method *) _wrap_gdk_gl_context_set_required_version},
  {"set_use_es",(nsp_method *) _wrap_gdk_gl_context_set_use_es},
  { NULL, NULL}
};

static NspMethods *gdkglcontext_get_methods(void) { return gdkglcontext_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gdkglcontext_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGdkGLTexture ----------- */


#define  NspGdkGLTexture_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gdkgltexture.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGdkGLTexture inherits from GdkTexture 
 * and implements GdkPaintable GIcon GLoadableIcon
 */

int nsp_type_gdkgltexture_id=0;
NspTypeGdkGLTexture *nsp_type_gdkgltexture=NULL;

/*
 * Type object for NspGdkGLTexture 
 * all the instance of NspTypeGdkGLTexture share the same id. 
 * nsp_type_gdkgltexture: is an instance of NspTypeGdkGLTexture 
 *    used for objects of NspGdkGLTexture type (i.e built with new_gdkgltexture) 
 * other instances are used for derived classes 
 */
NspTypeGdkGLTexture *new_type_gdkgltexture(type_mode mode)
{
  NspTypeGdkPaintable *t_gdkpaintable;
  NspTypeGIcon *t_gicon;
  NspTypeGLoadableIcon *t_gloadableicon;
  NspTypeGdkGLTexture *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gdkgltexture != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gdkgltexture;
    }
  if (( type =  malloc(sizeof(NspTypeGdkTexture))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gdktexture(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gdkgltexture_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gdkgltexture_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gdkgltexture;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gdkgltexture */ 

  top->s_type =  (s_type_func *) nsp_gdkgltexture_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gdkgltexture_type_short_string;
  /* top->create = (create_func*) int_gdkgltexture_create;*/

  /* specific methods for gdkgltexture */

  type->init = (init_func *) init_gdkgltexture;

  /* 
   * NspGdkGLTexture interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  t_gdkpaintable = new_type_gdkpaintable(T_DERIVED);
  type->interface = (NspTypeBase * ) t_gdkpaintable;
  t_gicon = new_type_gicon(T_DERIVED);
  type->interface->interface = (NspTypeBase * ) t_gicon;
  t_gloadableicon = new_type_gloadableicon(T_DERIVED);
  type->interface->interface->interface = (NspTypeBase * ) t_gloadableicon;
  if ( nsp_type_gdkgltexture_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGdkGLTexture called nsp_type_gdkgltexture
       */
      type->id =  nsp_type_gdkgltexture_id = nsp_new_type_id();
      nsp_type_gdkgltexture = type;
      if ( nsp_register_type(nsp_type_gdkgltexture) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gdkgltexture, GDK_TYPE_GL_TEXTURE);
      return ( mode == T_BASE ) ? type : new_type_gdkgltexture(mode);
    }
  else 
    {
      type->id = nsp_type_gdkgltexture_id;
      return type;
    }
}

/*
 * initialize NspGdkGLTexture instances 
 * locally and by calling initializer on parent class 
 */

static int init_gdkgltexture(NspGdkGLTexture *Obj,NspTypeGdkGLTexture *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGdkGLTexture 
 */

NspGdkGLTexture *new_gdkgltexture() 
{
  NspGdkGLTexture *loc;
  /* type must exists */
  nsp_type_gdkgltexture = new_type_gdkgltexture(T_BASE);
  if ( (loc = malloc(sizeof(NspGdkGLTexture)))== NULLGDKGLTEXTURE) return loc;
  /* initialize object */
  if ( init_gdkgltexture(loc,nsp_type_gdkgltexture) == FAIL) return NULLGDKGLTEXTURE;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGdkGLTexture 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gdkgltexture_type_name[]="GdkGLTexture";
static char gdkgltexture_short_type_name[]="GdkGLTexture";

static char *nsp_gdkgltexture_type_as_string(void)
{
  return(gdkgltexture_type_name);
}

static char *nsp_gdkgltexture_type_short_string(NspObject *v)
{
  return(gdkgltexture_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGdkGLTexture objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGdkGLTexture   *nsp_gdkgltexture_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gdkgltexture_id)  == TRUE  ) return ((NspGdkGLTexture *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gdkgltexture));
  return NULL;
}

int IsGdkGLTextureObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gdkgltexture_id);
}

int IsGdkGLTexture(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gdkgltexture_id);
}

NspGdkGLTexture  *GetGdkGLTextureCopy(Stack stack, int i)
{
  if (  GetGdkGLTexture(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGdkGLTexture  *GetGdkGLTexture(Stack stack, int i)
{
  NspGdkGLTexture *M;
  if (( M = nsp_gdkgltexture_object(NthObj(i))) == NULLGDKGLTEXTURE)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGdkGLTexture *gdkgltexture_copy(NspGdkGLTexture *self)
{
  /* return gdktexture_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gdkgltexture);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gdkgltexture);
}

/*-------------------------------------------------------------------
 * wrappers for the GdkGLTexture
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int _wrap_gdk_gl_texture_release(NspGdkGLTexture *self,Stack stack,int rhs,int opt,int lhs)
{
  CheckRhs(0,0);
    gdk_gl_texture_release(GDK_GL_TEXTURE(self->obj));
  return 0;
}

static NspMethods gdkgltexture_methods[] = {
  {"release",(nsp_method *) _wrap_gdk_gl_texture_release},
  { NULL, NULL}
};

static NspMethods *gdkgltexture_get_methods(void) { return gdkgltexture_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gdkgltexture_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGdkGLTextureBuilder ----------- */


#define  NspGdkGLTextureBuilder_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gdkgltexturebuilder.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGdkGLTextureBuilder inherits from GObject 
 */

int nsp_type_gdkgltexturebuilder_id=0;
NspTypeGdkGLTextureBuilder *nsp_type_gdkgltexturebuilder=NULL;

/*
 * Type object for NspGdkGLTextureBuilder 
 * all the instance of NspTypeGdkGLTextureBuilder share the same id. 
 * nsp_type_gdkgltexturebuilder: is an instance of NspTypeGdkGLTextureBuilder 
 *    used for objects of NspGdkGLTextureBuilder type (i.e built with new_gdkgltexturebuilder) 
 * other instances are used for derived classes 
 */
NspTypeGdkGLTextureBuilder *new_type_gdkgltexturebuilder(type_mode mode)
{
  NspTypeGdkGLTextureBuilder *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gdkgltexturebuilder != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gdkgltexturebuilder;
    }
  if (( type =  malloc(sizeof(NspTypeGObject))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gobject(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gdkgltexturebuilder_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gdkgltexturebuilder_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gdkgltexturebuilder;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gdkgltexturebuilder */ 

  top->s_type =  (s_type_func *) nsp_gdkgltexturebuilder_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gdkgltexturebuilder_type_short_string;
  /* top->create = (create_func*) int_gdkgltexturebuilder_create;*/

  /* specific methods for gdkgltexturebuilder */

  type->init = (init_func *) init_gdkgltexturebuilder;

  /* 
   * NspGdkGLTextureBuilder interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gdkgltexturebuilder_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGdkGLTextureBuilder called nsp_type_gdkgltexturebuilder
       */
      type->id =  nsp_type_gdkgltexturebuilder_id = nsp_new_type_id();
      nsp_type_gdkgltexturebuilder = type;
      if ( nsp_register_type(nsp_type_gdkgltexturebuilder) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gdkgltexturebuilder, GDK_TYPE_GL_TEXTURE_BUILDER);
      return ( mode == T_BASE ) ? type : new_type_gdkgltexturebuilder(mode);
    }
  else 
    {
      type->id = nsp_type_gdkgltexturebuilder_id;
      return type;
    }
}

/*
 * initialize NspGdkGLTextureBuilder instances 
 * locally and by calling initializer on parent class 
 */

static int init_gdkgltexturebuilder(NspGdkGLTextureBuilder *Obj,NspTypeGdkGLTextureBuilder *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGdkGLTextureBuilder 
 */

NspGdkGLTextureBuilder *new_gdkgltexturebuilder() 
{
  NspGdkGLTextureBuilder *loc;
  /* type must exists */
  nsp_type_gdkgltexturebuilder = new_type_gdkgltexturebuilder(T_BASE);
  if ( (loc = malloc(sizeof(NspGdkGLTextureBuilder)))== NULLGDKGLTEXTUREBUILDER) return loc;
  /* initialize object */
  if ( init_gdkgltexturebuilder(loc,nsp_type_gdkgltexturebuilder) == FAIL) return NULLGDKGLTEXTUREBUILDER;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGdkGLTextureBuilder 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gdkgltexturebuilder_type_name[]="GdkGLTextureBuilder";
static char gdkgltexturebuilder_short_type_name[]="GdkGLTextureBuilder";

static char *nsp_gdkgltexturebuilder_type_as_string(void)
{
  return(gdkgltexturebuilder_type_name);
}

static char *nsp_gdkgltexturebuilder_type_short_string(NspObject *v)
{
  return(gdkgltexturebuilder_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGdkGLTextureBuilder objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGdkGLTextureBuilder   *nsp_gdkgltexturebuilder_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gdkgltexturebuilder_id)  == TRUE  ) return ((NspGdkGLTextureBuilder *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gdkgltexturebuilder));
  return NULL;
}

int IsGdkGLTextureBuilderObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gdkgltexturebuilder_id);
}

int IsGdkGLTextureBuilder(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gdkgltexturebuilder_id);
}

NspGdkGLTextureBuilder  *GetGdkGLTextureBuilderCopy(Stack stack, int i)
{
  if (  GetGdkGLTextureBuilder(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGdkGLTextureBuilder  *GetGdkGLTextureBuilder(Stack stack, int i)
{
  NspGdkGLTextureBuilder *M;
  if (( M = nsp_gdkgltexturebuilder_object(NthObj(i))) == NULLGDKGLTEXTUREBUILDER)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGdkGLTextureBuilder *gdkgltexturebuilder_copy(NspGdkGLTextureBuilder *self)
{
  /* return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gdkgltexturebuilder);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gdkgltexturebuilder);
}

/*-------------------------------------------------------------------
 * wrappers for the GdkGLTextureBuilder
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int
_wrap_gdk_gl_texture_builder_new (Stack stack, int rhs, int opt, int lhs)
{
  GObject *ret; NspObject *nsp_ret;
  CheckRhs(0,0);
  if ((ret = (GObject *)gdk_gl_texture_builder_new())== NULL) return RET_BUG;

  nsp_type_gdkgltexturebuilder = new_type_gdkgltexturebuilder(T_BASE);
  nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkgltexturebuilder);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_gl_texture_builder_get_color_state(NspGdkGLTextureBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  GdkColorState *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_gl_texture_builder_get_color_state(GDK_GL_TEXTURE_BUILDER(self->obj));
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GDK_TYPE_COLOR_STATE, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_gdkcolorstate))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_gl_texture_builder_get_context(NspGdkGLTextureBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  GdkGLContext *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_gl_texture_builder_get_context(GDK_GL_TEXTURE_BUILDER(self->obj));
  nsp_type_gdkglcontext = new_type_gdkglcontext(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkglcontext))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_gl_texture_builder_get_format(NspGdkGLTextureBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  gint ret;
  CheckRhs(0,0);
    ret =gdk_gl_texture_builder_get_format(GDK_GL_TEXTURE_BUILDER(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_gl_texture_builder_get_has_mipmap(NspGdkGLTextureBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gdk_gl_texture_builder_get_has_mipmap(GDK_GL_TEXTURE_BUILDER(self->obj));
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_gl_texture_builder_get_height(NspGdkGLTextureBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gdk_gl_texture_builder_get_height(GDK_GL_TEXTURE_BUILDER(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_gl_texture_builder_get_id(NspGdkGLTextureBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gdk_gl_texture_builder_get_id(GDK_GL_TEXTURE_BUILDER(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_gl_texture_builder_get_update_region(NspGdkGLTextureBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  cairo_region_t *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_gl_texture_builder_get_update_region(GDK_GL_TEXTURE_BUILDER(self->obj));
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,CAIRO_GOBJECT_TYPE_REGION, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_cairo_region_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_gl_texture_builder_get_update_texture(NspGdkGLTextureBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  GdkTexture *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_gl_texture_builder_get_update_texture(GDK_GL_TEXTURE_BUILDER(self->obj));
  nsp_type_gdktexture = new_type_gdktexture(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdktexture))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_gl_texture_builder_get_width(NspGdkGLTextureBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gdk_gl_texture_builder_get_width(GDK_GL_TEXTURE_BUILDER(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_gl_texture_builder_set_color_state(NspGdkGLTextureBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  GdkColorState *color_state = NULL;
  NspObject *nsp_color_state = NULL;
  if ( GetArgs(stack,rhs,opt,T,&nsp_color_state) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_color_state, GDK_TYPE_COLOR_STATE))
      color_state = nspg_boxed_get(nsp_color_state, GdkColorState);
  else {
      Scierror( "Error: color_state should be a GdkColorState\n");
      return RET_BUG;
  }
    gdk_gl_texture_builder_set_color_state(GDK_GL_TEXTURE_BUILDER(self->obj),color_state);
  return 0;
}

static int _wrap_gdk_gl_texture_builder_set_context(NspGdkGLTextureBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *context;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gdkglcontext, &context) == FAIL) return RET_BUG;
    gdk_gl_texture_builder_set_context(GDK_GL_TEXTURE_BUILDER(self->obj),GDK_GL_CONTEXT(context->obj));
  return 0;
}

static int _wrap_gdk_gl_texture_builder_set_format(NspGdkGLTextureBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  GdkMemoryFormat format;
  NspObject *nsp_format = NULL;
  if ( GetArgs(stack,rhs,opt,T,&nsp_format) == FAIL) return RET_BUG;
  if (nspg_enum_get_value(GDK_TYPE_MEMORY_FORMAT, nsp_format, &format)== FAIL)
      return RET_BUG;
    gdk_gl_texture_builder_set_format(GDK_GL_TEXTURE_BUILDER(self->obj),format);
  return 0;
}

static int _wrap_gdk_gl_texture_builder_set_has_mipmap(NspGdkGLTextureBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_bool, t_end};
  int has_mipmap;
  if ( GetArgs(stack,rhs,opt,T,&has_mipmap) == FAIL) return RET_BUG;
    gdk_gl_texture_builder_set_has_mipmap(GDK_GL_TEXTURE_BUILDER(self->obj),has_mipmap);
  return 0;
}

static int _wrap_gdk_gl_texture_builder_set_height(NspGdkGLTextureBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_int, t_end};
  int height;
  if ( GetArgs(stack,rhs,opt,T,&height) == FAIL) return RET_BUG;
    gdk_gl_texture_builder_set_height(GDK_GL_TEXTURE_BUILDER(self->obj),height);
  return 0;
}

static int _wrap_gdk_gl_texture_builder_set_id(NspGdkGLTextureBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_int, t_end};
  int id;
  if ( GetArgs(stack,rhs,opt,T,&id) == FAIL) return RET_BUG;
    gdk_gl_texture_builder_set_id(GDK_GL_TEXTURE_BUILDER(self->obj),id);
  return 0;
}

static int _wrap_gdk_gl_texture_builder_set_update_region(NspGdkGLTextureBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  cairo_region_t *region = NULL;
  NspObject *nsp_region = NULL;
  if ( GetArgs(stack,rhs,opt,T,&nsp_region) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_region, CAIRO_GOBJECT_TYPE_REGION))
      region = nspg_boxed_get(nsp_region, cairo_region_t);
  else {
      Scierror( "Error: region should be a cairo_region_t\n");
      return RET_BUG;
  }
    gdk_gl_texture_builder_set_update_region(GDK_GL_TEXTURE_BUILDER(self->obj),region);
  return 0;
}

static int _wrap_gdk_gl_texture_builder_set_update_texture(NspGdkGLTextureBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *texture;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gdktexture, &texture) == FAIL) return RET_BUG;
    gdk_gl_texture_builder_set_update_texture(GDK_GL_TEXTURE_BUILDER(self->obj),GDK_TEXTURE(texture->obj));
  return 0;
}

static int _wrap_gdk_gl_texture_builder_set_width(NspGdkGLTextureBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_int, t_end};
  int width;
  if ( GetArgs(stack,rhs,opt,T,&width) == FAIL) return RET_BUG;
    gdk_gl_texture_builder_set_width(GDK_GL_TEXTURE_BUILDER(self->obj),width);
  return 0;
}

static NspMethods gdkgltexturebuilder_methods[] = {
  {"get_color_state",(nsp_method *) _wrap_gdk_gl_texture_builder_get_color_state},
  {"get_context",(nsp_method *) _wrap_gdk_gl_texture_builder_get_context},
  {"get_format",(nsp_method *) _wrap_gdk_gl_texture_builder_get_format},
  {"get_has_mipmap",(nsp_method *) _wrap_gdk_gl_texture_builder_get_has_mipmap},
  {"get_height",(nsp_method *) _wrap_gdk_gl_texture_builder_get_height},
  {"get_id",(nsp_method *) _wrap_gdk_gl_texture_builder_get_id},
  {"get_update_region",(nsp_method *) _wrap_gdk_gl_texture_builder_get_update_region},
  {"get_update_texture",(nsp_method *) _wrap_gdk_gl_texture_builder_get_update_texture},
  {"get_width",(nsp_method *) _wrap_gdk_gl_texture_builder_get_width},
  {"set_color_state",(nsp_method *) _wrap_gdk_gl_texture_builder_set_color_state},
  {"set_context",(nsp_method *) _wrap_gdk_gl_texture_builder_set_context},
  {"set_format",(nsp_method *) _wrap_gdk_gl_texture_builder_set_format},
  {"set_has_mipmap",(nsp_method *) _wrap_gdk_gl_texture_builder_set_has_mipmap},
  {"set_height",(nsp_method *) _wrap_gdk_gl_texture_builder_set_height},
  {"set_id",(nsp_method *) _wrap_gdk_gl_texture_builder_set_id},
  {"set_update_region",(nsp_method *) _wrap_gdk_gl_texture_builder_set_update_region},
  {"set_update_texture",(nsp_method *) _wrap_gdk_gl_texture_builder_set_update_texture},
  {"set_width",(nsp_method *) _wrap_gdk_gl_texture_builder_set_width},
  { NULL, NULL}
};

static NspMethods *gdkgltexturebuilder_get_methods(void) { return gdkgltexturebuilder_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gdkgltexturebuilder_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGdkMemoryTexture ----------- */


#define  NspGdkMemoryTexture_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gdkmemorytexture.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGdkMemoryTexture inherits from GdkTexture 
 * and implements GdkPaintable GIcon GLoadableIcon
 */

int nsp_type_gdkmemorytexture_id=0;
NspTypeGdkMemoryTexture *nsp_type_gdkmemorytexture=NULL;

/*
 * Type object for NspGdkMemoryTexture 
 * all the instance of NspTypeGdkMemoryTexture share the same id. 
 * nsp_type_gdkmemorytexture: is an instance of NspTypeGdkMemoryTexture 
 *    used for objects of NspGdkMemoryTexture type (i.e built with new_gdkmemorytexture) 
 * other instances are used for derived classes 
 */
NspTypeGdkMemoryTexture *new_type_gdkmemorytexture(type_mode mode)
{
  NspTypeGdkPaintable *t_gdkpaintable;
  NspTypeGIcon *t_gicon;
  NspTypeGLoadableIcon *t_gloadableicon;
  NspTypeGdkMemoryTexture *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gdkmemorytexture != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gdkmemorytexture;
    }
  if (( type =  malloc(sizeof(NspTypeGdkTexture))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gdktexture(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gdkmemorytexture_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gdkmemorytexture_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gdkmemorytexture;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gdkmemorytexture */ 

  top->s_type =  (s_type_func *) nsp_gdkmemorytexture_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gdkmemorytexture_type_short_string;
  /* top->create = (create_func*) int_gdkmemorytexture_create;*/

  /* specific methods for gdkmemorytexture */

  type->init = (init_func *) init_gdkmemorytexture;

  /* 
   * NspGdkMemoryTexture interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  t_gdkpaintable = new_type_gdkpaintable(T_DERIVED);
  type->interface = (NspTypeBase * ) t_gdkpaintable;
  t_gicon = new_type_gicon(T_DERIVED);
  type->interface->interface = (NspTypeBase * ) t_gicon;
  t_gloadableicon = new_type_gloadableicon(T_DERIVED);
  type->interface->interface->interface = (NspTypeBase * ) t_gloadableicon;
  if ( nsp_type_gdkmemorytexture_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGdkMemoryTexture called nsp_type_gdkmemorytexture
       */
      type->id =  nsp_type_gdkmemorytexture_id = nsp_new_type_id();
      nsp_type_gdkmemorytexture = type;
      if ( nsp_register_type(nsp_type_gdkmemorytexture) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gdkmemorytexture, GDK_TYPE_MEMORY_TEXTURE);
      return ( mode == T_BASE ) ? type : new_type_gdkmemorytexture(mode);
    }
  else 
    {
      type->id = nsp_type_gdkmemorytexture_id;
      return type;
    }
}

/*
 * initialize NspGdkMemoryTexture instances 
 * locally and by calling initializer on parent class 
 */

static int init_gdkmemorytexture(NspGdkMemoryTexture *Obj,NspTypeGdkMemoryTexture *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGdkMemoryTexture 
 */

NspGdkMemoryTexture *new_gdkmemorytexture() 
{
  NspGdkMemoryTexture *loc;
  /* type must exists */
  nsp_type_gdkmemorytexture = new_type_gdkmemorytexture(T_BASE);
  if ( (loc = malloc(sizeof(NspGdkMemoryTexture)))== NULLGDKMEMORYTEXTURE) return loc;
  /* initialize object */
  if ( init_gdkmemorytexture(loc,nsp_type_gdkmemorytexture) == FAIL) return NULLGDKMEMORYTEXTURE;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGdkMemoryTexture 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gdkmemorytexture_type_name[]="GdkMemoryTexture";
static char gdkmemorytexture_short_type_name[]="GdkMemoryTexture";

static char *nsp_gdkmemorytexture_type_as_string(void)
{
  return(gdkmemorytexture_type_name);
}

static char *nsp_gdkmemorytexture_type_short_string(NspObject *v)
{
  return(gdkmemorytexture_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGdkMemoryTexture objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGdkMemoryTexture   *nsp_gdkmemorytexture_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gdkmemorytexture_id)  == TRUE  ) return ((NspGdkMemoryTexture *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gdkmemorytexture));
  return NULL;
}

int IsGdkMemoryTextureObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gdkmemorytexture_id);
}

int IsGdkMemoryTexture(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gdkmemorytexture_id);
}

NspGdkMemoryTexture  *GetGdkMemoryTextureCopy(Stack stack, int i)
{
  if (  GetGdkMemoryTexture(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGdkMemoryTexture  *GetGdkMemoryTexture(Stack stack, int i)
{
  NspGdkMemoryTexture *M;
  if (( M = nsp_gdkmemorytexture_object(NthObj(i))) == NULLGDKMEMORYTEXTURE)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGdkMemoryTexture *gdkmemorytexture_copy(NspGdkMemoryTexture *self)
{
  /* return gdktexture_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gdkmemorytexture);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gdkmemorytexture);
}

/*-------------------------------------------------------------------
 * wrappers for the GdkMemoryTexture
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static NspMethods *gdkmemorytexture_get_methods(void) { return NULL;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gdkmemorytexture_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGdkMemoryTextureBuilder ----------- */


#define  NspGdkMemoryTextureBuilder_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gdkmemorytexturebuilder.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGdkMemoryTextureBuilder inherits from GObject 
 */

int nsp_type_gdkmemorytexturebuilder_id=0;
NspTypeGdkMemoryTextureBuilder *nsp_type_gdkmemorytexturebuilder=NULL;

/*
 * Type object for NspGdkMemoryTextureBuilder 
 * all the instance of NspTypeGdkMemoryTextureBuilder share the same id. 
 * nsp_type_gdkmemorytexturebuilder: is an instance of NspTypeGdkMemoryTextureBuilder 
 *    used for objects of NspGdkMemoryTextureBuilder type (i.e built with new_gdkmemorytexturebuilder) 
 * other instances are used for derived classes 
 */
NspTypeGdkMemoryTextureBuilder *new_type_gdkmemorytexturebuilder(type_mode mode)
{
  NspTypeGdkMemoryTextureBuilder *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gdkmemorytexturebuilder != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gdkmemorytexturebuilder;
    }
  if (( type =  malloc(sizeof(NspTypeGObject))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gobject(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gdkmemorytexturebuilder_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gdkmemorytexturebuilder_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gdkmemorytexturebuilder;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gdkmemorytexturebuilder */ 

  top->s_type =  (s_type_func *) nsp_gdkmemorytexturebuilder_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gdkmemorytexturebuilder_type_short_string;
  /* top->create = (create_func*) int_gdkmemorytexturebuilder_create;*/

  /* specific methods for gdkmemorytexturebuilder */

  type->init = (init_func *) init_gdkmemorytexturebuilder;

  /* 
   * NspGdkMemoryTextureBuilder interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gdkmemorytexturebuilder_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGdkMemoryTextureBuilder called nsp_type_gdkmemorytexturebuilder
       */
      type->id =  nsp_type_gdkmemorytexturebuilder_id = nsp_new_type_id();
      nsp_type_gdkmemorytexturebuilder = type;
      if ( nsp_register_type(nsp_type_gdkmemorytexturebuilder) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gdkmemorytexturebuilder, GDK_TYPE_MEMORY_TEXTURE_BUILDER);
      return ( mode == T_BASE ) ? type : new_type_gdkmemorytexturebuilder(mode);
    }
  else 
    {
      type->id = nsp_type_gdkmemorytexturebuilder_id;
      return type;
    }
}

/*
 * initialize NspGdkMemoryTextureBuilder instances 
 * locally and by calling initializer on parent class 
 */

static int init_gdkmemorytexturebuilder(NspGdkMemoryTextureBuilder *Obj,NspTypeGdkMemoryTextureBuilder *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGdkMemoryTextureBuilder 
 */

NspGdkMemoryTextureBuilder *new_gdkmemorytexturebuilder() 
{
  NspGdkMemoryTextureBuilder *loc;
  /* type must exists */
  nsp_type_gdkmemorytexturebuilder = new_type_gdkmemorytexturebuilder(T_BASE);
  if ( (loc = malloc(sizeof(NspGdkMemoryTextureBuilder)))== NULLGDKMEMORYTEXTUREBUILDER) return loc;
  /* initialize object */
  if ( init_gdkmemorytexturebuilder(loc,nsp_type_gdkmemorytexturebuilder) == FAIL) return NULLGDKMEMORYTEXTUREBUILDER;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGdkMemoryTextureBuilder 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gdkmemorytexturebuilder_type_name[]="GdkMemoryTextureBuilder";
static char gdkmemorytexturebuilder_short_type_name[]="GdkMemoryTextureBuilder";

static char *nsp_gdkmemorytexturebuilder_type_as_string(void)
{
  return(gdkmemorytexturebuilder_type_name);
}

static char *nsp_gdkmemorytexturebuilder_type_short_string(NspObject *v)
{
  return(gdkmemorytexturebuilder_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGdkMemoryTextureBuilder objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGdkMemoryTextureBuilder   *nsp_gdkmemorytexturebuilder_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gdkmemorytexturebuilder_id)  == TRUE  ) return ((NspGdkMemoryTextureBuilder *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gdkmemorytexturebuilder));
  return NULL;
}

int IsGdkMemoryTextureBuilderObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gdkmemorytexturebuilder_id);
}

int IsGdkMemoryTextureBuilder(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gdkmemorytexturebuilder_id);
}

NspGdkMemoryTextureBuilder  *GetGdkMemoryTextureBuilderCopy(Stack stack, int i)
{
  if (  GetGdkMemoryTextureBuilder(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGdkMemoryTextureBuilder  *GetGdkMemoryTextureBuilder(Stack stack, int i)
{
  NspGdkMemoryTextureBuilder *M;
  if (( M = nsp_gdkmemorytexturebuilder_object(NthObj(i))) == NULLGDKMEMORYTEXTUREBUILDER)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGdkMemoryTextureBuilder *gdkmemorytexturebuilder_copy(NspGdkMemoryTextureBuilder *self)
{
  /* return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gdkmemorytexturebuilder);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gdkmemorytexturebuilder);
}

/*-------------------------------------------------------------------
 * wrappers for the GdkMemoryTextureBuilder
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int
_wrap_gdk_memory_texture_builder_new (Stack stack, int rhs, int opt, int lhs)
{
  GObject *ret; NspObject *nsp_ret;
  CheckRhs(0,0);
  if ((ret = (GObject *)gdk_memory_texture_builder_new())== NULL) return RET_BUG;

  nsp_type_gdkmemorytexturebuilder = new_type_gdkmemorytexturebuilder(T_BASE);
  nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkmemorytexturebuilder);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_memory_texture_builder_build(NspGdkMemoryTextureBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  GdkTexture *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_memory_texture_builder_build(GDK_MEMORY_TEXTURE_BUILDER(self->obj));
  nsp_type_gdktexture = new_type_gdktexture(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdktexture))== NULL) return RET_BUG;
  if (ret != NULL) g_object_unref(ret);
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_memory_texture_builder_get_color_state(NspGdkMemoryTextureBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  GdkColorState *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_memory_texture_builder_get_color_state(GDK_MEMORY_TEXTURE_BUILDER(self->obj));
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GDK_TYPE_COLOR_STATE, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_gdkcolorstate))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_memory_texture_builder_get_format(NspGdkMemoryTextureBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  gint ret;
  CheckRhs(0,0);
    ret =gdk_memory_texture_builder_get_format(GDK_MEMORY_TEXTURE_BUILDER(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_memory_texture_builder_get_height(NspGdkMemoryTextureBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gdk_memory_texture_builder_get_height(GDK_MEMORY_TEXTURE_BUILDER(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_memory_texture_builder_get_offset(NspGdkMemoryTextureBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_int, t_end};
  int plane, ret;
  if ( GetArgs(stack,rhs,opt,T,&plane) == FAIL) return RET_BUG;
    ret =gdk_memory_texture_builder_get_offset(GDK_MEMORY_TEXTURE_BUILDER(self->obj),plane);
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_memory_texture_builder_get_stride(NspGdkMemoryTextureBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gdk_memory_texture_builder_get_stride(GDK_MEMORY_TEXTURE_BUILDER(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_memory_texture_builder_get_stride_for_plane(NspGdkMemoryTextureBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_int, t_end};
  int plane, ret;
  if ( GetArgs(stack,rhs,opt,T,&plane) == FAIL) return RET_BUG;
    ret =gdk_memory_texture_builder_get_stride_for_plane(GDK_MEMORY_TEXTURE_BUILDER(self->obj),plane);
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_memory_texture_builder_get_update_region(NspGdkMemoryTextureBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  cairo_region_t *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_memory_texture_builder_get_update_region(GDK_MEMORY_TEXTURE_BUILDER(self->obj));
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,CAIRO_GOBJECT_TYPE_REGION, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_cairo_region_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_memory_texture_builder_get_update_texture(NspGdkMemoryTextureBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  GdkTexture *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_memory_texture_builder_get_update_texture(GDK_MEMORY_TEXTURE_BUILDER(self->obj));
  nsp_type_gdktexture = new_type_gdktexture(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdktexture))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_memory_texture_builder_get_width(NspGdkMemoryTextureBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gdk_memory_texture_builder_get_width(GDK_MEMORY_TEXTURE_BUILDER(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_memory_texture_builder_set_color_state(NspGdkMemoryTextureBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  GdkColorState *color_state = NULL;
  NspObject *nsp_color_state = NULL;
  if ( GetArgs(stack,rhs,opt,T,&nsp_color_state) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_color_state, GDK_TYPE_COLOR_STATE))
      color_state = nspg_boxed_get(nsp_color_state, GdkColorState);
  else {
      Scierror( "Error: color_state should be a GdkColorState\n");
      return RET_BUG;
  }
    gdk_memory_texture_builder_set_color_state(GDK_MEMORY_TEXTURE_BUILDER(self->obj),color_state);
  return 0;
}

static int _wrap_gdk_memory_texture_builder_set_format(NspGdkMemoryTextureBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  GdkMemoryFormat format;
  NspObject *nsp_format = NULL;
  if ( GetArgs(stack,rhs,opt,T,&nsp_format) == FAIL) return RET_BUG;
  if (nspg_enum_get_value(GDK_TYPE_MEMORY_FORMAT, nsp_format, &format)== FAIL)
      return RET_BUG;
    gdk_memory_texture_builder_set_format(GDK_MEMORY_TEXTURE_BUILDER(self->obj),format);
  return 0;
}

static int _wrap_gdk_memory_texture_builder_set_height(NspGdkMemoryTextureBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_int, t_end};
  int height;
  if ( GetArgs(stack,rhs,opt,T,&height) == FAIL) return RET_BUG;
    gdk_memory_texture_builder_set_height(GDK_MEMORY_TEXTURE_BUILDER(self->obj),height);
  return 0;
}

static int _wrap_gdk_memory_texture_builder_set_offset(NspGdkMemoryTextureBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_int,s_int, t_end};
  int plane, offset;
  if ( GetArgs(stack,rhs,opt,T,&plane, &offset) == FAIL) return RET_BUG;
    gdk_memory_texture_builder_set_offset(GDK_MEMORY_TEXTURE_BUILDER(self->obj),plane,offset);
  return 0;
}

static int _wrap_gdk_memory_texture_builder_set_stride(NspGdkMemoryTextureBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_int, t_end};
  int stride;
  if ( GetArgs(stack,rhs,opt,T,&stride) == FAIL) return RET_BUG;
    gdk_memory_texture_builder_set_stride(GDK_MEMORY_TEXTURE_BUILDER(self->obj),stride);
  return 0;
}

static int _wrap_gdk_memory_texture_builder_set_stride_for_plane(NspGdkMemoryTextureBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_int,s_int, t_end};
  int plane, stride;
  if ( GetArgs(stack,rhs,opt,T,&plane, &stride) == FAIL) return RET_BUG;
    gdk_memory_texture_builder_set_stride_for_plane(GDK_MEMORY_TEXTURE_BUILDER(self->obj),plane,stride);
  return 0;
}

static int _wrap_gdk_memory_texture_builder_set_update_region(NspGdkMemoryTextureBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  cairo_region_t *region = NULL;
  NspObject *nsp_region = NULL;
  if ( GetArgs(stack,rhs,opt,T,&nsp_region) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_region, CAIRO_GOBJECT_TYPE_REGION))
      region = nspg_boxed_get(nsp_region, cairo_region_t);
  else {
      Scierror( "Error: region should be a cairo_region_t\n");
      return RET_BUG;
  }
    gdk_memory_texture_builder_set_update_region(GDK_MEMORY_TEXTURE_BUILDER(self->obj),region);
  return 0;
}

static int _wrap_gdk_memory_texture_builder_set_update_texture(NspGdkMemoryTextureBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *texture;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gdktexture, &texture) == FAIL) return RET_BUG;
    gdk_memory_texture_builder_set_update_texture(GDK_MEMORY_TEXTURE_BUILDER(self->obj),GDK_TEXTURE(texture->obj));
  return 0;
}

static int _wrap_gdk_memory_texture_builder_set_width(NspGdkMemoryTextureBuilder *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_int, t_end};
  int width;
  if ( GetArgs(stack,rhs,opt,T,&width) == FAIL) return RET_BUG;
    gdk_memory_texture_builder_set_width(GDK_MEMORY_TEXTURE_BUILDER(self->obj),width);
  return 0;
}

static NspMethods gdkmemorytexturebuilder_methods[] = {
  {"build",(nsp_method *) _wrap_gdk_memory_texture_builder_build},
  {"get_color_state",(nsp_method *) _wrap_gdk_memory_texture_builder_get_color_state},
  {"get_format",(nsp_method *) _wrap_gdk_memory_texture_builder_get_format},
  {"get_height",(nsp_method *) _wrap_gdk_memory_texture_builder_get_height},
  {"get_offset",(nsp_method *) _wrap_gdk_memory_texture_builder_get_offset},
  {"get_stride",(nsp_method *) _wrap_gdk_memory_texture_builder_get_stride},
  {"get_stride_for_plane",(nsp_method *) _wrap_gdk_memory_texture_builder_get_stride_for_plane},
  {"get_update_region",(nsp_method *) _wrap_gdk_memory_texture_builder_get_update_region},
  {"get_update_texture",(nsp_method *) _wrap_gdk_memory_texture_builder_get_update_texture},
  {"get_width",(nsp_method *) _wrap_gdk_memory_texture_builder_get_width},
  {"set_color_state",(nsp_method *) _wrap_gdk_memory_texture_builder_set_color_state},
  {"set_format",(nsp_method *) _wrap_gdk_memory_texture_builder_set_format},
  {"set_height",(nsp_method *) _wrap_gdk_memory_texture_builder_set_height},
  {"set_offset",(nsp_method *) _wrap_gdk_memory_texture_builder_set_offset},
  {"set_stride",(nsp_method *) _wrap_gdk_memory_texture_builder_set_stride},
  {"set_stride_for_plane",(nsp_method *) _wrap_gdk_memory_texture_builder_set_stride_for_plane},
  {"set_update_region",(nsp_method *) _wrap_gdk_memory_texture_builder_set_update_region},
  {"set_update_texture",(nsp_method *) _wrap_gdk_memory_texture_builder_set_update_texture},
  {"set_width",(nsp_method *) _wrap_gdk_memory_texture_builder_set_width},
  { NULL, NULL}
};

static NspMethods *gdkmemorytexturebuilder_get_methods(void) { return gdkmemorytexturebuilder_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gdkmemorytexturebuilder_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGdkMonitor ----------- */


#define  NspGdkMonitor_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gdkmonitor.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGdkMonitor inherits from GObject 
 */

int nsp_type_gdkmonitor_id=0;
NspTypeGdkMonitor *nsp_type_gdkmonitor=NULL;

/*
 * Type object for NspGdkMonitor 
 * all the instance of NspTypeGdkMonitor share the same id. 
 * nsp_type_gdkmonitor: is an instance of NspTypeGdkMonitor 
 *    used for objects of NspGdkMonitor type (i.e built with new_gdkmonitor) 
 * other instances are used for derived classes 
 */
NspTypeGdkMonitor *new_type_gdkmonitor(type_mode mode)
{
  NspTypeGdkMonitor *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gdkmonitor != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gdkmonitor;
    }
  if (( type =  malloc(sizeof(NspTypeGObject))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gobject(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gdkmonitor_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gdkmonitor_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gdkmonitor;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gdkmonitor */ 

  top->s_type =  (s_type_func *) nsp_gdkmonitor_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gdkmonitor_type_short_string;
  /* top->create = (create_func*) int_gdkmonitor_create;*/

  /* specific methods for gdkmonitor */

  type->init = (init_func *) init_gdkmonitor;

  /* 
   * NspGdkMonitor interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gdkmonitor_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGdkMonitor called nsp_type_gdkmonitor
       */
      type->id =  nsp_type_gdkmonitor_id = nsp_new_type_id();
      nsp_type_gdkmonitor = type;
      if ( nsp_register_type(nsp_type_gdkmonitor) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gdkmonitor, GDK_TYPE_MONITOR);
      return ( mode == T_BASE ) ? type : new_type_gdkmonitor(mode);
    }
  else 
    {
      type->id = nsp_type_gdkmonitor_id;
      return type;
    }
}

/*
 * initialize NspGdkMonitor instances 
 * locally and by calling initializer on parent class 
 */

static int init_gdkmonitor(NspGdkMonitor *Obj,NspTypeGdkMonitor *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGdkMonitor 
 */

NspGdkMonitor *new_gdkmonitor() 
{
  NspGdkMonitor *loc;
  /* type must exists */
  nsp_type_gdkmonitor = new_type_gdkmonitor(T_BASE);
  if ( (loc = malloc(sizeof(NspGdkMonitor)))== NULLGDKMONITOR) return loc;
  /* initialize object */
  if ( init_gdkmonitor(loc,nsp_type_gdkmonitor) == FAIL) return NULLGDKMONITOR;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGdkMonitor 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gdkmonitor_type_name[]="GdkMonitor";
static char gdkmonitor_short_type_name[]="GdkMonitor";

static char *nsp_gdkmonitor_type_as_string(void)
{
  return(gdkmonitor_type_name);
}

static char *nsp_gdkmonitor_type_short_string(NspObject *v)
{
  return(gdkmonitor_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGdkMonitor objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGdkMonitor   *nsp_gdkmonitor_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gdkmonitor_id)  == TRUE  ) return ((NspGdkMonitor *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gdkmonitor));
  return NULL;
}

int IsGdkMonitorObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gdkmonitor_id);
}

int IsGdkMonitor(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gdkmonitor_id);
}

NspGdkMonitor  *GetGdkMonitorCopy(Stack stack, int i)
{
  if (  GetGdkMonitor(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGdkMonitor  *GetGdkMonitor(Stack stack, int i)
{
  NspGdkMonitor *M;
  if (( M = nsp_gdkmonitor_object(NthObj(i))) == NULLGDKMONITOR)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGdkMonitor *gdkmonitor_copy(NspGdkMonitor *self)
{
  /* return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gdkmonitor);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gdkmonitor);
}

/*-------------------------------------------------------------------
 * wrappers for the GdkMonitor
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int _wrap_gdk_monitor_get_connector(NspGdkMonitor *self,Stack stack,int rhs,int opt,int lhs)
{
  const gchar *ret;
  CheckRhs(0,0);
    ret =gdk_monitor_get_connector(GDK_MONITOR(self->obj));
  if ( nsp_move_string(stack,1,(ret) ? ret: "",-1)== FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_monitor_get_description(NspGdkMonitor *self,Stack stack,int rhs,int opt,int lhs)
{
  const gchar *ret;
  CheckRhs(0,0);
    ret =gdk_monitor_get_description(GDK_MONITOR(self->obj));
  if ( nsp_move_string(stack,1,(ret) ? ret: "",-1)== FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_monitor_get_display(NspGdkMonitor *self,Stack stack,int rhs,int opt,int lhs)
{
  GdkDisplay *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_monitor_get_display(GDK_MONITOR(self->obj));
  nsp_type_gdkdisplay = new_type_gdkdisplay(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkdisplay))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

#line 209 "codegen-4.0/gdk.override"
#line 210 "codegen-4.0/gdk-gen.override"
static int
_wrap_gdk_monitor_get_geometry(NspGObject *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  NspObject *nsp_o = NULL;
  GdkRectangle p_geometry;
  CheckLhs(0,1);
  CheckRhs(0,0);
  gdk_monitor_get_geometry((GdkMonitor *) self->obj, &p_geometry);
  nsp_type_gdkrectangle = new_type_gdkrectangle(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GDK_TYPE_RECTANGLE,&p_geometry,TRUE,TRUE,(NspTypeBase *) nsp_type_gdkrectangle)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 13528 "gdk.c"


static int _wrap_gdk_monitor_get_height_mm(NspGdkMonitor *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gdk_monitor_get_height_mm(GDK_MONITOR(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_monitor_get_manufacturer(NspGdkMonitor *self,Stack stack,int rhs,int opt,int lhs)
{
  const gchar *ret;
  CheckRhs(0,0);
    ret =gdk_monitor_get_manufacturer(GDK_MONITOR(self->obj));
  if ( nsp_move_string(stack,1,(ret) ? ret: "",-1)== FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_monitor_get_model(NspGdkMonitor *self,Stack stack,int rhs,int opt,int lhs)
{
  const gchar *ret;
  CheckRhs(0,0);
    ret =gdk_monitor_get_model(GDK_MONITOR(self->obj));
  if ( nsp_move_string(stack,1,(ret) ? ret: "",-1)== FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_monitor_get_refresh_rate(NspGdkMonitor *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gdk_monitor_get_refresh_rate(GDK_MONITOR(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_monitor_get_scale(NspGdkMonitor *self,Stack stack,int rhs,int opt,int lhs)
{
  double ret;
  CheckRhs(0,0);
    ret =gdk_monitor_get_scale(GDK_MONITOR(self->obj));
  if ( nsp_move_double(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_monitor_get_scale_factor(NspGdkMonitor *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gdk_monitor_get_scale_factor(GDK_MONITOR(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_monitor_get_subpixel_layout(NspGdkMonitor *self,Stack stack,int rhs,int opt,int lhs)
{
  gint ret;
  CheckRhs(0,0);
    ret =gdk_monitor_get_subpixel_layout(GDK_MONITOR(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_monitor_get_width_mm(NspGdkMonitor *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gdk_monitor_get_width_mm(GDK_MONITOR(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_monitor_is_valid(NspGdkMonitor *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gdk_monitor_is_valid(GDK_MONITOR(self->obj));
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static NspMethods gdkmonitor_methods[] = {
  {"get_connector",(nsp_method *) _wrap_gdk_monitor_get_connector},
  {"get_description",(nsp_method *) _wrap_gdk_monitor_get_description},
  {"get_display",(nsp_method *) _wrap_gdk_monitor_get_display},
  {"get_geometry",(nsp_method *) _wrap_gdk_monitor_get_geometry},
  {"get_height_mm",(nsp_method *) _wrap_gdk_monitor_get_height_mm},
  {"get_manufacturer",(nsp_method *) _wrap_gdk_monitor_get_manufacturer},
  {"get_model",(nsp_method *) _wrap_gdk_monitor_get_model},
  {"get_refresh_rate",(nsp_method *) _wrap_gdk_monitor_get_refresh_rate},
  {"get_scale",(nsp_method *) _wrap_gdk_monitor_get_scale},
  {"get_scale_factor",(nsp_method *) _wrap_gdk_monitor_get_scale_factor},
  {"get_subpixel_layout",(nsp_method *) _wrap_gdk_monitor_get_subpixel_layout},
  {"get_width_mm",(nsp_method *) _wrap_gdk_monitor_get_width_mm},
  {"is_valid",(nsp_method *) _wrap_gdk_monitor_is_valid},
  { NULL, NULL}
};

static NspMethods *gdkmonitor_get_methods(void) { return gdkmonitor_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gdkmonitor_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGdkSeat ----------- */


#define  NspGdkSeat_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gdkseat.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGdkSeat inherits from GObject 
 */

int nsp_type_gdkseat_id=0;
NspTypeGdkSeat *nsp_type_gdkseat=NULL;

/*
 * Type object for NspGdkSeat 
 * all the instance of NspTypeGdkSeat share the same id. 
 * nsp_type_gdkseat: is an instance of NspTypeGdkSeat 
 *    used for objects of NspGdkSeat type (i.e built with new_gdkseat) 
 * other instances are used for derived classes 
 */
NspTypeGdkSeat *new_type_gdkseat(type_mode mode)
{
  NspTypeGdkSeat *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gdkseat != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gdkseat;
    }
  if (( type =  malloc(sizeof(NspTypeGObject))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gobject(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gdkseat_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gdkseat_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gdkseat;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gdkseat */ 

  top->s_type =  (s_type_func *) nsp_gdkseat_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gdkseat_type_short_string;
  /* top->create = (create_func*) int_gdkseat_create;*/

  /* specific methods for gdkseat */

  type->init = (init_func *) init_gdkseat;

  /* 
   * NspGdkSeat interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gdkseat_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGdkSeat called nsp_type_gdkseat
       */
      type->id =  nsp_type_gdkseat_id = nsp_new_type_id();
      nsp_type_gdkseat = type;
      if ( nsp_register_type(nsp_type_gdkseat) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gdkseat, GDK_TYPE_SEAT);
      return ( mode == T_BASE ) ? type : new_type_gdkseat(mode);
    }
  else 
    {
      type->id = nsp_type_gdkseat_id;
      return type;
    }
}

/*
 * initialize NspGdkSeat instances 
 * locally and by calling initializer on parent class 
 */

static int init_gdkseat(NspGdkSeat *Obj,NspTypeGdkSeat *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGdkSeat 
 */

NspGdkSeat *new_gdkseat() 
{
  NspGdkSeat *loc;
  /* type must exists */
  nsp_type_gdkseat = new_type_gdkseat(T_BASE);
  if ( (loc = malloc(sizeof(NspGdkSeat)))== NULLGDKSEAT) return loc;
  /* initialize object */
  if ( init_gdkseat(loc,nsp_type_gdkseat) == FAIL) return NULLGDKSEAT;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGdkSeat 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gdkseat_type_name[]="GdkSeat";
static char gdkseat_short_type_name[]="GdkSeat";

static char *nsp_gdkseat_type_as_string(void)
{
  return(gdkseat_type_name);
}

static char *nsp_gdkseat_type_short_string(NspObject *v)
{
  return(gdkseat_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGdkSeat objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGdkSeat   *nsp_gdkseat_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gdkseat_id)  == TRUE  ) return ((NspGdkSeat *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gdkseat));
  return NULL;
}

int IsGdkSeatObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gdkseat_id);
}

int IsGdkSeat(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gdkseat_id);
}

NspGdkSeat  *GetGdkSeatCopy(Stack stack, int i)
{
  if (  GetGdkSeat(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGdkSeat  *GetGdkSeat(Stack stack, int i)
{
  NspGdkSeat *M;
  if (( M = nsp_gdkseat_object(NthObj(i))) == NULLGDKSEAT)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGdkSeat *gdkseat_copy(NspGdkSeat *self)
{
  /* return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gdkseat);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gdkseat);
}

/*-------------------------------------------------------------------
 * wrappers for the GdkSeat
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int _wrap_gdk_seat_get_capabilities(NspGdkSeat *self,Stack stack,int rhs,int opt,int lhs)
{
  guint ret;
  CheckRhs(0,0);
    ret =gdk_seat_get_capabilities(GDK_SEAT(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_seat_get_devices(NspGdkSeat *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  GdkSeatCapabilities capabilities;
  NspObject *nsp_capabilities = NULL;
  GList *ret, *tmp;
  NspList *nsp_list;
  if ( GetArgs(stack,rhs,opt,T,&nsp_capabilities) == FAIL) return RET_BUG;
  if (nspg_flags_get_value(GDK_TYPE_SEAT_CAPABILITIES, nsp_capabilities, &capabilities)==FAIL)
      return RET_BUG;
    ret =gdk_seat_get_devices(GDK_SEAT(self->obj),capabilities);
  NSP_LIST_FROM_GLIST(ret,nspgobject_new("lel",(GObject *)tmp->data),g_list_free);

}

static int _wrap_gdk_seat_get_display(NspGdkSeat *self,Stack stack,int rhs,int opt,int lhs)
{
  GdkDisplay *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_seat_get_display(GDK_SEAT(self->obj));
  nsp_type_gdkdisplay = new_type_gdkdisplay(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkdisplay))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_seat_get_keyboard(NspGdkSeat *self,Stack stack,int rhs,int opt,int lhs)
{
  GdkDevice *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_seat_get_keyboard(GDK_SEAT(self->obj));
  nsp_type_gdkdevice = new_type_gdkdevice(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkdevice))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_seat_get_pointer(NspGdkSeat *self,Stack stack,int rhs,int opt,int lhs)
{
  GdkDevice *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_seat_get_pointer(GDK_SEAT(self->obj));
  nsp_type_gdkdevice = new_type_gdkdevice(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkdevice))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_seat_get_tools(NspGdkSeat *self,Stack stack,int rhs,int opt,int lhs)
{
  GList *ret, *tmp;
  NspList *nsp_list;
  CheckRhs(0,0);
    ret =gdk_seat_get_tools(GDK_SEAT(self->obj));
  NSP_LIST_FROM_GLIST(ret,nspgobject_new("lel",(GObject *)tmp->data),g_list_free);

}

static NspMethods gdkseat_methods[] = {
  {"get_capabilities",(nsp_method *) _wrap_gdk_seat_get_capabilities},
  {"get_devices",(nsp_method *) _wrap_gdk_seat_get_devices},
  {"get_display",(nsp_method *) _wrap_gdk_seat_get_display},
  {"get_keyboard",(nsp_method *) _wrap_gdk_seat_get_keyboard},
  {"get_pointer",(nsp_method *) _wrap_gdk_seat_get_pointer},
  {"get_tools",(nsp_method *) _wrap_gdk_seat_get_tools},
  { NULL, NULL}
};

static NspMethods *gdkseat_get_methods(void) { return gdkseat_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gdkseat_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGdkSnapshot ----------- */


#define  NspGdkSnapshot_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gdksnapshot.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGdkSnapshot inherits from GObject 
 */

int nsp_type_gdksnapshot_id=0;
NspTypeGdkSnapshot *nsp_type_gdksnapshot=NULL;

/*
 * Type object for NspGdkSnapshot 
 * all the instance of NspTypeGdkSnapshot share the same id. 
 * nsp_type_gdksnapshot: is an instance of NspTypeGdkSnapshot 
 *    used for objects of NspGdkSnapshot type (i.e built with new_gdksnapshot) 
 * other instances are used for derived classes 
 */
NspTypeGdkSnapshot *new_type_gdksnapshot(type_mode mode)
{
  NspTypeGdkSnapshot *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gdksnapshot != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gdksnapshot;
    }
  if (( type =  malloc(sizeof(NspTypeGObject))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gobject(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gdksnapshot_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gdksnapshot_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gdksnapshot;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gdksnapshot */ 

  top->s_type =  (s_type_func *) nsp_gdksnapshot_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gdksnapshot_type_short_string;
  /* top->create = (create_func*) int_gdksnapshot_create;*/

  /* specific methods for gdksnapshot */

  type->init = (init_func *) init_gdksnapshot;

  /* 
   * NspGdkSnapshot interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gdksnapshot_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGdkSnapshot called nsp_type_gdksnapshot
       */
      type->id =  nsp_type_gdksnapshot_id = nsp_new_type_id();
      nsp_type_gdksnapshot = type;
      if ( nsp_register_type(nsp_type_gdksnapshot) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gdksnapshot, GDK_TYPE_SNAPSHOT);
      return ( mode == T_BASE ) ? type : new_type_gdksnapshot(mode);
    }
  else 
    {
      type->id = nsp_type_gdksnapshot_id;
      return type;
    }
}

/*
 * initialize NspGdkSnapshot instances 
 * locally and by calling initializer on parent class 
 */

static int init_gdksnapshot(NspGdkSnapshot *Obj,NspTypeGdkSnapshot *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGdkSnapshot 
 */

NspGdkSnapshot *new_gdksnapshot() 
{
  NspGdkSnapshot *loc;
  /* type must exists */
  nsp_type_gdksnapshot = new_type_gdksnapshot(T_BASE);
  if ( (loc = malloc(sizeof(NspGdkSnapshot)))== NULLGDKSNAPSHOT) return loc;
  /* initialize object */
  if ( init_gdksnapshot(loc,nsp_type_gdksnapshot) == FAIL) return NULLGDKSNAPSHOT;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGdkSnapshot 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gdksnapshot_type_name[]="GdkSnapshot";
static char gdksnapshot_short_type_name[]="GdkSnapshot";

static char *nsp_gdksnapshot_type_as_string(void)
{
  return(gdksnapshot_type_name);
}

static char *nsp_gdksnapshot_type_short_string(NspObject *v)
{
  return(gdksnapshot_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGdkSnapshot objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGdkSnapshot   *nsp_gdksnapshot_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gdksnapshot_id)  == TRUE  ) return ((NspGdkSnapshot *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gdksnapshot));
  return NULL;
}

int IsGdkSnapshotObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gdksnapshot_id);
}

int IsGdkSnapshot(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gdksnapshot_id);
}

NspGdkSnapshot  *GetGdkSnapshotCopy(Stack stack, int i)
{
  if (  GetGdkSnapshot(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGdkSnapshot  *GetGdkSnapshot(Stack stack, int i)
{
  NspGdkSnapshot *M;
  if (( M = nsp_gdksnapshot_object(NthObj(i))) == NULLGDKSNAPSHOT)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGdkSnapshot *gdksnapshot_copy(NspGdkSnapshot *self)
{
  /* return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gdksnapshot);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gdksnapshot);
}

/*-------------------------------------------------------------------
 * wrappers for the GdkSnapshot
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static NspMethods *gdksnapshot_get_methods(void) { return NULL;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gdksnapshot_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGdkSurface ----------- */


#define  NspGdkSurface_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gdksurface.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGdkSurface inherits from GObject 
 */

int nsp_type_gdksurface_id=0;
NspTypeGdkSurface *nsp_type_gdksurface=NULL;

/*
 * Type object for NspGdkSurface 
 * all the instance of NspTypeGdkSurface share the same id. 
 * nsp_type_gdksurface: is an instance of NspTypeGdkSurface 
 *    used for objects of NspGdkSurface type (i.e built with new_gdksurface) 
 * other instances are used for derived classes 
 */
NspTypeGdkSurface *new_type_gdksurface(type_mode mode)
{
  NspTypeGdkSurface *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gdksurface != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gdksurface;
    }
  if (( type =  malloc(sizeof(NspTypeGObject))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gobject(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gdksurface_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gdksurface_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gdksurface;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gdksurface */ 

  top->s_type =  (s_type_func *) nsp_gdksurface_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gdksurface_type_short_string;
  /* top->create = (create_func*) int_gdksurface_create;*/

  /* specific methods for gdksurface */

  type->init = (init_func *) init_gdksurface;

  /* 
   * NspGdkSurface interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gdksurface_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGdkSurface called nsp_type_gdksurface
       */
      type->id =  nsp_type_gdksurface_id = nsp_new_type_id();
      nsp_type_gdksurface = type;
      if ( nsp_register_type(nsp_type_gdksurface) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gdksurface, GDK_TYPE_SURFACE);
      return ( mode == T_BASE ) ? type : new_type_gdksurface(mode);
    }
  else 
    {
      type->id = nsp_type_gdksurface_id;
      return type;
    }
}

/*
 * initialize NspGdkSurface instances 
 * locally and by calling initializer on parent class 
 */

static int init_gdksurface(NspGdkSurface *Obj,NspTypeGdkSurface *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGdkSurface 
 */

NspGdkSurface *new_gdksurface() 
{
  NspGdkSurface *loc;
  /* type must exists */
  nsp_type_gdksurface = new_type_gdksurface(T_BASE);
  if ( (loc = malloc(sizeof(NspGdkSurface)))== NULLGDKSURFACE) return loc;
  /* initialize object */
  if ( init_gdksurface(loc,nsp_type_gdksurface) == FAIL) return NULLGDKSURFACE;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGdkSurface 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gdksurface_type_name[]="GdkSurface";
static char gdksurface_short_type_name[]="GdkSurface";

static char *nsp_gdksurface_type_as_string(void)
{
  return(gdksurface_type_name);
}

static char *nsp_gdksurface_type_short_string(NspObject *v)
{
  return(gdksurface_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGdkSurface objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGdkSurface   *nsp_gdksurface_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gdksurface_id)  == TRUE  ) return ((NspGdkSurface *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gdksurface));
  return NULL;
}

int IsGdkSurfaceObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gdksurface_id);
}

int IsGdkSurface(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gdksurface_id);
}

NspGdkSurface  *GetGdkSurfaceCopy(Stack stack, int i)
{
  if (  GetGdkSurface(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGdkSurface  *GetGdkSurface(Stack stack, int i)
{
  NspGdkSurface *M;
  if (( M = nsp_gdksurface_object(NthObj(i))) == NULLGDKSURFACE)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGdkSurface *gdksurface_copy(NspGdkSurface *self)
{
  /* return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gdksurface);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gdksurface);
}

/*-------------------------------------------------------------------
 * wrappers for the GdkSurface
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int
_wrap_gdk_surface_new_toplevel (Stack stack, int rhs, int opt, int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *display;
  GObject *ret; NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gdkdisplay, &display) == FAIL) return RET_BUG;
  if ((ret = (GObject *)gdk_surface_new_toplevel(GDK_DISPLAY(display->obj)))== NULL) return RET_BUG;

  nsp_type_gdksurface = new_type_gdksurface(T_BASE);
  nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdksurface);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int
_wrap_gdk_surface_new_popup (Stack stack, int rhs, int opt, int lhs)
{
  int_types T[] = {obj_check,s_bool, t_end};
  NspGObject *parent;
  int autohide;
  GObject *ret; NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gdksurface, &parent, &autohide) == FAIL) return RET_BUG;
  if ((ret = (GObject *)gdk_surface_new_popup(GDK_SURFACE(parent->obj),autohide))== NULL) return RET_BUG;

  nsp_type_gdksurface = new_type_gdksurface(T_BASE);
  nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdksurface);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_surface_beep(NspGdkSurface *self,Stack stack,int rhs,int opt,int lhs)
{
  CheckRhs(0,0);
    gdk_surface_beep(GDK_SURFACE(self->obj));
  return 0;
}

static int _wrap_gdk_surface_create_cairo_context(NspGdkSurface *self,Stack stack,int rhs,int opt,int lhs)
{
  GdkCairoContext *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_surface_create_cairo_context(GDK_SURFACE(self->obj));
  nsp_type_gdkcairocontext = new_type_gdkcairocontext(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkcairocontext))== NULL) return RET_BUG;
  if (ret != NULL) g_object_unref(ret);
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_surface_create_gl_context(NspGdkSurface *self,Stack stack,int rhs,int opt,int lhs)
{
  GError *error = NULL;
  GdkGLContext *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_surface_create_gl_context(GDK_SURFACE(self->obj),&error);
  if ( error != NULL ) {
    Scierror("%s: gtk error\n%s\n",NspFname(stack),error->message);
    return RET_BUG;
  }
  nsp_type_gdkglcontext = new_type_gdkglcontext(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkglcontext))== NULL) return RET_BUG;
  if (ret != NULL) g_object_unref(ret);
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_surface_create_similar_surface(NspGdkSurface *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj,s_int,s_int, t_end};
  cairo_content_t content;
  NspObject *nsp_content = NULL, *nsp_ret;
  int width, height;
  cairo_surface_t *ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_content, &width, &height) == FAIL) return RET_BUG;
  if (nspg_enum_get_value(CAIRO_GOBJECT_TYPE_CONTENT, nsp_content, &content)== FAIL)
      return RET_BUG;
    ret =gdk_surface_create_similar_surface(GDK_SURFACE(self->obj),content,width,height);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,CAIRO_GOBJECT_TYPE_SURFACE, ret, FALSE, TRUE,
                                             (NspTypeBase *) nsp_type_cairo_surface_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_surface_create_vulkan_context(NspGdkSurface *self,Stack stack,int rhs,int opt,int lhs)
{
  GError *error = NULL;
  GdkVulkanContext *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_surface_create_vulkan_context(GDK_SURFACE(self->obj),&error);
  if ( error != NULL ) {
    Scierror("%s: gtk error\n%s\n",NspFname(stack),error->message);
    return RET_BUG;
  }
  nsp_type_gdkvulkancontext = new_type_gdkvulkancontext(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkvulkancontext))== NULL) return RET_BUG;
  if (ret != NULL) g_object_unref(ret);
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_surface_destroy(NspGdkSurface *self,Stack stack,int rhs,int opt,int lhs)
{
  CheckRhs(0,0);
    gdk_surface_destroy(GDK_SURFACE(self->obj));
  return 0;
}

static int _wrap_gdk_surface_get_cursor(NspGdkSurface *self,Stack stack,int rhs,int opt,int lhs)
{
  GdkCursor *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_surface_get_cursor(GDK_SURFACE(self->obj));
  nsp_type_gdkcursor = new_type_gdkcursor(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkcursor))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_surface_get_device_cursor(NspGdkSurface *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *device;
  GdkCursor *ret;
  NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gdkdevice, &device) == FAIL) return RET_BUG;
    ret =gdk_surface_get_device_cursor(GDK_SURFACE(self->obj),GDK_DEVICE(device->obj));
  nsp_type_gdkcursor = new_type_gdkcursor(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkcursor))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

#line 227 "codegen-4.0/gdk.override"
#line 228 "codegen-4.0/gdk-gen.override"
static int
_wrap_gdk_surface_get_device_position(NspGObject *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check, t_end};
  NspGObject *p_device;
  double p_x = 0;
  double p_y = 0;
  GdkModifierType p_mask = 0;
  gboolean ret;
  CheckLhs(0,4);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gdkdevice, &p_device) == FAIL) return RET_BUG;
  ret = gdk_surface_get_device_position((GdkSurface *) self->obj, (GdkDevice *) p_device->obj, &p_x, &p_y, &p_mask);
  if ( nsp_move_boolean(stack,1,ret) == FAIL) return RET_BUG;
  if ( lhs >= 2 )
    {
    if ( nsp_move_double(stack,2,(double) p_x) == FAIL) return RET_BUG;
    }
  if ( lhs >= 3 )
    {
    if ( nsp_move_double(stack,3,(double) p_y) == FAIL) return RET_BUG;
    }
  if ( lhs >= 4 )
    {
    if ( nsp_move_double(stack,4,(double) p_mask) == FAIL) return RET_BUG;
    }
  return Max(lhs,1);
}

#line 14477 "gdk.c"


static int _wrap_gdk_surface_get_display(NspGdkSurface *self,Stack stack,int rhs,int opt,int lhs)
{
  GdkDisplay *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_surface_get_display(GDK_SURFACE(self->obj));
  nsp_type_gdkdisplay = new_type_gdkdisplay(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkdisplay))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_surface_get_frame_clock(NspGdkSurface *self,Stack stack,int rhs,int opt,int lhs)
{
  GdkFrameClock *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_surface_get_frame_clock(GDK_SURFACE(self->obj));
  nsp_type_gdkframeclock = new_type_gdkframeclock(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkframeclock))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_surface_get_height(NspGdkSurface *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gdk_surface_get_height(GDK_SURFACE(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_surface_get_mapped(NspGdkSurface *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gdk_surface_get_mapped(GDK_SURFACE(self->obj));
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_surface_get_scale(NspGdkSurface *self,Stack stack,int rhs,int opt,int lhs)
{
  double ret;
  CheckRhs(0,0);
    ret =gdk_surface_get_scale(GDK_SURFACE(self->obj));
  if ( nsp_move_double(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_surface_get_scale_factor(NspGdkSurface *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gdk_surface_get_scale_factor(GDK_SURFACE(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_surface_get_width(NspGdkSurface *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gdk_surface_get_width(GDK_SURFACE(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_surface_hide(NspGdkSurface *self,Stack stack,int rhs,int opt,int lhs)
{
  CheckRhs(0,0);
    gdk_surface_hide(GDK_SURFACE(self->obj));
  return 0;
}

static int _wrap_gdk_surface_is_destroyed(NspGdkSurface *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gdk_surface_is_destroyed(GDK_SURFACE(self->obj));
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_surface_queue_render(NspGdkSurface *self,Stack stack,int rhs,int opt,int lhs)
{
  CheckRhs(0,0);
    gdk_surface_queue_render(GDK_SURFACE(self->obj));
  return 0;
}

static int _wrap_gdk_surface_request_layout(NspGdkSurface *self,Stack stack,int rhs,int opt,int lhs)
{
  CheckRhs(0,0);
    gdk_surface_request_layout(GDK_SURFACE(self->obj));
  return 0;
}

static int _wrap_gdk_surface_set_cursor(NspGdkSurface *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *cursor;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gdkcursor, &cursor) == FAIL) return RET_BUG;
    gdk_surface_set_cursor(GDK_SURFACE(self->obj),GDK_CURSOR(cursor->obj));
  return 0;
}

static int _wrap_gdk_surface_set_device_cursor(NspGdkSurface *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check,obj_check, t_end};
  NspGObject *device, *cursor;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gdkdevice, &device, &nsp_type_gdkcursor, &cursor) == FAIL) return RET_BUG;
    gdk_surface_set_device_cursor(GDK_SURFACE(self->obj),GDK_DEVICE(device->obj),GDK_CURSOR(cursor->obj));
  return 0;
}

static int _wrap_gdk_surface_set_input_region(NspGdkSurface *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  cairo_region_t *region = NULL;
  NspObject *nsp_region = NULL;
  if ( GetArgs(stack,rhs,opt,T,&nsp_region) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_region, CAIRO_GOBJECT_TYPE_REGION))
      region = nspg_boxed_get(nsp_region, cairo_region_t);
  else {
      Scierror( "Error: region should be a cairo_region_t\n");
      return RET_BUG;
  }
    gdk_surface_set_input_region(GDK_SURFACE(self->obj),region);
  return 0;
}

static int _wrap_gdk_surface_set_opaque_region(NspGdkSurface *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  cairo_region_t *region = NULL;
  NspObject *nsp_region = NULL;
  if ( GetArgs(stack,rhs,opt,T,&nsp_region) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_region, CAIRO_GOBJECT_TYPE_REGION))
      region = nspg_boxed_get(nsp_region, cairo_region_t);
  else {
      Scierror( "Error: region should be a cairo_region_t\n");
      return RET_BUG;
  }
    gdk_surface_set_opaque_region(GDK_SURFACE(self->obj),region);
  return 0;
}

#line 259 "codegen-4.0/gdk.override"
#line 260 "codegen-4.0/gdk-gen.override"
static int
_wrap_gdk_surface_translate_coordinates(NspGObject *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check,s_double,s_double, t_end};
  NspGObject *p_to;
  double p_x_in;
  double p_x;
  double p_y_in;
  double p_y;
  gboolean ret;
  CheckLhs(0,3);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gdksurface, &p_to, &p_x_in, &p_y_in) == FAIL) return RET_BUG;
  p_x = p_x_in;
  p_y = p_y_in;
  ret = gdk_surface_translate_coordinates((GdkSurface *) self->obj, (GdkSurface *) p_to->obj, &p_x, &p_y);
  if ( nsp_move_boolean(stack,1,ret) == FAIL) return RET_BUG;
  if ( lhs >= 2 )
    {
    if ( nsp_move_double(stack,2,(double) p_x) == FAIL) return RET_BUG;
    }
  if ( lhs >= 3 )
    {
    if ( nsp_move_double(stack,3,(double) p_y) == FAIL) return RET_BUG;
    }
  return Max(lhs,1);
}

#line 14659 "gdk.c"


static NspMethods gdksurface_methods[] = {
  {"beep",(nsp_method *) _wrap_gdk_surface_beep},
  {"create_cairo_context",(nsp_method *) _wrap_gdk_surface_create_cairo_context},
  {"create_gl_context",(nsp_method *) _wrap_gdk_surface_create_gl_context},
  {"create_similar_surface",(nsp_method *) _wrap_gdk_surface_create_similar_surface},
  {"create_vulkan_context",(nsp_method *) _wrap_gdk_surface_create_vulkan_context},
  {"destroy",(nsp_method *) _wrap_gdk_surface_destroy},
  {"get_cursor",(nsp_method *) _wrap_gdk_surface_get_cursor},
  {"get_device_cursor",(nsp_method *) _wrap_gdk_surface_get_device_cursor},
  {"get_device_position",(nsp_method *) _wrap_gdk_surface_get_device_position},
  {"get_display",(nsp_method *) _wrap_gdk_surface_get_display},
  {"get_frame_clock",(nsp_method *) _wrap_gdk_surface_get_frame_clock},
  {"get_height",(nsp_method *) _wrap_gdk_surface_get_height},
  {"get_mapped",(nsp_method *) _wrap_gdk_surface_get_mapped},
  {"get_scale",(nsp_method *) _wrap_gdk_surface_get_scale},
  {"get_scale_factor",(nsp_method *) _wrap_gdk_surface_get_scale_factor},
  {"get_width",(nsp_method *) _wrap_gdk_surface_get_width},
  {"hide",(nsp_method *) _wrap_gdk_surface_hide},
  {"is_destroyed",(nsp_method *) _wrap_gdk_surface_is_destroyed},
  {"queue_render",(nsp_method *) _wrap_gdk_surface_queue_render},
  {"request_layout",(nsp_method *) _wrap_gdk_surface_request_layout},
  {"set_cursor",(nsp_method *) _wrap_gdk_surface_set_cursor},
  {"set_device_cursor",(nsp_method *) _wrap_gdk_surface_set_device_cursor},
  {"set_input_region",(nsp_method *) _wrap_gdk_surface_set_input_region},
  {"set_opaque_region",(nsp_method *) _wrap_gdk_surface_set_opaque_region},
  {"translate_coordinates",(nsp_method *) _wrap_gdk_surface_translate_coordinates},
  { NULL, NULL}
};

static NspMethods *gdksurface_get_methods(void) { return gdksurface_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gdksurface_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGdkTexture ----------- */


#define  NspGdkTexture_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gdktexture.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGdkTexture inherits from GObject 
 * and implements GdkPaintable GIcon GLoadableIcon
 */

int nsp_type_gdktexture_id=0;
NspTypeGdkTexture *nsp_type_gdktexture=NULL;

/*
 * Type object for NspGdkTexture 
 * all the instance of NspTypeGdkTexture share the same id. 
 * nsp_type_gdktexture: is an instance of NspTypeGdkTexture 
 *    used for objects of NspGdkTexture type (i.e built with new_gdktexture) 
 * other instances are used for derived classes 
 */
NspTypeGdkTexture *new_type_gdktexture(type_mode mode)
{
  NspTypeGdkPaintable *t_gdkpaintable;
  NspTypeGIcon *t_gicon;
  NspTypeGLoadableIcon *t_gloadableicon;
  NspTypeGdkTexture *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gdktexture != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gdktexture;
    }
  if (( type =  malloc(sizeof(NspTypeGObject))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gobject(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gdktexture_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gdktexture_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gdktexture;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gdktexture */ 

  top->s_type =  (s_type_func *) nsp_gdktexture_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gdktexture_type_short_string;
  /* top->create = (create_func*) int_gdktexture_create;*/

  /* specific methods for gdktexture */

  type->init = (init_func *) init_gdktexture;

  /* 
   * NspGdkTexture interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  t_gdkpaintable = new_type_gdkpaintable(T_DERIVED);
  type->interface = (NspTypeBase * ) t_gdkpaintable;
  t_gicon = new_type_gicon(T_DERIVED);
  type->interface->interface = (NspTypeBase * ) t_gicon;
  t_gloadableicon = new_type_gloadableicon(T_DERIVED);
  type->interface->interface->interface = (NspTypeBase * ) t_gloadableicon;
  if ( nsp_type_gdktexture_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGdkTexture called nsp_type_gdktexture
       */
      type->id =  nsp_type_gdktexture_id = nsp_new_type_id();
      nsp_type_gdktexture = type;
      if ( nsp_register_type(nsp_type_gdktexture) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gdktexture, GDK_TYPE_TEXTURE);
      return ( mode == T_BASE ) ? type : new_type_gdktexture(mode);
    }
  else 
    {
      type->id = nsp_type_gdktexture_id;
      return type;
    }
}

/*
 * initialize NspGdkTexture instances 
 * locally and by calling initializer on parent class 
 */

static int init_gdktexture(NspGdkTexture *Obj,NspTypeGdkTexture *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGdkTexture 
 */

NspGdkTexture *new_gdktexture() 
{
  NspGdkTexture *loc;
  /* type must exists */
  nsp_type_gdktexture = new_type_gdktexture(T_BASE);
  if ( (loc = malloc(sizeof(NspGdkTexture)))== NULLGDKTEXTURE) return loc;
  /* initialize object */
  if ( init_gdktexture(loc,nsp_type_gdktexture) == FAIL) return NULLGDKTEXTURE;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGdkTexture 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gdktexture_type_name[]="GdkTexture";
static char gdktexture_short_type_name[]="GdkTexture";

static char *nsp_gdktexture_type_as_string(void)
{
  return(gdktexture_type_name);
}

static char *nsp_gdktexture_type_short_string(NspObject *v)
{
  return(gdktexture_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGdkTexture objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGdkTexture   *nsp_gdktexture_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gdktexture_id)  == TRUE  ) return ((NspGdkTexture *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gdktexture));
  return NULL;
}

int IsGdkTextureObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gdktexture_id);
}

int IsGdkTexture(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gdktexture_id);
}

NspGdkTexture  *GetGdkTextureCopy(Stack stack, int i)
{
  if (  GetGdkTexture(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGdkTexture  *GetGdkTexture(Stack stack, int i)
{
  NspGdkTexture *M;
  if (( M = nsp_gdktexture_object(NthObj(i))) == NULLGDKTEXTURE)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGdkTexture *gdktexture_copy(NspGdkTexture *self)
{
  /* return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gdktexture);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gdktexture);
}

/*-------------------------------------------------------------------
 * wrappers for the GdkTexture
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int
_wrap_gdk_texture_new_from_resource (Stack stack, int rhs, int opt, int lhs)
{
  int_types T[] = {string, t_end};
  char *resource_path;
  GObject *ret; NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&resource_path) == FAIL) return RET_BUG;
  if ((ret = (GObject *)gdk_texture_new_from_resource(resource_path))== NULL) return RET_BUG;

  nsp_type_gdktexture = new_type_gdktexture(T_BASE);
  nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdktexture);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int
_wrap_gdk_texture_new_from_filename (Stack stack, int rhs, int opt, int lhs)
{
  int_types T[] = {string, t_end};
  char *path;
  GError *error = NULL;
  GObject *ret; NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&path) == FAIL) return RET_BUG;
  if ((ret = (GObject *)gdk_texture_new_from_filename(path,&error))== NULL) return RET_BUG;
  if ( error != NULL ) {
    Scierror("%s: gtk error\n%s\n",NspFname(stack),error->message);
    return RET_BUG;
  }

  nsp_type_gdktexture = new_type_gdktexture(T_BASE);
  nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdktexture);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int
_wrap_gdk_texture_new_from_file (Stack stack, int rhs, int opt, int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *file;
  GError *error = NULL;
  GObject *ret; NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gfile, &file) == FAIL) return RET_BUG;
  if ((ret = (GObject *)gdk_texture_new_from_file(G_FILE(file->obj),&error))== NULL) return RET_BUG;
  if ( error != NULL ) {
    Scierror("%s: gtk error\n%s\n",NspFname(stack),error->message);
    return RET_BUG;
  }

  nsp_type_gdktexture = new_type_gdktexture(T_BASE);
  nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdktexture);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int
_wrap_gdk_texture_new_for_pixbuf (Stack stack, int rhs, int opt, int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *pixbuf;
  GObject *ret; NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gdkpixbuf, &pixbuf) == FAIL) return RET_BUG;
  if ((ret = (GObject *)gdk_texture_new_for_pixbuf(GDK_PIXBUF(pixbuf->obj)))== NULL) return RET_BUG;

  nsp_type_gdktexture = new_type_gdktexture(T_BASE);
  nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdktexture);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_texture_download(NspGdkTexture *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {string,s_int, t_end};
  guchar *data;
  int stride;
  if ( GetArgs(stack,rhs,opt,T,&data, &stride) == FAIL) return RET_BUG;
    gdk_texture_download(GDK_TEXTURE(self->obj),data,stride);
  return 0;
}

static int _wrap_gdk_texture_get_color_state(NspGdkTexture *self,Stack stack,int rhs,int opt,int lhs)
{
  GdkColorState *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_texture_get_color_state(GDK_TEXTURE(self->obj));
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GDK_TYPE_COLOR_STATE, ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_gdkcolorstate))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_texture_get_format(NspGdkTexture *self,Stack stack,int rhs,int opt,int lhs)
{
  gint ret;
  CheckRhs(0,0);
    ret =gdk_texture_get_format(GDK_TEXTURE(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_texture_get_height(NspGdkTexture *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gdk_texture_get_height(GDK_TEXTURE(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_texture_get_width(NspGdkTexture *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gdk_texture_get_width(GDK_TEXTURE(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_texture_save_to_png(NspGdkTexture *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {string, t_end};
  char *filename;
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&filename) == FAIL) return RET_BUG;
    ret =gdk_texture_save_to_png(GDK_TEXTURE(self->obj),filename);
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_texture_save_to_tiff(NspGdkTexture *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {string, t_end};
  char *filename;
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&filename) == FAIL) return RET_BUG;
    ret =gdk_texture_save_to_tiff(GDK_TEXTURE(self->obj),filename);
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static NspMethods gdktexture_methods[] = {
  {"download",(nsp_method *) _wrap_gdk_texture_download},
  {"get_color_state",(nsp_method *) _wrap_gdk_texture_get_color_state},
  {"get_format",(nsp_method *) _wrap_gdk_texture_get_format},
  {"get_height",(nsp_method *) _wrap_gdk_texture_get_height},
  {"get_width",(nsp_method *) _wrap_gdk_texture_get_width},
  {"save_to_png",(nsp_method *) _wrap_gdk_texture_save_to_png},
  {"save_to_tiff",(nsp_method *) _wrap_gdk_texture_save_to_tiff},
  { NULL, NULL}
};

static NspMethods *gdktexture_get_methods(void) { return gdktexture_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gdktexture_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGdkVulkanContext ----------- */


#define  NspGdkVulkanContext_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gdkvulkancontext.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGdkVulkanContext inherits from GdkDrawContext 
 */

int nsp_type_gdkvulkancontext_id=0;
NspTypeGdkVulkanContext *nsp_type_gdkvulkancontext=NULL;

/*
 * Type object for NspGdkVulkanContext 
 * all the instance of NspTypeGdkVulkanContext share the same id. 
 * nsp_type_gdkvulkancontext: is an instance of NspTypeGdkVulkanContext 
 *    used for objects of NspGdkVulkanContext type (i.e built with new_gdkvulkancontext) 
 * other instances are used for derived classes 
 */
NspTypeGdkVulkanContext *new_type_gdkvulkancontext(type_mode mode)
{
  NspTypeGdkVulkanContext *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gdkvulkancontext != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gdkvulkancontext;
    }
  if (( type =  malloc(sizeof(NspTypeGdkDrawContext))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gdkdrawcontext(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gdkvulkancontext_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gdkvulkancontext_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gdkvulkancontext;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gdkvulkancontext */ 

  top->s_type =  (s_type_func *) nsp_gdkvulkancontext_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gdkvulkancontext_type_short_string;
  /* top->create = (create_func*) int_gdkvulkancontext_create;*/

  /* specific methods for gdkvulkancontext */

  type->init = (init_func *) init_gdkvulkancontext;

  /* 
   * NspGdkVulkanContext interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gdkvulkancontext_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGdkVulkanContext called nsp_type_gdkvulkancontext
       */
      type->id =  nsp_type_gdkvulkancontext_id = nsp_new_type_id();
      nsp_type_gdkvulkancontext = type;
      if ( nsp_register_type(nsp_type_gdkvulkancontext) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gdkvulkancontext, GDK_TYPE_VULKAN_CONTEXT);
      return ( mode == T_BASE ) ? type : new_type_gdkvulkancontext(mode);
    }
  else 
    {
      type->id = nsp_type_gdkvulkancontext_id;
      return type;
    }
}

/*
 * initialize NspGdkVulkanContext instances 
 * locally and by calling initializer on parent class 
 */

static int init_gdkvulkancontext(NspGdkVulkanContext *Obj,NspTypeGdkVulkanContext *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGdkVulkanContext 
 */

NspGdkVulkanContext *new_gdkvulkancontext() 
{
  NspGdkVulkanContext *loc;
  /* type must exists */
  nsp_type_gdkvulkancontext = new_type_gdkvulkancontext(T_BASE);
  if ( (loc = malloc(sizeof(NspGdkVulkanContext)))== NULLGDKVULKANCONTEXT) return loc;
  /* initialize object */
  if ( init_gdkvulkancontext(loc,nsp_type_gdkvulkancontext) == FAIL) return NULLGDKVULKANCONTEXT;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGdkVulkanContext 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gdkvulkancontext_type_name[]="GdkVulkanContext";
static char gdkvulkancontext_short_type_name[]="GdkVulkanContext";

static char *nsp_gdkvulkancontext_type_as_string(void)
{
  return(gdkvulkancontext_type_name);
}

static char *nsp_gdkvulkancontext_type_short_string(NspObject *v)
{
  return(gdkvulkancontext_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGdkVulkanContext objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGdkVulkanContext   *nsp_gdkvulkancontext_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gdkvulkancontext_id)  == TRUE  ) return ((NspGdkVulkanContext *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gdkvulkancontext));
  return NULL;
}

int IsGdkVulkanContextObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gdkvulkancontext_id);
}

int IsGdkVulkanContext(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gdkvulkancontext_id);
}

NspGdkVulkanContext  *GetGdkVulkanContextCopy(Stack stack, int i)
{
  if (  GetGdkVulkanContext(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGdkVulkanContext  *GetGdkVulkanContext(Stack stack, int i)
{
  NspGdkVulkanContext *M;
  if (( M = nsp_gdkvulkancontext_object(NthObj(i))) == NULLGDKVULKANCONTEXT)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGdkVulkanContext *gdkvulkancontext_copy(NspGdkVulkanContext *self)
{
  /* return gdkdrawcontext_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gdkvulkancontext);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gdkvulkancontext);
}

/*-------------------------------------------------------------------
 * wrappers for the GdkVulkanContext
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static NspMethods *gdkvulkancontext_get_methods(void) { return NULL;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gdkvulkancontext_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGdkPixbuf ----------- */


#define  NspGdkPixbuf_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gdkpixbuf.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGdkPixbuf inherits from GObject 
 */

int nsp_type_gdkpixbuf_id=0;
NspTypeGdkPixbuf *nsp_type_gdkpixbuf=NULL;

/*
 * Type object for NspGdkPixbuf 
 * all the instance of NspTypeGdkPixbuf share the same id. 
 * nsp_type_gdkpixbuf: is an instance of NspTypeGdkPixbuf 
 *    used for objects of NspGdkPixbuf type (i.e built with new_gdkpixbuf) 
 * other instances are used for derived classes 
 */
NspTypeGdkPixbuf *new_type_gdkpixbuf(type_mode mode)
{
  NspTypeGdkPixbuf *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gdkpixbuf != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gdkpixbuf;
    }
  if (( type =  malloc(sizeof(NspTypeGObject))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gobject(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gdkpixbuf_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gdkpixbuf_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gdkpixbuf;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gdkpixbuf */ 

  top->s_type =  (s_type_func *) nsp_gdkpixbuf_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gdkpixbuf_type_short_string;
  /* top->create = (create_func*) int_gdkpixbuf_create;*/

  /* specific methods for gdkpixbuf */

  type->init = (init_func *) init_gdkpixbuf;

  /* 
   * NspGdkPixbuf interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gdkpixbuf_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGdkPixbuf called nsp_type_gdkpixbuf
       */
      type->id =  nsp_type_gdkpixbuf_id = nsp_new_type_id();
      nsp_type_gdkpixbuf = type;
      if ( nsp_register_type(nsp_type_gdkpixbuf) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gdkpixbuf, GDK_TYPE_PIXBUF);
      return ( mode == T_BASE ) ? type : new_type_gdkpixbuf(mode);
    }
  else 
    {
      type->id = nsp_type_gdkpixbuf_id;
      return type;
    }
}

/*
 * initialize NspGdkPixbuf instances 
 * locally and by calling initializer on parent class 
 */

static int init_gdkpixbuf(NspGdkPixbuf *Obj,NspTypeGdkPixbuf *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGdkPixbuf 
 */

NspGdkPixbuf *new_gdkpixbuf() 
{
  NspGdkPixbuf *loc;
  /* type must exists */
  nsp_type_gdkpixbuf = new_type_gdkpixbuf(T_BASE);
  if ( (loc = malloc(sizeof(NspGdkPixbuf)))== NULLGDKPIXBUF) return loc;
  /* initialize object */
  if ( init_gdkpixbuf(loc,nsp_type_gdkpixbuf) == FAIL) return NULLGDKPIXBUF;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGdkPixbuf 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gdkpixbuf_type_name[]="GdkPixbuf";
static char gdkpixbuf_short_type_name[]="GdkPixbuf";

static char *nsp_gdkpixbuf_type_as_string(void)
{
  return(gdkpixbuf_type_name);
}

static char *nsp_gdkpixbuf_type_short_string(NspObject *v)
{
  return(gdkpixbuf_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGdkPixbuf objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGdkPixbuf   *nsp_gdkpixbuf_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gdkpixbuf_id)  == TRUE  ) return ((NspGdkPixbuf *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gdkpixbuf));
  return NULL;
}

int IsGdkPixbufObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gdkpixbuf_id);
}

int IsGdkPixbuf(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gdkpixbuf_id);
}

NspGdkPixbuf  *GetGdkPixbufCopy(Stack stack, int i)
{
  if (  GetGdkPixbuf(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGdkPixbuf  *GetGdkPixbuf(Stack stack, int i)
{
  NspGdkPixbuf *M;
  if (( M = nsp_gdkpixbuf_object(NthObj(i))) == NULLGDKPIXBUF)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGdkPixbuf *gdkpixbuf_copy(NspGdkPixbuf *self)
{
  /* return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gdkpixbuf);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gdkpixbuf);
}

/*-------------------------------------------------------------------
 * wrappers for the GdkPixbuf
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int
_wrap_gdk_pixbuf_new_from_stream_at_scale (Stack stack, int rhs, int opt, int lhs)
{
  int_types T[] = {obj_check,s_int,s_int,s_bool,obj_check, t_end};
  NspGObject *stream, *cancellable;
  int width, height, preserve_aspect_ratio;
  GError *error = NULL;
  GObject *ret; NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_ginputstream, &stream, &width, &height, &preserve_aspect_ratio, &nsp_type_gcancellable, &cancellable) == FAIL) return RET_BUG;
  if ((ret = (GObject *)gdk_pixbuf_new_from_stream_at_scale(G_INPUT_STREAM(stream->obj),width,height,preserve_aspect_ratio,G_CANCELLABLE(cancellable->obj),&error))== NULL) return RET_BUG;
  if ( error != NULL ) {
    Scierror("%s: gtk error\n%s\n",NspFname(stack),error->message);
    return RET_BUG;
  }

  nsp_type_gdkpixbuf = new_type_gdkpixbuf(T_BASE);
  nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkpixbuf);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int
_wrap_gdk_pixbuf_new_from_stream_finish (Stack stack, int rhs, int opt, int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *async_result;
  GError *error = NULL;
  GObject *ret; NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gasyncresult, &async_result) == FAIL) return RET_BUG;
  if ((ret = (GObject *)gdk_pixbuf_new_from_stream_finish(G_ASYNC_RESULT(async_result->obj),&error))== NULL) return RET_BUG;
  if ( error != NULL ) {
    Scierror("%s: gtk error\n%s\n",NspFname(stack),error->message);
    return RET_BUG;
  }

  nsp_type_gdkpixbuf = new_type_gdkpixbuf(T_BASE);
  nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkpixbuf);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int
_wrap_gdk_pixbuf_new_from_stream (Stack stack, int rhs, int opt, int lhs)
{
  int_types T[] = {obj_check,obj_check, t_end};
  NspGObject *stream, *cancellable;
  GError *error = NULL;
  GObject *ret; NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_ginputstream, &stream, &nsp_type_gcancellable, &cancellable) == FAIL) return RET_BUG;
  if ((ret = (GObject *)gdk_pixbuf_new_from_stream(G_INPUT_STREAM(stream->obj),G_CANCELLABLE(cancellable->obj),&error))== NULL) return RET_BUG;
  if ( error != NULL ) {
    Scierror("%s: gtk error\n%s\n",NspFname(stack),error->message);
    return RET_BUG;
  }

  nsp_type_gdkpixbuf = new_type_gdkpixbuf(T_BASE);
  nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkpixbuf);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

#line 187 "codegen-4.0/gdk.override"
static int
_wrap_gdk_pixbuf_new_from_xpm_data(Stack stack,int rhs,int opt,int lhs)
{
  NspSMatrix *data;
  NspObject *ret;
  GdkPixbuf *pixbuf;

  CheckRhs(1,1);
  if (( data = GetSMat(stack,1)) == NULLSMAT) return RET_BUG;
  if (( pixbuf = gdk_pixbuf_new_from_xpm_data((const char**)data->S)) == NULL)
    {
      Scierror("%s:can't load pixbuf\n",NspFname(stack));
      return RET_BUG;
    }

  if(( ret = (NspObject *) gobject_create(NVOID,(GObject *)pixbuf, (NspTypeBase *) nsp_type_gdkpixbuf)) == NULL) return RET_BUG;
  /* g_object_unref(pixbuf); XXXX */
  MoveObj(stack,1,ret);
  return 1;
}

#line 15541 "gdk.c"


static int
_wrap_gdk_pixbuf_new_from_resource_at_scale (Stack stack, int rhs, int opt, int lhs)
{
  int_types T[] = {string,s_int,s_int,s_bool, t_end};
  char *resource_path;
  int width, height, preserve_aspect_ratio;
  GError *error = NULL;
  GObject *ret; NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&resource_path, &width, &height, &preserve_aspect_ratio) == FAIL) return RET_BUG;
  if ((ret = (GObject *)gdk_pixbuf_new_from_resource_at_scale(resource_path,width,height,preserve_aspect_ratio,&error))== NULL) return RET_BUG;
  if ( error != NULL ) {
    Scierror("%s: gtk error\n%s\n",NspFname(stack),error->message);
    return RET_BUG;
  }

  nsp_type_gdkpixbuf = new_type_gdkpixbuf(T_BASE);
  nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkpixbuf);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int
_wrap_gdk_pixbuf_new_from_resource (Stack stack, int rhs, int opt, int lhs)
{
  int_types T[] = {string, t_end};
  char *resource_path;
  GError *error = NULL;
  GObject *ret; NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&resource_path) == FAIL) return RET_BUG;
  if ((ret = (GObject *)gdk_pixbuf_new_from_resource(resource_path,&error))== NULL) return RET_BUG;
  if ( error != NULL ) {
    Scierror("%s: gtk error\n%s\n",NspFname(stack),error->message);
    return RET_BUG;
  }

  nsp_type_gdkpixbuf = new_type_gdkpixbuf(T_BASE);
  nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkpixbuf);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int
_wrap_gdk_pixbuf_new_from_file_at_scale (Stack stack, int rhs, int opt, int lhs)
{
  int_types T[] = {string,s_int,s_int,s_bool, t_end};
  char *filename;
  int width, height, preserve_aspect_ratio;
  GError *error = NULL;
  GObject *ret; NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&filename, &width, &height, &preserve_aspect_ratio) == FAIL) return RET_BUG;
  if ((ret = (GObject *)gdk_pixbuf_new_from_file_at_scale(filename,width,height,preserve_aspect_ratio,&error))== NULL) return RET_BUG;
  if ( error != NULL ) {
    Scierror("%s: gtk error\n%s\n",NspFname(stack),error->message);
    return RET_BUG;
  }

  nsp_type_gdkpixbuf = new_type_gdkpixbuf(T_BASE);
  nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkpixbuf);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int
_wrap_gdk_pixbuf_new_from_file_at_size (Stack stack, int rhs, int opt, int lhs)
{
  int_types T[] = {string,s_int,s_int, t_end};
  char *filename;
  int width, height;
  GError *error = NULL;
  GObject *ret; NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&filename, &width, &height) == FAIL) return RET_BUG;
  if ((ret = (GObject *)gdk_pixbuf_new_from_file_at_size(filename,width,height,&error))== NULL) return RET_BUG;
  if ( error != NULL ) {
    Scierror("%s: gtk error\n%s\n",NspFname(stack),error->message);
    return RET_BUG;
  }

  nsp_type_gdkpixbuf = new_type_gdkpixbuf(T_BASE);
  nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkpixbuf);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int
_wrap_gdk_pixbuf_new_from_file (Stack stack, int rhs, int opt, int lhs)
{
  int_types T[] = {string, t_end};
  char *filename;
  GError *error = NULL;
  GObject *ret; NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&filename) == FAIL) return RET_BUG;
  if ((ret = (GObject *)gdk_pixbuf_new_from_file(filename,&error))== NULL) return RET_BUG;
  if ( error != NULL ) {
    Scierror("%s: gtk error\n%s\n",NspFname(stack),error->message);
    return RET_BUG;
  }

  nsp_type_gdkpixbuf = new_type_gdkpixbuf(T_BASE);
  nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkpixbuf);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int
_wrap_gdk_pixbuf_new_subpixbuf (Stack stack, int rhs, int opt, int lhs)
{
  int_types T[] = {obj_check,s_int,s_int,s_int,s_int, t_end};
  NspGObject *src_pixbuf;
  int src_x, src_y, width, height;
  GObject *ret; NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gdkpixbuf, &src_pixbuf, &src_x, &src_y, &width, &height) == FAIL) return RET_BUG;
  if ((ret = (GObject *)gdk_pixbuf_new_subpixbuf(GDK_PIXBUF(src_pixbuf->obj),src_x,src_y,width,height))== NULL) return RET_BUG;

  nsp_type_gdkpixbuf = new_type_gdkpixbuf(T_BASE);
  nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkpixbuf);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int
_wrap_gdk_pixbuf_new (Stack stack, int rhs, int opt, int lhs)
{
  int_types T[] = {obj,s_bool,s_int,s_int,s_int, t_end};
  GdkColorspace colorspace;
  NspObject *nsp_colorspace = NULL;
  int has_alpha, bits_per_sample, width, height;
  GObject *ret; NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_colorspace, &has_alpha, &bits_per_sample, &width, &height) == FAIL) return RET_BUG;
  if (nspg_enum_get_value(GDK_TYPE_COLORSPACE, nsp_colorspace, &colorspace)== FAIL)
      return RET_BUG;
  if ((ret = (GObject *)gdk_pixbuf_new(colorspace,has_alpha,bits_per_sample,width,height))== NULL) return RET_BUG;

  nsp_type_gdkpixbuf = new_type_gdkpixbuf(T_BASE);
  nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkpixbuf);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_pixbuf_get_colorspace(NspGdkPixbuf *self,Stack stack,int rhs,int opt,int lhs)
{
  gint ret;
  CheckRhs(0,0);
    ret =gdk_pixbuf_get_colorspace(GDK_PIXBUF(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_pixbuf_get_n_channels(NspGdkPixbuf *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gdk_pixbuf_get_n_channels(GDK_PIXBUF(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_pixbuf_get_has_alpha(NspGdkPixbuf *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gdk_pixbuf_get_has_alpha(GDK_PIXBUF(self->obj));
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_pixbuf_get_bits_per_sample(NspGdkPixbuf *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gdk_pixbuf_get_bits_per_sample(GDK_PIXBUF(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

#line 68 "codegen-4.0/gdk.override"
static int
_wrap_gdk_pixbuf_get_pixels(NspGObject *self, Stack stack,int rhs,int opt,int lhs)
{
  GdkPixbuf *pixbuf;
  guchar *pixels;
  gint rowstride, height;
  NspObject *ret;

  pixbuf = GDK_PIXBUF(self->obj);
  pixels = gdk_pixbuf_get_pixels(pixbuf);
  rowstride = gdk_pixbuf_get_rowstride(pixbuf);
  height = gdk_pixbuf_get_height(pixbuf);

  if (pixels == NULL) {
    Scierror("could not get pixel data\n");
    return RET_BUG;
  }
  if ((ret = nsp_new_string_obj(NVOID,(const char *) pixels, rowstride*height)) == NULL) return RET_BUG;
  MoveObj(stack,1,ret);
  return 1;
}
#line 15747 "gdk.c"


static int _wrap_gdk_pixbuf_get_width(NspGdkPixbuf *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gdk_pixbuf_get_width(GDK_PIXBUF(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_pixbuf_get_height(NspGdkPixbuf *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gdk_pixbuf_get_height(GDK_PIXBUF(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_pixbuf_get_rowstride(NspGdkPixbuf *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gdk_pixbuf_get_rowstride(GDK_PIXBUF(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_pixbuf_get_byte_length(NspGdkPixbuf *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gdk_pixbuf_get_byte_length(GDK_PIXBUF(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_pixbuf_copy(NspGdkPixbuf *self,Stack stack,int rhs,int opt,int lhs)
{
  GdkPixbuf *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_pixbuf_copy(GDK_PIXBUF(self->obj));
  nsp_type_gdkpixbuf = new_type_gdkpixbuf(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkpixbuf))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_pixbuf_fill(NspGdkPixbuf *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_int, t_end};
  gulong pixel;
  if ( GetArgs(stack,rhs,opt,T,&pixel) == FAIL) return RET_BUG;
    gdk_pixbuf_fill(GDK_PIXBUF(self->obj),pixel);
  return 0;
}

#line 91 "codegen-4.0/gdk.override"

static NspSMatrix *writable_formats() ;

static int
_wrap_gdk_pixbuf_save(NspGObject *self, Stack stack,int rhs,int opt,int lhs)

{
  const char *opt_key;
  char *filename,*type,*opt_value;
  int i,len;
  char **option_keys,**option_values;
  GError *error = NULL;
  /* static char *kwlist[] = {"filename", "type", "options", NULL};*/
  /* GdkPixbuf *pixbuf = GDK_PIXBUF(self->obj); */
  CheckStdRhs(2,2);
  CheckLhs(0,1);
  if ((filename = GetString(stack,1)) == (char*)0) return RET_BUG;
  if ((type = GetString(stack,2)) == (char*)0) return RET_BUG;
  len = opt;
  option_keys = g_new(gchar *, len + 1);
  option_values = g_new(gchar *, len + 1);
  for ( i = 3 ; i <= rhs ; i++)
    {
      NspObject * option;
      if ((option =nsp_get_object(stack,i)) == NULLOBJ ) return RET_BUG;
      opt_key = nsp_object_get_name(option);
      if ( IsString(option))
	{
	  opt_value = ((NspSMatrix *) option)->S[0];
	}
      else
	{
	  Scierror("%s option value is not a string !\n",opt_key);
	  g_free(option_keys);
	  g_free(option_values);
	  return RET_BUG;
	}
      if ((option_keys[i] = new_nsp_string(opt_key)) == NULLSTRING)
	{
	  g_free(option_keys);
	  g_free(option_values);
	  return RET_BUG;
	}
      if ((option_values[i] = new_nsp_string(opt_value)) == NULLSTRING)
	{
	  g_free(option_keys);
	  g_free(option_values);
	  return RET_BUG;
	}
    }
  option_keys[len] = NULL;
  option_values[len] = NULL;
  gdk_pixbuf_savev(GDK_PIXBUF(self->obj), filename, type,
		   option_keys, option_values, &error);
  /*
  if (nspg_error_check(&error)) return RET_BUG;
  */
  if ( error != NULL ) {
    Scierror("%s: gtk error\n",NspFname(stack));
    return RET_BUG;
  }
  g_free(option_keys);
  g_free(option_values);
  if ( lhs == 1 )
    {
      NspSMatrix *S = writable_formats();
      if ( S == NULL) return RET_BUG;
      MoveObj(stack,1,NSP_OBJECT(S));
      return 1;
    }
  return 0;
}


static void add_if_writable  (gpointer data, gpointer user_data)
{
  GdkPixbufFormat *pdata=data;
  NspSMatrix *S=user_data;
  if (gdk_pixbuf_format_is_writable (pdata))
    {
      nsp_row_smatrix_append_string(S, gdk_pixbuf_format_get_name(pdata));
    }
}

static NspSMatrix *writable_formats()
{
  GSList *formats = gdk_pixbuf_get_formats ();
  NspSMatrix *S;
  if (( S = nsp_smatrix_create(NVOID,0,0,NULL,0)) == NULLSMAT ) return NULL;
  g_slist_foreach (formats, add_if_writable,S);
  g_slist_free (formats);
  return S;
}

#line 15902 "gdk.c"


static int _wrap_gdk_pixbuf_savev(NspGdkPixbuf *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {string,string,obj,obj, t_end};
  char *filename, *type;
  gchar **option_keys = NULL, **option_values = NULL;
  NspObject *nsp_option_keys = NULL, *nsp_option_values = NULL;
  GError *error = NULL;
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&filename, &type, &nsp_option_keys, &nsp_option_values) == FAIL) return RET_BUG;
  if ( IsSMat(nsp_option_keys))
    { option_keys =  ((NspSMatrix *) nsp_option_keys)->S;}
  else
    {
      Scierror("Error: option_keys should be of type SMat\n");
      return RET_BUG;
    }
  if ( IsSMat(nsp_option_values))
    { option_values =  ((NspSMatrix *) nsp_option_values)->S;}
  else
    {
      Scierror("Error: option_values should be of type SMat\n");
      return RET_BUG;
    }
    ret =gdk_pixbuf_savev(GDK_PIXBUF(self->obj),filename,type,option_keys,option_values,&error);
  if ( error != NULL ) {
    Scierror("%s: gtk error\n%s\n",NspFname(stack),error->message);
    return RET_BUG;
  }
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_pixbuf_save_to_stream(NspGdkPixbuf *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check,string,obj_check, t_end};
  NspGObject *stream, *cancellable;
  char *type;
  GError *error = NULL;
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_goutputstream, &stream, &type, &nsp_type_gcancellable, &cancellable) == FAIL) return RET_BUG;
    ret =gdk_pixbuf_save_to_stream(GDK_PIXBUF(self->obj),G_OUTPUT_STREAM(stream->obj),type,G_CANCELLABLE(cancellable->obj),&error);
  if ( error != NULL ) {
    Scierror("%s: gtk error\n%s\n",NspFname(stack),error->message);
    return RET_BUG;
  }
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_pixbuf_add_alpha(NspGdkPixbuf *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_bool,s_int,s_int,s_int, t_end};
  int substitute_color, r, g, b;
  GdkPixbuf *ret;
  NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&substitute_color, &r, &g, &b) == FAIL) return RET_BUG;
    ret =gdk_pixbuf_add_alpha(GDK_PIXBUF(self->obj),substitute_color,r,g,b);
  nsp_type_gdkpixbuf = new_type_gdkpixbuf(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkpixbuf))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_pixbuf_copy_area(NspGdkPixbuf *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_int,s_int,s_int,s_int,obj_check,s_int,s_int, t_end};
  int src_x, src_y, width, height, dest_x, dest_y;
  NspGObject *dest_pixbuf;
  if ( GetArgs(stack,rhs,opt,T,&src_x, &src_y, &width, &height, &nsp_type_gdkpixbuf, &dest_pixbuf, &dest_x, &dest_y) == FAIL) return RET_BUG;
    gdk_pixbuf_copy_area(GDK_PIXBUF(self->obj),src_x,src_y,width,height,GDK_PIXBUF(dest_pixbuf->obj),dest_x,dest_y);
  return 0;
}

static int _wrap_gdk_pixbuf_saturate_and_pixelate(NspGdkPixbuf *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check,s_double,s_bool, t_end};
  NspGObject *dest;
  double saturation;
  int pixelate;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gdkpixbuf, &dest, &saturation, &pixelate) == FAIL) return RET_BUG;
    gdk_pixbuf_saturate_and_pixelate(GDK_PIXBUF(self->obj),GDK_PIXBUF(dest->obj),saturation,pixelate);
  return 0;
}

static int _wrap_gdk_pixbuf_apply_embedded_orientation(NspGdkPixbuf *self,Stack stack,int rhs,int opt,int lhs)
{
  GdkPixbuf *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_pixbuf_apply_embedded_orientation(GDK_PIXBUF(self->obj));
  nsp_type_gdkpixbuf = new_type_gdkpixbuf(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkpixbuf))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_pixbuf_get_option(NspGdkPixbuf *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {string, t_end};
  char *key;
  const gchar *ret;
  if ( GetArgs(stack,rhs,opt,T,&key) == FAIL) return RET_BUG;
    ret =gdk_pixbuf_get_option(GDK_PIXBUF(self->obj),key);
  if ( nsp_move_string(stack,1,(ret) ? ret: "",-1)== FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_pixbuf_scale(NspGdkPixbuf *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check,s_int,s_int,s_int,s_int,s_double,s_double,s_double,s_double,obj, t_end};
  NspGObject *dest;
  int dest_x, dest_y, dest_width, dest_height;
  double offset_x, offset_y, scale_x, scale_y;
  GdkInterpType interp_type;
  NspObject *nsp_interp_type = NULL;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gdkpixbuf, &dest, &dest_x, &dest_y, &dest_width, &dest_height, &offset_x, &offset_y, &scale_x, &scale_y, &nsp_interp_type) == FAIL) return RET_BUG;
  if (nspg_enum_get_value(GDK_TYPE_INTERP_TYPE, nsp_interp_type, &interp_type)== FAIL)
      return RET_BUG;
    gdk_pixbuf_scale(GDK_PIXBUF(self->obj),GDK_PIXBUF(dest->obj),dest_x,dest_y,dest_width,dest_height,offset_x,offset_y,scale_x,scale_y,interp_type);
  return 0;
}

static int _wrap_gdk_pixbuf_composite(NspGdkPixbuf *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check,s_int,s_int,s_int,s_int,s_double,s_double,s_double,s_double,obj,s_int, t_end};
  NspGObject *dest;
  int dest_x, dest_y, dest_width, dest_height, overall_alpha;
  double offset_x, offset_y, scale_x, scale_y;
  GdkInterpType interp_type;
  NspObject *nsp_interp_type = NULL;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gdkpixbuf, &dest, &dest_x, &dest_y, &dest_width, &dest_height, &offset_x, &offset_y, &scale_x, &scale_y, &nsp_interp_type, &overall_alpha) == FAIL) return RET_BUG;
  if (nspg_enum_get_value(GDK_TYPE_INTERP_TYPE, nsp_interp_type, &interp_type)== FAIL)
      return RET_BUG;
    gdk_pixbuf_composite(GDK_PIXBUF(self->obj),GDK_PIXBUF(dest->obj),dest_x,dest_y,dest_width,dest_height,offset_x,offset_y,scale_x,scale_y,interp_type,overall_alpha);
  return 0;
}

static int _wrap_gdk_pixbuf_composite_color(NspGdkPixbuf *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check,s_int,s_int,s_int,s_int,s_double,s_double,s_double,s_double,obj,s_int,s_int,s_int,s_int,s_int,s_int, t_end};
  NspGObject *dest;
  int dest_x, dest_y, dest_width, dest_height, overall_alpha, check_x, check_y, check_size;
  double offset_x, offset_y, scale_x, scale_y;
  GdkInterpType interp_type;
  NspObject *nsp_interp_type = NULL;
  gulong color1, color2;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gdkpixbuf, &dest, &dest_x, &dest_y, &dest_width, &dest_height, &offset_x, &offset_y, &scale_x, &scale_y, &nsp_interp_type, &overall_alpha, &check_x, &check_y, &check_size, &color1, &color2) == FAIL) return RET_BUG;
  if (nspg_enum_get_value(GDK_TYPE_INTERP_TYPE, nsp_interp_type, &interp_type)== FAIL)
      return RET_BUG;
    gdk_pixbuf_composite_color(GDK_PIXBUF(self->obj),GDK_PIXBUF(dest->obj),dest_x,dest_y,dest_width,dest_height,offset_x,offset_y,scale_x,scale_y,interp_type,overall_alpha,check_x,check_y,check_size,color1,color2);
  return 0;
}

static int _wrap_gdk_pixbuf_scale_simple(NspGdkPixbuf *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_int,s_int,obj, t_end};
  int dest_width, dest_height;
  GdkInterpType interp_type;
  NspObject *nsp_interp_type = NULL, *nsp_ret;
  GdkPixbuf *ret;
  if ( GetArgs(stack,rhs,opt,T,&dest_width, &dest_height, &nsp_interp_type) == FAIL) return RET_BUG;
  if (nspg_enum_get_value(GDK_TYPE_INTERP_TYPE, nsp_interp_type, &interp_type)== FAIL)
      return RET_BUG;
    ret =gdk_pixbuf_scale_simple(GDK_PIXBUF(self->obj),dest_width,dest_height,interp_type);
  nsp_type_gdkpixbuf = new_type_gdkpixbuf(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkpixbuf))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_pixbuf_composite_color_simple(NspGdkPixbuf *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_int,s_int,obj,s_int,s_int,s_int,s_int, t_end};
  int dest_width, dest_height, overall_alpha, check_size;
  GdkInterpType interp_type;
  NspObject *nsp_interp_type = NULL, *nsp_ret;
  gulong color1, color2;
  GdkPixbuf *ret;
  if ( GetArgs(stack,rhs,opt,T,&dest_width, &dest_height, &nsp_interp_type, &overall_alpha, &check_size, &color1, &color2) == FAIL) return RET_BUG;
  if (nspg_enum_get_value(GDK_TYPE_INTERP_TYPE, nsp_interp_type, &interp_type)== FAIL)
      return RET_BUG;
    ret =gdk_pixbuf_composite_color_simple(GDK_PIXBUF(self->obj),dest_width,dest_height,interp_type,overall_alpha,check_size,color1,color2);
  nsp_type_gdkpixbuf = new_type_gdkpixbuf(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkpixbuf))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_pixbuf_rotate_simple(NspGdkPixbuf *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  GdkPixbufRotation angle;
  NspObject *nsp_angle = NULL, *nsp_ret;
  GdkPixbuf *ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_angle) == FAIL) return RET_BUG;
  if (nspg_enum_get_value(GDK_TYPE_PIXBUF_ROTATION, nsp_angle, &angle)== FAIL)
      return RET_BUG;
    ret =gdk_pixbuf_rotate_simple(GDK_PIXBUF(self->obj),angle);
  nsp_type_gdkpixbuf = new_type_gdkpixbuf(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkpixbuf))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_pixbuf_flip(NspGdkPixbuf *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_bool, t_end};
  int horizontal;
  GdkPixbuf *ret;
  NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&horizontal) == FAIL) return RET_BUG;
    ret =gdk_pixbuf_flip(GDK_PIXBUF(self->obj),horizontal);
  nsp_type_gdkpixbuf = new_type_gdkpixbuf(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkpixbuf))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static NspMethods gdkpixbuf_methods[] = {
  {"get_colorspace",(nsp_method *) _wrap_gdk_pixbuf_get_colorspace},
  {"get_n_channels",(nsp_method *) _wrap_gdk_pixbuf_get_n_channels},
  {"get_has_alpha",(nsp_method *) _wrap_gdk_pixbuf_get_has_alpha},
  {"get_bits_per_sample",(nsp_method *) _wrap_gdk_pixbuf_get_bits_per_sample},
  {"get_pixels",(nsp_method *) _wrap_gdk_pixbuf_get_pixels},
  {"get_width",(nsp_method *) _wrap_gdk_pixbuf_get_width},
  {"get_height",(nsp_method *) _wrap_gdk_pixbuf_get_height},
  {"get_rowstride",(nsp_method *) _wrap_gdk_pixbuf_get_rowstride},
  {"get_byte_length",(nsp_method *) _wrap_gdk_pixbuf_get_byte_length},
  {"copy",(nsp_method *) _wrap_gdk_pixbuf_copy},
  {"fill",(nsp_method *) _wrap_gdk_pixbuf_fill},
  {"save",(nsp_method *) _wrap_gdk_pixbuf_save},
  {"savev",(nsp_method *) _wrap_gdk_pixbuf_savev},
  {"save_to_stream",(nsp_method *) _wrap_gdk_pixbuf_save_to_stream},
  {"add_alpha",(nsp_method *) _wrap_gdk_pixbuf_add_alpha},
  {"copy_area",(nsp_method *) _wrap_gdk_pixbuf_copy_area},
  {"saturate_and_pixelate",(nsp_method *) _wrap_gdk_pixbuf_saturate_and_pixelate},
  {"apply_embedded_orientation",(nsp_method *) _wrap_gdk_pixbuf_apply_embedded_orientation},
  {"get_option",(nsp_method *) _wrap_gdk_pixbuf_get_option},
  {"scale",(nsp_method *) _wrap_gdk_pixbuf_scale},
  {"composite",(nsp_method *) _wrap_gdk_pixbuf_composite},
  {"composite_color",(nsp_method *) _wrap_gdk_pixbuf_composite_color},
  {"scale_simple",(nsp_method *) _wrap_gdk_pixbuf_scale_simple},
  {"composite_color_simple",(nsp_method *) _wrap_gdk_pixbuf_composite_color_simple},
  {"rotate_simple",(nsp_method *) _wrap_gdk_pixbuf_rotate_simple},
  {"flip",(nsp_method *) _wrap_gdk_pixbuf_flip},
  { NULL, NULL}
};

static NspMethods *gdkpixbuf_get_methods(void) { return gdkpixbuf_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

#line 48 "codegen-4.0/gdk.override"
static NspObject *
_wrap_gdk_pixbuf__get_pixel_array(NspGObject *self, char *attr)
{
  GdkPixbuf *pixbuf = GDK_PIXBUF(self->obj);
  NspMatrix  *array;
  char *data = (char *)gdk_pixbuf_get_pixels(pixbuf);
  int m,n,i;
  n = gdk_pixbuf_get_width(pixbuf)* gdk_pixbuf_get_height(pixbuf);
  if (gdk_pixbuf_get_has_alpha(pixbuf))
    m = 4;
  else
    m = 3;
  if ((array = nsp_matrix_create(NVOID,'r',m,n)) == NULLMAT) return  NULL;
  for ( i = 0 ; i < m*n ; i++)  array->R[i] = data[i];

  /* array->strides[0] = gdk_pixbuf_get_rowstride(pixbuf);*/
  return (NspObject *)array;
}
#line 16177 "gdk.c"
static AttrTab gdkpixbuf_attrs[] = {
  { "pixel_array", (attr_get_function * )_wrap_gdk_pixbuf__get_pixel_array, (attr_set_function * )int_set_failed, (attr_get_object_function * )int_get_object_failed, NULL },
  { NULL,NULL,NULL,NULL,NULL },
};



/* -----------NspGdkPixbufAnimation ----------- */


#define  NspGdkPixbufAnimation_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gdkpixbufanimation.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGdkPixbufAnimation inherits from GObject 
 */

int nsp_type_gdkpixbufanimation_id=0;
NspTypeGdkPixbufAnimation *nsp_type_gdkpixbufanimation=NULL;

/*
 * Type object for NspGdkPixbufAnimation 
 * all the instance of NspTypeGdkPixbufAnimation share the same id. 
 * nsp_type_gdkpixbufanimation: is an instance of NspTypeGdkPixbufAnimation 
 *    used for objects of NspGdkPixbufAnimation type (i.e built with new_gdkpixbufanimation) 
 * other instances are used for derived classes 
 */
NspTypeGdkPixbufAnimation *new_type_gdkpixbufanimation(type_mode mode)
{
  NspTypeGdkPixbufAnimation *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gdkpixbufanimation != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gdkpixbufanimation;
    }
  if (( type =  malloc(sizeof(NspTypeGObject))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gobject(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gdkpixbufanimation_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gdkpixbufanimation_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gdkpixbufanimation;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gdkpixbufanimation */ 

  top->s_type =  (s_type_func *) nsp_gdkpixbufanimation_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gdkpixbufanimation_type_short_string;
  /* top->create = (create_func*) int_gdkpixbufanimation_create;*/

  /* specific methods for gdkpixbufanimation */

  type->init = (init_func *) init_gdkpixbufanimation;

  /* 
   * NspGdkPixbufAnimation interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gdkpixbufanimation_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGdkPixbufAnimation called nsp_type_gdkpixbufanimation
       */
      type->id =  nsp_type_gdkpixbufanimation_id = nsp_new_type_id();
      nsp_type_gdkpixbufanimation = type;
      if ( nsp_register_type(nsp_type_gdkpixbufanimation) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gdkpixbufanimation, GDK_TYPE_PIXBUF_ANIMATION);
      return ( mode == T_BASE ) ? type : new_type_gdkpixbufanimation(mode);
    }
  else 
    {
      type->id = nsp_type_gdkpixbufanimation_id;
      return type;
    }
}

/*
 * initialize NspGdkPixbufAnimation instances 
 * locally and by calling initializer on parent class 
 */

static int init_gdkpixbufanimation(NspGdkPixbufAnimation *Obj,NspTypeGdkPixbufAnimation *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGdkPixbufAnimation 
 */

NspGdkPixbufAnimation *new_gdkpixbufanimation() 
{
  NspGdkPixbufAnimation *loc;
  /* type must exists */
  nsp_type_gdkpixbufanimation = new_type_gdkpixbufanimation(T_BASE);
  if ( (loc = malloc(sizeof(NspGdkPixbufAnimation)))== NULLGDKPIXBUFANIMATION) return loc;
  /* initialize object */
  if ( init_gdkpixbufanimation(loc,nsp_type_gdkpixbufanimation) == FAIL) return NULLGDKPIXBUFANIMATION;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGdkPixbufAnimation 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gdkpixbufanimation_type_name[]="GdkPixbufAnimation";
static char gdkpixbufanimation_short_type_name[]="GdkPixbufAnimation";

static char *nsp_gdkpixbufanimation_type_as_string(void)
{
  return(gdkpixbufanimation_type_name);
}

static char *nsp_gdkpixbufanimation_type_short_string(NspObject *v)
{
  return(gdkpixbufanimation_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGdkPixbufAnimation objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGdkPixbufAnimation   *nsp_gdkpixbufanimation_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gdkpixbufanimation_id)  == TRUE  ) return ((NspGdkPixbufAnimation *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gdkpixbufanimation));
  return NULL;
}

int IsGdkPixbufAnimationObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gdkpixbufanimation_id);
}

int IsGdkPixbufAnimation(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gdkpixbufanimation_id);
}

NspGdkPixbufAnimation  *GetGdkPixbufAnimationCopy(Stack stack, int i)
{
  if (  GetGdkPixbufAnimation(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGdkPixbufAnimation  *GetGdkPixbufAnimation(Stack stack, int i)
{
  NspGdkPixbufAnimation *M;
  if (( M = nsp_gdkpixbufanimation_object(NthObj(i))) == NULLGDKPIXBUFANIMATION)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGdkPixbufAnimation *gdkpixbufanimation_copy(NspGdkPixbufAnimation *self)
{
  /* return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gdkpixbufanimation);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gdkpixbufanimation);
}

/*-------------------------------------------------------------------
 * wrappers for the GdkPixbufAnimation
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int
_wrap_gdk_pixbuf_animation_new_from_resource (Stack stack, int rhs, int opt, int lhs)
{
  int_types T[] = {string, t_end};
  char *resource_path;
  GError *error = NULL;
  GObject *ret; NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&resource_path) == FAIL) return RET_BUG;
  if ((ret = (GObject *)gdk_pixbuf_animation_new_from_resource(resource_path,&error))== NULL) return RET_BUG;
  if ( error != NULL ) {
    Scierror("%s: gtk error\n%s\n",NspFname(stack),error->message);
    return RET_BUG;
  }

  nsp_type_gdkpixbufanimation = new_type_gdkpixbufanimation(T_BASE);
  nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkpixbufanimation);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int
_wrap_gdk_pixbuf_animation_new_from_stream_finish (Stack stack, int rhs, int opt, int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *async_result;
  GError *error = NULL;
  GObject *ret; NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gasyncresult, &async_result) == FAIL) return RET_BUG;
  if ((ret = (GObject *)gdk_pixbuf_animation_new_from_stream_finish(G_ASYNC_RESULT(async_result->obj),&error))== NULL) return RET_BUG;
  if ( error != NULL ) {
    Scierror("%s: gtk error\n%s\n",NspFname(stack),error->message);
    return RET_BUG;
  }

  nsp_type_gdkpixbufanimation = new_type_gdkpixbufanimation(T_BASE);
  nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkpixbufanimation);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int
_wrap_gdk_pixbuf_animation_new_from_stream (Stack stack, int rhs, int opt, int lhs)
{
  int_types T[] = {obj_check,obj_check, t_end};
  NspGObject *stream, *cancellable;
  GError *error = NULL;
  GObject *ret; NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_ginputstream, &stream, &nsp_type_gcancellable, &cancellable) == FAIL) return RET_BUG;
  if ((ret = (GObject *)gdk_pixbuf_animation_new_from_stream(G_INPUT_STREAM(stream->obj),G_CANCELLABLE(cancellable->obj),&error))== NULL) return RET_BUG;
  if ( error != NULL ) {
    Scierror("%s: gtk error\n%s\n",NspFname(stack),error->message);
    return RET_BUG;
  }

  nsp_type_gdkpixbufanimation = new_type_gdkpixbufanimation(T_BASE);
  nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkpixbufanimation);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int
_wrap_gdk_pixbuf_animation_new_from_file (Stack stack, int rhs, int opt, int lhs)
{
  int_types T[] = {string, t_end};
  char *filename;
  GError *error = NULL;
  GObject *ret; NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&filename) == FAIL) return RET_BUG;
  if ((ret = (GObject *)gdk_pixbuf_animation_new_from_file(filename,&error))== NULL) return RET_BUG;
  if ( error != NULL ) {
    Scierror("%s: gtk error\n%s\n",NspFname(stack),error->message);
    return RET_BUG;
  }

  nsp_type_gdkpixbufanimation = new_type_gdkpixbufanimation(T_BASE);
  nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkpixbufanimation);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_pixbuf_animation_get_width(NspGdkPixbufAnimation *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gdk_pixbuf_animation_get_width(GDK_PIXBUF_ANIMATION(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_pixbuf_animation_get_height(NspGdkPixbufAnimation *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gdk_pixbuf_animation_get_height(GDK_PIXBUF_ANIMATION(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_pixbuf_animation_is_static_image(NspGdkPixbufAnimation *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gdk_pixbuf_animation_is_static_image(GDK_PIXBUF_ANIMATION(self->obj));
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_pixbuf_animation_get_static_image(NspGdkPixbufAnimation *self,Stack stack,int rhs,int opt,int lhs)
{
  GdkPixbuf *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_pixbuf_animation_get_static_image(GDK_PIXBUF_ANIMATION(self->obj));
  nsp_type_gdkpixbuf = new_type_gdkpixbuf(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkpixbuf))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static NspMethods gdkpixbufanimation_methods[] = {
  {"get_width",(nsp_method *) _wrap_gdk_pixbuf_animation_get_width},
  {"get_height",(nsp_method *) _wrap_gdk_pixbuf_animation_get_height},
  {"is_static_image",(nsp_method *) _wrap_gdk_pixbuf_animation_is_static_image},
  {"get_static_image",(nsp_method *) _wrap_gdk_pixbuf_animation_get_static_image},
  { NULL, NULL}
};

static NspMethods *gdkpixbufanimation_get_methods(void) { return gdkpixbufanimation_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gdkpixbufanimation_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGdkPixbufAnimationIter ----------- */


#define  NspGdkPixbufAnimationIter_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gdkpixbufanimationiter.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGdkPixbufAnimationIter inherits from GObject 
 */

int nsp_type_gdkpixbufanimationiter_id=0;
NspTypeGdkPixbufAnimationIter *nsp_type_gdkpixbufanimationiter=NULL;

/*
 * Type object for NspGdkPixbufAnimationIter 
 * all the instance of NspTypeGdkPixbufAnimationIter share the same id. 
 * nsp_type_gdkpixbufanimationiter: is an instance of NspTypeGdkPixbufAnimationIter 
 *    used for objects of NspGdkPixbufAnimationIter type (i.e built with new_gdkpixbufanimationiter) 
 * other instances are used for derived classes 
 */
NspTypeGdkPixbufAnimationIter *new_type_gdkpixbufanimationiter(type_mode mode)
{
  NspTypeGdkPixbufAnimationIter *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gdkpixbufanimationiter != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gdkpixbufanimationiter;
    }
  if (( type =  malloc(sizeof(NspTypeGObject))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gobject(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gdkpixbufanimationiter_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gdkpixbufanimationiter_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gdkpixbufanimationiter;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gdkpixbufanimationiter */ 

  top->s_type =  (s_type_func *) nsp_gdkpixbufanimationiter_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gdkpixbufanimationiter_type_short_string;
  /* top->create = (create_func*) int_gdkpixbufanimationiter_create;*/

  /* specific methods for gdkpixbufanimationiter */

  type->init = (init_func *) init_gdkpixbufanimationiter;

  /* 
   * NspGdkPixbufAnimationIter interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gdkpixbufanimationiter_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGdkPixbufAnimationIter called nsp_type_gdkpixbufanimationiter
       */
      type->id =  nsp_type_gdkpixbufanimationiter_id = nsp_new_type_id();
      nsp_type_gdkpixbufanimationiter = type;
      if ( nsp_register_type(nsp_type_gdkpixbufanimationiter) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gdkpixbufanimationiter, GDK_TYPE_PIXBUF_ANIMATION_ITER);
      return ( mode == T_BASE ) ? type : new_type_gdkpixbufanimationiter(mode);
    }
  else 
    {
      type->id = nsp_type_gdkpixbufanimationiter_id;
      return type;
    }
}

/*
 * initialize NspGdkPixbufAnimationIter instances 
 * locally and by calling initializer on parent class 
 */

static int init_gdkpixbufanimationiter(NspGdkPixbufAnimationIter *Obj,NspTypeGdkPixbufAnimationIter *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGdkPixbufAnimationIter 
 */

NspGdkPixbufAnimationIter *new_gdkpixbufanimationiter() 
{
  NspGdkPixbufAnimationIter *loc;
  /* type must exists */
  nsp_type_gdkpixbufanimationiter = new_type_gdkpixbufanimationiter(T_BASE);
  if ( (loc = malloc(sizeof(NspGdkPixbufAnimationIter)))== NULLGDKPIXBUFANIMATIONITER) return loc;
  /* initialize object */
  if ( init_gdkpixbufanimationiter(loc,nsp_type_gdkpixbufanimationiter) == FAIL) return NULLGDKPIXBUFANIMATIONITER;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGdkPixbufAnimationIter 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gdkpixbufanimationiter_type_name[]="GdkPixbufAnimationIter";
static char gdkpixbufanimationiter_short_type_name[]="GdkPixbufAnimationIter";

static char *nsp_gdkpixbufanimationiter_type_as_string(void)
{
  return(gdkpixbufanimationiter_type_name);
}

static char *nsp_gdkpixbufanimationiter_type_short_string(NspObject *v)
{
  return(gdkpixbufanimationiter_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGdkPixbufAnimationIter objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGdkPixbufAnimationIter   *nsp_gdkpixbufanimationiter_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gdkpixbufanimationiter_id)  == TRUE  ) return ((NspGdkPixbufAnimationIter *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gdkpixbufanimationiter));
  return NULL;
}

int IsGdkPixbufAnimationIterObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gdkpixbufanimationiter_id);
}

int IsGdkPixbufAnimationIter(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gdkpixbufanimationiter_id);
}

NspGdkPixbufAnimationIter  *GetGdkPixbufAnimationIterCopy(Stack stack, int i)
{
  if (  GetGdkPixbufAnimationIter(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGdkPixbufAnimationIter  *GetGdkPixbufAnimationIter(Stack stack, int i)
{
  NspGdkPixbufAnimationIter *M;
  if (( M = nsp_gdkpixbufanimationiter_object(NthObj(i))) == NULLGDKPIXBUFANIMATIONITER)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGdkPixbufAnimationIter *gdkpixbufanimationiter_copy(NspGdkPixbufAnimationIter *self)
{
  /* return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gdkpixbufanimationiter);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gdkpixbufanimationiter);
}

/*-------------------------------------------------------------------
 * wrappers for the GdkPixbufAnimationIter
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int _wrap_gdk_pixbuf_animation_iter_get_delay_time(NspGdkPixbufAnimationIter *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gdk_pixbuf_animation_iter_get_delay_time(GDK_PIXBUF_ANIMATION_ITER(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_pixbuf_animation_iter_get_pixbuf(NspGdkPixbufAnimationIter *self,Stack stack,int rhs,int opt,int lhs)
{
  GdkPixbuf *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_pixbuf_animation_iter_get_pixbuf(GDK_PIXBUF_ANIMATION_ITER(self->obj));
  nsp_type_gdkpixbuf = new_type_gdkpixbuf(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkpixbuf))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_pixbuf_animation_iter_on_currently_loading_frame(NspGdkPixbufAnimationIter *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gdk_pixbuf_animation_iter_on_currently_loading_frame(GDK_PIXBUF_ANIMATION_ITER(self->obj));
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static NspMethods gdkpixbufanimationiter_methods[] = {
  {"get_delay_time",(nsp_method *) _wrap_gdk_pixbuf_animation_iter_get_delay_time},
  {"get_pixbuf",(nsp_method *) _wrap_gdk_pixbuf_animation_iter_get_pixbuf},
  {"on_currently_loading_frame",(nsp_method *) _wrap_gdk_pixbuf_animation_iter_on_currently_loading_frame},
  { NULL, NULL}
};

static NspMethods *gdkpixbufanimationiter_get_methods(void) { return gdkpixbufanimationiter_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gdkpixbufanimationiter_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGdkPixbufLoader ----------- */


#define  NspGdkPixbufLoader_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gdkpixbufloader.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGdkPixbufLoader inherits from GObject 
 */

int nsp_type_gdkpixbufloader_id=0;
NspTypeGdkPixbufLoader *nsp_type_gdkpixbufloader=NULL;

/*
 * Type object for NspGdkPixbufLoader 
 * all the instance of NspTypeGdkPixbufLoader share the same id. 
 * nsp_type_gdkpixbufloader: is an instance of NspTypeGdkPixbufLoader 
 *    used for objects of NspGdkPixbufLoader type (i.e built with new_gdkpixbufloader) 
 * other instances are used for derived classes 
 */
NspTypeGdkPixbufLoader *new_type_gdkpixbufloader(type_mode mode)
{
  NspTypeGdkPixbufLoader *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gdkpixbufloader != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gdkpixbufloader;
    }
  if (( type =  malloc(sizeof(NspTypeGObject))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gobject(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gdkpixbufloader_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gdkpixbufloader_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gdkpixbufloader;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gdkpixbufloader */ 

  top->s_type =  (s_type_func *) nsp_gdkpixbufloader_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gdkpixbufloader_type_short_string;
  /* top->create = (create_func*) int_gdkpixbufloader_create;*/

  /* specific methods for gdkpixbufloader */

  type->init = (init_func *) init_gdkpixbufloader;

  /* 
   * NspGdkPixbufLoader interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gdkpixbufloader_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGdkPixbufLoader called nsp_type_gdkpixbufloader
       */
      type->id =  nsp_type_gdkpixbufloader_id = nsp_new_type_id();
      nsp_type_gdkpixbufloader = type;
      if ( nsp_register_type(nsp_type_gdkpixbufloader) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gdkpixbufloader, GDK_TYPE_PIXBUF_LOADER);
      return ( mode == T_BASE ) ? type : new_type_gdkpixbufloader(mode);
    }
  else 
    {
      type->id = nsp_type_gdkpixbufloader_id;
      return type;
    }
}

/*
 * initialize NspGdkPixbufLoader instances 
 * locally and by calling initializer on parent class 
 */

static int init_gdkpixbufloader(NspGdkPixbufLoader *Obj,NspTypeGdkPixbufLoader *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGdkPixbufLoader 
 */

NspGdkPixbufLoader *new_gdkpixbufloader() 
{
  NspGdkPixbufLoader *loc;
  /* type must exists */
  nsp_type_gdkpixbufloader = new_type_gdkpixbufloader(T_BASE);
  if ( (loc = malloc(sizeof(NspGdkPixbufLoader)))== NULLGDKPIXBUFLOADER) return loc;
  /* initialize object */
  if ( init_gdkpixbufloader(loc,nsp_type_gdkpixbufloader) == FAIL) return NULLGDKPIXBUFLOADER;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGdkPixbufLoader 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gdkpixbufloader_type_name[]="GdkPixbufLoader";
static char gdkpixbufloader_short_type_name[]="GdkPixbufLoader";

static char *nsp_gdkpixbufloader_type_as_string(void)
{
  return(gdkpixbufloader_type_name);
}

static char *nsp_gdkpixbufloader_type_short_string(NspObject *v)
{
  return(gdkpixbufloader_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGdkPixbufLoader objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGdkPixbufLoader   *nsp_gdkpixbufloader_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gdkpixbufloader_id)  == TRUE  ) return ((NspGdkPixbufLoader *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gdkpixbufloader));
  return NULL;
}

int IsGdkPixbufLoaderObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gdkpixbufloader_id);
}

int IsGdkPixbufLoader(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gdkpixbufloader_id);
}

NspGdkPixbufLoader  *GetGdkPixbufLoaderCopy(Stack stack, int i)
{
  if (  GetGdkPixbufLoader(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGdkPixbufLoader  *GetGdkPixbufLoader(Stack stack, int i)
{
  NspGdkPixbufLoader *M;
  if (( M = nsp_gdkpixbufloader_object(NthObj(i))) == NULLGDKPIXBUFLOADER)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGdkPixbufLoader *gdkpixbufloader_copy(NspGdkPixbufLoader *self)
{
  /* return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gdkpixbufloader);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gdkpixbufloader);
}

/*-------------------------------------------------------------------
 * wrappers for the GdkPixbufLoader
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int
_wrap_gdk_pixbuf_loader_new_with_mime_type (Stack stack, int rhs, int opt, int lhs)
{
  int_types T[] = {string, t_end};
  char *mime_type;
  GError *error = NULL;
  GObject *ret; NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&mime_type) == FAIL) return RET_BUG;
  if ((ret = (GObject *)gdk_pixbuf_loader_new_with_mime_type(mime_type,&error))== NULL) return RET_BUG;
  if ( error != NULL ) {
    Scierror("%s: gtk error\n%s\n",NspFname(stack),error->message);
    return RET_BUG;
  }

  nsp_type_gdkpixbufloader = new_type_gdkpixbufloader(T_BASE);
  nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkpixbufloader);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int
_wrap_gdk_pixbuf_loader_new_with_type (Stack stack, int rhs, int opt, int lhs)
{
  int_types T[] = {string, t_end};
  char *image_type;
  GError *error = NULL;
  GObject *ret; NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&image_type) == FAIL) return RET_BUG;
  if ((ret = (GObject *)gdk_pixbuf_loader_new_with_type(image_type,&error))== NULL) return RET_BUG;
  if ( error != NULL ) {
    Scierror("%s: gtk error\n%s\n",NspFname(stack),error->message);
    return RET_BUG;
  }

  nsp_type_gdkpixbufloader = new_type_gdkpixbufloader(T_BASE);
  nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkpixbufloader);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int
_wrap_gdk_pixbuf_loader_new (Stack stack, int rhs, int opt, int lhs)
{
  GObject *ret; NspObject *nsp_ret;
  CheckRhs(0,0);
  if ((ret = (GObject *)gdk_pixbuf_loader_new())== NULL) return RET_BUG;

  nsp_type_gdkpixbufloader = new_type_gdkpixbufloader(T_BASE);
  nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkpixbufloader);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_pixbuf_loader_set_size(NspGdkPixbufLoader *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_int,s_int, t_end};
  int width, height;
  if ( GetArgs(stack,rhs,opt,T,&width, &height) == FAIL) return RET_BUG;
    gdk_pixbuf_loader_set_size(GDK_PIXBUF_LOADER(self->obj),width,height);
  return 0;
}

static int _wrap_gdk_pixbuf_loader_write(NspGdkPixbufLoader *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {string,s_int, t_end};
  guchar *buf;
  int count, ret;
  GError *error = NULL;
  if ( GetArgs(stack,rhs,opt,T,&buf, &count) == FAIL) return RET_BUG;
    ret =gdk_pixbuf_loader_write(GDK_PIXBUF_LOADER(self->obj),buf,count,&error);
  if ( error != NULL ) {
    Scierror("%s: gtk error\n%s\n",NspFname(stack),error->message);
    return RET_BUG;
  }
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gdk_pixbuf_loader_get_pixbuf(NspGdkPixbufLoader *self,Stack stack,int rhs,int opt,int lhs)
{
  GdkPixbuf *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_pixbuf_loader_get_pixbuf(GDK_PIXBUF_LOADER(self->obj));
  nsp_type_gdkpixbuf = new_type_gdkpixbuf(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkpixbuf))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_pixbuf_loader_get_animation(NspGdkPixbufLoader *self,Stack stack,int rhs,int opt,int lhs)
{
  GdkPixbufAnimation *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_pixbuf_loader_get_animation(GDK_PIXBUF_LOADER(self->obj));
  nsp_type_gdkpixbufanimation = new_type_gdkpixbufanimation(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkpixbufanimation))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gdk_pixbuf_loader_close(NspGdkPixbufLoader *self,Stack stack,int rhs,int opt,int lhs)
{
  GError *error = NULL;
  int ret;
  CheckRhs(0,0);
    ret =gdk_pixbuf_loader_close(GDK_PIXBUF_LOADER(self->obj),&error);
  if ( error != NULL ) {
    Scierror("%s: gtk error\n%s\n",NspFname(stack),error->message);
    return RET_BUG;
  }
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static NspMethods gdkpixbufloader_methods[] = {
  {"set_size",(nsp_method *) _wrap_gdk_pixbuf_loader_set_size},
  {"write",(nsp_method *) _wrap_gdk_pixbuf_loader_write},
  {"get_pixbuf",(nsp_method *) _wrap_gdk_pixbuf_loader_get_pixbuf},
  {"get_animation",(nsp_method *) _wrap_gdk_pixbuf_loader_get_animation},
  {"close",(nsp_method *) _wrap_gdk_pixbuf_loader_close},
  { NULL, NULL}
};

static NspMethods *gdkpixbufloader_get_methods(void) { return gdkpixbufloader_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gdkpixbufloader_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;

/*-------------------------------------------
 * functions 
 *-------------------------------------------*/
int _wrap_gdk_pixbuf_save_to_stream_finish(Stack stack, int rhs, int opt, int lhs) /* gdk_pixbuf_save_to_stream_finish */
{
  int_types T[] = {obj_check, t_end};
  NspGObject *async_result;
  GError *error = NULL;
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gasyncresult, &async_result) == FAIL) return RET_BUG;
    ret =gdk_pixbuf_save_to_stream_finish(G_ASYNC_RESULT(async_result->obj),&error);
  if ( error != NULL ) {
    Scierror("%s: gtk error\n%s\n",NspFname(stack),error->message);
    return RET_BUG;
  }
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

int _wrap_gdk_pixbuf_get_formats(Stack stack, int rhs, int opt, int lhs) /* gdk_pixbuf_get_formats */
{
  GSList *ret, *tmp;
  NspList *nsp_list;
  CheckRhs(0,0);
    ret =gdk_pixbuf_get_formats();
  NSP_LIST_FROM_GLIST(ret,nspgobject_new("lel",(GObject *)tmp->data),g_slist_free);

}

int _wrap_gdk_display_get_default(Stack stack, int rhs, int opt, int lhs) /* gdk_display_get_default */
{
  GdkDisplay *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_display_get_default();
  nsp_type_gdkdisplay = new_type_gdkdisplay(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkdisplay))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

int _wrap_gdk_display_open(Stack stack, int rhs, int opt, int lhs) /* gdk_display_open */
{
  int_types T[] = {string, t_end};
  char *display_name;
  GdkDisplay *ret;
  NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&display_name) == FAIL) return RET_BUG;
    ret =gdk_display_open(display_name);
  nsp_type_gdkdisplay = new_type_gdkdisplay(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkdisplay))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

int _wrap_gdk_display_manager_get(Stack stack, int rhs, int opt, int lhs) /* gdk_display_manager_get */
{
  GdkDisplayManager *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_display_manager_get();
  nsp_type_gdkdisplaymanager = new_type_gdkdisplaymanager(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkdisplaymanager))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

int _wrap_gdk_drag_begin(Stack stack, int rhs, int opt, int lhs) /* gdk_drag_begin */
{
  int_types T[] = {obj_check,obj_check,obj_check,obj,s_double,s_double, t_end};
  NspGObject *surface, *device, *content;
  GdkDragAction actions;
  NspObject *nsp_actions = NULL, *nsp_ret;
  double dx, dy;
  GdkDrag *ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gdksurface, &surface, &nsp_type_gdkdevice, &device, &nsp_type_gdkcontentprovider, &content, &nsp_actions, &dx, &dy) == FAIL) return RET_BUG;
  if (nspg_flags_get_value(GDK_TYPE_DRAG_ACTION, nsp_actions, &actions)==FAIL)
      return RET_BUG;
    ret =gdk_drag_begin(GDK_SURFACE(surface->obj),GDK_DEVICE(device->obj),GDK_CONTENT_PROVIDER(content->obj),actions,dx,dy);
  nsp_type_gdkdrag = new_type_gdkdrag(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkdrag))== NULL) return RET_BUG;
  if (ret != NULL) g_object_unref(ret);
  MoveObj(stack,1,nsp_ret);
  return 1;
}

int _wrap_gdk_gl_context_clear_current(Stack stack, int rhs, int opt, int lhs) /* gdk_gl_context_clear_current */
{
  CheckRhs(0,0);
    gdk_gl_context_clear_current();
  return 0;
}

int _wrap_gdk_gl_context_get_current(Stack stack, int rhs, int opt, int lhs) /* gdk_gl_context_get_current */
{
  GdkGLContext *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_gl_context_get_current();
  nsp_type_gdkglcontext = new_type_gdkglcontext(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkglcontext))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

int _wrap_gdk_paintable_new_empty(Stack stack, int rhs, int opt, int lhs) /* gdk_paintable_new_empty */
{
  int_types T[] = {s_int,s_int, t_end};
  int intrinsic_width, intrinsic_height;
  GdkPaintable *ret;
  NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&intrinsic_width, &intrinsic_height) == FAIL) return RET_BUG;
    ret =gdk_paintable_new_empty(intrinsic_width,intrinsic_height);
  nsp_type_gdkpaintable = new_type_gdkpaintable(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkpaintable))== NULL) return RET_BUG;
  if (ret != NULL) g_object_unref(ret);
  MoveObj(stack,1,nsp_ret);
  return 1;
}

int _wrap_gdk_color_state_get_oklab(Stack stack, int rhs, int opt, int lhs) /* gdk_color_state_get_oklab */
{
  GdkColorState *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_color_state_get_oklab();
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GDK_TYPE_COLOR_STATE, ret, FALSE, TRUE,
                                             (NspTypeBase *) nsp_type_gdkcolorstate))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

int _wrap_gdk_color_state_get_oklch(Stack stack, int rhs, int opt, int lhs) /* gdk_color_state_get_oklch */
{
  GdkColorState *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_color_state_get_oklch();
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GDK_TYPE_COLOR_STATE, ret, FALSE, TRUE,
                                             (NspTypeBase *) nsp_type_gdkcolorstate))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

int _wrap_gdk_color_state_get_rec2100_linear(Stack stack, int rhs, int opt, int lhs) /* gdk_color_state_get_rec2100_linear */
{
  GdkColorState *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_color_state_get_rec2100_linear();
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GDK_TYPE_COLOR_STATE, ret, FALSE, TRUE,
                                             (NspTypeBase *) nsp_type_gdkcolorstate))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

int _wrap_gdk_color_state_get_rec2100_pq(Stack stack, int rhs, int opt, int lhs) /* gdk_color_state_get_rec2100_pq */
{
  GdkColorState *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_color_state_get_rec2100_pq();
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GDK_TYPE_COLOR_STATE, ret, FALSE, TRUE,
                                             (NspTypeBase *) nsp_type_gdkcolorstate))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

int _wrap_gdk_color_state_get_srgb(Stack stack, int rhs, int opt, int lhs) /* gdk_color_state_get_srgb */
{
  GdkColorState *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_color_state_get_srgb();
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GDK_TYPE_COLOR_STATE, ret, FALSE, TRUE,
                                             (NspTypeBase *) nsp_type_gdkcolorstate))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

int _wrap_gdk_color_state_get_srgb_linear(Stack stack, int rhs, int opt, int lhs) /* gdk_color_state_get_srgb_linear */
{
  GdkColorState *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gdk_color_state_get_srgb_linear();
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GDK_TYPE_COLOR_STATE, ret, FALSE, TRUE,
                                             (NspTypeBase *) nsp_type_gdkcolorstate))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

int _wrap_gdk_content_formats_parse(Stack stack, int rhs, int opt, int lhs) /* gdk_content_formats_parse */
{
  int_types T[] = {string, t_end};
  char *string;
  GdkContentFormats *ret;
  NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&string) == FAIL) return RET_BUG;
    ret =gdk_content_formats_parse(string);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GDK_TYPE_CONTENT_FORMATS, ret, FALSE, TRUE,
                                             (NspTypeBase *) nsp_type_gdkcontentformats))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

int _wrap_gdk_cairo_draw_from_gl(Stack stack, int rhs, int opt, int lhs) /* gdk_cairo_draw_from_gl */
{
  int_types T[] = {obj,obj_check,s_int,s_int,s_int,s_int,s_int,s_int,s_int, t_end};
  cairo_t *cr = NULL;
  NspObject *nsp_cr = NULL;
  NspGObject *surface;
  int source, source_type, buffer_scale, x, y, width, height;
  if ( GetArgs(stack,rhs,opt,T,&nsp_cr, &nsp_type_gdksurface, &surface, &source, &source_type, &buffer_scale, &x, &y, &width, &height) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_cr, CAIRO_GOBJECT_TYPE_CONTEXT))
      cr = nspg_boxed_get(nsp_cr, cairo_t);
  else {
      Scierror( "Error: cr should be a cairo_t\n");
      return RET_BUG;
  }
    gdk_cairo_draw_from_gl(cr,GDK_SURFACE(surface->obj),source,source_type,buffer_scale,x,y,width,height);
  return 0;
}

int _wrap_gdk_cairo_rectangle(Stack stack, int rhs, int opt, int lhs) /* gdk_cairo_rectangle */
{
  int_types T[] = {obj,obj, t_end};
  cairo_t *cr = NULL;
  NspObject *nsp_cr = NULL, *nsp_rectangle;
  GdkRectangle rectangle = { 0, 0, 0, 0 };
  if ( GetArgs(stack,rhs,opt,T,&nsp_cr, &nsp_rectangle) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_cr, CAIRO_GOBJECT_TYPE_CONTEXT))
      cr = nspg_boxed_get(nsp_cr, cairo_t);
  else {
      Scierror( "Error: cr should be a cairo_t\n");
      return RET_BUG;
  }
  if (!nsp_gdk_rectangle_from_object(nsp_rectangle, &rectangle))
      return RET_BUG;
    gdk_cairo_rectangle(cr,&rectangle);
  return 0;
}

int _wrap_gdk_cairo_region(Stack stack, int rhs, int opt, int lhs) /* gdk_cairo_region */
{
  int_types T[] = {obj,obj, t_end};
  cairo_t *cr = NULL;
  NspObject *nsp_cr = NULL, *nsp_region = NULL;
  cairo_region_t *region = NULL;
  if ( GetArgs(stack,rhs,opt,T,&nsp_cr, &nsp_region) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_cr, CAIRO_GOBJECT_TYPE_CONTEXT))
      cr = nspg_boxed_get(nsp_cr, cairo_t);
  else {
      Scierror( "Error: cr should be a cairo_t\n");
      return RET_BUG;
  }
  if (nspg_boxed_check(nsp_region, CAIRO_GOBJECT_TYPE_REGION))
      region = nspg_boxed_get(nsp_region, cairo_region_t);
  else {
      Scierror( "Error: region should be a cairo_region_t\n");
      return RET_BUG;
  }
    gdk_cairo_region(cr,region);
  return 0;
}

int _wrap_gdk_cairo_region_create_from_surface(Stack stack, int rhs, int opt, int lhs) /* gdk_cairo_region_create_from_surface */
{
  int_types T[] = {obj, t_end};
  cairo_surface_t *surface = NULL;
  NspObject *nsp_surface = NULL, *nsp_ret;
  cairo_region_t *ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_surface) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_surface, CAIRO_GOBJECT_TYPE_SURFACE))
      surface = nspg_boxed_get(nsp_surface, cairo_surface_t);
  else {
      Scierror( "Error: surface should be a cairo_surface_t\n");
      return RET_BUG;
  }
    ret =gdk_cairo_region_create_from_surface(surface);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,CAIRO_GOBJECT_TYPE_REGION, ret, FALSE, TRUE,
                                             (NspTypeBase *) nsp_type_cairo_region_t))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

int _wrap_gdk_cairo_set_source_rgba(Stack stack, int rhs, int opt, int lhs) /* gdk_cairo_set_source_rgba */
{
  int_types T[] = {obj,obj, t_end};
  cairo_t *cr = NULL;
  NspObject *nsp_cr = NULL, *nsp_rgba = NULL;
  GdkRGBA *rgba = NULL;
  if ( GetArgs(stack,rhs,opt,T,&nsp_cr, &nsp_rgba) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_cr, CAIRO_GOBJECT_TYPE_CONTEXT))
      cr = nspg_boxed_get(nsp_cr, cairo_t);
  else {
      Scierror( "Error: cr should be a cairo_t\n");
      return RET_BUG;
  }
  if (nspg_boxed_check(nsp_rgba, GDK_TYPE_RGBA))
      rgba = nspg_boxed_get(nsp_rgba, GdkRGBA);
  else {
      Scierror( "Error: rgba should be a GdkRGBA\n");
      return RET_BUG;
  }
    gdk_cairo_set_source_rgba(cr,rgba);
  return 0;
}

int _wrap_gdk_content_serialize_finish(Stack stack, int rhs, int opt, int lhs) /* gdk_content_serialize_finish */
{
  int_types T[] = {obj_check, t_end};
  NspGObject *result;
  GError *error = NULL;
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gasyncresult, &result) == FAIL) return RET_BUG;
    ret =gdk_content_serialize_finish(G_ASYNC_RESULT(result->obj),&error);
  if ( error != NULL ) {
    Scierror("%s: gtk error\n%s\n",NspFname(stack),error->message);
    return RET_BUG;
  }
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

int _wrap_gdk_intern_mime_type(Stack stack, int rhs, int opt, int lhs) /* gdk_intern_mime_type */
{
  int_types T[] = {string, t_end};
  char *string;
  const gchar *ret;
  if ( GetArgs(stack,rhs,opt,T,&string) == FAIL) return RET_BUG;
    ret =gdk_intern_mime_type(string);
  if ( nsp_move_string(stack,1,(ret) ? ret: "",-1)== FAIL) return RET_BUG;
  return 1;
}

#line 447 "codegen-4.0/gdk.override"
#line 448 "codegen-4.0/gdk-gen.override"
static int
_wrap_gdk_keyval_convert_case(Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {s_int, t_end};
  int p_symbol;
  guint p_lower = 0;
  guint p_upper = 0;
  CheckLhs(0,2);
  if ( GetArgs(stack,rhs,opt,T,&p_symbol) == FAIL) return RET_BUG;
  gdk_keyval_convert_case(p_symbol, &p_lower, &p_upper);
  if ( nsp_move_double(stack,1,(double) p_lower) == FAIL) return RET_BUG;
  if ( lhs >= 2 )
    {
    if ( nsp_move_double(stack,2,(double) p_upper) == FAIL) return RET_BUG;
    }
  return Max(lhs,1);
}
#line 17441 "gdk.c"


int _wrap_gdk_keyval_from_name(Stack stack, int rhs, int opt, int lhs) /* gdk_keyval_from_name */
{
  int_types T[] = {string, t_end};
  char *keyval_name;
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&keyval_name) == FAIL) return RET_BUG;
    ret =gdk_keyval_from_name(keyval_name);
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

int _wrap_gdk_keyval_is_lower(Stack stack, int rhs, int opt, int lhs) /* gdk_keyval_is_lower */
{
  int_types T[] = {s_int, t_end};
  int keyval, ret;
  if ( GetArgs(stack,rhs,opt,T,&keyval) == FAIL) return RET_BUG;
    ret =gdk_keyval_is_lower(keyval);
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

int _wrap_gdk_keyval_is_upper(Stack stack, int rhs, int opt, int lhs) /* gdk_keyval_is_upper */
{
  int_types T[] = {s_int, t_end};
  int keyval, ret;
  if ( GetArgs(stack,rhs,opt,T,&keyval) == FAIL) return RET_BUG;
    ret =gdk_keyval_is_upper(keyval);
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

int _wrap_gdk_keyval_name(Stack stack, int rhs, int opt, int lhs) /* gdk_keyval_name */
{
  int_types T[] = {s_int, t_end};
  int keyval;
  const gchar *ret;
  if ( GetArgs(stack,rhs,opt,T,&keyval) == FAIL) return RET_BUG;
    ret =gdk_keyval_name(keyval);
  if ( nsp_move_string(stack,1,(ret) ? ret: "",-1)== FAIL) return RET_BUG;
  return 1;
}

int _wrap_gdk_keyval_to_lower(Stack stack, int rhs, int opt, int lhs) /* gdk_keyval_to_lower */
{
  int_types T[] = {s_int, t_end};
  int keyval, ret;
  if ( GetArgs(stack,rhs,opt,T,&keyval) == FAIL) return RET_BUG;
    ret =gdk_keyval_to_lower(keyval);
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

int _wrap_gdk_keyval_to_unicode(Stack stack, int rhs, int opt, int lhs) /* gdk_keyval_to_unicode */
{
  int_types T[] = {s_int, t_end};
  int keyval;
  gulong ret;
  if ( GetArgs(stack,rhs,opt,T,&keyval) == FAIL) return RET_BUG;
    ret =gdk_keyval_to_unicode(keyval);
 if (  nsp_move_double(stack,1,(double) ret) == FAIL) return RET_BUG;
  return 1;
}

int _wrap_gdk_keyval_to_upper(Stack stack, int rhs, int opt, int lhs) /* gdk_keyval_to_upper */
{
  int_types T[] = {s_int, t_end};
  int keyval, ret;
  if ( GetArgs(stack,rhs,opt,T,&keyval) == FAIL) return RET_BUG;
    ret =gdk_keyval_to_upper(keyval);
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

int _wrap_gdk_pixbuf_get_from_surface(Stack stack, int rhs, int opt, int lhs) /* gdk_pixbuf_get_from_surface */
{
  int_types T[] = {obj,s_int,s_int,s_int,s_int, t_end};
  cairo_surface_t *surface = NULL;
  NspObject *nsp_surface = NULL, *nsp_ret;
  int src_x, src_y, width, height;
  GdkPixbuf *ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_surface, &src_x, &src_y, &width, &height) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_surface, CAIRO_GOBJECT_TYPE_SURFACE))
      surface = nspg_boxed_get(nsp_surface, cairo_surface_t);
  else {
      Scierror( "Error: surface should be a cairo_surface_t\n");
      return RET_BUG;
  }
    ret =gdk_pixbuf_get_from_surface(surface,src_x,src_y,width,height);
  nsp_type_gdkpixbuf = new_type_gdkpixbuf(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkpixbuf))== NULL) return RET_BUG;
  if (ret != NULL) g_object_unref(ret);
  MoveObj(stack,1,nsp_ret);
  return 1;
}

int _wrap_gdk_pixbuf_get_from_texture(Stack stack, int rhs, int opt, int lhs) /* gdk_pixbuf_get_from_texture */
{
  int_types T[] = {obj_check, t_end};
  NspGObject *texture;
  GdkPixbuf *ret;
  NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gdktexture, &texture) == FAIL) return RET_BUG;
    ret =gdk_pixbuf_get_from_texture(GDK_TEXTURE(texture->obj));
  nsp_type_gdkpixbuf = new_type_gdkpixbuf(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkpixbuf))== NULL) return RET_BUG;
  if (ret != NULL) g_object_unref(ret);
  MoveObj(stack,1,nsp_ret);
  return 1;
}

int _wrap_gdk_set_allowed_backends(Stack stack, int rhs, int opt, int lhs) /* gdk_set_allowed_backends */
{
  int_types T[] = {string, t_end};
  char *backends;
  if ( GetArgs(stack,rhs,opt,T,&backends) == FAIL) return RET_BUG;
    gdk_set_allowed_backends(backends);
  return 0;
}

int _wrap_gdk_unicode_to_keyval(Stack stack, int rhs, int opt, int lhs) /* gdk_unicode_to_keyval */
{
  int_types T[] = {s_int, t_end};
  gulong wc;
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&wc) == FAIL) return RET_BUG;
    ret =gdk_unicode_to_keyval(wc);
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

/*----------------------------------------------------
 * Interface 
 * i.e a set of function which are accessible at nsp level
 *----------------------------------------------------*/

static OpTab gdk_func[]={
  { "gdk_content_formats_new", _wrap_gdk_content_formats_new},
  { "gdkcontentformats_new", _wrap_gdk_content_formats_new},
  { "gdk_content_formats_new_for_gtype", _wrap_gdk_content_formats_new_for_gtype},
  { "gdk_content_formats_builder_new", _wrap_gdk_content_formats_builder_new},
  { "gdkcontentformatsbuilder_new", _wrap_gdk_content_formats_builder_new},
 /* gdkfilelist_new gdk_file_list_new_from_array */
  { "gdk_file_list_new_from_list", _wrap_gdk_file_list_new_from_list},
  { "gdk_popup_layout_new", _wrap_gdk_popup_layout_new},
  { "gdkpopuplayout_new", _wrap_gdk_popup_layout_new},
  { "gdk_rgba_new", _wrap_gdk_rgba_new},
  { "gdkrgba_new", _wrap_gdk_rgba_new},
  { "gdk_rectangle_new", _wrap_gdk_rectangle_new},
  { "gdkrectangle_new", _wrap_gdk_rectangle_new},
  { "gdk_texture_downloader_new", _wrap_gdk_texture_downloader_new},
  { "gdktexturedownloader_new", _wrap_gdk_texture_downloader_new},
  { "gdk_toplevel_layout_new", _wrap_gdk_toplevel_layout_new},
  { "gdktoplevellayout_new", _wrap_gdk_toplevel_layout_new},
  { "gdk_cicp_params_new", _wrap_gdk_cicp_params_new},
  { "gdkcicpparams_new", _wrap_gdk_cicp_params_new},
 /* gdkcontentprovider_new gdk_content_provider_new_for_bytes */
 /* gdkcontentprovider_new gdk_content_provider_new_for_value */
 /* gdkcontentprovider_new gdk_content_provider_new_union */
 /* gdkcursor_new gdk_cursor_new_from_callback */
  { "gdk_cursor_new_from_name", _wrap_gdk_cursor_new_from_name},
  { "gdk_cursor_new_from_texture", _wrap_gdk_cursor_new_from_texture},
  { "gdk_dmabuf_texture_builder_new", _wrap_gdk_dmabuf_texture_builder_new},
  { "gdkdmabuftexturebuilder_new", _wrap_gdk_dmabuf_texture_builder_new},
 /* gdkgltexture_new gdk_gl_texture_new */
  { "gdk_gl_texture_builder_new", _wrap_gdk_gl_texture_builder_new},
  { "gdkgltexturebuilder_new", _wrap_gdk_gl_texture_builder_new},
 /* gdkmemorytexture_new gdk_memory_texture_new */
  { "gdk_memory_texture_builder_new", _wrap_gdk_memory_texture_builder_new},
  { "gdkmemorytexturebuilder_new", _wrap_gdk_memory_texture_builder_new},
  { "gdk_surface_new_popup", _wrap_gdk_surface_new_popup},
  { "gdk_surface_new_toplevel", _wrap_gdk_surface_new_toplevel},
  { "gdk_texture_new_for_pixbuf", _wrap_gdk_texture_new_for_pixbuf},
 /* gdktexture_new gdk_texture_new_from_bytes */
  { "gdk_texture_new_from_file", _wrap_gdk_texture_new_from_file},
  { "gdk_texture_new_from_filename", _wrap_gdk_texture_new_from_filename},
  { "gdk_texture_new_from_resource", _wrap_gdk_texture_new_from_resource},
  { "gdk_pixbuf_new", _wrap_gdk_pixbuf_new},
  { "gdkpixbuf_new", _wrap_gdk_pixbuf_new},
  { "gdk_pixbuf_new_subpixbuf", _wrap_gdk_pixbuf_new_subpixbuf},
  { "gdk_pixbuf_new_from_file", _wrap_gdk_pixbuf_new_from_file},
  { "gdk_pixbuf_new_from_file_at_size", _wrap_gdk_pixbuf_new_from_file_at_size},
  { "gdk_pixbuf_new_from_file_at_scale", _wrap_gdk_pixbuf_new_from_file_at_scale},
  { "gdk_pixbuf_new_from_resource", _wrap_gdk_pixbuf_new_from_resource},
  { "gdk_pixbuf_new_from_resource_at_scale", _wrap_gdk_pixbuf_new_from_resource_at_scale},
 /* gdkpixbuf_new gdk_pixbuf_new_from_data */
  { "gdk_pixbuf_new_from_xpm_data", _wrap_gdk_pixbuf_new_from_xpm_data},
 /* gdkpixbuf_new gdk_pixbuf_new_from_inline */
  { "gdk_pixbuf_new_from_stream", _wrap_gdk_pixbuf_new_from_stream},
  { "gdk_pixbuf_new_from_stream_finish", _wrap_gdk_pixbuf_new_from_stream_finish},
  { "gdk_pixbuf_new_from_stream_at_scale", _wrap_gdk_pixbuf_new_from_stream_at_scale},
  { "gdk_pixbuf_animation_new_from_file", _wrap_gdk_pixbuf_animation_new_from_file},
  { "gdk_pixbuf_animation_new_from_stream", _wrap_gdk_pixbuf_animation_new_from_stream},
  { "gdk_pixbuf_animation_new_from_stream_finish", _wrap_gdk_pixbuf_animation_new_from_stream_finish},
  { "gdk_pixbuf_animation_new_from_resource", _wrap_gdk_pixbuf_animation_new_from_resource},
  { "gdk_pixbuf_loader_new", _wrap_gdk_pixbuf_loader_new},
  { "gdkpixbufloader_new", _wrap_gdk_pixbuf_loader_new},
  { "gdk_pixbuf_loader_new_with_type", _wrap_gdk_pixbuf_loader_new_with_type},
  { "gdk_pixbuf_loader_new_with_mime_type", _wrap_gdk_pixbuf_loader_new_with_mime_type},
  { "gdk_pixbuf_save_to_stream_finish", _wrap_gdk_pixbuf_save_to_stream_finish},
  { "gdk_pixbuf_get_formats", _wrap_gdk_pixbuf_get_formats},
  { "gdk_display_get_default", _wrap_gdk_display_get_default},
  { "gdk_display_open", _wrap_gdk_display_open},
  { "gdk_display_manager_get", _wrap_gdk_display_manager_get},
  { "gdk_drag_begin", _wrap_gdk_drag_begin},
  { "gdk_gl_context_clear_current", _wrap_gdk_gl_context_clear_current},
  { "gdk_gl_context_get_current", _wrap_gdk_gl_context_get_current},
  { "gdk_paintable_new_empty", _wrap_gdk_paintable_new_empty},
  { "gdk_color_state_get_oklab", _wrap_gdk_color_state_get_oklab},
  { "gdk_color_state_get_oklch", _wrap_gdk_color_state_get_oklch},
  { "gdk_color_state_get_rec2100_linear", _wrap_gdk_color_state_get_rec2100_linear},
  { "gdk_color_state_get_rec2100_pq", _wrap_gdk_color_state_get_rec2100_pq},
  { "gdk_color_state_get_srgb", _wrap_gdk_color_state_get_srgb},
  { "gdk_color_state_get_srgb_linear", _wrap_gdk_color_state_get_srgb_linear},
  { "gdk_content_formats_parse", _wrap_gdk_content_formats_parse},
  { "gdk_cairo_draw_from_gl", _wrap_gdk_cairo_draw_from_gl},
  { "gdk_cairo_rectangle", _wrap_gdk_cairo_rectangle},
  { "gdk_cairo_region", _wrap_gdk_cairo_region},
  { "gdk_cairo_region_create_from_surface", _wrap_gdk_cairo_region_create_from_surface},
  { "gdk_cairo_set_source_rgba", _wrap_gdk_cairo_set_source_rgba},
  { "gdk_content_serialize_finish", _wrap_gdk_content_serialize_finish},
  { "gdk_intern_mime_type", _wrap_gdk_intern_mime_type},
  { "gdk_keyval_convert_case", _wrap_gdk_keyval_convert_case},
  { "gdk_keyval_from_name", _wrap_gdk_keyval_from_name},
  { "gdk_keyval_is_lower", _wrap_gdk_keyval_is_lower},
  { "gdk_keyval_is_upper", _wrap_gdk_keyval_is_upper},
  { "gdk_keyval_name", _wrap_gdk_keyval_name},
  { "gdk_keyval_to_lower", _wrap_gdk_keyval_to_lower},
  { "gdk_keyval_to_unicode", _wrap_gdk_keyval_to_unicode},
  { "gdk_keyval_to_upper", _wrap_gdk_keyval_to_upper},
  { "gdk_pixbuf_get_from_surface", _wrap_gdk_pixbuf_get_from_surface},
  { "gdk_pixbuf_get_from_texture", _wrap_gdk_pixbuf_get_from_texture},
  { "gdk_set_allowed_backends", _wrap_gdk_set_allowed_backends},
  { "gdk_unicode_to_keyval", _wrap_gdk_unicode_to_keyval},
  { NULL, NULL}
};

/* call ith function in the gdk interface */

int gdk_Interf(int i, Stack stack, int rhs, int opt, int lhs)
{
  return (*(gdk_func[i].fonc))(stack,rhs,opt,lhs);
}

/* used to walk through the interface table 
    (for adding or removing functions) */

void gdk_Interf_Info(int i, char **fname, function ( **f))
{
  *fname = gdk_func[i].name;
  *f = gdk_func[i].fonc;
}

/* ----------- enums and flags ----------- */

void
gdk_add_constants(NspObject *module, const gchar *strip_prefix)
{
  nsp_enum_add_constants((NspHash  * ) module, GDK_TYPE_AXIS_USE, strip_prefix);
  nsp_enum_add_constants((NspHash  * ) module, GDK_TYPE_CICP_RANGE, strip_prefix);
  nsp_enum_add_constants((NspHash  * ) module, GDK_TYPE_COLOR_CHANNEL, strip_prefix);
  nsp_enum_add_constants((NspHash  * ) module, GDK_TYPE_CROSSING_MODE, strip_prefix);
  nsp_enum_add_constants((NspHash  * ) module, GDK_TYPE_DEVICE_PAD_FEATURE, strip_prefix);
  nsp_enum_add_constants((NspHash  * ) module, GDK_TYPE_DEVICE_TOOL_TYPE, strip_prefix);
  nsp_enum_add_constants((NspHash  * ) module, GDK_TYPE_DMABUF_ERROR, strip_prefix);
  nsp_enum_add_constants((NspHash  * ) module, GDK_TYPE_DRAG_CANCEL_REASON, strip_prefix);
  nsp_enum_add_constants((NspHash  * ) module, GDK_TYPE_EVENT_TYPE, strip_prefix);
  nsp_enum_add_constants((NspHash  * ) module, GDK_TYPE_FULLSCREEN_MODE, strip_prefix);
  nsp_enum_add_constants((NspHash  * ) module, GDK_TYPE_GL_ERROR, strip_prefix);
  nsp_enum_add_constants((NspHash  * ) module, GDK_TYPE_GRAVITY, strip_prefix);
  nsp_enum_add_constants((NspHash  * ) module, GDK_TYPE_INPUT_SOURCE, strip_prefix);
  nsp_enum_add_constants((NspHash  * ) module, GDK_TYPE_KEY_MATCH, strip_prefix);
  nsp_enum_add_constants((NspHash  * ) module, GDK_TYPE_MEMORY_FORMAT, strip_prefix);
  nsp_enum_add_constants((NspHash  * ) module, GDK_TYPE_NOTIFY_TYPE, strip_prefix);
  nsp_enum_add_constants((NspHash  * ) module, GDK_TYPE_SCROLL_DIRECTION, strip_prefix);
  nsp_enum_add_constants((NspHash  * ) module, GDK_TYPE_SCROLL_RELATIVE_DIRECTION, strip_prefix);
  nsp_enum_add_constants((NspHash  * ) module, GDK_TYPE_SCROLL_UNIT, strip_prefix);
  nsp_enum_add_constants((NspHash  * ) module, GDK_TYPE_SUBPIXEL_LAYOUT, strip_prefix);
  nsp_enum_add_constants((NspHash  * ) module, GDK_TYPE_SURFACE_EDGE, strip_prefix);
  nsp_enum_add_constants((NspHash  * ) module, GDK_TYPE_TEXTURE_ERROR, strip_prefix);
  nsp_enum_add_constants((NspHash  * ) module, GDK_TYPE_TITLEBAR_GESTURE, strip_prefix);
  nsp_enum_add_constants((NspHash  * ) module, GDK_TYPE_TOUCHPAD_GESTURE_PHASE, strip_prefix);
  nsp_enum_add_constants((NspHash  * ) module, GDK_TYPE_VULKAN_ERROR, strip_prefix);
  nsp_flags_add_constants((NspHash * ) module, GDK_TYPE_ANCHOR_HINTS, strip_prefix);
  nsp_flags_add_constants((NspHash * ) module, GDK_TYPE_AXIS_FLAGS, strip_prefix);
  nsp_flags_add_constants((NspHash * ) module, GDK_TYPE_DRAG_ACTION, strip_prefix);
  nsp_flags_add_constants((NspHash * ) module, GDK_TYPE_FRAME_CLOCK_PHASE, strip_prefix);
  nsp_flags_add_constants((NspHash * ) module, GDK_TYPE_GL_API, strip_prefix);
  nsp_flags_add_constants((NspHash * ) module, GDK_TYPE_MODIFIER_TYPE, strip_prefix);
  nsp_flags_add_constants((NspHash * ) module, GDK_TYPE_PAINTABLE_FLAGS, strip_prefix);
  nsp_flags_add_constants((NspHash * ) module, GDK_TYPE_SEAT_CAPABILITIES, strip_prefix);
  nsp_flags_add_constants((NspHash * ) module, GDK_TYPE_TOPLEVEL_CAPABILITIES, strip_prefix);
  nsp_flags_add_constants((NspHash * ) module, GDK_TYPE_TOPLEVEL_STATE, strip_prefix);
  nsp_enum_add_constants((NspHash  * ) module, GDK_TYPE_PIXBUF_ALPHA_MODE, strip_prefix);
  nsp_enum_add_constants((NspHash  * ) module, GDK_TYPE_COLORSPACE, strip_prefix);
  nsp_enum_add_constants((NspHash  * ) module, GDK_TYPE_PIXBUF_ERROR, strip_prefix);
  nsp_enum_add_constants((NspHash  * ) module, GDK_TYPE_INTERP_TYPE, strip_prefix);
  nsp_enum_add_constants((NspHash  * ) module, GDK_TYPE_PIXBUF_ROTATION, strip_prefix);
}

void nsp_initialize_gdk_types(void)
{
  new_type_gdkcolorstate(T_BASE);
  new_type_gdkcontentformats(T_BASE);
  new_type_gdkcontentformatsbuilder(T_BASE);
  new_type_gdkdmabufformats(T_BASE);
  new_type_gdkdragsurfacesize(T_BASE);
  new_type_gdkeventsequence(T_BASE);
  new_type_gdkfilelist(T_BASE);
  new_type_gdkframetimings(T_BASE);
  new_type_gdkpopuplayout(T_BASE);
  new_type_gdkrgba(T_BASE);
  new_type_gdkrectangle(T_BASE);
  new_type_gdktexturedownloader(T_BASE);
  new_type_gdktoplevellayout(T_BASE);
  new_type_gdktoplevelsize(T_BASE);
  new_type_gdkdevicepad(T_BASE);
  new_type_gdkdragsurface(T_BASE);
  new_type_gdkpaintable(T_BASE);
  new_type_gdkpopup(T_BASE);
  new_type_gdktoplevel(T_BASE);
  new_type_gdkapplaunchcontext(T_BASE);
  new_type_gdkcairocontext(T_BASE);
  new_type_gdkcicpparams(T_BASE);
  new_type_gdkclipboard(T_BASE);
  new_type_gdkcontentdeserializer(T_BASE);
  new_type_gdkcontentprovider(T_BASE);
  new_type_gdkcontentserializer(T_BASE);
  new_type_gdkcursor(T_BASE);
  new_type_gdkdevice(T_BASE);
  new_type_gdkdevicetool(T_BASE);
  new_type_gdkdisplay(T_BASE);
  new_type_gdkdisplaymanager(T_BASE);
  new_type_gdkdmabuftexture(T_BASE);
  new_type_gdkdmabuftexturebuilder(T_BASE);
  new_type_gdkdrag(T_BASE);
  new_type_gdkdrawcontext(T_BASE);
  new_type_gdkdrop(T_BASE);
  new_type_gdkframeclock(T_BASE);
  new_type_gdkglcontext(T_BASE);
  new_type_gdkgltexture(T_BASE);
  new_type_gdkgltexturebuilder(T_BASE);
  new_type_gdkmemorytexture(T_BASE);
  new_type_gdkmemorytexturebuilder(T_BASE);
  new_type_gdkmonitor(T_BASE);
  new_type_gdkseat(T_BASE);
  new_type_gdksnapshot(T_BASE);
  new_type_gdksurface(T_BASE);
  new_type_gdktexture(T_BASE);
  new_type_gdkvulkancontext(T_BASE);
  new_type_gdkpixbuf(T_BASE);
  new_type_gdkpixbufanimation(T_BASE);
  new_type_gdkpixbufanimationiter(T_BASE);
  new_type_gdkpixbufloader(T_BASE);
}

#line 17799 "gdk.c"
