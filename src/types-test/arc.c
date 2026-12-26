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





#line 114 "codegen/arc.override"
#include <math.h>
#include <nsp/objects.h>
#include "nsp/arc.h"
#include "nsp/node.h"
#include "nsp/graph.h"

extern int nsp_message_(char *message,char **buttons,int n_buttons);

#line 37 "arc.c"

/* -----------NspArc ----------- */


#define  NspArc_Private 
#include <nsp/objects.h>
#include <nsp/arc.h>
#include <nsp/interf.h>

/* 
 * NspArc inherits from Graphic 
 * and implements GRint
 */

int nsp_type_arc_id=0;
NspTypeArc *nsp_type_arc=NULL;

/*
 * Type object for NspArc 
 * all the instance of NspTypeArc share the same id. 
 * nsp_type_arc: is an instance of NspTypeArc 
 *    used for objects of NspArc type (i.e built with new_arc) 
 * other instances are used for derived classes 
 */
NspTypeArc *new_type_arc(type_mode mode)
{
  NspTypeGRint *t_grint;
  NspTypeArc *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_arc != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_arc;
    }
  if (( type =  malloc(sizeof(NspTypeArc))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_graphic(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = arc_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = arc_get_methods;
  type->gtk_methods = FALSE;
  type->new = (new_func *) new_arc;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for arc */ 

  top->pr = (print_func *) nsp_arc_print;
  top->dealloc = (dealloc_func *) nsp_arc_destroy;
  top->copy  =  (copy_func *) nsp_arc_copy;
  top->size  = (size_func *) nsp_arc_size;
  top->s_type =  (s_type_func *) nsp_arc_type_as_string;
  top->sh_type = (sh_type_func *) nsp_arc_type_short_string;
  top->info = (info_func *) nsp_arc_info;
  /* top->is_true = (is_true_func  *) nsp_arc_is_true; */
  /* top->loop =(loop_func *) nsp_arc_loop;*/
  top->path_extract = (path_func *)  object_path_extract;
  top->get_from_obj = (get_from_obj_func *) nsp_arc_object;
  top->eq  = (eq_func *) nsp_arc_eq;
  top->neq  = (eq_func *) nsp_arc_neq;
  top->save  = (save_func *) nsp_arc_xdr_save;
  top->load  = (load_func *) nsp_arc_xdr_load;
  top->create = (create_func*) int_arc_create;
  top->latex = (print_func *) nsp_arc_latex;
  top->full_copy = (copy_func *) nsp_arc_full_copy;

  /* specific methods for arc */

  type->init = (init_func *) init_arc;

#line 129 "codegen/arc.override"
  /* inserted verbatim in the type definition */
  type->gtk_methods = TRUE;
  /* here we override the method or its father class i.e Graphic */
  ((NspTypeGraphic *) type->surtype)->draw = nsp_draw_arc;
  ((NspTypeGraphic *) type->surtype)->translate =nsp_translate_arc ;
  ((NspTypeGraphic *) type->surtype)->rotate =nsp_rotate_arc  ;
  ((NspTypeGraphic *) type->surtype)->scale =nsp_scale_arc  ;
  ((NspTypeGraphic *) type->surtype)->bounds =nsp_getbounds_arc  ;
  /* next method are defined in NspGraphic and need not be changed here for Arc */
  /* ((NspTypeNspGraphic *) type->surtype)->link_figure = nsp_graphic_link_figure; */ 
  /* ((NspTypeNspGraphic *) type->surtype)->unlink_figure = nsp_graphic_unlink_figure; */ 

#line 125 "arc.c"
  /* 
   * NspArc interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  t_grint = new_type_grint(T_DERIVED);
  type->interface = (NspTypeBase * ) t_grint;
#line 143 "codegen/arc.override"

  t_grint->get_hilited 	=(gr_get_hilited *) arc_get_hilited;
  t_grint->set_hilited 	=(gr_set_hilited *) arc_set_hilited;
  t_grint->get_show    	=(gr_get_show *) arc_get_show;
  t_grint->set_show		=(gr_set_show *) arc_set_show;
  t_grint->set_pos  	=(gr_set_pos *) arc_set_pos;
  t_grint->get_pos  	=(gr_get_pos *) arc_get_pos;
  t_grint->resize 		=(gr_resize *) arc_resize;
  t_grint->update_locks 	=(gr_update_locks *) arc_update_locks;
  t_grint->contains_pt 	=(gr_contains_pt *) arc_contains_pt;
  t_grint->control_near_pt 	=(gr_control_near_pt *) arc_control_near_pt;
  t_grint->lock_near_pt 	=(gr_lock_near_pt *) arc_lock_near_pt;
  t_grint->move_control_init=(gr_move_control_init *) arc_move_control_init;
  t_grint->move_control 	=(gr_move_control *) arc_move_control;

  t_grint->get_number_of_locks =(gr_get_number_of_locks *) arc_get_number_of_locks;
  t_grint->get_number_of_ports =(gr_get_number_of_ports *) arc_get_number_of_ports;
  t_grint->get_lock_connection =(gr_get_lock_connection *) arc_get_lock_connection;
  t_grint->get_lock_pos =(gr_get_lock_pos *) arc_get_lock_pos;
  t_grint->get_lock_dir =(gr_get_lock_dir *) arc_get_lock_dir;
  t_grint->set_lock_connection =(gr_set_lock_connection *) arc_set_lock_connection;
  t_grint->unset_lock_connection =(gr_unset_lock_connection *) arc_unset_lock_connection;
  t_grint->is_lock_connectable =(gr_is_lock_connectable *) arc_is_lock_connectable;
  t_grint->is_lock_connected =(gr_is_lock_connected *) arc_is_lock_connected;
  t_grint->set_lock_pos =(gr_set_lock_pos *) arc_set_lock_pos;
  t_grint->unlock =(gr_unlock *) arc_unlock;

#line 162 "arc.c"
  if ( nsp_type_arc_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeArc called nsp_type_arc
       */
      type->id =  nsp_type_arc_id = nsp_new_type_id();
      nsp_type_arc = type;
      if ( nsp_register_type(nsp_type_arc) == FALSE) return NULL;
      return ( mode == T_BASE ) ? type : new_type_arc(mode);
    }
  else 
    {
      type->id = nsp_type_arc_id;
      return type;
    }
}

/*
 * initialize NspArc instances 
 * locally and by calling initializer on parent class 
 */

static int init_arc(NspArc *Obj,NspTypeArc *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
  Obj->obj = NULL;
 return OK;
}

/*
 * new instance of NspArc 
 */

NspArc *new_arc() 
{
  NspArc *loc;
  /* type must exists */
  nsp_type_arc = new_type_arc(T_BASE);
  if ( (loc = malloc(sizeof(NspArc)))== NULLARC) return loc;
  /* initialize object */
  if ( init_arc(loc,nsp_type_arc) == FAIL) return NULLARC;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspArc 
 *-----------------------------------------------*/
/*
 * size 
 */

static int nsp_arc_size(NspArc *Mat, int flag)
{
  return 1;
}

/*
 * type as string 
 */

static char arc_type_name[]="Arc";
static char arc_short_type_name[]="arc";

static char *nsp_arc_type_as_string(void)
{
  return(arc_type_name);
}

static char *nsp_arc_type_short_string(NspObject *v)
{
  return(arc_short_type_name);
}

/*
 * A == B 
 */

static int nsp_arc_eq(NspArc *A, NspObject *B)
{
  NspArc *loc = (NspArc *) B;
  if ( check_cast(B,nsp_type_arc_id) == FALSE) return FALSE ;
  if ( A->obj == loc->obj ) return TRUE;
  if ( A->obj->object_sid != loc->obj->object_sid) return FALSE;
  if ( A->obj->color != loc->obj->color) return FALSE;
  if ( A->obj->thickness != loc->obj->thickness) return FALSE;
  if ( A->obj->background != loc->obj->background) return FALSE;
  if ( NSP_OBJECT(A->obj->poly)->type->eq(A->obj->poly,loc->obj->poly) == FALSE ) return FALSE;
  if ( NSP_OBJECT(A->obj->val)->type->eq(A->obj->val,loc->obj->val) == FALSE ) return FALSE;
  if ( nsp_eq_grl_lock(&A->obj->lock1,&loc->obj->lock1)== FALSE) return FALSE;
  if ( nsp_eq_grl_lock(&A->obj->lock2,&loc->obj->lock2)== FALSE) return FALSE;
   return TRUE;
}

/*
 * A != B 
 */

static int nsp_arc_neq(NspArc *A, NspObject *B)
{
  return ( nsp_arc_eq(A,B) == TRUE ) ? FALSE : TRUE;
}

/*
 * save 
 */

#line 172 "codegen/arc.override"

/*
 * save 
 */

int nsp_arc_xdr_save(XDR *xdrs, NspArc *M)
{
  /* if (nsp_xdr_save_id(xdrs,NSP_OBJECT(M)) == FAIL) return FAIL;*/
  /* if (nsp_xdr_save_i(xdrs,M->type->id) == FAIL) return FAIL; */ 
  if (nsp_xdr_save_i(xdrs,nsp_dynamic_id) == FAIL) return FAIL;
  if (nsp_xdr_save_string(xdrs,type_get_name(nsp_type_arc)) == FAIL) return FAIL;
  if (nsp_xdr_save_string(xdrs, NSP_OBJECT(M)->name) == FAIL) return FAIL;
  if (nsp_xdr_save_i(xdrs,NSP_POINTER_TO_INT(M)) == FAIL) return FAIL;
  if (nsp_xdr_save_i(xdrs, M->obj->color) == FAIL) return FAIL;
  if (nsp_xdr_save_i(xdrs, M->obj->thickness) == FAIL) return FAIL;
  if (nsp_xdr_save_i(xdrs, M->obj->background) == FAIL) return FAIL;
  if (nsp_object_xdr_save(xdrs,NSP_OBJECT(M->obj->poly)) == FAIL) return FAIL;
  if (nsp_object_xdr_save(xdrs,NSP_OBJECT(M->obj->val)) == FAIL) return FAIL;
  if ( nsp_save_grl_lock(xdrs,&M->obj->lock1,M) == FAIL ) return FAIL;
  if ( nsp_save_grl_lock(xdrs,&M->obj->lock2,M) == FAIL ) return FAIL;
  if (nsp_graphic_xdr_save(xdrs, (NspGraphic *) M)== FAIL) return FAIL;
  return OK;
}

/*
 * load 
 */

NspArc  *nsp_arc_xdr_load_partial(XDR *xdrs, NspArc *M)
{
  int id,fid;
  char name[NAME_MAXL];
  M->obj->ref_count=1;
  if ( nsp_xdr_load_i(xdrs,&id) == FAIL) return  NULLARC;
  M->obj->object_sid = NSP_INT_TO_POINTER(id);
  if (nsp_xdr_load_i(xdrs, &M->obj->color) == FAIL) return NULL;
  if (nsp_xdr_load_i(xdrs, &M->obj->thickness) == FAIL) return NULL;
  if (nsp_xdr_load_i(xdrs, &M->obj->background) == FAIL) return NULL;
  if ((M->obj->poly =(NspMatrix *) nsp_object_xdr_load(xdrs))== NULLMAT) return NULL;
  if ((M->obj->val =(NspMatrix *) nsp_object_xdr_load(xdrs))== NULLMAT) return NULL;
  if ( nsp_load_grl_lock(xdrs,&M->obj->lock1,M) == FAIL ) return NULL;
  if ( nsp_load_grl_lock(xdrs,&M->obj->lock2,M) == FAIL ) return NULL;
  if (nsp_xdr_load_i(xdrs, &fid) == FAIL) return NULL;
  if ( fid == nsp_dynamic_id)
    {
     if (nsp_xdr_load_string(xdrs,name,NAME_MAXL) == FAIL) return NULL;
    }
  if (nsp_xdr_load_string(xdrs,name,NAME_MAXL) == FAIL) return NULL;
  if ( nsp_graphic_xdr_load_partial(xdrs,(NspGraphic *)M) == NULL) return NULL;
 return M;
}

static NspArc  *nsp_arc_xdr_load(XDR *xdrs)
{
  NspArc *H = NULL;
  char name[NAME_MAXL];
  if (nsp_xdr_load_string(xdrs,name,NAME_MAXL) == FAIL) return NULLARC;
  if ((H  = nsp_arc_create_void(name,(NspTypeBase *) nsp_type_arc))== NULLARC) return H;
  if ( nsp_arc_create_partial(H) == FAIL) return NULLARC;
  if ((H  = nsp_arc_xdr_load_partial(xdrs,H))== NULLARC) return H;
  if ( nsp_arc_check_values(H) == FAIL) return NULLARC;
  return H;
}


#line 340 "arc.c"
/*
 * delete 
 */

void nsp_arc_destroy_partial(NspArc *H)
{
  nsp_graphic_destroy_partial((NspGraphic * ) H);
   H->obj->ref_count--;
  if ( H->obj->ref_count == 0 )
   {
    if ( H->obj->poly != NULL ) 
      nsp_matrix_destroy(H->obj->poly);
    if ( H->obj->val != NULL ) 
      nsp_matrix_destroy(H->obj->val);
  nsp_destroy_grl_lock(&H->obj->lock1,H); 
  nsp_destroy_grl_lock(&H->obj->lock2,H); 
    FREE(H->obj);
   }
}

void nsp_arc_destroy(NspArc *H)
{
  nsp_object_destroy_name(NSP_OBJECT(H));
  nsp_arc_destroy_partial(H);
  FREE(H);
}

/*
 * info 
 */

int nsp_arc_info(NspArc *M,int indent,const char *name,int rec_level)
{
  const char *pname;
  if ( M == NULLARC) 
    {
      Sciprintf("Null Pointer NspArc \n");
      return TRUE;
    }
  pname = (name != NULL) ? name : NSP_OBJECT(M)->name;
  Sciprintf1(indent,"%s\t=\t\t%s\n", (pname==NULL) ? "" : pname,
             nsp_arc_type_short_string(NSP_OBJECT(M)));
  return TRUE;
}

/*
 * print 
 */

int nsp_arc_print(NspArc *M, int indent,const char *name, int rec_level)
{
  const char *pname = (name != NULL) ? name : NSP_OBJECT(M)->name;
  if ( M == NULLARC) 
    {
      Sciprintf("Null Pointer NspArc \n");
      return TRUE;
    }
  if (user_pref.pr_as_read_syntax) 
    { 
      Sciprintf1(indent,"%s=TO_BE_DONE();\n",pname);
    } 
  else 
    { 
      if ( user_pref.pr_depth  <= rec_level -1 ) 
        {
          nsp_arc_info(M,indent,pname,rec_level);
          return TRUE;
        }
      Sciprintf1(indent,"%s\t=\t\t%s (nref=%d)\n",pname, nsp_arc_type_short_string(NSP_OBJECT(M)), M->obj->ref_count);
      Sciprintf1(indent+1,"{\n");
  Sciprintf1(indent+2,"object_sid=0x%x\n", M->obj->object_sid);
  Sciprintf1(indent+2,"color=%d\n", M->obj->color);
  Sciprintf1(indent+2,"thickness=%d\n", M->obj->thickness);
  Sciprintf1(indent+2,"background=%d\n", M->obj->background);
  if ( M->obj->poly != NULL)
    { if ( nsp_object_print(NSP_OBJECT(M->obj->poly),indent+2,"poly", rec_level+1)== FALSE ) return FALSE ;
    }
  if ( M->obj->val != NULL)
    { if ( nsp_object_print(NSP_OBJECT(M->obj->val),indent+2,"val", rec_level+1)== FALSE ) return FALSE ;
    }
  nsp_print_grl_lock(indent+2,&M->obj->lock1,M);
  nsp_print_grl_lock(indent+2,&M->obj->lock2,M);
  nsp_graphic_print((NspGraphic * ) M, indent+2,NULL,rec_level);
    Sciprintf1(indent+1,"}\n");
    }
  return TRUE;
}

/*
 * latex print 
 */

int nsp_arc_latex(NspArc *M, int use_math,const char *name, int rec_level)
{
  int indent=2;
  const char *pname = (name != NULL) ? name : NSP_OBJECT(M)->name;
  if ( nsp_from_texmacs() == TRUE ) Sciprintf("\002latex:\\[");
  if ( use_math ) Sciprintf("\\begin{equation*}\n");

  if ( name != NULL || strcmp(NSP_OBJECT(M)->name,NVOID) != 0)
    Sciprintf("\\verb|%s| = \\left\\{\n", pname);

  else 
    Sciprintf("\\left\{\n");

  // Sciprintf1(indent,"%s\t=\t\t%s\n",pname, nsp_arc_type_short_string(NSP_OBJECT(M)));
  Sciprintf("\\begin{array}{l}");

  Sciprintf1(indent+2,"\\verb|object_sid|= \\verb@0x%x@\n",M->obj->object_sid);
  Sciprintf1(2,"\\\\\n");
  Sciprintf1(indent+2,"\\verb|color|= \\numprint{%d}\n",M->obj->color);
  Sciprintf1(2,"\\\\\n");
  Sciprintf1(indent+2,"\\verb|thickness|= \\numprint{%d}\n",M->obj->thickness);
  Sciprintf1(2,"\\\\\n");
  Sciprintf1(indent+2,"\\verb|background|= \\numprint{%d}\n",M->obj->background);
  Sciprintf1(2,"\\\\\n");
  if ( M->obj->poly != NULL)
    { if ( nsp_object_latex(NSP_OBJECT(M->obj->poly),FALSE,"poly", rec_level+1)== FALSE ) return FALSE ;
    }
  Sciprintf1(2,"\\\\\n");
  if ( M->obj->val != NULL)
    { if ( nsp_object_latex(NSP_OBJECT(M->obj->val),FALSE,"val", rec_level+1)== FALSE ) return FALSE ;
    }
  Sciprintf1(2,"\\\\\n");
  nsp_print_grl_lock(indent+2,&M->obj->lock1,M);
  Sciprintf1(2,"\\\\\n");
  nsp_print_grl_lock(indent+2,&M->obj->lock2,M);
  Sciprintf1(2,"\\\\\n");
  nsp_graphic_latex((NspGraphic * ) M, FALSE,NULL,rec_level);
  Sciprintf1(indent+1,"\n");
  Sciprintf("\\end{array}\n");

  Sciprintf("\\right.\n");

  if ( use_math ) Sciprintf("\\end{equation*}\n");

  if ( nsp_from_texmacs() == TRUE ) Sciprintf("\\]\005");
  return TRUE;
}
/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspArc objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspArc   *nsp_arc_object(NspObject *O)
{
  /* Follow pointer */
  if ( check_cast(O,nsp_type_hobj_id) == TRUE)  O = ((NspHobj *) O)->O ;
  /* Check type */
  if ( check_cast (O,nsp_type_arc_id)  == TRUE  ) return ((NspArc *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_arc));
  return NULL;
}

int IsArcObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_arc_id);
}

int IsArc(NspObject *O)
{
  return nsp_object_type(O,nsp_type_arc_id);
}

NspArc  *GetArcCopy(Stack stack, int i)
{
  if (  GetArc(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspArc  *GetArc(Stack stack, int i)
{
  NspArc *M;
  if (( M = nsp_arc_object(NthObj(i))) == NULLARC)
     ArgMessage(stack,i);
  return M;
}

/*-----------------------------------------------------
 * constructor 
 * if type is non NULL it is a subtype which can be used to 
 * create a NspArc instance 
 *-----------------------------------------------------*/
#line 239 "codegen/arc.override"
/* override the code for arc creation */

static NspArc *nsp_arc_create_void(const char *name,NspTypeBase *type)
{
 NspArc *H  = (type == NULL) ? new_arc() : type->new();
 if ( H ==  NULLARC)
  {
   Sciprintf("No more memory\n");
   return NULLARC;
  }
 if ( nsp_object_set_initial_name(NSP_OBJECT(H),name) == NULLSTRING) return NULLARC;
 NSP_OBJECT(H)->ret_pos = -1 ;
 return H;
}

int nsp_arc_create_partial(NspArc *H)
{
  if ( nsp_graphic_create_partial((NspGraphic *) H)== FAIL) return FAIL;
  if((H->obj = calloc(1,sizeof(nsp_arc)))== NULL ) return FAIL;
  H->obj->ref_count=1;
  H->obj->object_sid = NULL;
  H->obj->color = 0;
  H->obj->thickness = 0;
  H->obj->background = 0;
  H->obj->poly = NULLMAT;
  H->obj->val = NULLMAT;
  nsp_init_grl_lock(&H->obj->lock1);
  nsp_init_grl_lock(&H->obj->lock2);
  return OK;
}

int nsp_arc_check_values(NspArc *H)
{
  if ( H->obj->val == NULLMAT) 
    {
      if (( H->obj->val = nsp_matrix_create("val",'r',0,0)) == NULLMAT) return FAIL;
    }
  if ( H->obj->poly == NULLMAT) 
    {
      if (( H->obj->poly = nsp_matrix_create("poly",'r',0,0)) == NULLMAT)
	return FAIL;
    }
  if ( nsp_check_grl_lock(&H->obj->lock1,H) == FAIL ) return FAIL;
  if ( nsp_check_grl_lock(&H->obj->lock2,H) == FAIL ) return FAIL;
  nsp_graphic_check_values((NspGraphic *) H);
  return OK;
}

NspArc *nsp_arc_create(const char *name,void* object_sid,int color,int thickness,int background,NspMatrix* poly,NspMatrix* val,grl_lock lock1,grl_lock lock2,NspTypeBase *type)
{
 NspArc *H  = nsp_arc_create_void(name,type);
 if ( H ==  NULLARC) return NULLARC;
  if ( nsp_arc_create_partial(H) == FAIL) return NULLARC;
  H->obj->object_sid = object_sid;
  H->obj->color=color;
  H->obj->thickness=thickness;
  H->obj->background=background;
  if ( poly != NULL) 
    {
      if (( H->obj->poly = nsp_matrix_copy(poly))== NULLMAT) return NULLARC;
      if (nsp_object_set_name(NSP_OBJECT(H->obj->poly),"lpt") == FAIL) return NULLARC;
    }
  H->obj->val = val;
  H->obj->lock1 = lock1;
  H->obj->lock2 = lock2;
  H->obj->lock1.port.object_id = NULL;
  H->obj->lock2.port.object_id = NULL;
  if ( nsp_arc_check_values(H) == FAIL) return NULLARC;
  return H;
}

NspArc *nsp_arc_create_default(const char *name)
{
 NspArc *H  = nsp_arc_create_void(name,NULL);
 if ( H ==  NULLARC) return NULLARC;
  if ( nsp_arc_create_partial(H) == FAIL) return NULLARC;
 if ( nsp_arc_check_values(H) == FAIL) return NULLARC;
 return H;
}

#line 607 "arc.c"
/*
 * copy for gobject derived class  
 */

NspArc *nsp_arc_copy_partial(NspArc *H,NspArc *self)
{
  if ( nsp_graphic_copy_partial((NspGraphic *) H,(NspGraphic * ) self ) == NULL) return NULLARC;
  H->obj = self->obj; self->obj->ref_count++;
  return H;
}

NspArc *nsp_arc_copy(NspArc *self)
{
  NspArc *H  =nsp_arc_create_void(NVOID,(NspTypeBase *) nsp_type_arc);
  if ( H ==  NULLARC) return NULLARC;
  if ( nsp_arc_copy_partial(H,self)== NULL) return NULLARC;

  return H;
}
/*
 * full copy for gobject derived class
 */

NspArc *nsp_arc_full_copy_partial(NspArc *H,NspArc *self)
{
  if ( nsp_graphic_full_copy_partial((NspGraphic *) H,(NspGraphic * ) self ) == NULL) return NULLARC;
  if ((H->obj = calloc(1,sizeof(nsp_arc))) == NULL) return NULLARC;
  H->obj->ref_count=1;
  H->obj->object_sid = self->obj->object_sid;
  H->obj->color=self->obj->color;
  H->obj->thickness=self->obj->thickness;
  H->obj->background=self->obj->background;
  if ( self->obj->poly == NULL )
    { H->obj->poly = NULL;}
  else
    {
      if ((H->obj->poly = (NspMatrix *) nsp_object_full_copy_and_name("poly", NSP_OBJECT(self->obj->poly))) == NULLMAT) return NULL;
    }
  if ( self->obj->val == NULL )
    { H->obj->val = NULL;}
  else
    {
      if ((H->obj->val = (NspMatrix *) nsp_object_full_copy_and_name("val", NSP_OBJECT(self->obj->val))) == NULLMAT) return NULL;
    }
  if( nsp_grl_lock_full_copy(H,&H->obj->lock1,self)== FAIL) return NULL;
  if( nsp_grl_lock_full_copy(H,&H->obj->lock2,self)== FAIL) return NULL;
  return H;
}

NspArc *nsp_arc_full_copy(NspArc *self)
{
  NspArc *H  =nsp_arc_create_void(NVOID,(NspTypeBase *) nsp_type_arc);
  if ( H ==  NULLARC) return NULLARC;
  if ( nsp_arc_full_copy_partial(H,self)== NULL) return NULLARC;
  return H;
}

/*-------------------------------------------------------------------
 * wrappers for the NspArc
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/

#line 325 "codegen/arc.override"

/* override the default int_create */

int int_arc_create(Stack stack, int rhs, int opt, int lhs)
{
  NspArc *H;
  NspMatrix *M1;
  int color=-1,thickness=-1;
  grl_lock l;
  nsp_option opts[] ={{ "color",s_int,NULLOBJ,-1},
		      { "thickness",s_int,NULLOBJ,-1},
		      { NULL,t_end,NULLOBJ,-1}};

  CheckRhs(1,7);

  if ((M1=GetRealMat(stack,1)) == NULLMAT ) return FAIL;
  CheckCols(NspFname(stack),1,M1,2);
  if ( get_optional_args(stack,rhs,opt,opts,&color,&thickness) == FAIL) return RET_BUG;
  if(( H = nsp_arc_create(NVOID,NULL,color,thickness,0,M1,NULL,l,l,NULL)) 
    == NULLARC) return RET_BUG;
  MoveObj(stack,1,(NspObject  *) H);
  return 1;
} 


#line 696 "arc.c"
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
#line 394 "codegen/arc.override"

/* translate */

static int _wrap_arc_translate(void  *self,Stack stack, int rhs, int opt, int lhs)
{
  NspMatrix *M;
  CheckRhs(1,1);
  CheckLhs(0,1);
  if ((M = GetRealMat(stack,1)) == NULLMAT ) return RET_BUG;
  CheckLength(NspFname(stack),1,M,2);
  nsp_translate_arc(self,M->R);
  MoveObj(stack,1,self);
  return 1;

}

#line 717 "arc.c"


#line 412 "codegen/arc.override"
/* set_position */

static int _wrap_arc_set_pos(void  *self,Stack stack, int rhs, int opt, int lhs)
{
  NspMatrix *M;
  CheckRhs(1,1);
  CheckLhs(0,1);
  if ((M = GetRealMat(stack,1)) == NULLMAT ) return RET_BUG;
  CheckLength(NspFname(stack),1,M,2);
  arc_set_pos(self,M->R);
  MoveObj(stack,1,self);
  return 1;

}

#line 736 "arc.c"


#line 429 "codegen/arc.override"
/* resize */ 

static int _wrap_arc_resize(void  *self, Stack stack, int rhs, int opt, int lhs)
{
  NspMatrix *M;
  CheckRhs(2,2);
  CheckLhs(-1,1);
  if ((M = GetRealMat(stack,2)) == NULLMAT ) return RET_BUG;
  CheckLength(NspFname(stack),2,M,2);
  arc_resize(self,M->R);
  MoveObj(stack,1,self);
  return 1;
}

#line 754 "arc.c"


static NspMethods arc_methods[] = {
  {"translate",(nsp_method *) _wrap_arc_translate},
  {"set_pos",(nsp_method *) _wrap_arc_set_pos},
  {"resize",(nsp_method *) _wrap_arc_resize},
  { NULL, NULL}
};

static NspMethods *arc_get_methods(void) { return arc_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static NspObject *_wrap_arc_get_color(void *self,const char *attr)
{
  int ret;
  ret = ((NspArc *) self)->obj->color;
  return nsp_new_double_obj((double) ret);
}

static int _wrap_arc_set_color(void *self,const char *attr, NspObject *O)
{
  int color;
  if ( IntScalar(O,&color) == FAIL) return FAIL;
  ((NspArc *) self)->obj->color= color;
  return OK;
}

static NspObject *_wrap_arc_get_thickness(void *self,const char *attr)
{
  int ret;
  ret = ((NspArc *) self)->obj->thickness;
  return nsp_new_double_obj((double) ret);
}

static int _wrap_arc_set_thickness(void *self,const char *attr, NspObject *O)
{
  int thickness;
  if ( IntScalar(O,&thickness) == FAIL) return FAIL;
  ((NspArc *) self)->obj->thickness= thickness;
  return OK;
}

static NspObject *_wrap_arc_get_background(void *self,const char *attr)
{
  int ret;
  ret = ((NspArc *) self)->obj->background;
  return nsp_new_double_obj((double) ret);
}

static int _wrap_arc_set_background(void *self,const char *attr, NspObject *O)
{
  int background;
  if ( IntScalar(O,&background) == FAIL) return FAIL;
  ((NspArc *) self)->obj->background= background;
  return OK;
}

static NspObject *_wrap_arc_get_poly(void *self,const char *attr)
{
  NspMatrix *ret;
  ret = ((NspArc *) self)->obj->poly;
  return (NspObject *) ret;
}

static NspObject *_wrap_arc_get_obj_poly(void *self,const char *attr, int *copy)
{
  NspMatrix *ret;
  *copy = FALSE;
  ret = ((NspMatrix*) ((NspArc *) self)->obj->poly);
  return (NspObject *) ret;
}

static int _wrap_arc_set_poly(void *self,const char *attr, NspObject *O)
{
  NspMatrix *poly;
  if ( ! IsMat(O) ) return FAIL;
  if ((poly = (NspMatrix *) nsp_object_copy_and_name(attr,O)) == NULLMAT) return FAIL;
  if (((NspArc *) self)->obj->poly != NULL ) 
    nsp_matrix_destroy(((NspArc *) self)->obj->poly);
  ((NspArc *) self)->obj->poly= poly;
  return OK;
}

static AttrTab arc_attrs[] = {
  { "color", (attr_get_function * )_wrap_arc_get_color, (attr_set_function * )_wrap_arc_set_color, (attr_get_object_function * )int_get_object_failed, (attr_set_object_function * )int_set_object_failed },
  { "thickness", (attr_get_function * )_wrap_arc_get_thickness, (attr_set_function * )_wrap_arc_set_thickness, (attr_get_object_function * )int_get_object_failed, (attr_set_object_function * )int_set_object_failed },
  { "background", (attr_get_function * )_wrap_arc_get_background, (attr_set_function * )_wrap_arc_set_background, (attr_get_object_function * )int_get_object_failed, (attr_set_object_function * )int_set_object_failed },
  { "poly", (attr_get_function * )_wrap_arc_get_poly, (attr_set_function * )_wrap_arc_set_poly, (attr_get_object_function * )_wrap_arc_get_obj_poly, (attr_set_object_function * )int_set_object_failed },
  { NULL,NULL,NULL,NULL,NULL },
};


/*-------------------------------------------
 * functions 
 *-------------------------------------------*/
/*----------------------------------------------------
 * Interface 
 * i.e a set of function which are accessible at nsp level
 *----------------------------------------------------*/

static OpTab Arc_func[]={
  { "arc_create", int_arc_create},
  { NULL, NULL}
};

/* call ith function in the Arc interface */

int Arc_Interf(int i, Stack stack, int rhs, int opt, int lhs)
{
  return ( *(Arc_func[i].fonc))(stack,rhs,opt,lhs);
}

/* used to walk through the interface table 
    (for adding or removing functions) */

void Arc_Interf_Info(int i, char **fname, function ( **f))
{
  *fname = Arc_func[i].name;
  *f = Arc_func[i].fonc;
}
void nsp_initialize_Arc_types(void)
{
  new_type_arc(T_BASE);
}

#line 445 "codegen/arc.override"

/* inserted verbatim at the end */

static int arc_unconnected_color=10;

static void nsp_draw_arc(BCG *Xgc,NspGraphic *Obj, const GdkRectangle *rect,void *data)
{
  NspArc *L = (NspArc *) Obj;
  double loc[4];
  int cpat, cwidth, biconnected;
  /* only draw block which are in a frame */
  if ( Obj->obj->show == FALSE ) return ;

  /* check if the block is inside drawing rectangle
   */

  if ( ! nsp_graphic_intersect_rectangle(Obj, rect))
    {
      return ;
    }
  /* draw polyline */
  biconnected =  arc_is_lock_connected(L,0)== TRUE 
    && arc_is_lock_connected(L,1)== TRUE ;
  cpat = Xgc->graphic_engine->xset_color(Xgc,
					   (biconnected) ? L->obj->color : arc_unconnected_color);
  cwidth = Xgc->graphic_engine->xget_thickness(Xgc);
  if ( Obj->obj->hilited == TRUE ) 
    {
      /* a wider line under the arc shows that it is selected */
      int color = Xgc->graphic_engine->xset_color(Xgc,arc_halo_color);
      Xgc->graphic_engine->xset_thickness(Xgc,L->obj->thickness+8);
      Xgc->graphic_engine->scale->drawpolyline(Xgc,L->obj->poly->R, L->obj->poly->R + L->obj->poly->m,
					       L->obj->poly->m,0);
      Xgc->graphic_engine->xset_color(Xgc,color);
    }
  Xgc->graphic_engine->xset_thickness(Xgc,L->obj->thickness);
  Xgc->graphic_engine->scale->drawpolyline(Xgc,L->obj->poly->R, L->obj->poly->R + L->obj->poly->m,
					   L->obj->poly->m,0);
  Xgc->graphic_engine->xset_thickness(Xgc,cwidth);
  nsp_draw_arc_arrow(Xgc,L);
  nsp_draw_arc_values(Xgc,L);
  /* add hilited control points */ 
  Xgc->graphic_engine->xset_color(Xgc,lock_color);
  if ( Obj->obj->hilited == TRUE ) 
    {
      int i,m= L->obj->poly->m;
      double *x= L->obj->poly->R, *y = x + m; 
      /* arc points except first and last */
      for ( i=1 ; i < m -1; i++) 
	{
	  loc[0]=x[i]-lock_size/2; loc[1]=y[i]+lock_size/2;loc[2]=loc[3]= lock_size;
	  Xgc->graphic_engine->scale->fillrectangle(Xgc,loc);
	}
      /* firts and last arc points which are lock points */
      for ( i=0 ; i <= 1; i++) 
	{
	  if ( i== 1 && m == 1) break; /* just one point in the arc */
	  arc_get_lock_pos(L,i,loc);
	  loc[0] += -lock_size/2; loc[1] += lock_size/2;loc[2]=loc[3]= lock_size;
	  if ( arc_is_lock_connected(L,i)== TRUE)
	    {
	      Xgc->graphic_engine->xset_color(Xgc,lock_color); 
	      Xgc->graphic_engine->scale->fillrectangle(Xgc,loc);
	    }
	  else 
	    {
	      Xgc->graphic_engine->xset_color(Xgc,lock_color); 
	      Xgc->graphic_engine->scale->drawrectangle(Xgc,loc);
	    }
	}
    }
  else
    {
      int i;
      /* add unconnected locks points */
      /* firts and last arc points which are lock points */
      for ( i=0 ; i <= 1; i++) 
	{
	  arc_get_lock_pos(L,i,loc);
	  loc[0] += -lock_size/2; loc[1] += lock_size/2;loc[2]=loc[3]= lock_size;
	  if ( arc_is_lock_connected(L,i)== FALSE)
	    {
	      Xgc->graphic_engine->xset_color(Xgc,1); 
	      Xgc->graphic_engine->scale->drawrectangle(Xgc,loc);
	    }
	}
    }
  Xgc->graphic_engine->xset_color(Xgc,cpat);
}

/* arrow head at the end of the arc: its tip is put on the border of the
 * head node when the arc is connected.
 */

static void nsp_draw_arc_arrow(BCG *Xgc,NspArc *L)
{
  int i,m= L->obj->poly->m;
  double *x= L->obj->poly->R, *y = x + m; 
  double ux=0,uy=0,n=0,radius=0,vx[3],vy[3];
  double len=2.5+0.25*Max(L->obj->thickness-1,0),width=1.0+0.2*Max(L->obj->thickness-1,0);
  NspObject *head = L->obj->lock2.port.object_id;
  /* direction of the last segment of non null length */
  for ( i = m-2 ; i >= 0 && n < 1.e-6 ; i--) 
    {
      ux = x[m-1]-x[i];
      uy = y[m-1]-y[i];
      n = hypot(ux,uy);
    }
  if ( n < 1.e-6 ) return;
  ux /= n; uy /= n;
  if ( head != NULL && IsNode(head) ) radius = ((NspNode *) head)->obj->r[2]/2;
  vx[0]= x[m-1] - radius*ux;
  vy[0]= y[m-1] - radius*uy;
  vx[1]= vx[0] - len*ux - width*uy;
  vy[1]= vy[0] - len*uy + width*ux;
  vx[2]= vx[0] - len*ux + width*uy;
  vy[2]= vy[0] - len*uy - width*ux;
  Xgc->graphic_engine->scale->fillpolyline(Xgc,vx,vy,3,1);
}

/* the values separated by commas, empty string when there's no value */

static void arc_values_string(const NspMatrix *val,char *str,int size)
{
  int i,n=0;
  str[0]='\0';
  for ( i = 0 ; i < val->mn && n < size-1 ; i++) 
    n += snprintf(str+n,size-n,(i==0) ? "%g" : ",%g",val->R[i]);
}

/* the values are written near the middle of the arc, beside it */

static void nsp_draw_arc_values(BCG *Xgc,NspArc *L)
{
  int i,m= L->obj->poly->m;
  double *x= L->obj->poly->R, *y = x + m; 
  double total=0,s=0,l=0,t,ux,uy,px,py;
  char str[128];
  if ( L->obj->val->mn == 0 || m < 2 ) return;
  for ( i = 0 ; i < m-1 ; i++) total += hypot(x[i+1]-x[i],y[i+1]-y[i]);
  if ( total < 1.e-6 ) return;
  /* segment containing the middle of the polyline */
  for ( i = 0 ; i < m-1 ; i++) 
    {
      l = hypot(x[i+1]-x[i],y[i+1]-y[i]);
      if ( l > 0 && s + l >= total/2 ) break;
      s += l;
    }
  t = (total/2 - s)/l;
  ux = (x[i+1]-x[i])/l; uy = (y[i+1]-y[i])/l;
  px = x[i] + t*(x[i+1]-x[i]) - 2.0*uy;
  py = y[i] + t*(y[i+1]-y[i]) + 2.0*ux;
  arc_values_string(L->obj->val,str,sizeof(str));
  Xgc->graphic_engine->xset_color(Xgc,1);
  Xgc->graphic_engine->displaystring(Xgc,str,XDouble2Pixel_d(Xgc->scales,px),
				     YDouble2Pixel_d(Xgc->scales,py),
				     FALSE,0,GR_STR_XCENTER,GR_STR_YCENTER);
}

static void nsp_translate_arc(NspGraphic *Obj,const double *tr)
{
  NspArc *L = (NspArc *) Obj;
  int i,m= L->obj->poly->m,min=0,max=m;
  double *x= L->obj->poly->R, *y = x + m; 
  nsp_graphic_invalidate((NspGraphic *) Obj);
  /* cannot translate locked arc */
  if ( arc_is_lock_connected(L,0) ) min=1;
  if ( arc_is_lock_connected(L,1) ) max=m-1;
  for ( i= min ; i < max ; i++) 
    {
      x[i] += tr[0] ;
      y[i] += tr[1] ;
    }
  nsp_graphic_invalidate((NspGraphic *) Obj);
}

static void nsp_rotate_arc(NspGraphic *Obj,double *R)
{
  
}

static void nsp_scale_arc(NspGraphic *Obj,double *alpha)
{
  /*   NspArc *P = (NspArc *) Obj; */
}

/* compute in bounds the enclosing rectangle of arc 
 *
 */

static int nsp_getbounds_arc (NspGraphic *Obj,double *bounds)
{
  NspArc *L = (NspArc *) Obj;
  int m= L->obj->poly->m, i;
  double *x= L->obj->poly->R, *y = x + m; 
  if ( m == 0) 
    {
      for ( i=0; i < 4 ; i++) bounds[i]=0;
      return FALSE;
    }
  bounds[0]=bounds[2]=x[0];/* xmin,xmax*/
  bounds[1]=bounds[3]=y[0];/* ymin,ymax*/
  for ( i = 0 ; i < m ; i++) 
    {
      if ( x[i] < bounds[0] ) bounds[0]= x[i];
      else if ( x[i] > bounds[2]) bounds[2]= x[i];
      if ( y[i] < bounds[1] ) bounds[1]= y[i];
      else if ( y[i] > bounds[3]) bounds[3]= y[i];
    }
  return TRUE;
}


static void dist_2_polyline(const NspMatrix *poly,const double pt[2],
			    double pt_proj[2],int *kmin,double *pmin,double *d);

/*********************************************************************
 * Create a graphic arc
 *********************************************************************/

NspArc *arc_create_n(const char *name,int n,int color,int thickness)
{
  NspMatrix *P;
  grl_lock l;
  NspArc *L;
  l.port.lock = FALSE;
  l.port.port = 0;
  l.port.object_sid = 0;
  if ((P =nsp_mat_zeros(n,2))== NULLMAT) return NULLARC;
  if (nsp_object_set_name(NSP_OBJECT(P),"lpt") == FAIL) return NULLARC;  
  if(( L = nsp_arc_create(name,NULL,color,thickness,0,P,NULL,l,l,NULL)) 
     == NULLARC) return NULLARC;
  return L;
}

/*---------------------------------------------------------
 * GRint interface implementation 
 *---------------------------------------------------------*/

/**************************************************
 * change or get attributes 
 **************************************************/

int arc_get_hilited(NspArc *B) {return ((NspGraphic *)B)->obj->hilited; } 
void arc_set_hilited(NspArc *B,int val) 
{
  NspGraphic *G  = (NspGraphic *)B;
  if ( G->obj->hilited == val) return;
  G->obj->hilited = val; 
  nsp_graphic_invalidate(G);
}

int arc_get_show(NspArc *B) {  return ((NspGraphic *)B)->obj->show; } 
void arc_set_show(NspArc *B,int val) {  ((NspGraphic *)B)->obj->show = val; } 

/**************************************************
 * Draw 
 **************************************************/

/**************************************************
 * translate 
 **************************************************/


/**
 * arc_set_pos:
 * @message: 
 * @buttons: 
 * @n_buttons: 
 * 
 * @pt is used to set the position of a arc. 
 * Note that if the arc is connected the connected 
 * points are not moved.
 * 
 * Returns: %Ok or %FAIL
 **/

int arc_set_pos(NspArc *L,const double pt[2])
{
  double tr[2];
  int m= L->obj->poly->m;
  double *x= L->obj->poly->R, *y = x + m; 
  tr[0]=pt[0]-x[m/2];
  tr[1]=pt[1]-y[m/2];
  nsp_translate_arc((NspGraphic *) L,tr);
  return OK;
}

void arc_get_pos(NspArc *L, double pt[2])
{
  int m= L->obj->poly->m;
  double *x= L->obj->poly->R, *y = x + m; 
  pt[0]= x[m/2];
  pt[1]=y[m/2];
}


/**************************************************
 * resize 
 **************************************************/

void arc_resize(NspArc *R,const double size[2])
{
  
}

/**************************************************
 * Compute locks points and update R
 **************************************************/

void arc_update_locks(NspArc *R)
{
  
}

/**************************************************
 * pt is inside NspArc 
 **************************************************/

int arc_contains_pt(const NspArc *B,const double pt[2])
{
  double pt_proj[2],pmin,d;
  int kmin=-1;
  dist_2_polyline(B->obj->poly,pt,pt_proj,&kmin,&pmin,&d);
  if ( kmin != -1 && d <  lock_size/2 ) 
    return TRUE;
  else 
    return FALSE;
}
    
/**************************************************
 * utility function 
 * distance from a point to a polyline 
 * the point is on the segment [kmin,kmin+1] (note that 
 * kmin is < size(xp,'*'))
 * and its projection is at point 
 * pt = [ xp(kmin)+ pmin*(xp(kmin+1)-xp(kmin)) ;
 *        yp(kmin)+ pmin*(yp(kmin+1)-yp(kmin)) 
 * the distance is dmin 
 * Copyright ENPC
 **************************************************/

static void dist_2_polyline(const NspMatrix *poly,const double pt[2],
			    double pt_proj[2],int *kmin,double *pmin,
			    double *dmin)
{
  double ux,uy,wx,wy,un,gx,gy;
  int n= poly->m;
  double *xp= poly->R;
  double *yp= poly->R + n;
  double p,d;
  int i;
  *dmin = 1.0+10; /* XXXXX max_double */
  for ( i = 0 ; i < n-1 ; i++) 
    {
      ux = xp[i+1]-xp[i];
      uy = yp[i+1]-yp[i];
      wx = pt[0] - xp[i];
      wy = pt[1] - yp[i];
      un= Max(ux*ux + uy*uy,1.e-10); /* XXXX */
      p = Max(Min((ux*wx+ uy*wy)/un,1),0);
      /* the projection of pt on each segment */
      gx= wx -  p * ux;
      gy= wy -  p * uy;
      d = Max(Abs(gx),Abs(gy));
      if ( d < *dmin ) 
	{
	  *dmin = d;
	  *pmin = p;
	  *kmin = i;
	  pt_proj[0]= xp[i]+ p*ux;
	  pt_proj[1]= yp[i]+ p*uy;
	}
    }
}

/**************************************************
 * pt is inside a control point 
 **************************************************/

int arc_control_near_pt(const NspArc *B,const double pt[2], int *cp)
{
  int n= B->obj->poly->m;
  double *xp= B->obj->poly->R;
  double *yp= B->obj->poly->R + n;
  double d; 
  int i;
  for ( i = 0 ; i < n ; i++) 
    {
      d = Max(Abs( xp[i] -pt[0]),Abs( yp[i] -pt[1])) ;
      if ( d < lock_size ) 
	{ 
	  *cp = i ;
	  return TRUE;
	}
    }
  return FALSE;
}

/**************************************************
 * pt is inside a lock point 
 **************************************************/

int arc_lock_near_pt(const NspArc *B,const double pt[2], int *cp)
{
  return FALSE;
}

/**************************************************
 * used when moving a control point 
 **************************************************/

void arc_move_control_init( NspArc *B,int cp,double pt[2])
{
  pt[0]= B->obj->poly->R[cp];
  pt[1]= B->obj->poly->R[cp + B->obj->poly->m];
}

/* unlock, lock point lp = 0 or 1 */

static void arc_unlock( NspArc *L,int lp) 
{
  NspObject *O1;
  gr_port p; 
  /* just test if unlock is necessary */
  if ( arc_is_lock_connected(L,lp)==FALSE ) return; 
  if ( arc_get_lock_connection(L,lp,0,&p)==FAIL) return;
  /* we are locked to a block, unlock it */
  O1 = p.object_id;
  if ( O1 != NULLOBJ ) 
    {
      /* propagate unlock to the locked object */
      GR_INT(O1->basetype->interface)->unset_lock_connection(O1,p.lock,p.port);
    }
  /* unset the lock on the arc */
  arc_unset_lock_connection(L,lp,0);
}


/**
 * arc_lock: 
 * @F: a graphic frame  
 * @L: a arc 
 * @lp: lock point of the arc ie 0 or 1 
 * @p: an object to be connected to lp 
 * 
 * This function first unlock the lock point of Arc @L. 
 * Then the lock point of the arc is connected to the object/lock point 
 * stored in @p. @p is thus updated to contain a valid port number. 
 * Then @lp lock point of @L is locked to @p.
 * When calling this function, we assume that the object/lock point 
 * described by @p has an available port for connection. 
 * 
 **/

static void arc_lock(NspGraph *F, NspArc *L,int lp,gr_port *p)
{
  int port;
  NspObject *O1;
  gr_port p1 = {(NspObject *) L,NULL,lp,0};
  arc_unlock( L,lp); /* unlock lp */
  /* we first update the Object we want to lock */
  O1 = p->object_id;
  port=GR_INT(O1->basetype->interface)->set_lock_connection(O1,p->lock,-1,&p1);
  /* should not get through port == -1 */
  if ( port == -1 ) Scierror("Unable to connect arc to object \n");
  p->port = port; 
  /* Now we lock the arc loc to p */
  arc_set_lock_connection(L,lp,0,p);
}

/**
 * arc_lock_update: 
 * @F: a graphic frame  
 * @L: a arc 
 * @lp: lock point of the arc ie 0 or 1 
 * @ptnew: point coordinates.
 * 
 * If @ptnew is near an object lock point and the lock point has an available port, 
 * then the arc lock point @lp is unlocked and locked to this new lock point. 
 * @ptnew is also changed. 
 * 
 **/

void arc_lock_update(NspGraph *F, NspArc *L,int lp,double ptnew[2]) 
{
  int lock_c;
  /* double pt[]={ptnew[0],ptnew[1]};*/
  if ( F != NULLGRAPH) 
    {
      NspObject *Ob;
      int cp1;
      int rep = nsp_graph_select_lock(F,ptnew, &Ob, &cp1,&lock_c) ;
      if ( rep != 0 ) 
	{
	  if ( lock_c == TRUE)
	    {
	      gr_port p ={ Ob,NULL,cp1,0};/* arc_lock will find the available port */
	      arc_lock(F,L,lp,&p);
	    }
	}
      else 
	{
	  arc_unlock(L,lp);
	}
    }
}

/**
 * arc_move_control:
 * @F: 
 * @L: 
 * @mpt: mouse position  
 * @cp: control point id
 * @ptc: the control point position 
 * 
 * moves the control point @cp of a arc toward the mouse position @mpt.
 * @mpt is the mouse position and @ptc the control point position 
 * which is to be updated by the routine.
 * 
 **/

void arc_move_control(void *F, NspArc *L,const double mpt[2], int cp,double ptc[2])
{
  double ptb[2],ptn[2];
  /* move a control point : here the point cp of the polyline */
  int n = L->obj->poly->m;
  double *xp= L->obj->poly->R;
  double *yp= L->obj->poly->R + n;
  nsp_graphic_invalidate((NspGraphic *) L);
  /* 
   * ptc is where we should move ptc but due to magnetism 
   * it can be different.
   */
  ptc[0]  = mpt[0];
  ptc[1]  = mpt[1];

  if ( cp >= 1 && cp < n -1 ) 
    {
      int hvfactor=2*lock_size;
      /*  magnetism toward horizontal or vertival lines */
      ptb[0] = xp[cp-1]; ptb[1] = yp[cp-1];
      ptn[0] = xp[cp+1]; ptn[1] = yp[cp+1];
      if ( Abs( ptb[0] - ptc[0]) < hvfactor ) ptc[0]= ptb[0];
      if ( Abs( ptn[0] - ptc[0]) < hvfactor ) ptc[0]= ptn[0];
      if ( Abs( ptb[1] - ptc[1]) < hvfactor ) ptc[1]= ptb[1];
      if ( Abs( ptn[1] - ptc[1]) < hvfactor ) ptc[1]= ptn[1];
    }
  else if ( cp == 0 || cp == n-1 )
    {
      /* try to check if we are in the vivinity of 
       * a lock point lock of a Block 
       * if true this will change ptc due to block magnetism.
       */
      int lp= (cp == 0) ? 0 : 1 ;
      arc_lock_update(F,L,lp,ptc);
      if ( L->obj->poly->m >= 3 && arc_is_lock_connected(L,lp)== TRUE)
	{
	  /* magnetize previous point toward horiwontal or vertical line */
	  int next = ( cp == 0) ? 1 : n-2;
	  int hvfactor=2*lock_size;
	  double *x = L->obj->poly->R, *y = L->obj->poly->R + L->obj->poly->m;
	  /*  magnetism toward horizontal or vertival lines */
	  if ( Abs( x[cp] - x[next] ) < hvfactor ) x[next] = x[cp];
	  if ( Abs( y[cp] - y[next] ) < hvfactor ) y[next] = y[cp];
	}
    }
  xp[cp]=ptc[0];
  yp[cp]=ptc[1];
  nsp_graphic_invalidate((NspGraphic *) L);
  
}

/** 
 * arc_add_control_point: 
 * 
 * XXXX 
 * 
 */

int arc_add_control(NspArc *L,const double pt[2])
{
  int kmin,i,n;
  double proj[2], pmin,dmin;
  n = L->obj->poly->m;
  /* the point is to be inserted after kmin */
  dist_2_polyline(L->obj->poly,pt,proj,&kmin,&pmin,&dmin);
  if (  nsp_matrix_resize(L->obj->poly,n+1,L->obj->poly->n)== FAIL) return FAIL;
  /* insert point in resized matrix */
  for ( i= L->obj->poly->mn -1 ; i > L->obj->poly->m+kmin+1 ; i--) 
    L->obj->poly->R[i]= L->obj->poly->R[i-2];
  L->obj->poly->R[L->obj->poly->m+kmin+1]=pt[1];
  for ( i= L->obj->poly->m+kmin ; i> kmin+1 ; i--) 
    L->obj->poly->R[i]= L->obj->poly->R[i-1];
  L->obj->poly->R[kmin+1]=pt[0];
  return OK;
}

/** 
 * arc_remove_control_point: 
 * 
 */

int arc_remove_control(NspArc *L,const double pt[2])
{
  int cp=0;
  index_vector index = {&cp, cp+1,cp+1,1, FALSE,0};
  if ( arc_control_near_pt(L,pt,&cp) == FALSE ) return OK;
  if ( cp == 0 || cp == L->obj->poly->m -1 ) return OK;
  index.min = index.max = cp+1;
  /* remove point in matrix */
  return nsp_matint_delete_rows_from_index( (NspObject *) (L->obj->poly),
					    &index);
}


/*----------------------------------------------------
 * methods of GRint 
 *----------------------------------------------------*/

/**
 * arc_get_number_of_locks: 
 * @B: a arc 
 * 
 * Returns the number of lock points of the arc 
 * 
 * Return value: the number of lock points
 **/

int arc_get_number_of_locks(const NspArc *B) 
{
  return 2;
}

/**
 * arc_get_number_of_ports: 
 * @B: a arc 
 * @lp: a lock point 
 * 
 * Returns the number of ports of lock points lp;
 * 
 * Return value: the number of ports
 **/

int arc_get_number_of_ports(const NspArc *B,int lp) 
{
  return 1;
}


/**
 * arc_get_lock_connection: 
 * @B: a arc 
 * @i: a lock point id. 
 * @port: a port of the lock point @i;
 * 
 * Returns in a gr_port structure information about the object 
 * connected to the port @port of lock point @i. 
 * 
 * Return value: #TRUE if lock point and port number exists or #FALSE. 
 **/

int arc_get_lock_connection(const NspArc *B,int i,int port, gr_port *p )
{
  if ( port == 0)
    {
      switch (i){
      case 0:  *p = B->obj->lock1.port; return OK;
      case 1:  *p = B->obj->lock2.port; return OK;
      }
    }
  return FAIL;
}

/**
 * arc_get_lock_pos:
 * @B: a arc 
 * @i: a lock point id. 
 * @pt: point coordinates.
 *
 * @pt is filled with the position of lock point @i. 
 **/

void arc_get_lock_pos(const NspArc *B, int i,double pt[])
{
  if ( i ==  0 ) 
    {
      pt[0]= B->obj->poly->R[0];
      pt[1]= B->obj->poly->R[B->obj->poly->m];
    }
  else if ( i == 1 ) 
    {
      pt[0]= B->obj->poly->R[B->obj->poly->m-1];
      pt[1]= B->obj->poly->R[2*B->obj->poly->m-1];

    }
}


/**
 * arc_get_lock_dir:
 * @B: 
 * @i: 
 * 
 * Return value: 
 **/

lock_dir arc_get_lock_dir(const NspArc *L, int i)
{
  return LD_ANY;
}


/**
 * arc_set_lock_connection: 
 * @B: a arc 
 * @i: a lock point id. 
 * @prt: port id (0 for arcs)
 * @p: information to be connected to one port of lock point i;
 * 
 * the port described by @p is connected to a port of lock point i; 
 * return value: -1 or the port number used for connection.
 **/

int arc_set_lock_connection(NspArc *B,int i,int prt,const gr_port *p)
{
  if ( i ==  0 || i == 1 ) 
    {
      gr_port *port;
      if ( i == 0 ) 
	port= &B->obj->lock1.port;
      else
	port= &B->obj->lock2.port;
      if ( port->object_id != NULL) return -2;
      *port = *p;
      return 0;
    }
  return -1;
}

/**
 * arc_unset_lock_connection: 
 * @B: a arc 
 * @i: a lock point id. 
 * @prt: a lock point port. 
 * 
 * unconect the object locked to port @port of lock point @i.
 * 
 **/

void arc_unset_lock_connection(NspArc *B,int i,int port)
{
  if (( i == 0 || i ==1) && port == 0)
    {
      /* XXXX : faut-il aussi propager l'info sur l'object locké ? */
      if ( i== 0)
	B->obj->lock1.port.object_id = NULL;
      else
	B->obj->lock2.port.object_id = NULL;
    }
}

/**
 * arc_is_lock_connectable
 * @B: a arc 
 * @i: a lock point id. 
 * 
 * Checks if there's a free port in lock point @i.
 * 
 * return value: #TRUE or #FALSE.
 **/

int arc_is_lock_connectable(NspArc *B,int i)
{
  switch (i) 
    {
    case 0: if ( B->obj->lock1.port.object_id == NULL) return TRUE;
    case 1: if ( B->obj->lock2.port.object_id == NULL) return TRUE;
    }
  return FALSE;
}

/**
 * arc_is_lock_connected 
 * @B: a arc 
 * @i: a lock point id. 
 * 
 * Checks if there's a locked port for lock point @i.
 * 
 * return value: #TRUE or #FALSE.
 **/

int arc_is_lock_connected(NspArc *B,int i)
{
  switch (i ) {
  case 0 :  if ( B->obj->lock1.port.object_id != NULL) return TRUE; break;
  case 1 :  if ( B->obj->lock2.port.object_id != NULL) return TRUE; break;
  }
  return FALSE;
}

/**
 * arc_set_lock_pos: 
 * @B: a arc 
 * @i: a lock point id. 
 * @pt: a point coordinates 
 * @keep_angle: an integer 
 * 
 * Sets the lock point @i position to @pt. 
 * XXXX : keep_angle should be replaced in order 
 *      to impose pref for horizontal or vertical direction.
 *      according to the port position of the block 
 *      
 **/

static void arc_set_lock_pos(NspArc *B, int i,const double pt[],int  keep_angle,lock_dir dir)
{
  int hvfactor = 2*lock_size;
  NspMatrix *M = B->obj->poly;
  int m= B->obj->poly->m;
  int xp = ( i== 0) ? 0 : m-1;
  int yp = xp + m;
  int next = ( i==0 ) ? 1 : -1;

  if ( keep_angle == TRUE && dir != LD_ANY && m >= 3 ) 
    {
      /* double ptl[2];     ptl[0]=M->R[xp];      ptl[1]=M->R[yp]; */
      switch ( dir ) 
	{
	case LD_NORTH: 
	case LD_SOUTH: 
	  if ( Abs( M->R[xp] - M->R[xp+next]) < hvfactor )  M->R[xp+next]= pt[0];break;
	case LD_WEST:
	case LD_EAST: 
	  if ( Abs( M->R[yp] - M->R[yp+next]) < hvfactor )   M->R[yp+next]= pt[1];break;
	case LD_ANY: 
	  break;
	}
      M->R[xp]=pt[0];
      M->R[yp]=pt[1];
    }
  else 
    {
      M->R[xp]=pt[0];
      M->R[yp]=pt[1];
    }
}



/* requested for grl_lock
 *
 */

static void  nsp_destroy_grl_lock(grl_lock *locks,NspArc *H)
{
  if ( locks == &H->obj->lock1 ) 
    arc_unlock(H,0);
  else
    arc_unlock(H,1);
}

static int nsp_save_grl_lock(XDR *xdrs,grl_lock *locks,NspArc *M)
{
  grl_lock *lock= &M->obj->lock1;
  /* the port */
  if ( nsp_xdr_save_i(xdrs,NSP_POINTER_TO_INT(lock->port.object_id)) == FAIL) return FAIL;
  if ( nsp_xdr_save_i(xdrs,lock->port.lock) == FAIL) return FAIL;
  if ( nsp_xdr_save_i(xdrs,lock->port.port) == FAIL) return FAIL;
  lock= &M->obj->lock2;
  if ( nsp_xdr_save_i(xdrs,NSP_POINTER_TO_INT(lock->port.object_id)) == FAIL) return FAIL;
  if ( nsp_xdr_save_i(xdrs,lock->port.lock) == FAIL) return FAIL;
  if ( nsp_xdr_save_i(xdrs,lock->port.port) == FAIL) return FAIL;
  return OK;
}

static int nsp_eq_grl_lock(grl_lock *lock1,grl_lock *lock2)
{
  /* ZZZZ */
  return OK;
}

  
static int nsp_load_grl_lock(XDR *xdrs,grl_lock *locks,NspArc *L)
{
  int id;
  /* the lock points */
  grl_lock *lock= &L->obj->lock1;
  /* the port */
  lock->port.object_id = NULLOBJ;
  if ( nsp_xdr_load_i(xdrs,&id) == FAIL) return  FAIL;
  lock->port.object_sid = NSP_INT_TO_POINTER(id);
  if ( nsp_xdr_load_i(xdrs,&lock->port.lock) == FAIL) return FAIL;
  if ( nsp_xdr_load_i(xdrs,&lock->port.port) == FAIL) return FAIL;
  lock= &L->obj->lock2;
  /* the port */
  lock->port.object_id = NULLOBJ;
  if ( nsp_xdr_load_i(xdrs,&id) == FAIL) return  FAIL;
  lock->port.object_sid = NSP_INT_TO_POINTER(id);
  if ( nsp_xdr_load_i(xdrs,&lock->port.lock) == FAIL) return FAIL;
  if ( nsp_xdr_load_i(xdrs,&lock->port.port) == FAIL) return FAIL;
  return OK;
}

static int nsp_print_grl_lock(int indent,grl_lock *locks,NspArc *M)
{
  return OK;
}

static int nsp_check_grl_lock(grl_lock *locks,NspArc *M)
{
  return OK;
}

static void nsp_init_grl_lock(grl_lock *locks)
{
  
}

static int  nsp_grl_lock_full_copy(NspArc *C,grl_lock *Cl,NspArc *L)
{
  grl_lock *Ll = ( &C->obj->lock1 == Cl ) ?  &L->obj->lock1: &L->obj->lock2;
  *Cl = *Ll;
  Cl->port.object_id = NULLOBJ;
  Cl->port.object_sid = Ll->port.object_id;
  /* trick */
  /* trick: we use  this function to also update the object_sid value */
  C->obj->object_sid = L;
  return OK;
}

#line 1814 "arc.c"
