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





#line 83 "codegen/node.override"
#include <math.h>
#include <nsp/graphics-new/Graphics.h>

#line 32 "node.c"

/* -----------NspNode ----------- */


#define  NspNode_Private 
#include <nsp/objects.h>
#include <nsp/node.h>
#include <nsp/interf.h>

/* 
 * NspNode inherits from Graphic 
 * and implements GRint
 */

int nsp_type_node_id=0;
NspTypeNode *nsp_type_node=NULL;

/*
 * Type object for NspNode 
 * all the instance of NspTypeNode share the same id. 
 * nsp_type_node: is an instance of NspTypeNode 
 *    used for objects of NspNode type (i.e built with new_node) 
 * other instances are used for derived classes 
 */
NspTypeNode *new_type_node(type_mode mode)
{
  NspTypeGRint *t_grint;
  NspTypeNode *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_node != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_node;
    }
  if (( type =  malloc(sizeof(NspTypeNode))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_graphic(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = node_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = node_get_methods;
  type->gtk_methods = FALSE;
  type->new = (new_func *) new_node;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for node */ 

  top->pr = (print_func *) nsp_node_print;
  top->dealloc = (dealloc_func *) nsp_node_destroy;
  top->copy  =  (copy_func *) nsp_node_copy;
  top->size  = (size_func *) nsp_node_size;
  top->s_type =  (s_type_func *) nsp_node_type_as_string;
  top->sh_type = (sh_type_func *) nsp_node_type_short_string;
  top->info = (info_func *) nsp_node_info;
  /* top->is_true = (is_true_func  *) nsp_node_is_true; */
  /* top->loop =(loop_func *) nsp_node_loop;*/
  top->path_extract = (path_func *)  object_path_extract;
  top->get_from_obj = (get_from_obj_func *) nsp_node_object;
  top->eq  = (eq_func *) nsp_node_eq;
  top->neq  = (eq_func *) nsp_node_neq;
  top->save  = (save_func *) nsp_node_xdr_save;
  top->load  = (load_func *) nsp_node_xdr_load;
  top->create = (create_func*) int_node_create;
  top->latex = (print_func *) nsp_node_latex;
  top->full_copy = (copy_func *) nsp_node_full_copy;

  /* specific methods for node */

  type->init = (init_func *) init_node;

#line 93 "codegen/node.override"
  /* inserted verbatim in the type definition */
  type->gtk_methods = TRUE;
  /* here we override the method or its father class i.e Graphic */
  ((NspTypeGraphic *) type->surtype)->draw = nsp_draw_node;
  ((NspTypeGraphic *) type->surtype)->translate =nsp_translate_node ;
  ((NspTypeGraphic *) type->surtype)->rotate =nsp_rotate_node  ;
  ((NspTypeGraphic *) type->surtype)->scale =nsp_scale_node  ;
  ((NspTypeGraphic *) type->surtype)->bounds =nsp_getbounds_node  ;
  /* next method are defined in NspGraphic and need not be changed here for Node */
  /* ((NspTypeNspGraphic *) type->surtype)->node_figure = nsp_graphic_node_figure; */ 
  /* ((NspTypeNspGraphic *) type->surtype)->unnode_figure = nsp_graphic_unnode_figure; */ 

#line 120 "node.c"
  /* 
   * NspNode interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  t_grint = new_type_grint(T_DERIVED);
  type->interface = (NspTypeBase * ) t_grint;
#line 107 "codegen/node.override"

  t_grint->get_hilited 	=(gr_get_hilited *) node_get_hilited;
  t_grint->set_hilited 	=(gr_set_hilited *) node_set_hilited;
  t_grint->get_show    	=(gr_get_show *) node_get_show;
  t_grint->set_show		=(gr_set_show *) node_set_show;
  t_grint->set_pos  	=(gr_set_pos *) node_set_pos;
  t_grint->get_pos  	=(gr_get_pos *) node_get_pos;
  t_grint->resize 		=(gr_resize *) node_resize;
  t_grint->update_locks 	=(gr_update_locks *) node_update_locks;
  t_grint->contains_pt 	=(gr_contains_pt *) node_contains_pt;
  t_grint->control_near_pt 	=(gr_control_near_pt *) node_control_near_pt;
  t_grint->lock_near_pt 	=(gr_lock_near_pt *) node_lock_near_pt;
  t_grint->move_control_init=(gr_move_control_init *) node_move_control_init;
  t_grint->move_control 	=(gr_move_control *) node_move_control;

  t_grint->get_number_of_locks =(gr_get_number_of_locks *) node_get_number_of_locks;
  t_grint->get_number_of_ports =(gr_get_number_of_ports *) node_get_number_of_ports;
  t_grint->get_lock_connection =(gr_get_lock_connection *) node_get_lock_connection;
  t_grint->get_lock_pos =(gr_get_lock_pos *) node_get_lock_pos;
  t_grint->get_lock_dir =(gr_get_lock_dir *) node_get_lock_dir;
  t_grint->set_lock_connection =(gr_set_lock_connection *) node_set_lock_connection;
  t_grint->unset_lock_connection =(gr_unset_lock_connection *) node_unset_lock_connection;
  t_grint->is_lock_connectable =(gr_is_lock_connectable *) node_is_lock_connectable;
  t_grint->is_lock_connected =(gr_is_lock_connected *) node_is_lock_connected;
  t_grint->set_lock_pos =(gr_set_lock_pos *) node_set_lock_pos;
  t_grint->unlock =(gr_unlock *) node_unlock;

#line 157 "node.c"
  if ( nsp_type_node_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeNode called nsp_type_node
       */
      type->id =  nsp_type_node_id = nsp_new_type_id();
      nsp_type_node = type;
      if ( nsp_register_type(nsp_type_node) == FALSE) return NULL;
      return ( mode == T_BASE ) ? type : new_type_node(mode);
    }
  else 
    {
      type->id = nsp_type_node_id;
      return type;
    }
}

/*
 * initialize NspNode instances 
 * locally and by calling initializer on parent class 
 */

static int init_node(NspNode *Obj,NspTypeNode *type)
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
 * new instance of NspNode 
 */

NspNode *new_node() 
{
  NspNode *loc;
  /* type must exists */
  nsp_type_node = new_type_node(T_BASE);
  if ( (loc = malloc(sizeof(NspNode)))== NULLNODE) return loc;
  /* initialize object */
  if ( init_node(loc,nsp_type_node) == FAIL) return NULLNODE;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspNode 
 *-----------------------------------------------*/
/*
 * size 
 */

static int nsp_node_size(NspNode *Mat, int flag)
{
  return 1;
}

/*
 * type as string 
 */

static char node_type_name[]="Node";
static char node_short_type_name[]="node";

static char *nsp_node_type_as_string(void)
{
  return(node_type_name);
}

static char *nsp_node_type_short_string(NspObject *v)
{
  return(node_short_type_name);
}

/*
 * A == B 
 */

static int nsp_node_eq(NspNode *A, NspObject *B)
{
  NspNode *loc = (NspNode *) B;
  if ( check_cast(B,nsp_type_node_id) == FALSE) return FALSE ;
  if ( A->obj == loc->obj ) return TRUE;
  if ( A->obj->object_sid != loc->obj->object_sid) return FALSE;
  {
    int i;
    for ( i = 0 ; i < 4 ; i++ )
      if ( A->obj->r[i] != loc->obj->r[i] ) return FALSE;
  }
  if ( A->obj->color != loc->obj->color) return FALSE;
  if ( A->obj->thickness != loc->obj->thickness) return FALSE;
  if ( A->obj->background != loc->obj->background) return FALSE;
  if ( A->obj->num != loc->obj->num) return FALSE;
  if ( NSP_OBJECT(A->obj->val)->type->eq(A->obj->val,loc->obj->val) == FALSE ) return FALSE;
  if ( nsp_eq_gr_lock(&A->obj->lock,&loc->obj->lock)== FALSE) return FALSE;
   return TRUE;
}

/*
 * A != B 
 */

static int nsp_node_neq(NspNode *A, NspObject *B)
{
  return ( nsp_node_eq(A,B) == TRUE ) ? FALSE : TRUE;
}

/*
 * save 
 */

#line 136 "codegen/node.override"

/*
 * save 
 */

int nsp_node_xdr_save(XDR *xdrs, NspNode *M)
{
  /* if (nsp_xdr_save_id(xdrs,NSP_OBJECT(M)) == FAIL) return FAIL;*/
  /* if (nsp_xdr_save_i(xdrs,M->type->id) == FAIL) return FAIL; */ 
  if (nsp_xdr_save_i(xdrs,nsp_dynamic_id) == FAIL) return FAIL;
  if (nsp_xdr_save_string(xdrs,type_get_name(nsp_type_node)) == FAIL) return FAIL;
  if (nsp_xdr_save_string(xdrs, NSP_OBJECT(M)->name) == FAIL) return FAIL;
  if (nsp_xdr_save_i(xdrs,NSP_POINTER_TO_INT(M)) == FAIL) return FAIL;
  if (nsp_xdr_save_i(xdrs, M->obj->color) == FAIL) return FAIL;
  if (nsp_xdr_save_i(xdrs, M->obj->thickness) == FAIL) return FAIL;
  if (nsp_xdr_save_i(xdrs, M->obj->background) == FAIL) return FAIL;
  if (nsp_xdr_save_i(xdrs, M->obj->num) == FAIL) return FAIL;
  if (nsp_object_xdr_save(xdrs,NSP_OBJECT(M->obj->val)) == FAIL) return FAIL;
  if (nsp_xdr_save_array_d(xdrs, M->obj->r, 4) == FAIL) return FAIL;
  if (nsp_xdr_save_i(xdrs, M->obj->lock.n_ports) == FAIL) return FAIL;
  if (nsp_xdr_save_i(xdrs, M->obj->lock.fixed) == FAIL) return FAIL;
  if (nsp_save_gr_lock(xdrs,&M->obj->lock,M) == FAIL) return FAIL;
  if ( nsp_graphic_xdr_save(xdrs, (NspGraphic *) M)== FAIL) return FAIL;
  return OK;
}

/*
 * load 
 */

NspNode  *nsp_node_xdr_load_partial(XDR *xdrs, NspNode *M)
{
  int id,fid;
  char name[NAME_MAXL];
  M->obj->ref_count=1;
  if ( nsp_xdr_load_i(xdrs,&id) == FAIL) return  NULLNODE;
  M->obj->object_sid = NSP_INT_TO_POINTER(id);
  if (nsp_xdr_load_i(xdrs, &M->obj->color) == FAIL) return NULL;
  if (nsp_xdr_load_i(xdrs, &M->obj->thickness) == FAIL) return NULL;
  if (nsp_xdr_load_i(xdrs, &M->obj->background) == FAIL) return NULL;
  if (nsp_xdr_load_i(xdrs, &M->obj->num) == FAIL) return NULL;
  if ((M->obj->val =(NspMatrix *) nsp_object_xdr_load(xdrs))== NULLMAT) return NULL;
  if (nsp_xdr_load_array_d(xdrs, M->obj->r, 4) == FAIL) return NULL;
  if (nsp_xdr_load_i(xdrs, &M->obj->lock.n_ports) == FAIL) return NULL;
  if (nsp_xdr_load_i(xdrs, &M->obj->lock.fixed) == FAIL) return NULL;
  if (nsp_load_gr_lock(xdrs,&M->obj->lock,M) == FAIL) return NULL;
  node_update_locks(M);
  if (nsp_xdr_load_i(xdrs, &fid) == FAIL) return NULL;
  if ( fid == nsp_dynamic_id)
    {
     if (nsp_xdr_load_string(xdrs,name,NAME_MAXL) == FAIL) return NULL;
    }
  if (nsp_xdr_load_string(xdrs,name,NAME_MAXL) == FAIL) return NULL;
  if ( nsp_graphic_xdr_load_partial(xdrs,(NspGraphic *)M) == NULL) return NULL;
 return M;
}

static NspNode  *nsp_node_xdr_load(XDR *xdrs)
{
  NspNode *H = NULL;
  char name[NAME_MAXL];
  if (nsp_xdr_load_string(xdrs,name,NAME_MAXL) == FAIL) return NULLNODE;
  if ((H  = nsp_node_create_void(name,(NspTypeBase *) nsp_type_node))== NULLNODE) return H;
  if ( nsp_node_create_partial(H) == FAIL) return NULLNODE;
  if ((H  = nsp_node_xdr_load_partial(xdrs,H))== NULLNODE) return H;
  if ( nsp_node_check_values(H) == FAIL) return NULLNODE;
  return H;
}

#line 343 "node.c"
/*
 * delete 
 */

void nsp_node_destroy_partial(NspNode *H)
{
  nsp_graphic_destroy_partial((NspGraphic * ) H);
   H->obj->ref_count--;
  if ( H->obj->ref_count == 0 )
   {
    if ( H->obj->val != NULL ) 
      nsp_matrix_destroy(H->obj->val);
  nsp_destroy_gr_lock(&H->obj->lock,H); 
    FREE(H->obj);
   }
}

void nsp_node_destroy(NspNode *H)
{
  nsp_object_destroy_name(NSP_OBJECT(H));
  nsp_node_destroy_partial(H);
  FREE(H);
}

/*
 * info 
 */

int nsp_node_info(NspNode *M,int indent,const char *name,int rec_level)
{
  const char *pname;
  if ( M == NULLNODE) 
    {
      Sciprintf("Null Pointer NspNode \n");
      return TRUE;
    }
  pname = (name != NULL) ? name : NSP_OBJECT(M)->name;
  Sciprintf1(indent,"%s\t=\t\t%s\n", (pname==NULL) ? "" : pname,
             nsp_node_type_short_string(NSP_OBJECT(M)));
  return TRUE;
}

/*
 * print 
 */

int nsp_node_print(NspNode *M, int indent,const char *name, int rec_level)
{
  const char *pname = (name != NULL) ? name : NSP_OBJECT(M)->name;
  if ( M == NULLNODE) 
    {
      Sciprintf("Null Pointer NspNode \n");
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
          nsp_node_info(M,indent,pname,rec_level);
          return TRUE;
        }
      Sciprintf1(indent,"%s\t=\t\t%s (nref=%d)\n",pname, nsp_node_type_short_string(NSP_OBJECT(M)), M->obj->ref_count);
      Sciprintf1(indent+1,"{\n");
  Sciprintf1(indent+2,"object_sid=0x%x\n", M->obj->object_sid);
  if ( nsp_print_array_double(indent+2,"r",M->obj->r,4,rec_level) == FALSE ) return FALSE ;
  Sciprintf1(indent+2,"color=%d\n", M->obj->color);
  Sciprintf1(indent+2,"thickness=%d\n", M->obj->thickness);
  Sciprintf1(indent+2,"background=%d\n", M->obj->background);
  Sciprintf1(indent+2,"num=%d\n", M->obj->num);
  if ( M->obj->val != NULL)
    { if ( nsp_object_print(NSP_OBJECT(M->obj->val),indent+2,"val", rec_level+1)== FALSE ) return FALSE ;
    }
  nsp_print_gr_lock(indent+2,&M->obj->lock,M);
  nsp_graphic_print((NspGraphic * ) M, indent+2,NULL,rec_level);
    Sciprintf1(indent+1,"}\n");
    }
  return TRUE;
}

/*
 * latex print 
 */

int nsp_node_latex(NspNode *M, int use_math,const char *name, int rec_level)
{
  int indent=2;
  const char *pname = (name != NULL) ? name : NSP_OBJECT(M)->name;
  if ( nsp_from_texmacs() == TRUE ) Sciprintf("\002latex:\\[");
  if ( use_math ) Sciprintf("\\begin{equation*}\n");

  if ( name != NULL || strcmp(NSP_OBJECT(M)->name,NVOID) != 0)
    Sciprintf("\\verb|%s| = \\left\\{\n", pname);

  else 
    Sciprintf("\\left\{\n");

  // Sciprintf1(indent,"%s\t=\t\t%s\n",pname, nsp_node_type_short_string(NSP_OBJECT(M)));
  Sciprintf("\\begin{array}{l}");

  Sciprintf1(indent+2,"\\verb|object_sid|= \\verb@0x%x@\n",M->obj->object_sid);
  Sciprintf1(2,"\\\\\n");
  if ( nsp_print_latex_array_double(indent+2,"r",M->obj->r,4,rec_level) == FALSE ) return FALSE ;
  Sciprintf1(2,"\\\\\n");
  Sciprintf1(indent+2,"\\verb|color|= \\numprint{%d}\n",M->obj->color);
  Sciprintf1(2,"\\\\\n");
  Sciprintf1(indent+2,"\\verb|thickness|= \\numprint{%d}\n",M->obj->thickness);
  Sciprintf1(2,"\\\\\n");
  Sciprintf1(indent+2,"\\verb|background|= \\numprint{%d}\n",M->obj->background);
  Sciprintf1(2,"\\\\\n");
  Sciprintf1(indent+2,"\\verb|num|= \\numprint{%d}\n",M->obj->num);
  Sciprintf1(2,"\\\\\n");
  if ( M->obj->val != NULL)
    { if ( nsp_object_latex(NSP_OBJECT(M->obj->val),FALSE,"val", rec_level+1)== FALSE ) return FALSE ;
    }
  Sciprintf1(2,"\\\\\n");
  nsp_print_gr_lock(indent+2,&M->obj->lock,M);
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
 * for NspNode objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspNode   *nsp_node_object(NspObject *O)
{
  /* Follow pointer */
  if ( check_cast(O,nsp_type_hobj_id) == TRUE)  O = ((NspHobj *) O)->O ;
  /* Check type */
  if ( check_cast (O,nsp_type_node_id)  == TRUE  ) return ((NspNode *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_node));
  return NULL;
}

int IsNodeObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_node_id);
}

int IsNode(NspObject *O)
{
  return nsp_object_type(O,nsp_type_node_id);
}

NspNode  *GetNodeCopy(Stack stack, int i)
{
  if (  GetNode(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspNode  *GetNode(Stack stack, int i)
{
  NspNode *M;
  if (( M = nsp_node_object(NthObj(i))) == NULLNODE)
     ArgMessage(stack,i);
  return M;
}

/*-----------------------------------------------------
 * constructor 
 * if type is non NULL it is a subtype which can be used to 
 * create a NspNode instance 
 *-----------------------------------------------------*/
#line 207 "codegen/node.override"
/* override the code for node creation */


static NspNode *nsp_node_create_void(const char *name,NspTypeBase *type)
{
 NspNode *H  = (type == NULL) ? new_node() : type->new();
 if ( H ==  NULLNODE)
  {
   Sciprintf("No more memory\n");
   return NULLNODE;
  }
 if ( nsp_object_set_initial_name(NSP_OBJECT(H),name) == NULLSTRING) return NULLNODE;
 NSP_OBJECT(H)->ret_pos = -1 ;
 return H;
}

int nsp_node_create_partial(NspNode *H)
{
  if ( nsp_graphic_create_partial((NspGraphic *) H)== FAIL) return FAIL;
  if((H->obj = calloc(1,sizeof(nsp_node)))== NULL ) return FAIL;
  H->obj->ref_count=1;
  H->obj->object_sid = NULL;
  {
    double x_def[4]={0,0,0,0};
    memcpy(H->obj->r,x_def,4*sizeof(double));
  }
  H->obj->color = 0;
  H->obj->thickness = 0;
  H->obj->background = 0;
  H->obj->num = 0;
  H->obj->val = NULLMAT;
  nsp_init_gr_lock(&H->obj->lock);
  return OK;
}

int nsp_node_check_values(NspNode *H)
{
  if ( H->obj->val == NULLMAT) 
    {
      if (( H->obj->val = nsp_matrix_create("val",'r',0,0)) == NULLMAT) return FAIL;
    }
  if ( nsp_check_gr_lock(&H->obj->lock,H) == FAIL ) return FAIL;
  nsp_graphic_check_values((NspGraphic *) H);
  return OK;
}

NspNode *nsp_node_create(const char *name,void* object_sid,double* r,int color,int thickness,int background,int num,NspMatrix* val,gr_lock lock,NspTypeBase *type)
{
 NspNode *H  = nsp_node_create_void(name,type);
 if ( H ==  NULLNODE) return NULLNODE;
  if ( nsp_node_create_partial(H) == FAIL) return NULLNODE;
  H->obj->object_sid = object_sid;
  memcpy(H->obj->r,r,4*sizeof(double));
  H->obj->color=color;
  H->obj->thickness=thickness;
  H->obj->background=background;
  H->obj->num=num;
  H->obj->val=val;
  /* H->obj->lock = lock; */
  node_update_locks(H);
 if ( nsp_node_check_values(H) == FAIL) return NULLNODE;
 return H;
}


NspNode *nsp_node_create_default(const char *name)
{
 NspNode *H  = nsp_node_create_void(name,NULL);
 if ( H ==  NULLNODE) return NULLNODE;
  if ( nsp_node_create_partial(H) == FAIL) return NULLNODE;
 if ( nsp_node_check_values(H) == FAIL) return NULLNODE;
 return H;
}

#line 597 "node.c"
/*
 * copy for gobject derived class  
 */

NspNode *nsp_node_copy_partial(NspNode *H,NspNode *self)
{
  if ( nsp_graphic_copy_partial((NspGraphic *) H,(NspGraphic * ) self ) == NULL) return NULLNODE;
  H->obj = self->obj; self->obj->ref_count++;
  return H;
}

NspNode *nsp_node_copy(NspNode *self)
{
  NspNode *H  =nsp_node_create_void(NVOID,(NspTypeBase *) nsp_type_node);
  if ( H ==  NULLNODE) return NULLNODE;
  if ( nsp_node_copy_partial(H,self)== NULL) return NULLNODE;

  return H;
}
/*
 * full copy for gobject derived class
 */

NspNode *nsp_node_full_copy_partial(NspNode *H,NspNode *self)
{
  if ( nsp_graphic_full_copy_partial((NspGraphic *) H,(NspGraphic * ) self ) == NULL) return NULLNODE;
  if ((H->obj = calloc(1,sizeof(nsp_node))) == NULL) return NULLNODE;
  H->obj->ref_count=1;
  H->obj->object_sid = self->obj->object_sid;
  memcpy(H->obj->r,self->obj->r,4*sizeof(double));
  H->obj->color=self->obj->color;
  H->obj->thickness=self->obj->thickness;
  H->obj->background=self->obj->background;
  H->obj->num=self->obj->num;
  if ( self->obj->val == NULL )
    { H->obj->val = NULL;}
  else
    {
      if ((H->obj->val = (NspMatrix *) nsp_object_full_copy_and_name("val", NSP_OBJECT(self->obj->val))) == NULLMAT) return NULL;
    }
  if( nsp_gr_lock_full_copy(H,&H->obj->lock,self)== FAIL) return NULL;
  return H;
}

NspNode *nsp_node_full_copy(NspNode *self)
{
  NspNode *H  =nsp_node_create_void(NVOID,(NspTypeBase *) nsp_type_node);
  if ( H ==  NULLNODE) return NULLNODE;
  if ( nsp_node_full_copy_partial(H,self)== NULL) return NULLNODE;
  return H;
}

/*-------------------------------------------------------------------
 * wrappers for the NspNode
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/

#line 287 "codegen/node.override"

static int get_rect(Stack stack, int rhs, int opt, int lhs,double **val);

int int_node_create(Stack stack, int rhs, int opt, int lhs)
{
  gr_lock l;
  NspNode *H;
  double *val=NULL;
  int back=-1,color=-1,thickness=-1;

  nsp_option opts[] ={{ "background",s_int,NULLOBJ,-1},
		      { "color",s_int,NULLOBJ,-1},
		      { "thickness",s_int,NULLOBJ,-1},
		      { NULL,t_end,NULLOBJ,-1}};

  CheckRhs(1,7);

  if ( get_rect(stack,rhs,opt,lhs,&val)==FAIL) return RET_BUG;
  if ( get_optional_args(stack,rhs,opt,opts,&back,&color,&thickness) == FAIL) return RET_BUG;
  if(( H = nsp_node_create(NVOID,NULL,val,color,thickness,back,0,NULL,l,NULL)) == NULLNODE) return RET_BUG;
  MoveObj(stack,1,(NspObject  *) H);
  return 1;
} 

static int get_rect(Stack stack, int rhs, int opt, int lhs,double **val)
{
  NspMatrix *M1;
  int i;
  static double l[4];
  switch ( rhs - opt ) 
    {
    case 1 :
      if ((M1=GetRealMat(stack,1)) == NULLMAT ) return FAIL;
      CheckLength(NspFname(stack),1,M1,4);
      *val = M1->R;
      break;
    case 4 :
      for ( i = 1 ; i <= 4 ; i++) 
	{
	  if (GetScalarDouble(stack,i,l+i-1) == FAIL) return FAIL;
	}
      *val = l;
      break;
    default :
      Scierror("%s: wrong number of rhs argumens (%d), rhs must be 1 or 4\r\n",NspFname(stack),rhs-opt);
      return FAIL;
    }
  return OK;
}




#line 709 "node.c"
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
#line 371 "codegen/node.override"

/* translate */

static int _wrap_node_translate(void  *self,Stack stack, int rhs, int opt, int lhs)
{
  NspMatrix *M;
  CheckRhs(1,1);
  CheckLhs(0,1);
  if ((M = GetRealMat(stack,1)) == NULLMAT ) return RET_BUG;
  CheckLength(NspFname(stack),1,M,2);
  nsp_translate_node(self,M->R);
  MoveObj(stack,1,self);
  return 1;

}

#line 730 "node.c"


#line 389 "codegen/node.override"
/* set_position */

static int _wrap_node_set_pos(void  *self,Stack stack, int rhs, int opt, int lhs)
{
  NspMatrix *M;
  CheckRhs(1,1);
  CheckLhs(0,1);
  if ((M = GetRealMat(stack,1)) == NULLMAT ) return RET_BUG;
  CheckLength(NspFname(stack),1,M,2);
  node_set_pos(self,M->R);
  MoveObj(stack,1,self);
  return 1;

}

#line 749 "node.c"


#line 406 "codegen/node.override"
/* resize */ 

static int _wrap_node_resize(void  *self, Stack stack, int rhs, int opt, int lhs)
{
  NspMatrix *M;
  CheckRhs(1,1);
  CheckLhs(-1,1);
  if ((M = GetRealMat(stack,1)) == NULLMAT ) return RET_BUG;
  CheckLength(NspFname(stack),1,M,2);
  node_resize(self,M->R);
  MoveObj(stack,1,self);
  return 1;
}

#line 767 "node.c"


static NspMethods node_methods[] = {
  {"translate",(nsp_method *) _wrap_node_translate},
  {"set_pos",(nsp_method *) _wrap_node_set_pos},
  {"resize",(nsp_method *) _wrap_node_resize},
  { NULL, NULL}
};

static NspMethods *node_get_methods(void) { return node_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static NspObject *_wrap_node_get_color(void *self,const char *attr)
{
  int ret;
  ret = ((NspNode *) self)->obj->color;
  return nsp_new_double_obj((double) ret);
}

static int _wrap_node_set_color(void *self,const char *attr, NspObject *O)
{
  int color;
  if ( IntScalar(O,&color) == FAIL) return FAIL;
  ((NspNode *) self)->obj->color= color;
  return OK;
}

static NspObject *_wrap_node_get_thickness(void *self,const char *attr)
{
  int ret;
  ret = ((NspNode *) self)->obj->thickness;
  return nsp_new_double_obj((double) ret);
}

static int _wrap_node_set_thickness(void *self,const char *attr, NspObject *O)
{
  int thickness;
  if ( IntScalar(O,&thickness) == FAIL) return FAIL;
  ((NspNode *) self)->obj->thickness= thickness;
  return OK;
}

static NspObject *_wrap_node_get_background(void *self,const char *attr)
{
  int ret;
  ret = ((NspNode *) self)->obj->background;
  return nsp_new_double_obj((double) ret);
}

static int _wrap_node_set_background(void *self,const char *attr, NspObject *O)
{
  int background;
  if ( IntScalar(O,&background) == FAIL) return FAIL;
  ((NspNode *) self)->obj->background= background;
  return OK;
}

static NspObject *_wrap_node_get_num(void *self,const char *attr)
{
  int ret;
  ret = ((NspNode *) self)->obj->num;
  return nsp_new_double_obj((double) ret);
}

static int _wrap_node_set_num(void *self,const char *attr, NspObject *O)
{
  int num;
  if ( IntScalar(O,&num) == FAIL) return FAIL;
  ((NspNode *) self)->obj->num= num;
  return OK;
}

static AttrTab node_attrs[] = {
  { "color", (attr_get_function * )_wrap_node_get_color, (attr_set_function * )_wrap_node_set_color, (attr_get_object_function * )int_get_object_failed, (attr_set_object_function * )int_set_object_failed },
  { "thickness", (attr_get_function * )_wrap_node_get_thickness, (attr_set_function * )_wrap_node_set_thickness, (attr_get_object_function * )int_get_object_failed, (attr_set_object_function * )int_set_object_failed },
  { "background", (attr_get_function * )_wrap_node_get_background, (attr_set_function * )_wrap_node_set_background, (attr_get_object_function * )int_get_object_failed, (attr_set_object_function * )int_set_object_failed },
  { "num", (attr_get_function * )_wrap_node_get_num, (attr_set_function * )_wrap_node_set_num, (attr_get_object_function * )int_get_object_failed, (attr_set_object_function * )int_set_object_failed },
  { NULL,NULL,NULL,NULL,NULL },
};


/*-------------------------------------------
 * functions 
 *-------------------------------------------*/
/*----------------------------------------------------
 * Interface 
 * i.e a set of function which are accessible at nsp level
 *----------------------------------------------------*/

static OpTab Node_func[]={
  { "node_create", int_node_create},
  { NULL, NULL}
};

/* call ith function in the Node interface */

int Node_Interf(int i, Stack stack, int rhs, int opt, int lhs)
{
  return ( *(Node_func[i].fonc))(stack,rhs,opt,lhs);
}

/* used to walk through the interface table 
    (for adding or removing functions) */

void Node_Interf_Info(int i, char **fname, function ( **f))
{
  *fname = Node_func[i].name;
  *f = Node_func[i].fonc;
}
void nsp_initialize_Node_types(void)
{
  new_type_node(T_BASE);
}

#line 422 "codegen/node.override"

/* methods for the graphic class 
 *
 *
 */

/* the values separated by commas, empty string when there's no value */

static void node_values_string(const NspMatrix *val,char *str,int size)
{
  int i,n=0;
  str[0]='\0';
  for ( i = 0 ; i < val->mn && n < size-1 ; i++) 
    n += snprintf(str+n,size-n,(i==0) ? "%g" : ",%g",val->R[i]);
}

static void nsp_draw_node(BCG *Xgc,NspGraphic *Obj, const GdkRectangle *rect,void *data)
{
  NspNode *B = (NspNode *) Obj;
  double loc[6];
  int cpat, cwidth;
  char str[128];
  int c;
  if ( Obj->obj->show == FALSE ) return ;
  if ( ! nsp_graphic_intersect_rectangle((NspGraphic *) B, rect)) return ;
  cpat = Xgc->graphic_engine->xget_color(Xgc);
  cwidth = Xgc->graphic_engine->xget_thickness(Xgc);
  loc[0]=B->obj->r[0]; loc[1]=B->obj->r[1];
  loc[2]=B->obj->r[2]; loc[3]=B->obj->r[3];
  loc[4]=0; loc[5]=360*64;
  Xgc->graphic_engine->xset_color(Xgc,B->obj->color);
  Xgc->graphic_engine->scale->fillarc(Xgc,loc);
  if ( Obj->obj->hilited == TRUE ) 
    {
      Xgc->graphic_engine->xset_thickness(Xgc,3);
      Xgc->graphic_engine->xset_color(Xgc,hilited_color);
    }
  Xgc->graphic_engine->scale->drawarc(Xgc,loc);
  /* the node number */
  /* black number on light colors */
  c = B->obj->color;
  Xgc->graphic_engine->xset_color(Xgc,(c == 3 || c == 4 || c == 7 || c == 8) ? 1 : B->obj->background);
  snprintf(str,sizeof(str),"%d",B->obj->num);
  /* the number is not written when it does not fit in the disc */
  if ( XDouble2Pixel_d(Xgc->scales,B->obj->r[0]+B->obj->r[2]) 
       - XDouble2Pixel_d(Xgc->scales,B->obj->r[0]) >= 7*strlen(str) )
    Xgc->graphic_engine->displaystring(Xgc,str,
				     XDouble2Pixel_d(Xgc->scales,B->obj->r[0]+B->obj->r[2]/2),
				     YDouble2Pixel_d(Xgc->scales,B->obj->r[1]-B->obj->r[3]/2),
				     FALSE,0,GR_STR_XCENTER,GR_STR_YCENTER);
  /* the values, above the node */
  if ( B->obj->val->mn > 0 ) 
    {
      node_values_string(B->obj->val,str,sizeof(str));
      Xgc->graphic_engine->xset_color(Xgc,1);
      Xgc->graphic_engine->displaystring(Xgc,str,
					 XDouble2Pixel_d(Xgc->scales,B->obj->r[0]+B->obj->r[2]/2),
					 YDouble2Pixel_d(Xgc->scales,B->obj->r[1]+1.5),
					 FALSE,0,GR_STR_XCENTER,GR_STR_YCENTER);
    }
  Xgc->graphic_engine->xset_color(Xgc,cpat);
  Xgc->graphic_engine->xset_thickness(Xgc,cwidth);
}


/**
 * node_tranlate:
 * @B: a node 
 * @pt: 
 * 
 * Tranlates the node origin (upper left point) using the 
 * value of vector @pt. 
 *
 **/

static void nsp_translate_node(NspGraphic *Obj,const double *tr)
{
  NspNode *B = (NspNode *) Obj;
  nsp_graphic_invalidate((NspGraphic *) Obj);
  B->obj->r[0] += tr[0] ;
  B->obj->r[1] += tr[1] ;
  node_update_locks(B);
  nsp_graphic_invalidate((NspGraphic *) Obj);
}

static void nsp_rotate_node(NspGraphic *Obj,double *R)
{
  
}

static void nsp_scale_node(NspGraphic *Obj,double *alpha)
{
  /*   NspBlock *P = (NspBlock *) Obj; */
}

/* compute in bounds the enclosing rectangle of node 
 *
 */

static int nsp_getbounds_node (NspGraphic *Obj,double *bounds)
{
  NspNode *B = (NspNode *) Obj;
  bounds[0]=B->obj->r[0];/* xmin */
  bounds[1]=B->obj->r[1]-B->obj->r[3];/* ymin */
  bounds[2]=B->obj->r[0]+B->obj->r[2];/* xmax */
  bounds[3]=B->obj->r[1];/* ymax */
  return TRUE;
}

/*
 * implementation of the GRint interface 
 * for a node 
 */ 

/**
 * node_get_hilited:
 * @B: a node 
 *
 * Returns: the value of the hilited attribute of object @B.
 *
 **/

int node_get_hilited(NspNode *B) {  return ((NspGraphic *)B)->obj->hilited; } 

/**
 * node_set_hilited:
 * @B: a node 
 * @val: %True or %False. 
 * 
 * Sets the hilited status of the node @B.
 *
 **/

void node_set_hilited(NspNode *B,int val) 
{
  NspGraphic *G = (NspGraphic *)B;
  if ( G->obj->hilited == val) return;
  G->obj->hilited = val; 
  nsp_graphic_invalidate(G);
}


/**
 * node_get_show:
 * @B: a node 
 * @val:  %True or %False. 
 * 
 * Returns: the value of the show attribute of object @B.
 *
 **/

int node_get_show(NspNode *B) {  return ((NspGraphic *)B)->obj->show; } 

/**
 * node_set_show:
 * @B: a node 
 *
 * Sets the show status of the given Node.
 *
 **/

void node_set_show(NspNode *B,int val) {  ((NspGraphic *)B)->obj->show = val; } 


int node_set_pos(NspNode *B,const double pt[2])
{
  B->obj->r[0] = pt[0] ;
  B->obj->r[1] = pt[1] ;
  node_update_locks(B);
  return OK;
}

void node_get_pos(NspNode *B, double pt[2])
{
  pt[0]= B->obj->r[0]; 
  pt[1]= B->obj->r[1];
}


/**
 * node_resize: 
 * @B: a node 
 * @size: new width and height of the node given in an array of double.
 * 
 * Resize the node using the value of vector @size. 
 *
 **/

void node_resize(NspNode *B,const double size[2])
{
  nsp_graphic_invalidate((NspGraphic *) B);
  B->obj->r[2] = Max(size[0],3*lock_size) ;
  B->obj->r[3] = Max(size[1],3*lock_size) ;
  node_update_locks(B);
  nsp_graphic_invalidate((NspGraphic *) B);
}


/**
 * node_update_locks:
 * @B: a node 
 * 
 * Recomputes the positions of the lock points position. 
 *
 **/

void node_update_locks(NspNode *B)
{
  B->obj->lock.pt[0]=B->obj->r[0]+B->obj->r[2]/2; 
  B->obj->lock.pt[1]=B->obj->r[1]-B->obj->r[3]/2;
}

/**
 * node_contains_pt
 * @B: a node 
 * @pt: a point position 
 * 
 * Checks if the given point in inside the node rectangle.
 * If the point is inside the lock point of node and 
 *  is returned
 * (Because we want to be able to select a link lock point connected 
 *  to the node lock point) 
 *
 * Return value: %True or %False.
 **/

int node_contains_pt(const NspNode *B,const double pt[2])
{
  return hypot(B->obj->lock.pt[0]-pt[0],B->obj->lock.pt[1]-pt[1]) <= B->obj->r[2]/2;
}



/**
 * node_control_near_pt:
 * @B: a node 
 * @pt: a point position 
 * @cp: the control point id in case of success.
 * 
 * Checks if the given point is near a node control point. 
 * 
 * Return value: %True or %False.
 **/

int node_control_near_pt(const NspNode *B,const double pt[2], int *cp)
{
  return FALSE;
}

/**
 * node_lock_near_pt:
 * @B: a node 
 * @pt: a point position 
 * @cp: the control point id in case of success.
 * 
 * Checks if the given point is near a node lock point. 
 * If %True the given point is changed so as to contains 
 * the lock point coordinates and @cp is filled with the control point id. 
 * 
 * Return value: %True or %False.
 **/

int node_lock_near_pt(const NspNode *B, double pt[2], int *cp)
{
  if ( node_contains_pt(B,pt) == FALSE ) return FALSE;
  *cp = 0;
  pt[0]=B->obj->lock.pt[0];
  pt[1]=B->obj->lock.pt[1];
  return TRUE;
}

/**
 * node_move_control_init:
 * @B: a node 
 * @ct: a control point id
 * @pts: point coordinates 
 * 
 * Used to init a control point interactive move. 
 * This function is empty for Nodes. 
 **/

void node_move_control_init( NspNode *B,int cp,double ptc[2])
{
}

/**
 * node_move_control:
 * @F: a graphic frame 
 * @B: a node 
 * pt: point coordinates 
 * @ct: a control point id
 * @ptc: point coordinates 
 * 
 * Updates the node structure when a control point (there's just one control point 
 * for nodes) is moved. 
 **/

void node_move_control(void *F, NspNode *B,const double mpt[2], int cp,double ptc[2])
{
  ptc[0]  =  Max(  mpt[0] - B->obj->r[0] ,0);
  ptc[1]  =  Max(  B->obj->r[1] -mpt[1] ,0);
  node_resize(B,ptc);
  /* return a copy of mpt */
  ptc[0]=mpt[0];
  ptc[1]=mpt[1];
}

/**
 * node_get_number_of_locks: 
 * @B: a node 
 * 
 * Returns the number of lock points of the node 
 * 
 * Return value: the number of lock points
 **/

int node_get_number_of_locks(const NspNode *B) 
{
  return 1;
}

/**
 * node_get_number_of_ports: 
 * @B: a node 
 * @lp: a lock point 
 * 
 * Returns the number of ports of lock points lp;
 * 
 * Return value: the number of ports
 **/

int node_get_number_of_ports(const NspNode *B,int lp) 
{
  return  B->obj->lock.n_ports; 
}

/**
 * node_get_lock_connection: 
 * @B: a node 
 * @i: a lock point id. 
 * @port: a port of the lock point @i;
 * 
 * Returns in a gr_port structure information about the object 
 * connected to the port @port of lock point @i. 
 * 
 * Return value: #OK if lock point and port number exists or #FAIL.
 **/

int node_get_lock_connection(const NspNode *B,int i,int port, gr_port *p )
{
  int np = B->obj->lock.n_ports; 
  if ( i == 0 && port >= 0 && port < np ) 
    {
      *p = B->obj->lock.ports[port];
      return OK;
    }
  return FAIL;
}

/**
 * node_get_lock_pos:
 * @B: a node 
 * @i: a lock point id. 
 * @pt: point coordinates.
 *
 * @pt is filled with the position of lock point @i. 
 **/

void node_get_lock_pos(const NspNode *B,int i,double pt[])
{
  if ( i ==  0 ) 
    {
      pt[0]= B->obj->lock.pt[0];
      pt[1]= B->obj->lock.pt[1];
    }
}

/**
 * node_get_lock_dir:
 * @B: 
 * @i: 
 * 
 * Return value: 
 **/

lock_dir node_get_lock_dir(const NspNode *L, int i)
{
  return LD_ANY;
}

/**
 * node_set_lock_connection: 
 * @B: a node 
 * @i: a lock point id. 
 * @p: information to be connected to one port of lock point i;
 * 
 * the port described by @p is connected to a port @prt of lock point @i 
 * (a node just has one lock point). If @prt is equal to -1 a free 
 * port is checked else the port @prt is used.
 * return value: -1 or the port number used for connection.
 **/

int node_set_lock_connection(NspNode *B,int i,int prt,const gr_port *p)
{
  int port_number=0,j;
  gr_port *port= NULL;
  if ( i !=  0 ) return -1;
  if ( prt != -1 ) 
    {
      /* using an existing port */
      if ( prt >= 0 && prt < B->obj->lock.n_ports )
	{
	  port= &B->obj->lock.ports[prt]; 
	  port_number = prt;
	}
      else 
	{
	  return -1;
	}
    }
  else 
    {
      for ( j= 0 ; j < B->obj->lock.n_ports ; j++) 
	{
	  if ( B->obj->lock.ports[j].object_id == NULL) 
	    {
	      port= &B->obj->lock.ports[j]; 
	      port_number = j;
	      break;
	    }
	}
      if ( port == NULL ) 
	{
	  if ( B->obj->lock.fixed == FALSE ) 
	    {
	      gr_port *loc= NULL;
	      if ( B->obj->lock.ports == NULL ) 
		{
		  if ((loc = malloc((B->obj->lock.n_ports+1)*sizeof(gr_port)))==NULL)
		    return -1;
		}
	      else 
		{
		  if ((loc = realloc(B->obj->lock.ports,(B->obj->lock.n_ports+1)*sizeof(gr_port)))==NULL) 
		    return -1; 
		}
	      B->obj->lock.n_ports++; 
	      B->obj->lock.ports = loc;
	      port = &B->obj->lock.ports[B->obj->lock.n_ports-1];
	      port_number = B->obj->lock.n_ports-1;
	    }
	  else 
	    return -1;
	}
    }
  /* copy p values in port */
  *port = *p;
  /* Scierror("XXXget connection OK on port %d\n",port_number); */
  return port_number;
}

/**
 * node_unset_lock_connection: 
 * @B: a node 
 * @i: a lock point id. 
 * @prt: a lock point port. 
 * 
 * unconect the object locked to port @port of lock point @i.
 * 
 **/

void node_unset_lock_connection(NspNode *B,int i,int port)
{
  int n_port= B->obj->lock.n_ports;
  if ( i ==  0 && port >= 0 && port < n_port  ) 
    {
      B->obj->lock.ports[port].object_id = NULL;
    }
  /* no invalidation here: this is also called when the node is destroyed,
   * after its graphic part has been freed.
   */
}

/**
 * node_is_lock_connectable
 * @B: a node 
 * @i: a lock point id. 
 * 
 * Checks if there's a free port in lock point @i.
 * 
 * return value: #TRUE or #FALSE.
 **/

int node_is_lock_connectable(NspNode *B,int i)
{
  if ( i ==  0 ) 
    {
      int j;
      for ( j= 0 ; j < B->obj->lock.n_ports ; j++) 
	{
	  if ( B->obj->lock.ports[j].object_id == NULL) return TRUE; 
	}
      if ( B->obj->lock.fixed == FALSE ) 
	return TRUE; 
      else 
	return FALSE;
    }
  return FALSE;
}

/**
 * node_is_lock_connected 
 * @B: a node 
 * @i: a lock point id. 
 * 
 * Checks if there's a locked port for lock point @i.
 * 
 * return value: #TRUE or #FALSE.
 **/

int node_is_lock_connected(const NspNode *B,int i)
{
  if ( i ==  0 ) 
    {
      int j;
      for ( j= 0 ; j < B->obj->lock.n_ports ; j++) 
	{
	  if ( B->obj->lock.ports[j].object_id != NULL) return TRUE; 
	}
    }
  return FALSE;
}

/**
 * node_set_lock_pos: 
 * @B: a node 
 * @i: a lock point id. 
 * @pt: a point coordinates 
 * 
 * Sets the lock point @i poistion to @pt. 
 **/

void node_set_lock_pos(NspNode *B, int i,const double pt[],int keep_angle,lock_dir dir)
{
  if ( i == 0 )
    {
      B->obj->lock.pt[0] = pt[0];
      B->obj->lock.pt[1] = pt[1];
    }
}


/**
 * node_unlock:
 * @L: 
 * @lp: 
 * 
 * unlock the associated lock point of the node 
 **/

static void node_unlock( NspNode *B,int lp) 
{
  NspObject *O1;
  gr_port p; 
  int i;
  /* just test if unlock is necessary */
  if ( node_is_lock_connected(B,lp)==FALSE ) return; 
  for ( i= 0 ; i < B->obj->lock.n_ports ; i++) 
    {
      if ( node_get_lock_connection(B,0,i,&p)==FAIL) continue;
      /* we are locked to to an object unlock it */
      O1 = p.object_id;
      if ( O1 != NULLOBJ ) 
	{
	  /* propagate unlock to the locked object */
	  GR_INT(O1->basetype->interface)->unset_lock_connection(O1,p.lock,p.port);
	}
      /* unset the lock on the node */
      node_unset_lock_connection(B,lp,i);
    }
}







/* requested for gr_lock
 *
 */

static void  nsp_destroy_gr_lock(gr_lock *locks,NspNode *H)
{
  node_unlock(H,0);
  FREE(H->obj->lock.ports);
}

static int nsp_save_gr_lock(XDR *xdrs,gr_lock *lock,NspNode *M)
{
  int i;
  /* the ports of the unique lock point */
  for ( i = 0 ; i < M->obj->lock.n_ports  ; i++) 
    {
      gr_port *port = M->obj->lock.ports+i;
      /* the port */
      if ( nsp_xdr_save_i(xdrs,NSP_POINTER_TO_INT(port->object_id)) == FAIL) return FAIL;
      if ( nsp_xdr_save_i(xdrs,port->lock) == FAIL) return FAIL;
      if ( nsp_xdr_save_i(xdrs,port->port) == FAIL) return FAIL;
    }
  return OK;
}

static int nsp_eq_gr_lock(gr_lock *lock1,gr_lock *lock2)
{
  /* ZZZZ */
  return OK;
}

  
static int nsp_load_gr_lock(XDR *xdrs,gr_lock *locks,NspNode *M)
{  
  int i,id;
  if ( M->obj->lock.n_ports == 0) 
    {
      M->obj->lock.ports=NULL;
    }
  else 
    {
      if (( M->obj->lock.ports = malloc(M->obj->lock.n_ports*sizeof(gr_port))) == NULL) 
	return FAIL;
    }
  for ( i = 0 ; i < M->obj->lock.n_ports  ; i++) 
    {
      gr_port *port = M->obj->lock.ports+i;
      /* the port */
      port->object_id = NULL;
      if ( nsp_xdr_load_i(xdrs,&id) == FAIL) return FAIL;
      port->object_sid = NSP_INT_TO_POINTER(id);
      if ( nsp_xdr_load_i(xdrs,&port->lock) == FAIL) return FAIL;
      if ( nsp_xdr_load_i(xdrs,&port->port) == FAIL) return FAIL;
    }
  return OK;
}

static int nsp_print_gr_lock(int indent,gr_lock *locks,NspNode *M)
{
  return OK;
}

static int nsp_check_gr_lock(gr_lock *locks,NspNode *M)
{
  return OK;
}

static void nsp_init_gr_lock(gr_lock *lock)
{
  lock->n_ports  = 0;  /* initial number of ports */ 
  lock->fixed = FALSE; /* number of ports can be changed */
  lock->ports = NULL; 
}



static int nsp_gr_lock_full_copy(NspNode *C,gr_lock *lock_c,NspNode *M)
{
  gr_lock *lock = &M->obj->lock;
  int i;
  lock_c->n_ports = lock->n_ports;
  lock_c->fixed = lock->fixed;
  if (( lock_c->ports = malloc(lock_c->n_ports*sizeof(gr_port))) == NULL)
    return FAIL;
  for ( i = 0 ; i < lock_c->n_ports  ; i++) 
    {
      lock_c->ports[i]= lock->ports[i];
      lock_c->ports[i].object_id = NULLOBJ;
      lock_c->ports[i].object_sid = lock->ports[i].object_id ;
    }

  /* trick: we use  this function to also update the object_sid value */
  C->obj->object_sid = M;
  return OK;
}

#line 1569 "node.c"
