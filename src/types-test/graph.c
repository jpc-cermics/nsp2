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





#line 29 "codegen/graph.override"
#include <nsp/objects.h>
#include <nsp/graphics-new/Graphics.h>
#include <nsp/matrix.h>
#include "nsp/node.h"
#include "nsp/arc.h"
#include "nsp/figure.h"
#include "nsp/axes.h"
#include "nsp/graph.h"

#line 38 "graph.c"

/* -----------NspGraph ----------- */


#define  NspGraph_Private 
#include <nsp/objects.h>
#include <nsp/graph.h>
#include <nsp/interf.h>

/* 
 * NspGraph inherits from Graphic 
 */

int nsp_type_graph_id=0;
NspTypeGraph *nsp_type_graph=NULL;

/*
 * Type object for NspGraph 
 * all the instance of NspTypeGraph share the same id. 
 * nsp_type_graph: is an instance of NspTypeGraph 
 *    used for objects of NspGraph type (i.e built with new_graph) 
 * other instances are used for derived classes 
 */
NspTypeGraph *new_type_graph(type_mode mode)
{
  NspTypeGraph *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_graph != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_graph;
    }
  if (( type =  malloc(sizeof(NspTypeGraph))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_graphic(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = graph_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = graph_get_methods;
  type->gtk_methods = FALSE;
  type->new = (new_func *) new_graph;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for graph */ 

  top->pr = (print_func *) nsp_graph_print;
  top->dealloc = (dealloc_func *) nsp_graph_destroy;
  top->copy  =  (copy_func *) nsp_graph_copy;
  top->size  = (size_func *) nsp_graph_size;
  top->s_type =  (s_type_func *) nsp_graph_type_as_string;
  top->sh_type = (sh_type_func *) nsp_graph_type_short_string;
  top->info = (info_func *) nsp_graph_info;
  /* top->is_true = (is_true_func  *) nsp_graph_is_true; */
  /* top->loop =(loop_func *) nsp_graph_loop;*/
  top->path_extract = (path_func *)  object_path_extract;
  top->get_from_obj = (get_from_obj_func *) nsp_graph_object;
  top->eq  = (eq_func *) nsp_graph_eq;
  top->neq  = (eq_func *) nsp_graph_neq;
  top->save  = (save_func *) nsp_graph_xdr_save;
  top->load  = (load_func *) nsp_graph_xdr_load;
  top->create = (create_func*) int_graph_create;
  top->latex = (print_func *) nsp_graph_latex;
  top->full_copy = (copy_func *) nsp_graph_full_copy;

  /* specific methods for graph */

  type->init = (init_func *) init_graph;

#line 45 "codegen/graph.override"
  /* inserted verbatim in the type definition */
  type->gtk_methods = TRUE;
  ((NspTypeGraphic *) type->surtype)->draw = nsp_draw_graph;
  ((NspTypeGraphic *) type->surtype)->translate =nsp_translate_graph ;
  ((NspTypeGraphic *) type->surtype)->rotate =nsp_rotate_graph  ;
  ((NspTypeGraphic *) type->surtype)->scale =nsp_scale_graph  ;
  ((NspTypeGraphic *) type->surtype)->bounds =nsp_getbounds_graph  ;
  ((NspTypeGraphic *) type->surtype)->link_figure = nsp_graph_link_figure;
  ((NspTypeGraphic *) type->surtype)->unlink_figure = nsp_graph_unlink_figure;
  ((NspTypeGraphic *) type->surtype)->children = (children_func *) nsp_graph_children ;

#line 123 "graph.c"
  /* 
   * NspGraph interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_graph_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGraph called nsp_type_graph
       */
      type->id =  nsp_type_graph_id = nsp_new_type_id();
      nsp_type_graph = type;
      if ( nsp_register_type(nsp_type_graph) == FALSE) return NULL;
      return ( mode == T_BASE ) ? type : new_type_graph(mode);
    }
  else 
    {
      type->id = nsp_type_graph_id;
      return type;
    }
}

/*
 * initialize NspGraph instances 
 * locally and by calling initializer on parent class 
 */

static int init_graph(NspGraph *Obj,NspTypeGraph *type)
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
 * new instance of NspGraph 
 */

NspGraph *new_graph() 
{
  NspGraph *loc;
  /* type must exists */
  nsp_type_graph = new_type_graph(T_BASE);
  if ( (loc = malloc(sizeof(NspGraph)))== NULLGRAPH) return loc;
  /* initialize object */
  if ( init_graph(loc,nsp_type_graph) == FAIL) return NULLGRAPH;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGraph 
 *-----------------------------------------------*/
/*
 * size 
 */

static int nsp_graph_size(NspGraph *Mat, int flag)
{
  return 1;
}

/*
 * type as string 
 */

static char graph_type_name[]="Graph";
static char graph_short_type_name[]="graph";

static char *nsp_graph_type_as_string(void)
{
  return(graph_type_name);
}

static char *nsp_graph_type_short_string(NspObject *v)
{
  return(graph_short_type_name);
}

/*
 * A == B 
 */

static int nsp_graph_eq(NspGraph *A, NspObject *B)
{
  NspGraph *loc = (NspGraph *) B;
  if ( check_cast(B,nsp_type_graph_id) == FALSE) return FALSE ;
  if ( A->obj == loc->obj ) return TRUE;
  if ( NSP_OBJECT(A->obj->children)->type->eq(A->obj->children,loc->obj->children) == FALSE ) return FALSE;
   return TRUE;
}

/*
 * A != B 
 */

static int nsp_graph_neq(NspGraph *A, NspObject *B)
{
  return ( nsp_graph_eq(A,B) == TRUE ) ? FALSE : TRUE;
}

/*
 * save 
 */

int nsp_graph_xdr_save(XDR *xdrs, NspGraph *M)
{
  /* if (nsp_xdr_save_id(xdrs,NSP_OBJECT(M)) == FAIL) return FAIL;*/
  /* if (nsp_xdr_save_i(xdrs,M->type->id) == FAIL) return FAIL; */ 
  if (nsp_xdr_save_i(xdrs,nsp_dynamic_id) == FAIL) return FAIL;
  if (nsp_xdr_save_string(xdrs,type_get_name(nsp_type_graph)) == FAIL) return FAIL;
  if (nsp_xdr_save_string(xdrs, NSP_OBJECT(M)->name) == FAIL) return FAIL;
  if (nsp_object_xdr_save(xdrs,NSP_OBJECT(M->obj->children)) == FAIL) return FAIL;
  if ( nsp_graphic_xdr_save(xdrs, (NspGraphic * ) M)== FAIL) return FAIL;
  return OK;
}

/*
 * load 
 */

NspGraph  *nsp_graph_xdr_load_partial(XDR *xdrs, NspGraph *M)
{
  int fid;
  char name[NAME_MAXL];
  M->obj->ref_count=1;
  if ((M->obj->children =(NspList *) nsp_object_xdr_load(xdrs))== NULLLIST) return NULL;
  if (nsp_xdr_load_i(xdrs, &fid) == FAIL) return NULL;
  if ( fid == nsp_dynamic_id)
    {
     if (nsp_xdr_load_string(xdrs,name,NAME_MAXL) == FAIL) return NULL;
    }
  if (nsp_xdr_load_string(xdrs,name,NAME_MAXL) == FAIL) return NULL;
  if ( nsp_graphic_xdr_load_partial(xdrs,(NspGraphic * )M) == NULL) return NULL;
 return M;
}

static NspGraph  *nsp_graph_xdr_load(XDR *xdrs)
{
  NspGraph *H = NULL;
  char name[NAME_MAXL];
  if (nsp_xdr_load_string(xdrs,name,NAME_MAXL) == FAIL) return NULLGRAPH;
  if ((H  = nsp_graph_create_void(name,(NspTypeBase *) nsp_type_graph))== NULLGRAPH) return H;
  if ( nsp_graph_create_partial(H) == FAIL) return NULLGRAPH;
  if ((H  = nsp_graph_xdr_load_partial(xdrs,H))== NULLGRAPH) return H;
  if ( nsp_graph_check_values(H) == FAIL) return NULLGRAPH;
#line 58 "codegen/graph.override"
  /* verbatim in create/load/full_copy interface use NULL for returned value */
  nsp_graph_recompute_pointers(H->obj);

#line 279 "graph.c"
  return H;
}

/*
 * delete 
 */

void nsp_graph_destroy_partial(NspGraph *H)
{
  nsp_graphic_destroy_partial((NspGraphic * ) H);
   H->obj->ref_count--;
  if ( H->obj->ref_count == 0 )
   {
    if ( H->obj->children != NULL ) 
      nsp_list_destroy(H->obj->children);
    FREE(H->obj);
   }
}

void nsp_graph_destroy(NspGraph *H)
{
  nsp_object_destroy_name(NSP_OBJECT(H));
  nsp_graph_destroy_partial(H);
  FREE(H);
}

/*
 * info 
 */

int nsp_graph_info(NspGraph *M,int indent,const char *name,int rec_level)
{
  const char *pname;
  if ( M == NULLGRAPH) 
    {
      Sciprintf("Null Pointer NspGraph \n");
      return TRUE;
    }
  pname = (name != NULL) ? name : NSP_OBJECT(M)->name;
  Sciprintf1(indent,"%s\t=\t\t%s\n", (pname==NULL) ? "" : pname,
             nsp_graph_type_short_string(NSP_OBJECT(M)));
  return TRUE;
}

/*
 * print 
 */

int nsp_graph_print(NspGraph *M, int indent,const char *name, int rec_level)
{
  const char *pname = (name != NULL) ? name : NSP_OBJECT(M)->name;
  if ( M == NULLGRAPH) 
    {
      Sciprintf("Null Pointer NspGraph \n");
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
          nsp_graph_info(M,indent,pname,rec_level);
          return TRUE;
        }
      Sciprintf1(indent,"%s\t=\t\t%s (nref=%d)\n",pname, nsp_graph_type_short_string(NSP_OBJECT(M)), M->obj->ref_count);
      Sciprintf1(indent+1,"{\n");
  if ( M->obj->children != NULL)
    { if ( nsp_object_print(NSP_OBJECT(M->obj->children),indent+2,"children", rec_level+1)== FALSE ) return FALSE ;
    }
  nsp_graphic_print((NspGraphic * ) M, indent+2,NULL,rec_level);
    Sciprintf1(indent+1,"}\n");
    }
  return TRUE;
}

/*
 * latex print 
 */

int nsp_graph_latex(NspGraph *M, int use_math,const char *name, int rec_level)
{
  int indent=2;
  const char *pname = (name != NULL) ? name : NSP_OBJECT(M)->name;
  if ( nsp_from_texmacs() == TRUE ) Sciprintf("\002latex:\\[");
  if ( use_math ) Sciprintf("\\begin{equation*}\n");

  if ( name != NULL || strcmp(NSP_OBJECT(M)->name,NVOID) != 0)
    Sciprintf("\\verb|%s| = \\left\\{\n", pname);

  else 
    Sciprintf("\\left\{\n");

  // Sciprintf1(indent,"%s\t=\t\t%s\n",pname, nsp_graph_type_short_string(NSP_OBJECT(M)));
  Sciprintf("\\begin{array}{l}");

  if ( M->obj->children != NULL)
    { if ( nsp_object_latex(NSP_OBJECT(M->obj->children),FALSE,"children", rec_level+1)== FALSE ) return FALSE ;
    }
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
 * for NspGraph objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGraph   *nsp_graph_object(NspObject *O)
{
  /* Follow pointer */
  if ( check_cast(O,nsp_type_hobj_id) == TRUE)  O = ((NspHobj *) O)->O ;
  /* Check type */
  if ( check_cast (O,nsp_type_graph_id)  == TRUE  ) return ((NspGraph *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_graph));
  return NULL;
}

int IsGraphObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_graph_id);
}

int IsGraph(NspObject *O)
{
  return nsp_object_type(O,nsp_type_graph_id);
}

NspGraph  *GetGraphCopy(Stack stack, int i)
{
  if (  GetGraph(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGraph  *GetGraph(Stack stack, int i)
{
  NspGraph *M;
  if (( M = nsp_graph_object(NthObj(i))) == NULLGRAPH)
     ArgMessage(stack,i);
  return M;
}

/*-----------------------------------------------------
 * constructor 
 * if type is non NULL it is a subtype which can be used to 
 * create a NspGraph instance 
 *-----------------------------------------------------*/

static NspGraph *nsp_graph_create_void(const char *name,NspTypeBase *type)
{
 NspGraph *H  = (type == NULL) ? new_graph() : type->new();
 if ( H ==  NULLGRAPH)
  {
   Sciprintf("No more memory\n");
   return NULLGRAPH;
  }
 if ( nsp_object_set_initial_name(NSP_OBJECT(H),name) == NULLSTRING) return NULLGRAPH;
 NSP_OBJECT(H)->ret_pos = -1 ;
 return H;
}

int nsp_graph_create_partial(NspGraph *H)
{
  if ( nsp_graphic_create_partial((NspGraphic * ) H)== FAIL) return FAIL;
  if((H->obj = calloc(1,sizeof(nsp_graph)))== NULL ) return FAIL;
  H->obj->ref_count=1;
  H->obj->children = NULLLIST;
  return OK;
}

int nsp_graph_check_values(NspGraph *H)
{
  if ( H->obj->children == NULLLIST) 
    {
     if (( H->obj->children = nsp_list_create("children")) == NULLLIST)
       return FAIL;
    }
  nsp_graphic_check_values((NspGraphic * ) H);
  return OK;
}

NspGraph *nsp_graph_create(const char *name,NspList* children,NspTypeBase *type)
{
  NspGraph *H  = nsp_graph_create_void(name,type);
  if ( H ==  NULLGRAPH) return NULLGRAPH;
  if ( nsp_graph_create_partial(H) == FAIL) return NULLGRAPH;
  H->obj->children= children;
  if ( nsp_graph_check_values(H) == FAIL) return NULLGRAPH;
#line 58 "codegen/graph.override"
  /* verbatim in create/load/full_copy interface use NULL for returned value */
  nsp_graph_recompute_pointers(H->obj);

#line 484 "graph.c"
  return H;
}


NspGraph *nsp_graph_create_default(const char *name)
{
 NspGraph *H  = nsp_graph_create_void(name,NULL);
 if ( H ==  NULLGRAPH) return NULLGRAPH;
  if ( nsp_graph_create_partial(H) == FAIL) return NULLGRAPH;
  if ( nsp_graph_check_values(H) == FAIL) return NULLGRAPH;
 return H;
}

/*
 * copy for gobject derived class  
 */

NspGraph *nsp_graph_copy_partial(NspGraph *H,NspGraph *self)
{
  if ( nsp_graphic_copy_partial((NspGraphic *) H,(NspGraphic * ) self ) == NULL) return NULLGRAPH;
  H->obj = self->obj; self->obj->ref_count++;
  return H;
}

NspGraph *nsp_graph_copy(NspGraph *self)
{
  NspGraph *H  =nsp_graph_create_void(NVOID,(NspTypeBase *) nsp_type_graph);
  if ( H ==  NULLGRAPH) return NULLGRAPH;
  if ( nsp_graph_copy_partial(H,self)== NULL) return NULLGRAPH;

  return H;
}
/*
 * full copy for gobject derived class
 */

NspGraph *nsp_graph_full_copy_partial(NspGraph *H,NspGraph *self)
{
  if ( nsp_graphic_full_copy_partial((NspGraphic *) H,(NspGraphic * ) self ) == NULL) return NULLGRAPH;
  if ((H->obj = calloc(1,sizeof(nsp_graph))) == NULL) return NULLGRAPH;
  H->obj->ref_count=1;
  if ( self->obj->children == NULL )
    { H->obj->children = NULL;}
  else
    {
      if ((H->obj->children = (NspList *) nsp_object_full_copy_and_name("children", NSP_OBJECT(self->obj->children))) == NULLLIST) return NULL;
    }
  return H;
}

NspGraph *nsp_graph_full_copy(NspGraph *self)
{
  NspGraph *H  =nsp_graph_create_void(NVOID,(NspTypeBase *) nsp_type_graph);
  if ( H ==  NULLGRAPH) return NULLGRAPH;
  if ( nsp_graph_full_copy_partial(H,self)== NULL) return NULLGRAPH;
#line 58 "codegen/graph.override"
  /* verbatim in create/load/full_copy interface use NULL for returned value */
  nsp_graph_recompute_pointers(H->obj);

#line 544 "graph.c"
  return H;
}

/*-------------------------------------------------------------------
 * wrappers for the NspGraph
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/

int int_graph_create(Stack stack, int rhs, int opt, int lhs)
{
  NspGraph *H;
  CheckStdRhs(0,0);
  /* want to be sure that type graph is initialized */
  nsp_type_graph = new_type_graph(T_BASE);
  if(( H = nsp_graph_create_void(NVOID,(NspTypeBase *) nsp_type_graph)) == NULLGRAPH) return RET_BUG;
  /* then we use optional arguments to fill attributes */
    if ( nsp_graph_create_partial(H) == FAIL) return RET_BUG;
  if ( int_create_with_attributes((NspObject  * ) H,stack,rhs,opt,lhs) == RET_BUG)  return RET_BUG;
 if ( nsp_graph_check_values(H) == FAIL) return RET_BUG;
  #line 58 "codegen/graph.override"
  /* verbatim in create/load/full_copy interface use RET_BUG for returned value */
  nsp_graph_recompute_pointers(H->obj);

#line 568 "graph.c"
  MoveObj(stack,1,(NspObject  *) H);
  return 1;
} 

/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
#line 90 "codegen/graph.override"

#define NODE_RADIUS 2.5
#define GRAPH_ARC_COLOR 1

static void graph_link_new_object(NspGraph *G,NspObject *O)
{
  NspGraphic *Gr = (NspGraphic *) O;
  Gr->type->link_figure(Gr,((NspGraphic *) G)->obj->Fig,((NspGraphic *) G)->obj->Axe);
  nsp_graphic_invalidate(Gr);
}

/* number the nodes from 1 in their order in the list */

static int graph_renumber(NspGraph *G)
{
  int num=0;
  Cell *C;
  for ( C = G->obj->children->first; C != NULLCELL; C = C->next )
    if ( C->O != NULLOBJ && IsNode(C->O) ) 
      {
	((NspNode *) C->O)->obj->num = ++num;
	nsp_graphic_invalidate((NspGraphic *) C->O);
      }
  return num;
}

static NspNode *graph_get_node(NspGraph *G,int num)
{
  Cell *C;
  for ( C = G->obj->children->first; C != NULLCELL; C = C->next )
    if ( C->O != NULLOBJ && IsNode(C->O) && ((NspNode *) C->O)->obj->num == num) 
      return (NspNode *) C->O;
  return NULL;
}

/* add a node centered at pt (frame coordinates) */

static NspNode *graph_new_node_at(NspGraph *G,const double pt[2])
{
  double rect[]={pt[0]-NODE_RADIUS,pt[1]+NODE_RADIUS,2*NODE_RADIUS,2*NODE_RADIUS};
  gr_lock l;
  NspNode *N = nsp_node_create("node",NULL,rect,2,1,8,0,NULL,l,NULL);
  if ( N == NULL) return NULL;
  if ( nsp_list_end_insert(G->obj->children,NSP_OBJECT(N)) == FAIL) return NULL;
  graph_link_new_object(G,NSP_OBJECT(N));
  graph_renumber(G);
  return N;
}

/* connect end lp (0: tail, 1: head) of arc A to node N */

static int graph_connect(NspArc *A,int lp,NspNode *N)
{
  NspTypeGRint *bn = GR_INT(NSP_OBJECT(N)->basetype->interface);
  NspTypeGRint *ba = GR_INT(NSP_OBJECT(A)->basetype->interface);
  gr_port p = {NSP_OBJECT(A),NULL,lp,0}, q = {NSP_OBJECT(N),NULL,0,0};
  double pt[2];
  int port = bn->set_lock_connection(NSP_OBJECT(N),0,-1,&p);
  if ( port < 0 ) return FAIL;
  q.port = port;
  ba->set_lock_connection(NSP_OBJECT(A),lp,0,&q);
  bn->get_lock_pos(NSP_OBJECT(N),0,pt);
  ba->set_lock_pos(NSP_OBJECT(A),lp,pt,FALSE,LD_ANY);
  return OK;
}

/* the methods using the mouse need the graph to be displayed */

static int graph_check_window(Stack stack,NspGraph *G)
{
  nsp_figure *Fig = ((NspGraphic *) G)->obj->Fig;
  if ( Fig == NULL || Fig->Xgc == NULL || ((NspGraphic *) G)->obj->Axe == NULL ) 
    {
      Scierror("%s: the graph is not displayed in a window\n",NspFname(stack));
      return FAIL;
    }
  return OK;
}

static int graph_get_pixel_pt(Stack stack,NspGraph *G,double *pt)
{
  NspMatrix *M;
  if ((M = GetRealMat(stack,1)) == NULLMAT ) return FAIL;
  CheckLength(NspFname(stack),1,M,2);
  if ( graph_check_window(stack,G) == FAIL) return FAIL;
  nsp_axes_i2f(((NspGraphic *) G)->obj->Axe,(int) M->R[0],(int) M->R[1],pt);
  return OK;
}

/* the node, or else the arc, at position pt */

static NspObject *graph_select_obj(NspGraph *G,const double pt[2])
{
  int pass;
  Cell *C;
  for ( pass = 0 ; pass < 2 ; pass++)
    for ( C = G->obj->children->first; C != NULLCELL; C = C->next )
      if ( C->O != NULLOBJ && IsNode(C->O) == (pass == 0) ) 
	{
	  NspTypeGRint *bf = GR_INT(C->O->basetype->interface);
	  int cp;
	  if ( bf->contains_pt(C->O,pt) || (pass == 1 && bf->control_near_pt(C->O,pt,&cp)))
	    return C->O;
	}
  return NULL;
}

static void graph_hilite(NspGraph *G,NspObject *O)
{
  Cell *C;
  for ( C = G->obj->children->first; C != NULLCELL; C = C->next )
    if ( C->O != NULLOBJ ) 
      {
	NspTypeGRint *bf = GR_INT(C->O->basetype->interface);
	bf->set_hilited(C->O,C->O == O);
      }
}

static int graph_arc_ends(NspArc *A,int *tail,int *head)
{
  NspObject *T = A->obj->lock1.port.object_id, *H = A->obj->lock2.port.object_id;
  if ( T == NULL || H == NULL ) return FAIL;
  if ( tail != NULL ) *tail = ((NspNode *) T)->obj->num;
  if ( head != NULL ) *head = ((NspNode *) H)->obj->num;
  return OK;
}

/* delete the hilited objects and the arcs incident to a deleted node */

static void graph_delete_hilited(NspGraph *G)
{
  NspList *L = G->obj->children;
  int pass;
  /* arcs first, while their end nodes still exist */
  for ( pass = 0 ; pass < 2 ; pass++)
    {
      int i=1;
      Cell *C = L->first;
      while ( C != NULLCELL ) 
	{
	  Cell *next = C->next;
	  int del = FALSE;
	  if ( C->O != NULLOBJ && IsNode(C->O) == (pass == 1) ) 
	    {
	      del = ((NspGraphic *) C->O)->obj->hilited;
	      if ( pass == 0 ) 
		{
		  NspArc *A = (NspArc *) C->O;
		  NspObject *T = A->obj->lock1.port.object_id, *H = A->obj->lock2.port.object_id;
		  if ( (T != NULL && ((NspGraphic *) T)->obj->hilited)
		       || (H != NULL && ((NspGraphic *) H)->obj->hilited)) del = TRUE;
		}
	    }
	  if ( del ) 
	    {
	      nsp_graphic_invalidate((NspGraphic *) C->O);
	      nsp_list_delete_elt(L,i);
	    }
	  else i++;
	  C = next;
	}
    }
  graph_renumber(G);
}

/* move object O with the mouse until the button is released */

static int graph_move_obj(NspGraph *G,NspObject *O,const double pt[2])
{
  nsp_figure *Fig = (((NspGraphic *) G)->obj->Fig);
  BCG *Xgc= Fig->Xgc;
  NspTypeGRint *bf = GR_INT(O->basetype->interface);
  double mpt[2],prev[2]= {pt[0],pt[1]},ptwork[2];
  int ix,iy,ibutton=0,imask,cp=-1;
  if ( IsArc(O) && bf->control_near_pt(O,pt,&cp) == TRUE ) 
    bf->move_control_init(O,cp,ptwork);
  else
    cp = -1;
  nsp_set_cursor(Xgc,"move");
  while ( ibutton != -5 ) 
    {
      Xgc->graphic_engine->xgetmouse(Xgc,"one",&ibutton,&imask,&ix,&iy,FALSE,TRUE,TRUE,FALSE);
      if ( ibutton == -100 ) return ibutton; /* window destroyed */
      nsp_axes_i2f(((NspGraphic *) G)->obj->Axe,ix,iy,mpt);
      nsp_graphic_invalidate((NspGraphic *) O);
      if ( cp >= 0 ) 
	arc_move_control(G,(NspArc *) O,mpt,cp,ptwork);
      else
	{
	  double tr[2]={mpt[0]-prev[0],mpt[1]-prev[1]};
	  NspGraphic *Gr = (NspGraphic *) O;
	  Gr->type->translate(Gr,tr);
	  if ( IsNode(O) ) nsp_graph_locks_update(G,O);
	}
      nsp_graphic_invalidate((NspGraphic *) O);
      prev[0]=mpt[0]; prev[1]=mpt[1];
    }
  nsp_set_cursor(Xgc,NULL);
  return ibutton;
}

/* draw an arc: left click on the tail node, left clicks for the
 * intermediate points, right click (or left click) on the head node.
 */

static void graph_arc_point(NspArc *A,int i,const double pt[2])
{
  A->obj->poly->R[i]=pt[0];
  A->obj->poly->R[i+A->obj->poly->m]=pt[1];
}

static int graph_interactive_arc(NspGraph *G,const double *start)
{
  BCG *Xgc= ((nsp_figure*) (((NspGraphic *) G)->obj->Fig))->Xgc;
  NspArc *A = NULL;
  NspNode *tail = NULL, *head = NULL;
  NspObject *O;
  double mpt[2];
  int ix,iy,ibutton,imask,cp,lock_c,count=0;

  Xgc->graphic_engine->xinfo(Xgc,"Arc: click the tail node, then points, right click on the head node");
  if ((A= arc_create_n("arc",1,GRAPH_ARC_COLOR,1)) == NULL) return FAIL;
  if ( nsp_list_end_insert(G->obj->children,NSP_OBJECT(A)) == FAIL) return FAIL;
  graph_link_new_object(G,NSP_OBJECT(A));

  if ( start != NULL ) 
    {
      mpt[0]=start[0]; mpt[1]=start[1];
      if ( nsp_graph_select_lock(G,mpt,&O,&cp,&lock_c) != 0 ) tail = (NspNode *) O;
    }

  while ( 1 ) 
    {
      if ( tail != NULL && count == 0 ) 
	{
	  /* fix the first point and add the floating one */
	  graph_arc_point(A,0,tail->obj->lock.pt);
	  if ( nsp_matrix_add_rows(A->obj->poly,1,0.0)== FAIL ) return FAIL;
	  count = 1;
	  graph_arc_point(A,count,tail->obj->lock.pt);
	}
      Xgc->graphic_engine->xgetmouse(Xgc,"one",&ibutton,&imask,&ix,&iy,FALSE,TRUE,TRUE,FALSE);
      if ( ibutton == -100 ) return OK; /* window destroyed */
      nsp_axes_i2f(((NspGraphic *) G)->obj->Axe,ix,iy,mpt);
      nsp_graphic_invalidate((NspGraphic *) A);
      O = NULL;
      if ( nsp_graph_select_lock(G,mpt,&O,&cp,&lock_c) == 0 ) O = NULL;
      if ( tail == NULL ) 
	{
	  if ( ibutton == 2 ) break;
	  if ( ibutton == 0 && O != NULL) tail = (NspNode *) O;
	  continue;
	}
      graph_arc_point(A,count,mpt);
      nsp_graphic_invalidate((NspGraphic *) A);
      if ( ibutton == 2 ) 
	{
	  head = (NspNode *) O;
	  break;
	}
      if ( ibutton == 0 ) 
	{
	  if ( O != NULL && (O != NSP_OBJECT(tail) || count >= 2) ) 
	    {
	      head = (NspNode *) O;
	      break;
	    }
	  if ( O == NULL ) 
	    {
	      if ( nsp_matrix_add_rows(A->obj->poly,1,0.0)== FAIL ) return FAIL;
	      count++;
	      graph_arc_point(A,count,mpt);
	    }
	}
    }

  nsp_graphic_invalidate((NspGraphic *) A);
  if ( tail == NULL || head == NULL || (head == tail && count < 2)) 
    {
      /* not a valid arc */
      nsp_list_delete_elt(G->obj->children,nsp_list_length(G->obj->children));
      return OK;
    }
  if ( graph_connect(A,0,tail) == FAIL || graph_connect(A,1,head) == FAIL) return FAIL;
  nsp_graphic_invalidate((NspGraphic *) A);
  return OK;
}


/* attributes of nodes and arcs */

static NspArc *graph_get_arc(NspGraph *G,int num)
{
  Cell *C;
  int i=0;
  /* same numbering as in get_graph */
  for ( C = G->obj->children->first; C != NULLCELL; C = C->next )
    if ( C->O != NULLOBJ && IsArc(C->O) && graph_arc_ends((NspArc *) C->O,NULL,NULL) == OK && ++i == num) 
      return (NspArc *) C->O;
  return NULL;
}

/* value, color and thickness are not changed when NULL or negative */

static int graph_set_attributes(NspGraph *G,NspObject *O,const NspMatrix *value,
				int color,int thickness,double size)
{
  NspMatrix **val = IsNode(O) ? &((NspNode *) O)->obj->val : &((NspArc *) O)->obj->val;
  nsp_graphic_invalidate((NspGraphic *) O);
  if ( value != NULL ) 
    {
      NspMatrix *M = nsp_matrix_copy(value);
      if ( M == NULLMAT ) return FAIL;
      if ( nsp_object_set_name(NSP_OBJECT(M),"val") == FAIL) return FAIL;
      nsp_matrix_destroy(*val);
      *val = M;
    }
  if ( color >= 0 ) 
    {
      if ( IsNode(O) ) ((NspNode *) O)->obj->color = color;
      else ((NspArc *) O)->obj->color = color;
    }
  if ( thickness >= 0 && IsArc(O) ) ((NspArc *) O)->obj->thickness = thickness;
  if ( size > 0 && IsNode(O) ) 
    {
      /* size is a factor of the default size, the center does not move */
      NspNode *N = (NspNode *) O;
      double radius = size*NODE_RADIUS;
      N->obj->r[0] = N->obj->lock.pt[0] - radius;
      N->obj->r[1] = N->obj->lock.pt[1] + radius;
      N->obj->r[2] = N->obj->r[3] = 2*radius;
      /* redraw the arcs: their arrow head touches the border of the node */
      nsp_graph_locks_update(G,O);
    }
  nsp_graphic_invalidate((NspGraphic *) O);
  return OK;
}

/* values of nodes or arcs as the columns of a matrix, completed with %nan */

static NspMatrix *graph_values(NspGraph *G,int nodes,int n)
{
  NspMatrix *M;
  Cell *C;
  int rows=0, i=0, j;
  for ( C = G->obj->children->first; C != NULLCELL; C = C->next )
    if ( C->O != NULLOBJ && IsNode(C->O) == nodes ) 
      {
	NspMatrix *v = nodes ? ((NspNode *) C->O)->obj->val : ((NspArc *) C->O)->obj->val;
	rows = Max(rows,v->mn);
      }
  if ((M = nsp_matrix_create(NVOID,'r',rows,n)) == NULLMAT) return NULLMAT;
  for ( C = G->obj->children->first; C != NULLCELL; C = C->next )
    {
      NspMatrix *v;
      int col;
      if ( C->O == NULLOBJ || IsNode(C->O) != nodes ) continue;
      if ( nodes ) 
	col = ((NspNode *) C->O)->obj->num - 1;
      else if ( graph_arc_ends((NspArc *) C->O,NULL,NULL) == OK) 
	col = i++;
      else continue;
      v = nodes ? ((NspNode *) C->O)->obj->val : ((NspArc *) C->O)->obj->val;
      for ( j = 0 ; j < rows ; j++) 
	M->R[j+rows*col] = ( j < v->mn ) ? v->R[j] : 0.0/0.0;
    }
  return M;
}

static int graph_count_arcs(NspGraph *G)
{
  Cell *C;
  int m=0;
  for ( C = G->obj->children->first; C != NULLCELL; C = C->next )
    if ( C->O != NULLOBJ && IsArc(C->O) && graph_arc_ends((NspArc *) C->O,NULL,NULL) == OK) m++;
  return m;
}

/* optional arguments value=, color=, thickness= */

static int graph_get_options(Stack stack,int rhs,int opt,NspMatrix **value,int *color,int *thickness,
			     double *size)
{
  nsp_option opts[] ={{ "color",s_int,NULLOBJ,-1},
		      { "thickness",s_int,NULLOBJ,-1},
		      { "value",realmat,NULLOBJ,-1},
		      { "size",s_double,NULLOBJ,-1},
		      { NULL,t_end,NULLOBJ,-1}};
  *value=NULL; *color=-1; *thickness=-1; *size=-1;
  return get_optional_args(stack,rhs,opt,opts,color,thickness,value,size);
}

/* move the nodes to new positions. The arcs become straight lines, but
 * an arc going the other way, or a duplicated arc, gets a bend so that
 * both can be seen. Loops keep their shape.
 */

static int graph_reshape_arc(NspGraph *G,NspArc *A,int rank)
{
  NspNode *T = (NspNode *) A->obj->lock1.port.object_id;
  NspNode *H = (NspNode *) A->obj->lock2.port.object_id;
  const double *a= T->obj->lock.pt, *b = H->obj->lock.pt;
  int n = (rank == 0) ? 2 : 3;
  double ux,uy,l,offset;
  nsp_graphic_invalidate((NspGraphic *) A);
  if ( nsp_matrix_resize(A->obj->poly,n,2) == FAIL) return FAIL;
  graph_arc_point(A,0,a);
  graph_arc_point(A,n-1,b);
  if ( n == 3 ) 
    {
      double mid[2];
      ux = b[0]-a[0]; uy = b[1]-a[1];
      l = Max(hypot(ux,uy),1.e-6);
      /* on the left of the arc: opposite arcs go to opposite sides */
      offset = 2*NODE_RADIUS*rank;
      mid[0] = (a[0]+b[0])/2 - offset*uy/l;
      mid[1] = (a[1]+b[1])/2 + offset*ux/l;
      graph_arc_point(A,1,mid);
    }
  nsp_graphic_invalidate((NspGraphic *) A);
  return OK;
}

static int graph_set_positions(NspGraph *G,const double *x,const double *y)
{
  Cell *C,*C1;
  /* move the loops with their node, then the nodes */
  for ( C = G->obj->children->first; C != NULLCELL; C = C->next )
    {
      NspArc *A;
      NspNode *T;
      int i,m;
      if ( C->O == NULLOBJ || ! IsArc(C->O) || graph_arc_ends((NspArc *) C->O,NULL,NULL) == FAIL) continue;
      A = (NspArc *) C->O;
      T = (NspNode *) A->obj->lock1.port.object_id;
      if ( (NspObject *) T != A->obj->lock2.port.object_id ) continue;
      nsp_graphic_invalidate((NspGraphic *) A);
      m = A->obj->poly->m;
      for ( i = 0 ; i < m ; i++) 
	{
	  A->obj->poly->R[i] += x[T->obj->num-1] - T->obj->lock.pt[0];
	  A->obj->poly->R[i+m] += y[T->obj->num-1] - T->obj->lock.pt[1];
	}
      nsp_graphic_invalidate((NspGraphic *) A);
    }
  for ( C = G->obj->children->first; C != NULLCELL; C = C->next )
    if ( C->O != NULLOBJ && IsNode(C->O) ) 
      {
	NspNode *N = (NspNode *) C->O;
	NspGraphic *Gr = (NspGraphic *) N;
	double tr[2] = { x[N->obj->num-1] - N->obj->lock.pt[0], y[N->obj->num-1] - N->obj->lock.pt[1]};
	Gr->type->translate(Gr,tr);
      }
  for ( C = G->obj->children->first; C != NULLCELL; C = C->next )
    {
      NspArc *A;
      NspObject *T,*H;
      int rank=0, opposite=FALSE;
      if ( C->O == NULLOBJ || ! IsArc(C->O) || graph_arc_ends((NspArc *) C->O,NULL,NULL) == FAIL) continue;
      A = (NspArc *) C->O;
      T = A->obj->lock1.port.object_id; H = A->obj->lock2.port.object_id;
      if ( T == H ) continue;
      /* number of previous arcs between the same nodes in the same
       * direction, and existence of an arc in the other direction.
       */
      for ( C1 = G->obj->children->first; C1 != NULLCELL; C1 = C1->next )
	{
	  NspArc *A1;
	  if ( C1->O == NULLOBJ || ! IsArc(C1->O) || C1 == C ) continue;
	  A1 = (NspArc *) C1->O;
	  if ( A1->obj->lock1.port.object_id == H && A1->obj->lock2.port.object_id == T) opposite=TRUE;
	}
      for ( C1 = G->obj->children->first; C1 != C; C1 = C1->next )
	if ( C1->O != NULLOBJ && IsArc(C1->O) 
	     && ((NspArc *) C1->O)->obj->lock1.port.object_id == T 
	     && ((NspArc *) C1->O)->obj->lock2.port.object_id == H) rank++;
      if ( opposite ) rank++;
      if ( graph_reshape_arc(G,A,rank) == FAIL) return FAIL;
    }
  return OK;
}

static int _wrap_graph_add_node(void *self,Stack stack, int rhs, int opt, int lhs)
{
  NspMatrix *M;
  NspNode *N;
  CheckRhs(1,1);
  CheckLhs(0,1);
  if ((M = GetRealMat(stack,1)) == NULLMAT ) return RET_BUG;
  CheckLength(NspFname(stack),1,M,2);
  if ((N = graph_new_node_at(self,M->R)) == NULL) return RET_BUG;
  if ( nsp_move_double(stack,1,(double) N->obj->num) == FAIL)  return RET_BUG;
  return 1;
}

#line 1072 "graph.c"


#line 587 "codegen/graph.override"

static int _wrap_graph_add_arc(void *self,Stack stack, int rhs, int opt, int lhs)
{
  NspGraph *G = self;
  NspNode *T,*H;
  NspArc *A;
  int tail,head;
  CheckRhs(2,2);
  CheckLhs(0,1);
  if ( GetScalarInt(stack,1,&tail) == FAIL) return RET_BUG;
  if ( GetScalarInt(stack,2,&head) == FAIL) return RET_BUG;
  if ((T= graph_get_node(G,tail)) == NULL || (H= graph_get_node(G,head)) == NULL)
    {
      Scierror("%s: no such node\n",NspFname(stack));
      return RET_BUG;
    }
  /* a loop gets two intermediate points above its node */
  if ((A= arc_create_n("arc",(tail == head) ? 4 : 2,GRAPH_ARC_COLOR,1)) == NULL) return RET_BUG;
  if ( nsp_list_end_insert(G->obj->children,NSP_OBJECT(A)) == FAIL) return RET_BUG;
  graph_link_new_object(G,NSP_OBJECT(A));
  if ( graph_connect(A,0,T) == FAIL || graph_connect(A,1,H) == FAIL) return RET_BUG;
  if ( tail == head ) 
    {
      int i;
      for ( i = 1 ; i <= 2 ; i++) 
	{
	  double pt[2]= { T->obj->lock.pt[0] + (2*i-3)*2*NODE_RADIUS, T->obj->lock.pt[1] + 3*NODE_RADIUS};
	  graph_arc_point(A,i,pt);
	}
    }
  nsp_graphic_invalidate((NspGraphic *) A);
  return 0;
}

#line 1110 "graph.c"


#line 623 "codegen/graph.override"

static int _wrap_graph_new_node(void *self,Stack stack, int rhs, int opt, int lhs)
{
  double pt[2];
  CheckRhs(1,1);
  if ( graph_get_pixel_pt(stack,self,pt) == FAIL) return RET_BUG;
  graph_hilite(self,NULL);
  if ( graph_new_node_at(self,pt) == NULL) return RET_BUG;
  return 0;
}

#line 1125 "graph.c"


#line 636 "codegen/graph.override"

static int _wrap_graph_new_arc(void *self,Stack stack, int rhs, int opt, int lhs)
{
  double pt[2];
  CheckRhs(0,1);
  if ( rhs == 1 ) 
    {
      if ( graph_get_pixel_pt(stack,self,pt) == FAIL) return RET_BUG;
    }
  graph_hilite(self,NULL);
  if ( graph_check_window(stack,self) == FAIL) return RET_BUG;
  if ( graph_interactive_arc(self, (rhs == 1) ? pt : NULL) == FAIL) return RET_BUG;
  return 0;
}

#line 1144 "graph.c"


#line 653 "codegen/graph.override"

static int _wrap_graph_select_and_move(void *self,Stack stack, int rhs, int opt, int lhs)
{
  double pt[2];
  NspObject *O;
  CheckRhs(1,1);
  if ( graph_get_pixel_pt(stack,self,pt) == FAIL) return RET_BUG;
  O = graph_select_obj(self,pt);
  graph_hilite(self,O);
  if ( O != NULL) graph_move_obj(self,O,pt);
  return 0;
}

#line 1161 "graph.c"


#line 668 "codegen/graph.override"

static int _wrap_graph_hilite_near_pt(void *self,Stack stack, int rhs, int opt, int lhs)
{
  double pt[2];
  CheckRhs(1,1);
  if ( graph_get_pixel_pt(stack,self,pt) == FAIL) return RET_BUG;
  graph_hilite(self,graph_select_obj(self,pt));
  return 0;
}

#line 1175 "graph.c"


#line 680 "codegen/graph.override"

static int _wrap_graph_check_pointer(void *self,Stack stack, int rhs, int opt, int lhs)
{
  double pt[2];
  NspObject *O;
  const char *kind="";
  CheckRhs(1,1);
  if ( graph_get_pixel_pt(stack,self,pt) == FAIL) return RET_BUG;
  if ((O = graph_select_obj(self,pt)) != NULL) kind = IsNode(O) ? "node" : "arc";
  if ( nsp_move_string(stack,1,kind,-1) == FAIL)  return RET_BUG;
  return 1;
}

#line 1192 "graph.c"


#line 695 "codegen/graph.override"

static int _wrap_graph_add_control(void *self,Stack stack, int rhs, int opt, int lhs)
{
  double pt[2];
  NspObject *O;
  CheckRhs(1,1);
  if ( graph_get_pixel_pt(stack,self,pt) == FAIL) return RET_BUG;
  O = graph_select_obj(self,pt);
  if ( O != NULL && IsArc(O) ) 
    {
      nsp_graphic_invalidate((NspGraphic *) O);
      if ( arc_add_control((NspArc *) O,pt) == FAIL) return RET_BUG;
      nsp_graphic_invalidate((NspGraphic *) O);
    }
  return 0;
}

#line 1213 "graph.c"


#line 714 "codegen/graph.override"

static int _wrap_graph_remove_control(void *self,Stack stack, int rhs, int opt, int lhs)
{
  double pt[2];
  NspObject *O;
  CheckRhs(1,1);
  if ( graph_get_pixel_pt(stack,self,pt) == FAIL) return RET_BUG;
  O = graph_select_obj(self,pt);
  if ( O != NULL && IsArc(O) ) 
    {
      nsp_graphic_invalidate((NspGraphic *) O);
      if ( arc_remove_control((NspArc *) O,pt) == FAIL) return RET_BUG;
      nsp_graphic_invalidate((NspGraphic *) O);
    }
  return 0;
}

#line 1234 "graph.c"


#line 733 "codegen/graph.override"

static int _wrap_graph_delete_hilited(void *self,Stack stack, int rhs, int opt, int lhs)
{
  CheckRhs(0,0);
  graph_delete_hilited(self);
  return 0;
}

#line 1246 "graph.c"


#line 743 "codegen/graph.override"

static int _wrap_graph_get_graph(void *self,Stack stack, int rhs, int opt, int lhs)
{
  NspGraph *G = self;
  NspMatrix *T,*H,*X,*Y;
  Cell *C;
  int n, m=0, i=0;
  CheckRhs(0,0);
  CheckLhs(1,5);
  n = graph_renumber(G);
  for ( C = G->obj->children->first; C != NULLCELL; C = C->next )
    if ( C->O != NULLOBJ && IsArc(C->O) && graph_arc_ends((NspArc *) C->O,NULL,NULL) == OK) m++;
  if ((T = nsp_matrix_create(NVOID,'r',1,m)) == NULLMAT) return RET_BUG;
  if ((H = nsp_matrix_create(NVOID,'r',1,m)) == NULLMAT) return RET_BUG;
  if ((X = nsp_matrix_create(NVOID,'r',1,n)) == NULLMAT) return RET_BUG;
  if ((Y = nsp_matrix_create(NVOID,'r',1,n)) == NULLMAT) return RET_BUG;
  for ( C = G->obj->children->first; C != NULLCELL; C = C->next )
    {
      int tail,head;
      if ( C->O == NULLOBJ ) continue;
      if ( IsNode(C->O) ) 
	{
	  NspNode *N = (NspNode *) C->O;
	  X->R[N->obj->num-1] = N->obj->lock.pt[0];
	  Y->R[N->obj->num-1] = N->obj->lock.pt[1];
	}
      else if ( graph_arc_ends((NspArc *) C->O,&tail,&head) == OK) 
	{
	  T->R[i]=tail; H->R[i]=head; i++;
	}
    }
  if ( nsp_move_double(stack,1,(double) n) == FAIL)  return RET_BUG;
  MoveObj(stack,2,NSP_OBJECT(T));
  MoveObj(stack,3,NSP_OBJECT(H));
  MoveObj(stack,4,NSP_OBJECT(X));
  MoveObj(stack,5,NSP_OBJECT(Y));
  return Max(lhs,1);
}

#line 1289 "graph.c"


#line 784 "codegen/graph.override"

static int _wrap_graph_set_node(void *self,Stack stack, int rhs, int opt, int lhs)
{
  NspMatrix *value;
  int num,color,thickness;
  double size;
  void *O;
  CheckStdRhs(1,1);
  if ( GetScalarInt(stack,1,&num) == FAIL) return RET_BUG;
  if ( graph_get_options(stack,rhs,opt,&value,&color,&thickness,&size) == FAIL) return RET_BUG;
  if ((O = graph_get_node(self,num)) == NULL) 
    {
      Scierror("%s: no such node\n",NspFname(stack));
      return RET_BUG;
    }
  if ( graph_set_attributes(self,O,value,color,thickness,size) == FAIL) return RET_BUG;
  return 0;
}

#line 1312 "graph.c"


#line 805 "codegen/graph.override"

static int _wrap_graph_set_arc(void *self,Stack stack, int rhs, int opt, int lhs)
{
  NspMatrix *value;
  int num,color,thickness;
  double size;
  void *O;
  CheckStdRhs(1,1);
  if ( GetScalarInt(stack,1,&num) == FAIL) return RET_BUG;
  if ( graph_get_options(stack,rhs,opt,&value,&color,&thickness,&size) == FAIL) return RET_BUG;
  if ((O = graph_get_arc(self,num)) == NULL) 
    {
      Scierror("%s: no such arc\n",NspFname(stack));
      return RET_BUG;
    }
  if ( graph_set_attributes(self,O,value,color,thickness,size) == FAIL) return RET_BUG;
  return 0;
}

#line 1335 "graph.c"


#line 826 "codegen/graph.override"

static int _wrap_graph_set_selected(void *self,Stack stack, int rhs, int opt, int lhs)
{
  NspMatrix *value;
  Cell *C;
  int color,thickness;
  double size;
  CheckStdRhs(0,0);
  if ( graph_get_options(stack,rhs,opt,&value,&color,&thickness,&size) == FAIL) return RET_BUG;
  for ( C = ((NspGraph *) self)->obj->children->first; C != NULLCELL; C = C->next )
    if ( C->O != NULLOBJ && ((NspGraphic *) C->O)->obj->hilited ) 
      {
	if ( graph_set_attributes(self,C->O,value,color,thickness,size) == FAIL) return RET_BUG;
      }
  return 0;
}

#line 1356 "graph.c"


#line 845 "codegen/graph.override"

static int _wrap_graph_get_values(void *self,Stack stack, int rhs, int opt, int lhs)
{
  NspMatrix *N,*A;
  CheckRhs(0,0);
  CheckLhs(1,2);
  if ((N = graph_values(self,TRUE,graph_renumber(self))) == NULLMAT) return RET_BUG;
  if ((A = graph_values(self,FALSE,graph_count_arcs(self))) == NULLMAT) return RET_BUG;
  MoveObj(stack,1,NSP_OBJECT(N));
  MoveObj(stack,2,NSP_OBJECT(A));
  return Max(lhs,1);
}

#line 1373 "graph.c"


#line 860 "codegen/graph.override"

static int _wrap_graph_get_style(void *self,Stack stack, int rhs, int opt, int lhs)
{
  NspMatrix *NC,*AC,*AT,*NS;
  Cell *C;
  int n,m,i=0;
  CheckRhs(0,0);
  CheckLhs(1,4);
  n = graph_renumber(self);
  m = graph_count_arcs(self);
  if ((NC = nsp_matrix_create(NVOID,'r',1,n)) == NULLMAT) return RET_BUG;
  if ((AC = nsp_matrix_create(NVOID,'r',1,m)) == NULLMAT) return RET_BUG;
  if ((AT = nsp_matrix_create(NVOID,'r',1,m)) == NULLMAT) return RET_BUG;
  if ((NS = nsp_matrix_create(NVOID,'r',1,n)) == NULLMAT) return RET_BUG;
  for ( C = ((NspGraph *) self)->obj->children->first; C != NULLCELL; C = C->next )
    {
      if ( C->O == NULLOBJ ) continue;
      if ( IsNode(C->O) ) 
	{
	  NspNode *N = (NspNode *) C->O;
	  NC->R[N->obj->num-1] = N->obj->color;
	  NS->R[N->obj->num-1] = N->obj->r[2]/(2*NODE_RADIUS);
	}
      else if ( graph_arc_ends((NspArc *) C->O,NULL,NULL) == OK) 
	{
	  AC->R[i] = ((NspArc *) C->O)->obj->color;
	  AT->R[i] = ((NspArc *) C->O)->obj->thickness;
	  i++;
	}
    }
  MoveObj(stack,1,NSP_OBJECT(NC));
  MoveObj(stack,2,NSP_OBJECT(AC));
  MoveObj(stack,3,NSP_OBJECT(AT));
  MoveObj(stack,4,NSP_OBJECT(NS));
  return Max(lhs,1);
}

#line 1414 "graph.c"


#line 899 "codegen/graph.override"

static int _wrap_graph_set_positions(void *self,Stack stack, int rhs, int opt, int lhs)
{
  NspMatrix *X,*Y;
  int n;
  CheckRhs(2,2);
  if ((X = GetRealMat(stack,1)) == NULLMAT ) return RET_BUG;
  if ((Y = GetRealMat(stack,2)) == NULLMAT ) return RET_BUG;
  n = graph_renumber(self);
  CheckLength(NspFname(stack),1,X,n);
  CheckLength(NspFname(stack),2,Y,n);
  if ( graph_set_positions(self,X->R,Y->R) == FAIL) return RET_BUG;
  return 0;
}

#line 1433 "graph.c"


#line 916 "codegen/graph.override"

/* G.set_bends[k,x,y]: the intermediate points of arc k */

static int _wrap_graph_set_bends(void *self,Stack stack, int rhs, int opt, int lhs)
{
  NspArc *A;
  NspMatrix *X,*Y;
  const double *a,*b;
  double pt[2];
  int num,i,n;
  CheckRhs(3,3);
  if ( GetScalarInt(stack,1,&num) == FAIL) return RET_BUG;
  if ((X = GetRealMat(stack,2)) == NULLMAT ) return RET_BUG;
  if ((Y = GetRealMat(stack,3)) == NULLMAT ) return RET_BUG;
  CheckSameDims(NspFname(stack),2,3,X,Y);
  if ((A = graph_get_arc(self,num)) == NULL) 
    {
      Scierror("%s: no such arc\n",NspFname(stack));
      return RET_BUG;
    }
  a = ((NspNode *) A->obj->lock1.port.object_id)->obj->lock.pt;
  b = ((NspNode *) A->obj->lock2.port.object_id)->obj->lock.pt;
  n = X->mn + 2;
  nsp_graphic_invalidate((NspGraphic *) A);
  if ( nsp_matrix_resize(A->obj->poly,n,2) == FAIL) return RET_BUG;
  graph_arc_point(A,0,a);
  for ( i = 0 ; i < X->mn ; i++) 
    {
      pt[0]=X->R[i]; pt[1]=Y->R[i];
      graph_arc_point(A,i+1,pt);
    }
  graph_arc_point(A,n-1,b);
  nsp_graphic_invalidate((NspGraphic *) A);
  return 0;
}

#line 1473 "graph.c"


#line 954 "codegen/graph.override"

/* [x,y]=G.get_bends[k]: the intermediate points of arc k */

static int _wrap_graph_get_bends(void *self,Stack stack, int rhs, int opt, int lhs)
{
  NspArc *A;
  NspMatrix *X,*Y;
  int num,i,n,m;
  CheckRhs(1,1);
  CheckLhs(1,2);
  if ( GetScalarInt(stack,1,&num) == FAIL) return RET_BUG;
  if ((A = graph_get_arc(self,num)) == NULL) 
    {
      Scierror("%s: no such arc\n",NspFname(stack));
      return RET_BUG;
    }
  m = A->obj->poly->m;
  n = Max(m-2,0);
  if ((X = nsp_matrix_create(NVOID,'r',(n > 0) ? 1 : 0,n)) == NULLMAT) return RET_BUG;
  if ((Y = nsp_matrix_create(NVOID,'r',(n > 0) ? 1 : 0,n)) == NULLMAT) return RET_BUG;
  for ( i = 0 ; i < n ; i++) 
    {
      X->R[i] = A->obj->poly->R[i+1];
      Y->R[i] = A->obj->poly->R[i+1+m];
    }
  MoveObj(stack,1,NSP_OBJECT(X));
  MoveObj(stack,2,NSP_OBJECT(Y));
  return Max(lhs,1);
}

#line 1507 "graph.c"


static NspMethods graph_methods[] = {
  {"add_node",(nsp_method *) _wrap_graph_add_node},
  {"add_arc",(nsp_method *) _wrap_graph_add_arc},
  {"new_node",(nsp_method *) _wrap_graph_new_node},
  {"new_arc",(nsp_method *) _wrap_graph_new_arc},
  {"select_and_move",(nsp_method *) _wrap_graph_select_and_move},
  {"hilite_near_pt",(nsp_method *) _wrap_graph_hilite_near_pt},
  {"check_pointer",(nsp_method *) _wrap_graph_check_pointer},
  {"add_control",(nsp_method *) _wrap_graph_add_control},
  {"remove_control",(nsp_method *) _wrap_graph_remove_control},
  {"delete_hilited",(nsp_method *) _wrap_graph_delete_hilited},
  {"get_graph",(nsp_method *) _wrap_graph_get_graph},
  {"set_node",(nsp_method *) _wrap_graph_set_node},
  {"set_arc",(nsp_method *) _wrap_graph_set_arc},
  {"set_selected",(nsp_method *) _wrap_graph_set_selected},
  {"get_values",(nsp_method *) _wrap_graph_get_values},
  {"get_style",(nsp_method *) _wrap_graph_get_style},
  {"set_positions",(nsp_method *) _wrap_graph_set_positions},
  {"set_bends",(nsp_method *) _wrap_graph_set_bends},
  {"get_bends",(nsp_method *) _wrap_graph_get_bends},
  { NULL, NULL}
};

static NspMethods *graph_get_methods(void) { return graph_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static NspObject *_wrap_graph_get_children(void *self,const char *attr)
{
  NspList *ret;
  ret = ((NspGraph *) self)->obj->children;
  return (NspObject *) ret;
}

static NspObject *_wrap_graph_get_obj_children(void *self,const char *attr, int *copy)
{
  NspList *ret;
  *copy = FALSE;
  ret = ((NspList*) ((NspGraph *) self)->obj->children);
  return (NspObject *) ret;
}

static int _wrap_graph_set_children(void *self,const char *attr, NspObject *O)
{
  NspList *children;
  if ( ! IsList(O) ) return FAIL;
  if ((children = (NspList *) nsp_object_copy_and_name(attr,O)) == NULLLIST) return FAIL;
  if (((NspGraph *) self)->obj->children != NULL ) 
    nsp_list_destroy(((NspGraph *) self)->obj->children);
  ((NspGraph *) self)->obj->children= children;
  return OK;
}

static AttrTab graph_attrs[] = {
  { "children", (attr_get_function * )_wrap_graph_get_children, (attr_set_function * )_wrap_graph_set_children, (attr_get_object_function * )_wrap_graph_get_obj_children, (attr_set_object_function * )int_set_object_failed },
  { NULL,NULL,NULL,NULL,NULL },
};


/*-------------------------------------------
 * functions 
 *-------------------------------------------*/
#line 70 "codegen/graph.override"

extern function int_nspgraphic_extract;

int _wrap_nsp_extractelts_graph(Stack stack, int rhs, int opt, int lhs)
{
  return int_nspgraphic_extract(stack,rhs,opt,lhs);
}

#line 1582 "graph.c"


#line 80 "codegen/graph.override"

extern function int_graphic_set_attribute;

int _wrap_nsp_setrowscols_graph(Stack stack, int rhs, int opt, int lhs)
{
  return int_graphic_set_attribute(stack,rhs,opt,lhs);
}

#line 1594 "graph.c"


/*----------------------------------------------------
 * Interface 
 * i.e a set of function which are accessible at nsp level
 *----------------------------------------------------*/

static OpTab Graph_func[]={
  { "extractelts_graph", _wrap_nsp_extractelts_graph},
  { "setrowscols_graph", _wrap_nsp_setrowscols_graph},
  { "graph_create", int_graph_create},
  { NULL, NULL}
};

/* call ith function in the Graph interface */

int Graph_Interf(int i, Stack stack, int rhs, int opt, int lhs)
{
  return ( *(Graph_func[i].fonc))(stack,rhs,opt,lhs);
}

/* used to walk through the interface table 
    (for adding or removing functions) */

void Graph_Interf_Info(int i, char **fname, function ( **f))
{
  *fname = Graph_func[i].name;
  *f = Graph_func[i].fonc;
}
void nsp_initialize_Graph_types(void)
{
  new_type_graph(T_BASE);
}

#line 986 "codegen/graph.override"

/* inserted verbatim at the end */

/* arcs are drawn first, nodes are drawn over them */

static void nsp_draw_graph(BCG *Xgc,NspGraphic *Obj, const GdkRectangle *rect,void *data)
{
  NspGraph *P = (NspGraph *) Obj;
  Cell *C;
  int pass;
  if ( Obj->obj->show == FALSE ) return ;
  for ( pass = 0 ; pass < 2 ; pass++)
    for ( C = P->obj->children->first; C != NULLCELL; C = C->next )
      if ( C->O != NULLOBJ && IsNode(C->O) == (pass == 1) ) 
	{
	  NspGraphic *G= (NspGraphic *) C->O;
	  G->type->draw(Xgc,G,rect,data);
	}
}

static void nsp_translate_graph(NspGraphic *Obj,const double *tr)
{
  Cell *C;
  nsp_graphic_invalidate(Obj);
  for ( C = ((NspGraph *) Obj)->obj->children->first; C != NULLCELL; C = C->next )
    if ( C->O != NULLOBJ ) ((NspGraphic *) C->O)->type->translate((NspGraphic *) C->O,tr);
  nsp_graphic_invalidate(Obj);
}

static void nsp_rotate_graph(NspGraphic *Obj,double *R) {}

static void nsp_scale_graph(NspGraphic *Obj,double *alpha) {}

static int nsp_getbounds_graph(NspGraphic *Obj,double *bounds)
{
  bounds[0]=0; bounds[1]=0; bounds[2]=100; bounds[3]=100;
  return TRUE;
}

static void nsp_graph_link_figure(NspGraphic *G, void *F, void *A)
{
  nsp_graphic_link_figure(G, F, A);
  nsp_list_link_figure(((NspGraph *) G)->obj->children,F,A);
}

static void nsp_graph_unlink_figure(NspGraphic *G, void *F)
{
  nsp_graphic_unlink_figure(G, F);
  nsp_list_unlink_figure(((NspGraph *) G)->obj->children,F);
}

static NspList *nsp_graph_children(NspGraphic *Obj)
{
  return  ((NspGraph *) Obj)->obj->children;
}

/* lock points: only nodes can receive the ends of an arc */

int nsp_graph_select_lock(NspGraph *G,double pt[2], NspObject **O, int *cp, int *lock_c)
{
  Cell *C;
  for ( C = G->obj->children->first; C != NULLCELL; C = C->next )
    if ( C->O != NULLOBJ && IsNode(C->O) ) 
      {
	NspTypeGRint *bf = GR_INT(C->O->basetype->interface);
	if ( bf->lock_near_pt(C->O,pt,cp) == TRUE ) 
	  {
	    *O = C->O;
	    *lock_c = bf->is_lock_connectable(C->O,*cp);
	    return 1;
	  }
      }
  return 0;
}

/* move the ends of the arcs locked to node O */

void nsp_graph_locks_update(NspGraph *G,NspObject *O)
{
  NspTypeGRint *bf = GR_INT(O->basetype->interface);
  int np = bf->get_number_of_ports(O,0), j;
  double pt[2];
  bf->get_lock_pos(O,0,pt);
  for ( j= 0 ; j < np ; j++) 
    {
      gr_port p;
      if ( bf->get_lock_connection(O,0,j,&p)== OK && p.object_id != NULL) 
	{
	  NspObject *A = p.object_id; 
	  nsp_graphic_invalidate((NspGraphic *) A);
	  GR_INT(A->basetype->interface)->set_lock_pos(A,p.lock,pt,FALSE,LD_ANY);
	  nsp_graphic_invalidate((NspGraphic *) A);
	}
    }
}

/* after a load or a full copy, restore the cross references from the
 * addresses saved in the object_sid fields.
 */

static void *graph_get_address(NspList *L,void *old)
{
  Cell *C;
  for ( C = L->first; C != NULLCELL; C = C->next )
    if ( C->O != NULLOBJ ) 
      {
	void *sid = IsNode(C->O) ? ((NspNode *) C->O)->obj->object_sid : ((NspArc *) C->O)->obj->object_sid;
	if ( sid == old ) return C->O;
      }
  return NULL;
}

static void nsp_graph_recompute_pointers(nsp_graph *g)
{
  Cell *C;
  for ( C = g->children->first; C != NULLCELL; C = C->next )
    {
      NspTypeGRint *bf;
      int i,j,n;
      if ( C->O == NULLOBJ ) continue;
      bf = GR_INT(C->O->basetype->interface);
      n = bf->get_number_of_locks(C->O);
      for ( i = 0 ; i < n ; i++) 
	{
	  int np = bf->get_number_of_ports(C->O,i);
	  for ( j= 0 ; j < np ; j++) 
	    {
	      gr_port p;
	      if ( bf->get_lock_connection(C->O,i,j,&p)== OK && p.object_sid != NULL) 
		{
		  p.object_id = graph_get_address(g->children,p.object_sid );
		  p.object_sid = NULL;
		  bf->unset_lock_connection(C->O,i,j);
		  bf->set_lock_connection(C->O,i,j,&p);
		}
	    }
	}
    }
}

#line 1770 "graph.c"
