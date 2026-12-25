/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGraph
#define NSP_INC_NspGraph

/*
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

#line 4 "codegen/graph.override"
/* inserted at the start of include file */
#include <nsp/figure.h>

#line 29 "./graph.h"
/* NspGraph */

#include <nsp/graphic.h>

/*
 * NspGraph inherits from Graphic
 */

typedef struct _NspGraph NspGraph ;
typedef struct _NspTypeGraph NspTypeGraph ;

struct _NspTypeGraph {
  /*< private >*/
  NSP_TYPE_OBJECT__
  /*< public >*/
};

typedef struct _nsp_graph nsp_graph;
struct _nsp_graph {
  NspList* children;
  int ref_count;
};

struct _NspGraph {
  /*< private >*/
  NspGraphic father;
  NspTypeGraph*type;
  /*< public >*/
  nsp_graph *obj;
};

extern int nsp_type_graph_id;
extern NspTypeGraph *nsp_type_graph;

/* type instances for graphic */

NspTypeGraph *new_type_graph(type_mode mode);

/* instance for NspGraph */

NspGraph *new_graph();

/*
 * Object methods redefined for graph 
 */


#define NULLGRAPH (NspGraph*) 0

extern NspGraph *nsp_graph_create(const char *name,NspList* children,NspTypeBase *type);
extern NspGraph *nsp_graph_create_default(const char *name);

/* from NspGraphObj.c */

extern NspGraph *nsp_graph_copy(NspGraph *H);
extern void nsp_graph_destroy(NspGraph *H);
extern int nsp_graph_info(NspGraph *H, int indent,const char *name, int rec_level);
extern int nsp_graph_print(NspGraph *H, int indent,const char *name, int rec_level);
extern int nsp_graph_latex(NspGraph *H, int indent,const char *name, int rec_level);
extern NspGraph *nsp_graph_object (NspObject *O);
extern int IsGraphObj (Stack stack, int i);
extern int IsGraph(NspObject *O);
extern NspGraph *GetGraphCopy (Stack stack, int i);
extern NspGraph *GetGraph (Stack stack, int i);
extern int nsp_graph_create_partial(NspGraph *H);
extern void nsp_graph_destroy_partial(NspGraph *H);
extern NspGraph * nsp_graph_copy_partial(NspGraph *H,NspGraph *self);
extern NspGraph * nsp_graph_full_copy_partial(NspGraph *H,NspGraph *self);
extern NspGraph * nsp_graph_full_copy(NspGraph *self);
extern int nsp_graph_check_values(NspGraph *H);
extern int int_graph_create(Stack stack, int rhs, int opt, int lhs);
extern NspGraph *nsp_graph_xdr_load_partial(XDR *xdrs, NspGraph *M);
extern int nsp_graph_xdr_save(XDR  *xdrs, NspGraph *M);

#line 9 "codegen/graph.override"

/* inserted at the end of public part of include file */
extern int nsp_graph_select_lock(NspGraph *G,double pt[2], NspObject **O, int *cp, int *lock_c);
extern void nsp_graph_locks_update(NspGraph *G,NspObject *O);

#line 110 "./graph.h"
#endif /* NSP_INC_NspGraph */ 

#ifdef NspGraph_Private 
static int init_graph(NspGraph *o,NspTypeGraph *type);
static int nsp_graph_size(NspGraph *Mat, int flag);
static char *nsp_graph_type_as_string(void);
static char *nsp_graph_type_short_string(NspObject *v);
static int nsp_graph_eq(NspGraph *A, NspObject *B);
static int nsp_graph_neq(NspGraph *A, NspObject *B);
static NspGraph *nsp_graph_xdr_load(XDR *xdrs);
static AttrTab graph_attrs[];
static NspMethods *graph_get_methods(void);
/* static int int_graph_create(Stack stack, int rhs, int opt, int lhs);*/ 
static NspGraph *nsp_graph_create_void(const char *name,NspTypeBase *type);
#line 16 "codegen/graph.override"

static void nsp_draw_graph(BCG *Xgc,NspGraphic *Obj, const GdkRectangle *rect,void *data);
static void nsp_translate_graph(NspGraphic *o,const double *tr);
static void nsp_rotate_graph(NspGraphic *o,double *R);
static void nsp_scale_graph(NspGraphic *o,double *alpha);
static int nsp_getbounds_graph(NspGraphic *o,double *bounds);
static void nsp_graph_link_figure(NspGraphic *G, void *F, void *A);
static void nsp_graph_unlink_figure(NspGraphic *G, void *F);
static NspList *nsp_graph_children(NspGraphic *Obj);
static void nsp_graph_recompute_pointers(nsp_graph *g);

#line 137 "./graph.h"
#endif /* NspGraph_Private */

