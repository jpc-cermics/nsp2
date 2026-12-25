/* -*- Mode: C -*- */
#ifndef NSP_INC_NspNode
#define NSP_INC_NspNode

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

#line 4 "codegen/node.override"
/* inserted at the start of include file */
#include <stdio.h>   /* for file declaration */
#include <nsp/figure.h>
#include "nsp/grint.h" /* interface definition */

/**
 * NspNode:
 * @obj: pointer to a #nsp_node
 *
 * NspNode inherits from NspObject 
 * and implements GRint. It is used for 
 * multiple link connections. A node 
 * has just one lock point where many links can be locked 
 */

#include <nsp/connector.h> /* for gr_lock */




#line 46 "./node.h"
/* NspNode */

#include <nsp/graphic.h>

/*
 * NspNode inherits from Graphic
 */

typedef struct _NspNode NspNode ;
typedef struct _NspTypeNode NspTypeNode ;

struct _NspTypeNode {
  /*< private >*/
  NSP_TYPE_OBJECT__
  /*< public >*/
};

typedef struct _nsp_node nsp_node;
struct _nsp_node {
  void* object_sid;
  double r[4];
  int color;
  int thickness;
  int background;
  int num;
  NspMatrix* val;
  gr_lock lock;
  int ref_count;
};

struct _NspNode {
  /*< private >*/
  NspGraphic father;
  NspTypeNode*type;
  /*< public >*/
  nsp_node *obj;
};

extern int nsp_type_node_id;
extern NspTypeNode *nsp_type_node;

/* type instances for graphic */

NspTypeNode *new_type_node(type_mode mode);

/* instance for NspNode */

NspNode *new_node();

/*
 * Object methods redefined for node 
 */


#define NULLNODE (NspNode*) 0

extern NspNode *nsp_node_create(const char *name,void* object_sid,double* r,int color,int thickness,int background,int num,NspMatrix* val,gr_lock lock,NspTypeBase *type);
extern NspNode *nsp_node_create_default(const char *name);

/* from NspNodeObj.c */

extern NspNode *nsp_node_copy(NspNode *H);
extern void nsp_node_destroy(NspNode *H);
extern int nsp_node_info(NspNode *H, int indent,const char *name, int rec_level);
extern int nsp_node_print(NspNode *H, int indent,const char *name, int rec_level);
extern int nsp_node_latex(NspNode *H, int indent,const char *name, int rec_level);
extern NspNode *nsp_node_object (NspObject *O);
extern int IsNodeObj (Stack stack, int i);
extern int IsNode(NspObject *O);
extern NspNode *GetNodeCopy (Stack stack, int i);
extern NspNode *GetNode (Stack stack, int i);
extern int nsp_node_create_partial(NspNode *H);
extern void nsp_node_destroy_partial(NspNode *H);
extern NspNode * nsp_node_copy_partial(NspNode *H,NspNode *self);
extern NspNode * nsp_node_full_copy_partial(NspNode *H,NspNode *self);
extern NspNode * nsp_node_full_copy(NspNode *self);
extern int nsp_node_check_values(NspNode *H);
extern int int_node_create(Stack stack, int rhs, int opt, int lhs);
extern NspNode *nsp_node_xdr_load_partial(XDR *xdrs, NspNode *M);
extern int nsp_node_xdr_save(XDR  *xdrs, NspNode *M);

#line 26 "codegen/node.override"

/* inserted at the end of public part of include file */

#line 132 "./node.h"
#endif /* NSP_INC_NspNode */ 

#ifdef NspNode_Private 
static int init_node(NspNode *o,NspTypeNode *type);
static int nsp_node_size(NspNode *Mat, int flag);
static char *nsp_node_type_as_string(void);
static char *nsp_node_type_short_string(NspObject *v);
static int nsp_node_eq(NspNode *A, NspObject *B);
static int nsp_node_neq(NspNode *A, NspObject *B);
static NspNode *nsp_node_xdr_load(XDR *xdrs);
static AttrTab node_attrs[];
static NspMethods *node_get_methods(void);
/* static int int_node_create(Stack stack, int rhs, int opt, int lhs);*/ 
static NspNode *nsp_node_create_void(const char *name,NspTypeBase *type);
#line 31 "codegen/node.override"

static double lock_size=1; /*  XXX a factoriser quelque part ... */ 
static int hilited_color=5;

/* set of method for parent class graphic  */
static void nsp_draw_node(BCG *Xgc,NspGraphic *Obj, const GdkRectangle *rect,void *data);
static void nsp_translate_node(NspGraphic *o,const double *tr);
static void nsp_rotate_node(NspGraphic *o,double *R);
static void nsp_scale_node(NspGraphic *o,double *alpha);
static int nsp_getbounds_node(NspGraphic *o,double *bounds);

/* set of methods for implementing Grint */
static int node_get_hilited (NspNode *B); 
static void node_set_hilited (NspNode *B, int val); 
static int node_get_show (NspNode *B); 
static void node_set_show (NspNode *B, int val); 
static int node_set_pos (NspNode *R, const double pt[2]); 
static void node_get_pos (NspNode *R, double pt[2]); 
static void node_resize (NspNode *R, const double size[2]); 
static void node_update_locks (NspNode *R); 
static int node_contains_pt (const NspNode *B, const double pt[2]); 
static int node_control_near_pt (const NspNode *B, const double pt[2], int *cp); 
static int node_lock_near_pt (const NspNode *B, double pt[2], int *cp); 
static void node_move_control_init( NspNode *B,int cp,double ptc[2]);
static void node_move_control (void *F,NspNode *B, const double pt[2], int cp,double ptc[2]); 

static int node_get_number_of_locks(const NspNode *B) ;
static int node_get_number_of_ports(const NspNode *B,int lp) ;
static int node_get_lock_connection(const NspNode *B,int i,int port, gr_port *p );
static void node_get_lock_pos(const NspNode *B,int i,double pt[]);
static lock_dir node_get_lock_dir(const NspNode *B,int i);

static int node_set_lock_connection(NspNode *B,int i,int prt,const gr_port *p);
static void node_unset_lock_connection(NspNode *B,int i,int port);
static int node_is_lock_connectable(NspNode *B,int i);
static int node_is_lock_connected(const NspNode *B,int i);
static void node_set_lock_pos(NspNode *B, int i,const double pt[],int keep_angle,lock_dir dir);
static void node_unlock( NspNode *B,int lp) ;

/* requested for grl_lock */

static void nsp_destroy_gr_lock(gr_lock *locks,NspNode *H);
static int nsp_save_gr_lock(XDR *xdrs,gr_lock *locks,NspNode *M);
static int nsp_load_gr_lock(XDR *xdrs,gr_lock *locks,NspNode *M);
static int nsp_print_gr_lock(int indent,gr_lock *locks,NspNode *M);
static int nsp_check_gr_lock(gr_lock *locks,NspNode *M);
static int nsp_eq_gr_lock(gr_lock *lock1,gr_lock *lock2);
static void nsp_init_gr_lock(gr_lock *locks);
static int nsp_gr_lock_full_copy(NspNode *C,gr_lock *lock_c,NspNode *M);

#line 198 "./node.h"
#endif /* NspNode_Private */

