/* -*- Mode: C -*- */
#ifndef NSP_INC_NspArc
#define NSP_INC_NspArc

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

#line 4 "codegen/arc.override"
/* inserted at the start of include file */
#include <stdio.h>   /* for file declaration */
#include <nsp/figure.h>
#include "nsp/grint.h" /* interface definition */

/**
 * NspArc:
 * @obj: a #nsp_arc pointer 
 *
 * inherits from #NspObject and implements Grint. 
 * Used for graphic arcs for a C implementation of scicos.
 */

/**
 * grl_lock: 
 *  @port: a #gr_port. 
 *  @pt: position of the lock point in the frame
 *  @ptr: relative position of the lock point in the arc
 *  @type: type of the lock point.
 *
 * used for storing information about lock points of a arc. 
 * 
 */

#include <nsp/link.h> /* for grl_lock */


/**
 * nsp_arc: 
 * @frame: a arc must be in a frame to be drawn 
 * @object_sid: 
 * @r: the arc enclosing rectangle 
 * @color: color of the arc
 * @thickness: thickness of the enclosing rectangle 
 * @background: color of the background
 * @n_locks:  number of lock points 
 * @locks: array of lock points 
 * @hilited: is arc hilited 
 * @show: is arc to be visible 
 * @ref_count: a reference counter.
 *
 * used for storing information for a graphic arc.
 */


#line 71 "./arc.h"
/* NspArc */

#include <nsp/graphic.h>

/*
 * NspArc inherits from Graphic
 */

typedef struct _NspArc NspArc ;
typedef struct _NspTypeArc NspTypeArc ;

struct _NspTypeArc {
  /*< private >*/
  NSP_TYPE_OBJECT__
  /*< public >*/
};

typedef struct _nsp_arc nsp_arc;
struct _nsp_arc {
  void* object_sid;
  int color;
  int thickness;
  int background;
  NspMatrix* poly;
  NspMatrix* val;
  grl_lock lock1;
  grl_lock lock2;
  int ref_count;
};

struct _NspArc {
  /*< private >*/
  NspGraphic father;
  NspTypeArc*type;
  /*< public >*/
  nsp_arc *obj;
};

extern int nsp_type_arc_id;
extern NspTypeArc *nsp_type_arc;

/* type instances for graphic */

NspTypeArc *new_type_arc(type_mode mode);

/* instance for NspArc */

NspArc *new_arc();

/*
 * Object methods redefined for arc 
 */


#define NULLARC (NspArc*) 0

extern NspArc *nsp_arc_create(const char *name,void* object_sid,int color,int thickness,int background,NspMatrix* poly,NspMatrix* val,grl_lock lock1,grl_lock lock2,NspTypeBase *type);
extern NspArc *nsp_arc_create_default(const char *name);

/* from NspArcObj.c */

extern NspArc *nsp_arc_copy(NspArc *H);
extern void nsp_arc_destroy(NspArc *H);
extern int nsp_arc_info(NspArc *H, int indent,const char *name, int rec_level);
extern int nsp_arc_print(NspArc *H, int indent,const char *name, int rec_level);
extern int nsp_arc_latex(NspArc *H, int indent,const char *name, int rec_level);
extern NspArc *nsp_arc_object (NspObject *O);
extern int IsArcObj (Stack stack, int i);
extern int IsArc(NspObject *O);
extern NspArc *GetArcCopy (Stack stack, int i);
extern NspArc *GetArc (Stack stack, int i);
extern int nsp_arc_create_partial(NspArc *H);
extern void nsp_arc_destroy_partial(NspArc *H);
extern NspArc * nsp_arc_copy_partial(NspArc *H,NspArc *self);
extern NspArc * nsp_arc_full_copy_partial(NspArc *H,NspArc *self);
extern NspArc * nsp_arc_full_copy(NspArc *self);
extern int nsp_arc_check_values(NspArc *H);
extern int int_arc_create(Stack stack, int rhs, int opt, int lhs);
extern NspArc *nsp_arc_xdr_load_partial(XDR *xdrs, NspArc *M);
extern int nsp_arc_xdr_save(XDR  *xdrs, NspArc *M);

#line 51 "codegen/arc.override"

/* inserted at the end of public part of include file */
extern void arc_move_control (void *F,NspArc *B, const double pt[2], int cp,double ptc[2]);
extern int arc_add_control(NspArc *L,const double pt[2]);
extern int arc_remove_control(NspArc *L,const double pt[2]);
extern NspArc *arc_create_n(const char *name,int n,int color,int thickness);

#line 161 "./arc.h"
#endif /* NSP_INC_NspArc */ 

#ifdef NspArc_Private 
static int init_arc(NspArc *o,NspTypeArc *type);
static int nsp_arc_size(NspArc *Mat, int flag);
static char *nsp_arc_type_as_string(void);
static char *nsp_arc_type_short_string(NspObject *v);
static int nsp_arc_eq(NspArc *A, NspObject *B);
static int nsp_arc_neq(NspArc *A, NspObject *B);
static NspArc *nsp_arc_xdr_load(XDR *xdrs);
static AttrTab arc_attrs[];
static NspMethods *arc_get_methods(void);
/* static int int_arc_create(Stack stack, int rhs, int opt, int lhs);*/ 
static NspArc *nsp_arc_create_void(const char *name,NspTypeBase *type);
#line 60 "codegen/arc.override"

static double lock_size=1; /*  XXX a factoriser quelque part ... */ 
static int lock_color=10;
static int arc_halo_color=4; /* cyan */

/* set of method for parent class graphic  */
static void nsp_draw_arc(BCG *Xgc,NspGraphic *Obj, const GdkRectangle *rect,void *data);
static void nsp_draw_arc_arrow(BCG *Xgc,NspArc *L);
static void nsp_draw_arc_values(BCG *Xgc,NspArc *L);
static void nsp_translate_arc(NspGraphic *o,const double *tr);
static void nsp_rotate_arc(NspGraphic *o,double *R);
static void nsp_scale_arc(NspGraphic *o,double *alpha);
static int nsp_getbounds_arc(NspGraphic *o,double *bounds);

/* set of methods for implementing Grint */
static int arc_get_hilited (NspArc *B); 
static void arc_set_hilited (NspArc *B, int val); 
static int arc_get_show (NspArc *B); 
static void arc_set_show (NspArc *B, int val); 
static int arc_set_pos (NspArc *R, const double pt[2]); 
static void arc_get_pos (NspArc *R, double pt[2]); 
static void arc_resize (NspArc *R, const double size[2]); 
static void arc_update_locks (NspArc *R); 
static int arc_contains_pt (const NspArc *B, const double pt[2]); 
static int arc_control_near_pt (const NspArc *B, const double pt[2], int *cp); 
static int arc_lock_near_pt (const NspArc *B,const double pt[2], int *cp); 
static void arc_move_control_init( NspArc *B,int cp,double ptc[2]);

static int arc_get_number_of_locks(const NspArc *B) ;
static int arc_get_number_of_ports(const NspArc *B,int lp) ;
static int arc_get_lock_connection(const NspArc *B,int i,int port, gr_port *p );
static void arc_get_lock_pos(const NspArc *B,int i,double pt[]);
static lock_dir arc_get_lock_dir(const NspArc *B,int i);

static int arc_set_lock_connection(NspArc *B,int i,int prt,const gr_port *p);
static void arc_unset_lock_connection(NspArc *B,int i,int port);
static int arc_is_lock_connectable(NspArc *B,int i);
static int arc_is_lock_connected(NspArc *B,int i);
static void arc_set_lock_pos(NspArc *B, int i,const double pt[],int keep_angle,lock_dir dir);
static void arc_unlock( NspArc *B,int lp) ;

/* requested for grl_lock */

static void nsp_destroy_grl_lock(grl_lock *locks,NspArc *H);
static int nsp_save_grl_lock(XDR *xdrs,grl_lock *locks,NspArc *M);
static int nsp_load_grl_lock(XDR *xdrs,grl_lock *locks,NspArc *M);
static int nsp_print_grl_lock(int indent,grl_lock *locks,NspArc *M);
static int nsp_check_grl_lock(grl_lock *locks,NspArc *M);
static int nsp_eq_grl_lock(grl_lock *lock1,grl_lock *lock2);
static void nsp_init_grl_lock(grl_lock *locks);
static int  nsp_grl_lock_full_copy(NspArc *C,grl_lock *Cl,NspArc *L);

#line 229 "./arc.h"
#endif /* NspArc_Private */

