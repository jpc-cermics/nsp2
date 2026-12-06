/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkGestureDrag
#define NSP_INC_NspGtkGestureDrag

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

/* NspGtkGestureDrag */

#include <nsp/gtk/gtkgesturesingle.h>

/*
 * NspGtkGestureDrag inherits from GtkGestureSingle
 * just change some type attributes 
 */

typedef NspGtkGestureSingle NspGtkGestureDrag ;
typedef NspTypeGtkGestureSingle NspTypeGtkGestureDrag ;

extern int nsp_type_gtkgesturedrag_id;
extern NspTypeGtkGestureDrag *nsp_type_gtkgesturedrag;

/* type instances for gtkgesturesingle */

NspTypeGtkGestureDrag *new_type_gtkgesturedrag(type_mode mode);

/* instance for NspGtkGestureDrag */

NspGtkGestureDrag *new_gtkgesturedrag();

/*
 * Object methods redefined for gtkgesturedrag 
 */

#define NULLGTKGESTUREDRAG (NspGtkGestureDrag*) 0


/* from NspGtkGestureDragObj.c */

extern NspGtkGestureDrag *nsp_gtkgesturedrag_object (NspObject *O);
extern int IsGtkGestureDragObj (Stack stack, int i);
extern int IsGtkGestureDrag(NspObject *O);
extern NspGtkGestureDrag *GetGtkGestureDragCopy (Stack stack, int i);
extern NspGtkGestureDrag *GetGtkGestureDrag (Stack stack, int i);

#endif /* NSP_INC_NspGtkGestureDrag */ 

#ifdef NspGtkGestureDrag_Private 
static int init_gtkgesturedrag(NspGtkGestureDrag *o,NspTypeGtkGestureDrag *type);
static char *nsp_gtkgesturedrag_type_as_string(void);
static char *nsp_gtkgesturedrag_type_short_string(NspObject *v);
static AttrTab gtkgesturedrag_attrs[];
static NspMethods *gtkgesturedrag_get_methods(void);
/* static int int_gtkgesturedrag_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkGestureDrag_Private */
