/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkGestureZoom
#define NSP_INC_NspGtkGestureZoom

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

/* NspGtkGestureZoom */

#include <nsp/gtk/gtkgesture.h>

/*
 * NspGtkGestureZoom inherits from GtkGesture
 * just change some type attributes 
 */

typedef NspGtkGesture NspGtkGestureZoom ;
typedef NspTypeGtkGesture NspTypeGtkGestureZoom ;

extern int nsp_type_gtkgesturezoom_id;
extern NspTypeGtkGestureZoom *nsp_type_gtkgesturezoom;

/* type instances for gtkgesture */

NspTypeGtkGestureZoom *new_type_gtkgesturezoom(type_mode mode);

/* instance for NspGtkGestureZoom */

NspGtkGestureZoom *new_gtkgesturezoom();

/*
 * Object methods redefined for gtkgesturezoom 
 */

#define NULLGTKGESTUREZOOM (NspGtkGestureZoom*) 0


/* from NspGtkGestureZoomObj.c */

extern NspGtkGestureZoom *nsp_gtkgesturezoom_object (NspObject *O);
extern int IsGtkGestureZoomObj (Stack stack, int i);
extern int IsGtkGestureZoom(NspObject *O);
extern NspGtkGestureZoom *GetGtkGestureZoomCopy (Stack stack, int i);
extern NspGtkGestureZoom *GetGtkGestureZoom (Stack stack, int i);

#endif /* NSP_INC_NspGtkGestureZoom */ 

#ifdef NspGtkGestureZoom_Private 
static int init_gtkgesturezoom(NspGtkGestureZoom *o,NspTypeGtkGestureZoom *type);
static char *nsp_gtkgesturezoom_type_as_string(void);
static char *nsp_gtkgesturezoom_type_short_string(NspObject *v);
static AttrTab gtkgesturezoom_attrs[];
static NspMethods *gtkgesturezoom_get_methods(void);
/* static int int_gtkgesturezoom_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkGestureZoom_Private */
