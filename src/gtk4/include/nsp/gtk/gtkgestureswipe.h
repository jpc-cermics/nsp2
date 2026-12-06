/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkGestureSwipe
#define NSP_INC_NspGtkGestureSwipe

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

/* NspGtkGestureSwipe */

#include <nsp/gtk/gtkgesturesingle.h>

/*
 * NspGtkGestureSwipe inherits from GtkGestureSingle
 * just change some type attributes 
 */

typedef NspGtkGestureSingle NspGtkGestureSwipe ;
typedef NspTypeGtkGestureSingle NspTypeGtkGestureSwipe ;

extern int nsp_type_gtkgestureswipe_id;
extern NspTypeGtkGestureSwipe *nsp_type_gtkgestureswipe;

/* type instances for gtkgesturesingle */

NspTypeGtkGestureSwipe *new_type_gtkgestureswipe(type_mode mode);

/* instance for NspGtkGestureSwipe */

NspGtkGestureSwipe *new_gtkgestureswipe();

/*
 * Object methods redefined for gtkgestureswipe 
 */

#define NULLGTKGESTURESWIPE (NspGtkGestureSwipe*) 0


/* from NspGtkGestureSwipeObj.c */

extern NspGtkGestureSwipe *nsp_gtkgestureswipe_object (NspObject *O);
extern int IsGtkGestureSwipeObj (Stack stack, int i);
extern int IsGtkGestureSwipe(NspObject *O);
extern NspGtkGestureSwipe *GetGtkGestureSwipeCopy (Stack stack, int i);
extern NspGtkGestureSwipe *GetGtkGestureSwipe (Stack stack, int i);

#endif /* NSP_INC_NspGtkGestureSwipe */ 

#ifdef NspGtkGestureSwipe_Private 
static int init_gtkgestureswipe(NspGtkGestureSwipe *o,NspTypeGtkGestureSwipe *type);
static char *nsp_gtkgestureswipe_type_as_string(void);
static char *nsp_gtkgestureswipe_type_short_string(NspObject *v);
static AttrTab gtkgestureswipe_attrs[];
static NspMethods *gtkgestureswipe_get_methods(void);
/* static int int_gtkgestureswipe_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkGestureSwipe_Private */
