/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkGestureStylus
#define NSP_INC_NspGtkGestureStylus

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

/* NspGtkGestureStylus */

#include <nsp/gtk/gtkgesturesingle.h>

/*
 * NspGtkGestureStylus inherits from GtkGestureSingle
 * just change some type attributes 
 */

typedef NspGtkGestureSingle NspGtkGestureStylus ;
typedef NspTypeGtkGestureSingle NspTypeGtkGestureStylus ;

extern int nsp_type_gtkgesturestylus_id;
extern NspTypeGtkGestureStylus *nsp_type_gtkgesturestylus;

/* type instances for gtkgesturesingle */

NspTypeGtkGestureStylus *new_type_gtkgesturestylus(type_mode mode);

/* instance for NspGtkGestureStylus */

NspGtkGestureStylus *new_gtkgesturestylus();

/*
 * Object methods redefined for gtkgesturestylus 
 */

#define NULLGTKGESTURESTYLUS (NspGtkGestureStylus*) 0


/* from NspGtkGestureStylusObj.c */

extern NspGtkGestureStylus *nsp_gtkgesturestylus_object (NspObject *O);
extern int IsGtkGestureStylusObj (Stack stack, int i);
extern int IsGtkGestureStylus(NspObject *O);
extern NspGtkGestureStylus *GetGtkGestureStylusCopy (Stack stack, int i);
extern NspGtkGestureStylus *GetGtkGestureStylus (Stack stack, int i);

#endif /* NSP_INC_NspGtkGestureStylus */ 

#ifdef NspGtkGestureStylus_Private 
static int init_gtkgesturestylus(NspGtkGestureStylus *o,NspTypeGtkGestureStylus *type);
static char *nsp_gtkgesturestylus_type_as_string(void);
static char *nsp_gtkgesturestylus_type_short_string(NspObject *v);
static AttrTab gtkgesturestylus_attrs[];
static NspMethods *gtkgesturestylus_get_methods(void);
/* static int int_gtkgesturestylus_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkGestureStylus_Private */
