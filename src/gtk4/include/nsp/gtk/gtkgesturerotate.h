/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkGestureRotate
#define NSP_INC_NspGtkGestureRotate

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

/* NspGtkGestureRotate */

#include <nsp/gtk/gtkgesture.h>

/*
 * NspGtkGestureRotate inherits from GtkGesture
 * just change some type attributes 
 */

typedef NspGtkGesture NspGtkGestureRotate ;
typedef NspTypeGtkGesture NspTypeGtkGestureRotate ;

extern int nsp_type_gtkgesturerotate_id;
extern NspTypeGtkGestureRotate *nsp_type_gtkgesturerotate;

/* type instances for gtkgesture */

NspTypeGtkGestureRotate *new_type_gtkgesturerotate(type_mode mode);

/* instance for NspGtkGestureRotate */

NspGtkGestureRotate *new_gtkgesturerotate();

/*
 * Object methods redefined for gtkgesturerotate 
 */

#define NULLGTKGESTUREROTATE (NspGtkGestureRotate*) 0


/* from NspGtkGestureRotateObj.c */

extern NspGtkGestureRotate *nsp_gtkgesturerotate_object (NspObject *O);
extern int IsGtkGestureRotateObj (Stack stack, int i);
extern int IsGtkGestureRotate(NspObject *O);
extern NspGtkGestureRotate *GetGtkGestureRotateCopy (Stack stack, int i);
extern NspGtkGestureRotate *GetGtkGestureRotate (Stack stack, int i);

#endif /* NSP_INC_NspGtkGestureRotate */ 

#ifdef NspGtkGestureRotate_Private 
static int init_gtkgesturerotate(NspGtkGestureRotate *o,NspTypeGtkGestureRotate *type);
static char *nsp_gtkgesturerotate_type_as_string(void);
static char *nsp_gtkgesturerotate_type_short_string(NspObject *v);
static AttrTab gtkgesturerotate_attrs[];
static NspMethods *gtkgesturerotate_get_methods(void);
/* static int int_gtkgesturerotate_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkGestureRotate_Private */
