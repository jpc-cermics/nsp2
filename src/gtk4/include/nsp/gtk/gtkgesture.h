/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkGesture
#define NSP_INC_NspGtkGesture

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

/* NspGtkGesture */

#include <nsp/gtk/gtkeventcontroller.h>

/*
 * NspGtkGesture inherits from GtkEventController
 * just change some type attributes 
 */

typedef NspGtkEventController NspGtkGesture ;
typedef NspTypeGtkEventController NspTypeGtkGesture ;

extern int nsp_type_gtkgesture_id;
extern NspTypeGtkGesture *nsp_type_gtkgesture;

/* type instances for gtkeventcontroller */

NspTypeGtkGesture *new_type_gtkgesture(type_mode mode);

/* instance for NspGtkGesture */

NspGtkGesture *new_gtkgesture();

/*
 * Object methods redefined for gtkgesture 
 */

#define NULLGTKGESTURE (NspGtkGesture*) 0


/* from NspGtkGestureObj.c */

extern NspGtkGesture *nsp_gtkgesture_object (NspObject *O);
extern int IsGtkGestureObj (Stack stack, int i);
extern int IsGtkGesture(NspObject *O);
extern NspGtkGesture *GetGtkGestureCopy (Stack stack, int i);
extern NspGtkGesture *GetGtkGesture (Stack stack, int i);

#endif /* NSP_INC_NspGtkGesture */ 

#ifdef NspGtkGesture_Private 
static int init_gtkgesture(NspGtkGesture *o,NspTypeGtkGesture *type);
static char *nsp_gtkgesture_type_as_string(void);
static char *nsp_gtkgesture_type_short_string(NspObject *v);
static AttrTab gtkgesture_attrs[];
static NspMethods *gtkgesture_get_methods(void);
/* static int int_gtkgesture_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkGesture_Private */
