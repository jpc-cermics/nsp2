/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkGestureClick
#define NSP_INC_NspGtkGestureClick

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

/* NspGtkGestureClick */

#include <nsp/gtk/gtkgesturesingle.h>

/*
 * NspGtkGestureClick inherits from GtkGestureSingle
 * just change some type attributes 
 */

typedef NspGtkGestureSingle NspGtkGestureClick ;
typedef NspTypeGtkGestureSingle NspTypeGtkGestureClick ;

extern int nsp_type_gtkgestureclick_id;
extern NspTypeGtkGestureClick *nsp_type_gtkgestureclick;

/* type instances for gtkgesturesingle */

NspTypeGtkGestureClick *new_type_gtkgestureclick(type_mode mode);

/* instance for NspGtkGestureClick */

NspGtkGestureClick *new_gtkgestureclick();

/*
 * Object methods redefined for gtkgestureclick 
 */

#define NULLGTKGESTURECLICK (NspGtkGestureClick*) 0


/* from NspGtkGestureClickObj.c */

extern NspGtkGestureClick *nsp_gtkgestureclick_object (NspObject *O);
extern int IsGtkGestureClickObj (Stack stack, int i);
extern int IsGtkGestureClick(NspObject *O);
extern NspGtkGestureClick *GetGtkGestureClickCopy (Stack stack, int i);
extern NspGtkGestureClick *GetGtkGestureClick (Stack stack, int i);

#endif /* NSP_INC_NspGtkGestureClick */ 

#ifdef NspGtkGestureClick_Private 
static int init_gtkgestureclick(NspGtkGestureClick *o,NspTypeGtkGestureClick *type);
static char *nsp_gtkgestureclick_type_as_string(void);
static char *nsp_gtkgestureclick_type_short_string(NspObject *v);
static AttrTab gtkgestureclick_attrs[];
static NspMethods *gtkgestureclick_get_methods(void);
/* static int int_gtkgestureclick_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkGestureClick_Private */
