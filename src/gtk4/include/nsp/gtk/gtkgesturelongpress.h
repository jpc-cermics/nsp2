/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkGestureLongPress
#define NSP_INC_NspGtkGestureLongPress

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

/* NspGtkGestureLongPress */

#include <nsp/gtk/gtkgesturesingle.h>

/*
 * NspGtkGestureLongPress inherits from GtkGestureSingle
 * just change some type attributes 
 */

typedef NspGtkGestureSingle NspGtkGestureLongPress ;
typedef NspTypeGtkGestureSingle NspTypeGtkGestureLongPress ;

extern int nsp_type_gtkgesturelongpress_id;
extern NspTypeGtkGestureLongPress *nsp_type_gtkgesturelongpress;

/* type instances for gtkgesturesingle */

NspTypeGtkGestureLongPress *new_type_gtkgesturelongpress(type_mode mode);

/* instance for NspGtkGestureLongPress */

NspGtkGestureLongPress *new_gtkgesturelongpress();

/*
 * Object methods redefined for gtkgesturelongpress 
 */

#define NULLGTKGESTURELONGPRESS (NspGtkGestureLongPress*) 0


/* from NspGtkGestureLongPressObj.c */

extern NspGtkGestureLongPress *nsp_gtkgesturelongpress_object (NspObject *O);
extern int IsGtkGestureLongPressObj (Stack stack, int i);
extern int IsGtkGestureLongPress(NspObject *O);
extern NspGtkGestureLongPress *GetGtkGestureLongPressCopy (Stack stack, int i);
extern NspGtkGestureLongPress *GetGtkGestureLongPress (Stack stack, int i);

#endif /* NSP_INC_NspGtkGestureLongPress */ 

#ifdef NspGtkGestureLongPress_Private 
static int init_gtkgesturelongpress(NspGtkGestureLongPress *o,NspTypeGtkGestureLongPress *type);
static char *nsp_gtkgesturelongpress_type_as_string(void);
static char *nsp_gtkgesturelongpress_type_short_string(NspObject *v);
static AttrTab gtkgesturelongpress_attrs[];
static NspMethods *gtkgesturelongpress_get_methods(void);
/* static int int_gtkgesturelongpress_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkGestureLongPress_Private */
