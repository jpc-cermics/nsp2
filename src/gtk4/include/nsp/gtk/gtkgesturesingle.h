/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkGestureSingle
#define NSP_INC_NspGtkGestureSingle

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

/* NspGtkGestureSingle */

#include <nsp/gtk/gtkgesture.h>

/*
 * NspGtkGestureSingle inherits from GtkGesture
 * just change some type attributes 
 */

typedef NspGtkGesture NspGtkGestureSingle ;
typedef NspTypeGtkGesture NspTypeGtkGestureSingle ;

extern int nsp_type_gtkgesturesingle_id;
extern NspTypeGtkGestureSingle *nsp_type_gtkgesturesingle;

/* type instances for gtkgesture */

NspTypeGtkGestureSingle *new_type_gtkgesturesingle(type_mode mode);

/* instance for NspGtkGestureSingle */

NspGtkGestureSingle *new_gtkgesturesingle();

/*
 * Object methods redefined for gtkgesturesingle 
 */

#define NULLGTKGESTURESINGLE (NspGtkGestureSingle*) 0


/* from NspGtkGestureSingleObj.c */

extern NspGtkGestureSingle *nsp_gtkgesturesingle_object (NspObject *O);
extern int IsGtkGestureSingleObj (Stack stack, int i);
extern int IsGtkGestureSingle(NspObject *O);
extern NspGtkGestureSingle *GetGtkGestureSingleCopy (Stack stack, int i);
extern NspGtkGestureSingle *GetGtkGestureSingle (Stack stack, int i);

#endif /* NSP_INC_NspGtkGestureSingle */ 

#ifdef NspGtkGestureSingle_Private 
static int init_gtkgesturesingle(NspGtkGestureSingle *o,NspTypeGtkGestureSingle *type);
static char *nsp_gtkgesturesingle_type_as_string(void);
static char *nsp_gtkgesturesingle_type_short_string(NspObject *v);
static AttrTab gtkgesturesingle_attrs[];
static NspMethods *gtkgesturesingle_get_methods(void);
/* static int int_gtkgesturesingle_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkGestureSingle_Private */
