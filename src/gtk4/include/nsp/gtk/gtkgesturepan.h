/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkGesturePan
#define NSP_INC_NspGtkGesturePan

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

/* NspGtkGesturePan */

#include <nsp/gtk/gtkgesturedrag.h>

/*
 * NspGtkGesturePan inherits from GtkGestureDrag
 * just change some type attributes 
 */

typedef NspGtkGestureDrag NspGtkGesturePan ;
typedef NspTypeGtkGestureDrag NspTypeGtkGesturePan ;

extern int nsp_type_gtkgesturepan_id;
extern NspTypeGtkGesturePan *nsp_type_gtkgesturepan;

/* type instances for gtkgesturedrag */

NspTypeGtkGesturePan *new_type_gtkgesturepan(type_mode mode);

/* instance for NspGtkGesturePan */

NspGtkGesturePan *new_gtkgesturepan();

/*
 * Object methods redefined for gtkgesturepan 
 */

#define NULLGTKGESTUREPAN (NspGtkGesturePan*) 0


/* from NspGtkGesturePanObj.c */

extern NspGtkGesturePan *nsp_gtkgesturepan_object (NspObject *O);
extern int IsGtkGesturePanObj (Stack stack, int i);
extern int IsGtkGesturePan(NspObject *O);
extern NspGtkGesturePan *GetGtkGesturePanCopy (Stack stack, int i);
extern NspGtkGesturePan *GetGtkGesturePan (Stack stack, int i);

#endif /* NSP_INC_NspGtkGesturePan */ 

#ifdef NspGtkGesturePan_Private 
static int init_gtkgesturepan(NspGtkGesturePan *o,NspTypeGtkGesturePan *type);
static char *nsp_gtkgesturepan_type_as_string(void);
static char *nsp_gtkgesturepan_type_short_string(NspObject *v);
static AttrTab gtkgesturepan_attrs[];
static NspMethods *gtkgesturepan_get_methods(void);
/* static int int_gtkgesturepan_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkGesturePan_Private */
