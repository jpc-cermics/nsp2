/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkDragSource
#define NSP_INC_NspGtkDragSource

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

/* NspGtkDragSource */

#include <nsp/gtk/gtkgesturesingle.h>

/*
 * NspGtkDragSource inherits from GtkGestureSingle
 * just change some type attributes 
 */

typedef NspGtkGestureSingle NspGtkDragSource ;
typedef NspTypeGtkGestureSingle NspTypeGtkDragSource ;

extern int nsp_type_gtkdragsource_id;
extern NspTypeGtkDragSource *nsp_type_gtkdragsource;

/* type instances for gtkgesturesingle */

NspTypeGtkDragSource *new_type_gtkdragsource(type_mode mode);

/* instance for NspGtkDragSource */

NspGtkDragSource *new_gtkdragsource();

/*
 * Object methods redefined for gtkdragsource 
 */

#define NULLGTKDRAGSOURCE (NspGtkDragSource*) 0


/* from NspGtkDragSourceObj.c */

extern NspGtkDragSource *nsp_gtkdragsource_object (NspObject *O);
extern int IsGtkDragSourceObj (Stack stack, int i);
extern int IsGtkDragSource(NspObject *O);
extern NspGtkDragSource *GetGtkDragSourceCopy (Stack stack, int i);
extern NspGtkDragSource *GetGtkDragSource (Stack stack, int i);

#endif /* NSP_INC_NspGtkDragSource */ 

#ifdef NspGtkDragSource_Private 
static int init_gtkdragsource(NspGtkDragSource *o,NspTypeGtkDragSource *type);
static char *nsp_gtkdragsource_type_as_string(void);
static char *nsp_gtkdragsource_type_short_string(NspObject *v);
static AttrTab gtkdragsource_attrs[];
static NspMethods *gtkdragsource_get_methods(void);
/* static int int_gtkdragsource_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkDragSource_Private */
