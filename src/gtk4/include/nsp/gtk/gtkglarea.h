/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkGLArea
#define NSP_INC_NspGtkGLArea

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

/* NspGtkGLArea */

#include <nsp/gtk/gtkwidget.h>

/*
 * NspGtkGLArea inherits from GtkWidget
 * just change some type attributes 
 */

typedef NspGtkWidget NspGtkGLArea ;
typedef NspTypeGtkWidget NspTypeGtkGLArea ;

extern int nsp_type_gtkglarea_id;
extern NspTypeGtkGLArea *nsp_type_gtkglarea;

/* type instances for gtkwidget */

NspTypeGtkGLArea *new_type_gtkglarea(type_mode mode);

/* instance for NspGtkGLArea */

NspGtkGLArea *new_gtkglarea();

/*
 * Object methods redefined for gtkglarea 
 */

#define NULLGTKGLAREA (NspGtkGLArea*) 0


/* from NspGtkGLAreaObj.c */

extern NspGtkGLArea *nsp_gtkglarea_object (NspObject *O);
extern int IsGtkGLAreaObj (Stack stack, int i);
extern int IsGtkGLArea(NspObject *O);
extern NspGtkGLArea *GetGtkGLAreaCopy (Stack stack, int i);
extern NspGtkGLArea *GetGtkGLArea (Stack stack, int i);

#endif /* NSP_INC_NspGtkGLArea */ 

#ifdef NspGtkGLArea_Private 
static int init_gtkglarea(NspGtkGLArea *o,NspTypeGtkGLArea *type);
static char *nsp_gtkglarea_type_as_string(void);
static char *nsp_gtkglarea_type_short_string(NspObject *v);
static AttrTab gtkglarea_attrs[];
static NspMethods *gtkglarea_get_methods(void);
/* static int int_gtkglarea_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkGLArea_Private */
