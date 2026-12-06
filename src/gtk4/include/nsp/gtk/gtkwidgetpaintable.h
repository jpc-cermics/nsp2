/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkWidgetPaintable
#define NSP_INC_NspGtkWidgetPaintable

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

/* NspGtkWidgetPaintable */

#include <nsp/gtk/gobject.h>

/*
 * NspGtkWidgetPaintable inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGtkWidgetPaintable ;
typedef NspTypeGObject NspTypeGtkWidgetPaintable ;

extern int nsp_type_gtkwidgetpaintable_id;
extern NspTypeGtkWidgetPaintable *nsp_type_gtkwidgetpaintable;

/* type instances for gobject */

NspTypeGtkWidgetPaintable *new_type_gtkwidgetpaintable(type_mode mode);

/* instance for NspGtkWidgetPaintable */

NspGtkWidgetPaintable *new_gtkwidgetpaintable();

/*
 * Object methods redefined for gtkwidgetpaintable 
 */

#define NULLGTKWIDGETPAINTABLE (NspGtkWidgetPaintable*) 0


/* from NspGtkWidgetPaintableObj.c */

extern NspGtkWidgetPaintable *nsp_gtkwidgetpaintable_object (NspObject *O);
extern int IsGtkWidgetPaintableObj (Stack stack, int i);
extern int IsGtkWidgetPaintable(NspObject *O);
extern NspGtkWidgetPaintable *GetGtkWidgetPaintableCopy (Stack stack, int i);
extern NspGtkWidgetPaintable *GetGtkWidgetPaintable (Stack stack, int i);

#endif /* NSP_INC_NspGtkWidgetPaintable */ 

#ifdef NspGtkWidgetPaintable_Private 
static int init_gtkwidgetpaintable(NspGtkWidgetPaintable *o,NspTypeGtkWidgetPaintable *type);
static char *nsp_gtkwidgetpaintable_type_as_string(void);
static char *nsp_gtkwidgetpaintable_type_short_string(NspObject *v);
static AttrTab gtkwidgetpaintable_attrs[];
static NspMethods *gtkwidgetpaintable_get_methods(void);
/* static int int_gtkwidgetpaintable_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkWidgetPaintable_Private */
