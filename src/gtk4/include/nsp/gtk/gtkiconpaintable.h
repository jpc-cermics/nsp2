/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkIconPaintable
#define NSP_INC_NspGtkIconPaintable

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

/* NspGtkIconPaintable */

#include <nsp/gtk/gobject.h>

/*
 * NspGtkIconPaintable inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGtkIconPaintable ;
typedef NspTypeGObject NspTypeGtkIconPaintable ;

extern int nsp_type_gtkiconpaintable_id;
extern NspTypeGtkIconPaintable *nsp_type_gtkiconpaintable;

/* type instances for gobject */

NspTypeGtkIconPaintable *new_type_gtkiconpaintable(type_mode mode);

/* instance for NspGtkIconPaintable */

NspGtkIconPaintable *new_gtkiconpaintable();

/*
 * Object methods redefined for gtkiconpaintable 
 */

#define NULLGTKICONPAINTABLE (NspGtkIconPaintable*) 0


/* from NspGtkIconPaintableObj.c */

extern NspGtkIconPaintable *nsp_gtkiconpaintable_object (NspObject *O);
extern int IsGtkIconPaintableObj (Stack stack, int i);
extern int IsGtkIconPaintable(NspObject *O);
extern NspGtkIconPaintable *GetGtkIconPaintableCopy (Stack stack, int i);
extern NspGtkIconPaintable *GetGtkIconPaintable (Stack stack, int i);

#endif /* NSP_INC_NspGtkIconPaintable */ 

#ifdef NspGtkIconPaintable_Private 
static int init_gtkiconpaintable(NspGtkIconPaintable *o,NspTypeGtkIconPaintable *type);
static char *nsp_gtkiconpaintable_type_as_string(void);
static char *nsp_gtkiconpaintable_type_short_string(NspObject *v);
static AttrTab gtkiconpaintable_attrs[];
static NspMethods *gtkiconpaintable_get_methods(void);
/* static int int_gtkiconpaintable_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkIconPaintable_Private */
