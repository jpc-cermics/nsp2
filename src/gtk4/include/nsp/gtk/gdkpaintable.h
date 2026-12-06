/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGdkPaintable
#define NSP_INC_NspGdkPaintable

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

/* NspGdkPaintable */

#include <nsp/gtk/gobject.h>

/*
 * NspGdkPaintable inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGdkPaintable ;
typedef NspTypeGObject NspTypeGdkPaintable ;

extern int nsp_type_gdkpaintable_id;
extern NspTypeGdkPaintable *nsp_type_gdkpaintable;

/* type instances for gobject */

NspTypeGdkPaintable *new_type_gdkpaintable(type_mode mode);

/* instance for NspGdkPaintable */

NspGdkPaintable *new_gdkpaintable();

/*
 * Object methods redefined for gdkpaintable 
 */

#define NULLGDKPAINTABLE (NspGdkPaintable*) 0


/* from NspGdkPaintableObj.c */

extern NspGdkPaintable *nsp_gdkpaintable_object (NspObject *O);
extern int IsGdkPaintableObj (Stack stack, int i);
extern int IsGdkPaintable(NspObject *O);
extern NspGdkPaintable *GetGdkPaintableCopy (Stack stack, int i);
extern NspGdkPaintable *GetGdkPaintable (Stack stack, int i);

#endif /* NSP_INC_NspGdkPaintable */ 

#ifdef NspGdkPaintable_Private 
static int init_gdkpaintable(NspGdkPaintable *o,NspTypeGdkPaintable *type);
static char *nsp_gdkpaintable_type_as_string(void);
static char *nsp_gdkpaintable_type_short_string(NspObject *v);
static AttrTab gdkpaintable_attrs[];
static NspMethods *gdkpaintable_get_methods(void);
/* static int int_gdkpaintable_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGdkPaintable_Private */
