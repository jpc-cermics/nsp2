/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGdkDragSurface
#define NSP_INC_NspGdkDragSurface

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

/* NspGdkDragSurface */

#include <nsp/gtk/gobject.h>

/*
 * NspGdkDragSurface inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGdkDragSurface ;
typedef NspTypeGObject NspTypeGdkDragSurface ;

extern int nsp_type_gdkdragsurface_id;
extern NspTypeGdkDragSurface *nsp_type_gdkdragsurface;

/* type instances for gobject */

NspTypeGdkDragSurface *new_type_gdkdragsurface(type_mode mode);

/* instance for NspGdkDragSurface */

NspGdkDragSurface *new_gdkdragsurface();

/*
 * Object methods redefined for gdkdragsurface 
 */

#define NULLGDKDRAGSURFACE (NspGdkDragSurface*) 0


/* from NspGdkDragSurfaceObj.c */

extern NspGdkDragSurface *nsp_gdkdragsurface_object (NspObject *O);
extern int IsGdkDragSurfaceObj (Stack stack, int i);
extern int IsGdkDragSurface(NspObject *O);
extern NspGdkDragSurface *GetGdkDragSurfaceCopy (Stack stack, int i);
extern NspGdkDragSurface *GetGdkDragSurface (Stack stack, int i);

#endif /* NSP_INC_NspGdkDragSurface */ 

#ifdef NspGdkDragSurface_Private 
static int init_gdkdragsurface(NspGdkDragSurface *o,NspTypeGdkDragSurface *type);
static char *nsp_gdkdragsurface_type_as_string(void);
static char *nsp_gdkdragsurface_type_short_string(NspObject *v);
static AttrTab gdkdragsurface_attrs[];
static NspMethods *gdkdragsurface_get_methods(void);
/* static int int_gdkdragsurface_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGdkDragSurface_Private */
