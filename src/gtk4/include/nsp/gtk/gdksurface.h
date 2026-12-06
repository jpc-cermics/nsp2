/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGdkSurface
#define NSP_INC_NspGdkSurface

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

/* NspGdkSurface */

#include <nsp/gtk/gobject.h>

/*
 * NspGdkSurface inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGdkSurface ;
typedef NspTypeGObject NspTypeGdkSurface ;

extern int nsp_type_gdksurface_id;
extern NspTypeGdkSurface *nsp_type_gdksurface;

/* type instances for gobject */

NspTypeGdkSurface *new_type_gdksurface(type_mode mode);

/* instance for NspGdkSurface */

NspGdkSurface *new_gdksurface();

/*
 * Object methods redefined for gdksurface 
 */

#define NULLGDKSURFACE (NspGdkSurface*) 0


/* from NspGdkSurfaceObj.c */

extern NspGdkSurface *nsp_gdksurface_object (NspObject *O);
extern int IsGdkSurfaceObj (Stack stack, int i);
extern int IsGdkSurface(NspObject *O);
extern NspGdkSurface *GetGdkSurfaceCopy (Stack stack, int i);
extern NspGdkSurface *GetGdkSurface (Stack stack, int i);

#endif /* NSP_INC_NspGdkSurface */ 

#ifdef NspGdkSurface_Private 
static int init_gdksurface(NspGdkSurface *o,NspTypeGdkSurface *type);
static char *nsp_gdksurface_type_as_string(void);
static char *nsp_gdksurface_type_short_string(NspObject *v);
static AttrTab gdksurface_attrs[];
static NspMethods *gdksurface_get_methods(void);
/* static int int_gdksurface_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGdkSurface_Private */
