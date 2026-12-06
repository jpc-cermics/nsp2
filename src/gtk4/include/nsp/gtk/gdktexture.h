/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGdkTexture
#define NSP_INC_NspGdkTexture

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

/* NspGdkTexture */

#include <nsp/gtk/gobject.h>

/*
 * NspGdkTexture inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGdkTexture ;
typedef NspTypeGObject NspTypeGdkTexture ;

extern int nsp_type_gdktexture_id;
extern NspTypeGdkTexture *nsp_type_gdktexture;

/* type instances for gobject */

NspTypeGdkTexture *new_type_gdktexture(type_mode mode);

/* instance for NspGdkTexture */

NspGdkTexture *new_gdktexture();

/*
 * Object methods redefined for gdktexture 
 */

#define NULLGDKTEXTURE (NspGdkTexture*) 0


/* from NspGdkTextureObj.c */

extern NspGdkTexture *nsp_gdktexture_object (NspObject *O);
extern int IsGdkTextureObj (Stack stack, int i);
extern int IsGdkTexture(NspObject *O);
extern NspGdkTexture *GetGdkTextureCopy (Stack stack, int i);
extern NspGdkTexture *GetGdkTexture (Stack stack, int i);

#endif /* NSP_INC_NspGdkTexture */ 

#ifdef NspGdkTexture_Private 
static int init_gdktexture(NspGdkTexture *o,NspTypeGdkTexture *type);
static char *nsp_gdktexture_type_as_string(void);
static char *nsp_gdktexture_type_short_string(NspObject *v);
static AttrTab gdktexture_attrs[];
static NspMethods *gdktexture_get_methods(void);
/* static int int_gdktexture_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGdkTexture_Private */
