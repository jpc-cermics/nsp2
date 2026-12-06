/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGdkGLTexture
#define NSP_INC_NspGdkGLTexture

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

/* NspGdkGLTexture */

#include <nsp/gtk/gdktexture.h>

/*
 * NspGdkGLTexture inherits from GdkTexture
 * just change some type attributes 
 */

typedef NspGdkTexture NspGdkGLTexture ;
typedef NspTypeGdkTexture NspTypeGdkGLTexture ;

extern int nsp_type_gdkgltexture_id;
extern NspTypeGdkGLTexture *nsp_type_gdkgltexture;

/* type instances for gdktexture */

NspTypeGdkGLTexture *new_type_gdkgltexture(type_mode mode);

/* instance for NspGdkGLTexture */

NspGdkGLTexture *new_gdkgltexture();

/*
 * Object methods redefined for gdkgltexture 
 */

#define NULLGDKGLTEXTURE (NspGdkGLTexture*) 0


/* from NspGdkGLTextureObj.c */

extern NspGdkGLTexture *nsp_gdkgltexture_object (NspObject *O);
extern int IsGdkGLTextureObj (Stack stack, int i);
extern int IsGdkGLTexture(NspObject *O);
extern NspGdkGLTexture *GetGdkGLTextureCopy (Stack stack, int i);
extern NspGdkGLTexture *GetGdkGLTexture (Stack stack, int i);

#endif /* NSP_INC_NspGdkGLTexture */ 

#ifdef NspGdkGLTexture_Private 
static int init_gdkgltexture(NspGdkGLTexture *o,NspTypeGdkGLTexture *type);
static char *nsp_gdkgltexture_type_as_string(void);
static char *nsp_gdkgltexture_type_short_string(NspObject *v);
static AttrTab gdkgltexture_attrs[];
static NspMethods *gdkgltexture_get_methods(void);
/* static int int_gdkgltexture_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGdkGLTexture_Private */
