/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGdkGLTextureBuilder
#define NSP_INC_NspGdkGLTextureBuilder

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

/* NspGdkGLTextureBuilder */

#include <nsp/gtk/gobject.h>

/*
 * NspGdkGLTextureBuilder inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGdkGLTextureBuilder ;
typedef NspTypeGObject NspTypeGdkGLTextureBuilder ;

extern int nsp_type_gdkgltexturebuilder_id;
extern NspTypeGdkGLTextureBuilder *nsp_type_gdkgltexturebuilder;

/* type instances for gobject */

NspTypeGdkGLTextureBuilder *new_type_gdkgltexturebuilder(type_mode mode);

/* instance for NspGdkGLTextureBuilder */

NspGdkGLTextureBuilder *new_gdkgltexturebuilder();

/*
 * Object methods redefined for gdkgltexturebuilder 
 */

#define NULLGDKGLTEXTUREBUILDER (NspGdkGLTextureBuilder*) 0


/* from NspGdkGLTextureBuilderObj.c */

extern NspGdkGLTextureBuilder *nsp_gdkgltexturebuilder_object (NspObject *O);
extern int IsGdkGLTextureBuilderObj (Stack stack, int i);
extern int IsGdkGLTextureBuilder(NspObject *O);
extern NspGdkGLTextureBuilder *GetGdkGLTextureBuilderCopy (Stack stack, int i);
extern NspGdkGLTextureBuilder *GetGdkGLTextureBuilder (Stack stack, int i);

#endif /* NSP_INC_NspGdkGLTextureBuilder */ 

#ifdef NspGdkGLTextureBuilder_Private 
static int init_gdkgltexturebuilder(NspGdkGLTextureBuilder *o,NspTypeGdkGLTextureBuilder *type);
static char *nsp_gdkgltexturebuilder_type_as_string(void);
static char *nsp_gdkgltexturebuilder_type_short_string(NspObject *v);
static AttrTab gdkgltexturebuilder_attrs[];
static NspMethods *gdkgltexturebuilder_get_methods(void);
/* static int int_gdkgltexturebuilder_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGdkGLTextureBuilder_Private */
