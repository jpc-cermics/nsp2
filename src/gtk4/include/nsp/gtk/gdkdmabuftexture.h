/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGdkDmabufTexture
#define NSP_INC_NspGdkDmabufTexture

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

/* NspGdkDmabufTexture */

#include <nsp/gtk/gdktexture.h>

/*
 * NspGdkDmabufTexture inherits from GdkTexture
 * just change some type attributes 
 */

typedef NspGdkTexture NspGdkDmabufTexture ;
typedef NspTypeGdkTexture NspTypeGdkDmabufTexture ;

extern int nsp_type_gdkdmabuftexture_id;
extern NspTypeGdkDmabufTexture *nsp_type_gdkdmabuftexture;

/* type instances for gdktexture */

NspTypeGdkDmabufTexture *new_type_gdkdmabuftexture(type_mode mode);

/* instance for NspGdkDmabufTexture */

NspGdkDmabufTexture *new_gdkdmabuftexture();

/*
 * Object methods redefined for gdkdmabuftexture 
 */

#define NULLGDKDMABUFTEXTURE (NspGdkDmabufTexture*) 0


/* from NspGdkDmabufTextureObj.c */

extern NspGdkDmabufTexture *nsp_gdkdmabuftexture_object (NspObject *O);
extern int IsGdkDmabufTextureObj (Stack stack, int i);
extern int IsGdkDmabufTexture(NspObject *O);
extern NspGdkDmabufTexture *GetGdkDmabufTextureCopy (Stack stack, int i);
extern NspGdkDmabufTexture *GetGdkDmabufTexture (Stack stack, int i);

#endif /* NSP_INC_NspGdkDmabufTexture */ 

#ifdef NspGdkDmabufTexture_Private 
static int init_gdkdmabuftexture(NspGdkDmabufTexture *o,NspTypeGdkDmabufTexture *type);
static char *nsp_gdkdmabuftexture_type_as_string(void);
static char *nsp_gdkdmabuftexture_type_short_string(NspObject *v);
static AttrTab gdkdmabuftexture_attrs[];
static NspMethods *gdkdmabuftexture_get_methods(void);
/* static int int_gdkdmabuftexture_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGdkDmabufTexture_Private */
