/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGdkMemoryTexture
#define NSP_INC_NspGdkMemoryTexture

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

/* NspGdkMemoryTexture */

#include <nsp/gtk/gdktexture.h>

/*
 * NspGdkMemoryTexture inherits from GdkTexture
 * just change some type attributes 
 */

typedef NspGdkTexture NspGdkMemoryTexture ;
typedef NspTypeGdkTexture NspTypeGdkMemoryTexture ;

extern int nsp_type_gdkmemorytexture_id;
extern NspTypeGdkMemoryTexture *nsp_type_gdkmemorytexture;

/* type instances for gdktexture */

NspTypeGdkMemoryTexture *new_type_gdkmemorytexture(type_mode mode);

/* instance for NspGdkMemoryTexture */

NspGdkMemoryTexture *new_gdkmemorytexture();

/*
 * Object methods redefined for gdkmemorytexture 
 */

#define NULLGDKMEMORYTEXTURE (NspGdkMemoryTexture*) 0


/* from NspGdkMemoryTextureObj.c */

extern NspGdkMemoryTexture *nsp_gdkmemorytexture_object (NspObject *O);
extern int IsGdkMemoryTextureObj (Stack stack, int i);
extern int IsGdkMemoryTexture(NspObject *O);
extern NspGdkMemoryTexture *GetGdkMemoryTextureCopy (Stack stack, int i);
extern NspGdkMemoryTexture *GetGdkMemoryTexture (Stack stack, int i);

#endif /* NSP_INC_NspGdkMemoryTexture */ 

#ifdef NspGdkMemoryTexture_Private 
static int init_gdkmemorytexture(NspGdkMemoryTexture *o,NspTypeGdkMemoryTexture *type);
static char *nsp_gdkmemorytexture_type_as_string(void);
static char *nsp_gdkmemorytexture_type_short_string(NspObject *v);
static AttrTab gdkmemorytexture_attrs[];
static NspMethods *gdkmemorytexture_get_methods(void);
/* static int int_gdkmemorytexture_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGdkMemoryTexture_Private */
