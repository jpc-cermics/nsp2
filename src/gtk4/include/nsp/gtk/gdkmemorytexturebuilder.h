/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGdkMemoryTextureBuilder
#define NSP_INC_NspGdkMemoryTextureBuilder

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

/* NspGdkMemoryTextureBuilder */

#include <nsp/gtk/gobject.h>

/*
 * NspGdkMemoryTextureBuilder inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGdkMemoryTextureBuilder ;
typedef NspTypeGObject NspTypeGdkMemoryTextureBuilder ;

extern int nsp_type_gdkmemorytexturebuilder_id;
extern NspTypeGdkMemoryTextureBuilder *nsp_type_gdkmemorytexturebuilder;

/* type instances for gobject */

NspTypeGdkMemoryTextureBuilder *new_type_gdkmemorytexturebuilder(type_mode mode);

/* instance for NspGdkMemoryTextureBuilder */

NspGdkMemoryTextureBuilder *new_gdkmemorytexturebuilder();

/*
 * Object methods redefined for gdkmemorytexturebuilder 
 */

#define NULLGDKMEMORYTEXTUREBUILDER (NspGdkMemoryTextureBuilder*) 0


/* from NspGdkMemoryTextureBuilderObj.c */

extern NspGdkMemoryTextureBuilder *nsp_gdkmemorytexturebuilder_object (NspObject *O);
extern int IsGdkMemoryTextureBuilderObj (Stack stack, int i);
extern int IsGdkMemoryTextureBuilder(NspObject *O);
extern NspGdkMemoryTextureBuilder *GetGdkMemoryTextureBuilderCopy (Stack stack, int i);
extern NspGdkMemoryTextureBuilder *GetGdkMemoryTextureBuilder (Stack stack, int i);

#endif /* NSP_INC_NspGdkMemoryTextureBuilder */ 

#ifdef NspGdkMemoryTextureBuilder_Private 
static int init_gdkmemorytexturebuilder(NspGdkMemoryTextureBuilder *o,NspTypeGdkMemoryTextureBuilder *type);
static char *nsp_gdkmemorytexturebuilder_type_as_string(void);
static char *nsp_gdkmemorytexturebuilder_type_short_string(NspObject *v);
static AttrTab gdkmemorytexturebuilder_attrs[];
static NspMethods *gdkmemorytexturebuilder_get_methods(void);
/* static int int_gdkmemorytexturebuilder_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGdkMemoryTextureBuilder_Private */
