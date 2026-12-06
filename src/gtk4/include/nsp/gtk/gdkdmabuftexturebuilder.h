/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGdkDmabufTextureBuilder
#define NSP_INC_NspGdkDmabufTextureBuilder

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

/* NspGdkDmabufTextureBuilder */

#include <nsp/gtk/gobject.h>

/*
 * NspGdkDmabufTextureBuilder inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGdkDmabufTextureBuilder ;
typedef NspTypeGObject NspTypeGdkDmabufTextureBuilder ;

extern int nsp_type_gdkdmabuftexturebuilder_id;
extern NspTypeGdkDmabufTextureBuilder *nsp_type_gdkdmabuftexturebuilder;

/* type instances for gobject */

NspTypeGdkDmabufTextureBuilder *new_type_gdkdmabuftexturebuilder(type_mode mode);

/* instance for NspGdkDmabufTextureBuilder */

NspGdkDmabufTextureBuilder *new_gdkdmabuftexturebuilder();

/*
 * Object methods redefined for gdkdmabuftexturebuilder 
 */

#define NULLGDKDMABUFTEXTUREBUILDER (NspGdkDmabufTextureBuilder*) 0


/* from NspGdkDmabufTextureBuilderObj.c */

extern NspGdkDmabufTextureBuilder *nsp_gdkdmabuftexturebuilder_object (NspObject *O);
extern int IsGdkDmabufTextureBuilderObj (Stack stack, int i);
extern int IsGdkDmabufTextureBuilder(NspObject *O);
extern NspGdkDmabufTextureBuilder *GetGdkDmabufTextureBuilderCopy (Stack stack, int i);
extern NspGdkDmabufTextureBuilder *GetGdkDmabufTextureBuilder (Stack stack, int i);

#endif /* NSP_INC_NspGdkDmabufTextureBuilder */ 

#ifdef NspGdkDmabufTextureBuilder_Private 
static int init_gdkdmabuftexturebuilder(NspGdkDmabufTextureBuilder *o,NspTypeGdkDmabufTextureBuilder *type);
static char *nsp_gdkdmabuftexturebuilder_type_as_string(void);
static char *nsp_gdkdmabuftexturebuilder_type_short_string(NspObject *v);
static AttrTab gdkdmabuftexturebuilder_attrs[];
static NspMethods *gdkdmabuftexturebuilder_get_methods(void);
/* static int int_gdkdmabuftexturebuilder_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGdkDmabufTextureBuilder_Private */
