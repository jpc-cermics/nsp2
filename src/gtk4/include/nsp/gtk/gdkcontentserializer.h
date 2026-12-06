/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGdkContentSerializer
#define NSP_INC_NspGdkContentSerializer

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

/* NspGdkContentSerializer */

#include <nsp/gtk/gobject.h>

/*
 * NspGdkContentSerializer inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGdkContentSerializer ;
typedef NspTypeGObject NspTypeGdkContentSerializer ;

extern int nsp_type_gdkcontentserializer_id;
extern NspTypeGdkContentSerializer *nsp_type_gdkcontentserializer;

/* type instances for gobject */

NspTypeGdkContentSerializer *new_type_gdkcontentserializer(type_mode mode);

/* instance for NspGdkContentSerializer */

NspGdkContentSerializer *new_gdkcontentserializer();

/*
 * Object methods redefined for gdkcontentserializer 
 */

#define NULLGDKCONTENTSERIALIZER (NspGdkContentSerializer*) 0


/* from NspGdkContentSerializerObj.c */

extern NspGdkContentSerializer *nsp_gdkcontentserializer_object (NspObject *O);
extern int IsGdkContentSerializerObj (Stack stack, int i);
extern int IsGdkContentSerializer(NspObject *O);
extern NspGdkContentSerializer *GetGdkContentSerializerCopy (Stack stack, int i);
extern NspGdkContentSerializer *GetGdkContentSerializer (Stack stack, int i);

#endif /* NSP_INC_NspGdkContentSerializer */ 

#ifdef NspGdkContentSerializer_Private 
static int init_gdkcontentserializer(NspGdkContentSerializer *o,NspTypeGdkContentSerializer *type);
static char *nsp_gdkcontentserializer_type_as_string(void);
static char *nsp_gdkcontentserializer_type_short_string(NspObject *v);
static AttrTab gdkcontentserializer_attrs[];
static NspMethods *gdkcontentserializer_get_methods(void);
/* static int int_gdkcontentserializer_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGdkContentSerializer_Private */
