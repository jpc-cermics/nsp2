/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGdkContentDeserializer
#define NSP_INC_NspGdkContentDeserializer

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

/* NspGdkContentDeserializer */

#include <nsp/gtk/gobject.h>

/*
 * NspGdkContentDeserializer inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGdkContentDeserializer ;
typedef NspTypeGObject NspTypeGdkContentDeserializer ;

extern int nsp_type_gdkcontentdeserializer_id;
extern NspTypeGdkContentDeserializer *nsp_type_gdkcontentdeserializer;

/* type instances for gobject */

NspTypeGdkContentDeserializer *new_type_gdkcontentdeserializer(type_mode mode);

/* instance for NspGdkContentDeserializer */

NspGdkContentDeserializer *new_gdkcontentdeserializer();

/*
 * Object methods redefined for gdkcontentdeserializer 
 */

#define NULLGDKCONTENTDESERIALIZER (NspGdkContentDeserializer*) 0


/* from NspGdkContentDeserializerObj.c */

extern NspGdkContentDeserializer *nsp_gdkcontentdeserializer_object (NspObject *O);
extern int IsGdkContentDeserializerObj (Stack stack, int i);
extern int IsGdkContentDeserializer(NspObject *O);
extern NspGdkContentDeserializer *GetGdkContentDeserializerCopy (Stack stack, int i);
extern NspGdkContentDeserializer *GetGdkContentDeserializer (Stack stack, int i);

#endif /* NSP_INC_NspGdkContentDeserializer */ 

#ifdef NspGdkContentDeserializer_Private 
static int init_gdkcontentdeserializer(NspGdkContentDeserializer *o,NspTypeGdkContentDeserializer *type);
static char *nsp_gdkcontentdeserializer_type_as_string(void);
static char *nsp_gdkcontentdeserializer_type_short_string(NspObject *v);
static AttrTab gdkcontentdeserializer_attrs[];
static NspMethods *gdkcontentdeserializer_get_methods(void);
/* static int int_gdkcontentdeserializer_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGdkContentDeserializer_Private */
