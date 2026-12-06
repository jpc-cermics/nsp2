/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGdkContentProvider
#define NSP_INC_NspGdkContentProvider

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

/* NspGdkContentProvider */

#include <nsp/gtk/gobject.h>

/*
 * NspGdkContentProvider inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGdkContentProvider ;
typedef NspTypeGObject NspTypeGdkContentProvider ;

extern int nsp_type_gdkcontentprovider_id;
extern NspTypeGdkContentProvider *nsp_type_gdkcontentprovider;

/* type instances for gobject */

NspTypeGdkContentProvider *new_type_gdkcontentprovider(type_mode mode);

/* instance for NspGdkContentProvider */

NspGdkContentProvider *new_gdkcontentprovider();

/*
 * Object methods redefined for gdkcontentprovider 
 */

#define NULLGDKCONTENTPROVIDER (NspGdkContentProvider*) 0


/* from NspGdkContentProviderObj.c */

extern NspGdkContentProvider *nsp_gdkcontentprovider_object (NspObject *O);
extern int IsGdkContentProviderObj (Stack stack, int i);
extern int IsGdkContentProvider(NspObject *O);
extern NspGdkContentProvider *GetGdkContentProviderCopy (Stack stack, int i);
extern NspGdkContentProvider *GetGdkContentProvider (Stack stack, int i);

#endif /* NSP_INC_NspGdkContentProvider */ 

#ifdef NspGdkContentProvider_Private 
static int init_gdkcontentprovider(NspGdkContentProvider *o,NspTypeGdkContentProvider *type);
static char *nsp_gdkcontentprovider_type_as_string(void);
static char *nsp_gdkcontentprovider_type_short_string(NspObject *v);
static AttrTab gdkcontentprovider_attrs[];
static NspMethods *gdkcontentprovider_get_methods(void);
/* static int int_gdkcontentprovider_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGdkContentProvider_Private */
