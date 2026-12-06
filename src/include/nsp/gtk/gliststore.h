/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGListStore
#define NSP_INC_NspGListStore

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

/* NspGListStore */

#include <nsp/gtk/gobject.h>

/*
 * NspGListStore inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGListStore ;
typedef NspTypeGObject NspTypeGListStore ;

extern int nsp_type_gliststore_id;
extern NspTypeGListStore *nsp_type_gliststore;

/* type instances for gobject */

NspTypeGListStore *new_type_gliststore(type_mode mode);

/* instance for NspGListStore */

NspGListStore *new_gliststore();

/*
 * Object methods redefined for gliststore 
 */

#define NULLGLISTSTORE (NspGListStore*) 0


/* from NspGListStoreObj.c */

extern NspGListStore *nsp_gliststore_object (NspObject *O);
extern int IsGListStoreObj (Stack stack, int i);
extern int IsGListStore(NspObject *O);
extern NspGListStore *GetGListStoreCopy (Stack stack, int i);
extern NspGListStore *GetGListStore (Stack stack, int i);

#endif /* NSP_INC_NspGListStore */ 

#ifdef NspGListStore_Private 
static int init_gliststore(NspGListStore *o,NspTypeGListStore *type);
static char *nsp_gliststore_type_as_string(void);
static char *nsp_gliststore_type_short_string(NspObject *v);
static AttrTab gliststore_attrs[];
static NspMethods *gliststore_get_methods(void);
/* static int int_gliststore_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGListStore_Private */
