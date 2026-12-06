/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkShortcutManager
#define NSP_INC_NspGtkShortcutManager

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

/* NspGtkShortcutManager */

#include <nsp/gtk/gobject.h>

/*
 * NspGtkShortcutManager inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGtkShortcutManager ;
typedef NspTypeGObject NspTypeGtkShortcutManager ;

extern int nsp_type_gtkshortcutmanager_id;
extern NspTypeGtkShortcutManager *nsp_type_gtkshortcutmanager;

/* type instances for gobject */

NspTypeGtkShortcutManager *new_type_gtkshortcutmanager(type_mode mode);

/* instance for NspGtkShortcutManager */

NspGtkShortcutManager *new_gtkshortcutmanager();

/*
 * Object methods redefined for gtkshortcutmanager 
 */

#define NULLGTKSHORTCUTMANAGER (NspGtkShortcutManager*) 0


/* from NspGtkShortcutManagerObj.c */

extern NspGtkShortcutManager *nsp_gtkshortcutmanager_object (NspObject *O);
extern int IsGtkShortcutManagerObj (Stack stack, int i);
extern int IsGtkShortcutManager(NspObject *O);
extern NspGtkShortcutManager *GetGtkShortcutManagerCopy (Stack stack, int i);
extern NspGtkShortcutManager *GetGtkShortcutManager (Stack stack, int i);

#endif /* NSP_INC_NspGtkShortcutManager */ 

#ifdef NspGtkShortcutManager_Private 
static int init_gtkshortcutmanager(NspGtkShortcutManager *o,NspTypeGtkShortcutManager *type);
static char *nsp_gtkshortcutmanager_type_as_string(void);
static char *nsp_gtkshortcutmanager_type_short_string(NspObject *v);
static AttrTab gtkshortcutmanager_attrs[];
static NspMethods *gtkshortcutmanager_get_methods(void);
/* static int int_gtkshortcutmanager_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkShortcutManager_Private */
