/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkShortcut
#define NSP_INC_NspGtkShortcut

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

/* NspGtkShortcut */

#include <nsp/gtk/gobject.h>

/*
 * NspGtkShortcut inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGtkShortcut ;
typedef NspTypeGObject NspTypeGtkShortcut ;

extern int nsp_type_gtkshortcut_id;
extern NspTypeGtkShortcut *nsp_type_gtkshortcut;

/* type instances for gobject */

NspTypeGtkShortcut *new_type_gtkshortcut(type_mode mode);

/* instance for NspGtkShortcut */

NspGtkShortcut *new_gtkshortcut();

/*
 * Object methods redefined for gtkshortcut 
 */

#define NULLGTKSHORTCUT (NspGtkShortcut*) 0


/* from NspGtkShortcutObj.c */

extern NspGtkShortcut *nsp_gtkshortcut_object (NspObject *O);
extern int IsGtkShortcutObj (Stack stack, int i);
extern int IsGtkShortcut(NspObject *O);
extern NspGtkShortcut *GetGtkShortcutCopy (Stack stack, int i);
extern NspGtkShortcut *GetGtkShortcut (Stack stack, int i);

#endif /* NSP_INC_NspGtkShortcut */ 

#ifdef NspGtkShortcut_Private 
static int init_gtkshortcut(NspGtkShortcut *o,NspTypeGtkShortcut *type);
static char *nsp_gtkshortcut_type_as_string(void);
static char *nsp_gtkshortcut_type_short_string(NspObject *v);
static AttrTab gtkshortcut_attrs[];
static NspMethods *gtkshortcut_get_methods(void);
/* static int int_gtkshortcut_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkShortcut_Private */
