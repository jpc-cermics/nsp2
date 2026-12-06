/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkShortcutsShortcut
#define NSP_INC_NspGtkShortcutsShortcut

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

/* NspGtkShortcutsShortcut */

#include <nsp/gtk/gtkwidget.h>

/*
 * NspGtkShortcutsShortcut inherits from GtkWidget
 * just change some type attributes 
 */

typedef NspGtkWidget NspGtkShortcutsShortcut ;
typedef NspTypeGtkWidget NspTypeGtkShortcutsShortcut ;

extern int nsp_type_gtkshortcutsshortcut_id;
extern NspTypeGtkShortcutsShortcut *nsp_type_gtkshortcutsshortcut;

/* type instances for gtkwidget */

NspTypeGtkShortcutsShortcut *new_type_gtkshortcutsshortcut(type_mode mode);

/* instance for NspGtkShortcutsShortcut */

NspGtkShortcutsShortcut *new_gtkshortcutsshortcut();

/*
 * Object methods redefined for gtkshortcutsshortcut 
 */

#define NULLGTKSHORTCUTSSHORTCUT (NspGtkShortcutsShortcut*) 0


/* from NspGtkShortcutsShortcutObj.c */

extern NspGtkShortcutsShortcut *nsp_gtkshortcutsshortcut_object (NspObject *O);
extern int IsGtkShortcutsShortcutObj (Stack stack, int i);
extern int IsGtkShortcutsShortcut(NspObject *O);
extern NspGtkShortcutsShortcut *GetGtkShortcutsShortcutCopy (Stack stack, int i);
extern NspGtkShortcutsShortcut *GetGtkShortcutsShortcut (Stack stack, int i);

#endif /* NSP_INC_NspGtkShortcutsShortcut */ 

#ifdef NspGtkShortcutsShortcut_Private 
static int init_gtkshortcutsshortcut(NspGtkShortcutsShortcut *o,NspTypeGtkShortcutsShortcut *type);
static char *nsp_gtkshortcutsshortcut_type_as_string(void);
static char *nsp_gtkshortcutsshortcut_type_short_string(NspObject *v);
static AttrTab gtkshortcutsshortcut_attrs[];
static NspMethods *gtkshortcutsshortcut_get_methods(void);
/* static int int_gtkshortcutsshortcut_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkShortcutsShortcut_Private */
