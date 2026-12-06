/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkShortcutsWindow
#define NSP_INC_NspGtkShortcutsWindow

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

/* NspGtkShortcutsWindow */

#include <nsp/gtk/gtkwindow.h>

/*
 * NspGtkShortcutsWindow inherits from GtkWindow
 * just change some type attributes 
 */

typedef NspGtkWindow NspGtkShortcutsWindow ;
typedef NspTypeGtkWindow NspTypeGtkShortcutsWindow ;

extern int nsp_type_gtkshortcutswindow_id;
extern NspTypeGtkShortcutsWindow *nsp_type_gtkshortcutswindow;

/* type instances for gtkwindow */

NspTypeGtkShortcutsWindow *new_type_gtkshortcutswindow(type_mode mode);

/* instance for NspGtkShortcutsWindow */

NspGtkShortcutsWindow *new_gtkshortcutswindow();

/*
 * Object methods redefined for gtkshortcutswindow 
 */

#define NULLGTKSHORTCUTSWINDOW (NspGtkShortcutsWindow*) 0


/* from NspGtkShortcutsWindowObj.c */

extern NspGtkShortcutsWindow *nsp_gtkshortcutswindow_object (NspObject *O);
extern int IsGtkShortcutsWindowObj (Stack stack, int i);
extern int IsGtkShortcutsWindow(NspObject *O);
extern NspGtkShortcutsWindow *GetGtkShortcutsWindowCopy (Stack stack, int i);
extern NspGtkShortcutsWindow *GetGtkShortcutsWindow (Stack stack, int i);

#endif /* NSP_INC_NspGtkShortcutsWindow */ 

#ifdef NspGtkShortcutsWindow_Private 
static int init_gtkshortcutswindow(NspGtkShortcutsWindow *o,NspTypeGtkShortcutsWindow *type);
static char *nsp_gtkshortcutswindow_type_as_string(void);
static char *nsp_gtkshortcutswindow_type_short_string(NspObject *v);
static AttrTab gtkshortcutswindow_attrs[];
static NspMethods *gtkshortcutswindow_get_methods(void);
/* static int int_gtkshortcutswindow_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkShortcutsWindow_Private */
