/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkShortcutAction
#define NSP_INC_NspGtkShortcutAction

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

/* NspGtkShortcutAction */

#include <nsp/gtk/gobject.h>

/*
 * NspGtkShortcutAction inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGtkShortcutAction ;
typedef NspTypeGObject NspTypeGtkShortcutAction ;

extern int nsp_type_gtkshortcutaction_id;
extern NspTypeGtkShortcutAction *nsp_type_gtkshortcutaction;

/* type instances for gobject */

NspTypeGtkShortcutAction *new_type_gtkshortcutaction(type_mode mode);

/* instance for NspGtkShortcutAction */

NspGtkShortcutAction *new_gtkshortcutaction();

/*
 * Object methods redefined for gtkshortcutaction 
 */

#define NULLGTKSHORTCUTACTION (NspGtkShortcutAction*) 0


/* from NspGtkShortcutActionObj.c */

extern NspGtkShortcutAction *nsp_gtkshortcutaction_object (NspObject *O);
extern int IsGtkShortcutActionObj (Stack stack, int i);
extern int IsGtkShortcutAction(NspObject *O);
extern NspGtkShortcutAction *GetGtkShortcutActionCopy (Stack stack, int i);
extern NspGtkShortcutAction *GetGtkShortcutAction (Stack stack, int i);

#endif /* NSP_INC_NspGtkShortcutAction */ 

#ifdef NspGtkShortcutAction_Private 
static int init_gtkshortcutaction(NspGtkShortcutAction *o,NspTypeGtkShortcutAction *type);
static char *nsp_gtkshortcutaction_type_as_string(void);
static char *nsp_gtkshortcutaction_type_short_string(NspObject *v);
static AttrTab gtkshortcutaction_attrs[];
static NspMethods *gtkshortcutaction_get_methods(void);
/* static int int_gtkshortcutaction_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkShortcutAction_Private */
