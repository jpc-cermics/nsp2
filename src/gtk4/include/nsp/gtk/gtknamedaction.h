/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkNamedAction
#define NSP_INC_NspGtkNamedAction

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

/* NspGtkNamedAction */

#include <nsp/gtk/gtkshortcutaction.h>

/*
 * NspGtkNamedAction inherits from GtkShortcutAction
 * just change some type attributes 
 */

typedef NspGtkShortcutAction NspGtkNamedAction ;
typedef NspTypeGtkShortcutAction NspTypeGtkNamedAction ;

extern int nsp_type_gtknamedaction_id;
extern NspTypeGtkNamedAction *nsp_type_gtknamedaction;

/* type instances for gtkshortcutaction */

NspTypeGtkNamedAction *new_type_gtknamedaction(type_mode mode);

/* instance for NspGtkNamedAction */

NspGtkNamedAction *new_gtknamedaction();

/*
 * Object methods redefined for gtknamedaction 
 */

#define NULLGTKNAMEDACTION (NspGtkNamedAction*) 0


/* from NspGtkNamedActionObj.c */

extern NspGtkNamedAction *nsp_gtknamedaction_object (NspObject *O);
extern int IsGtkNamedActionObj (Stack stack, int i);
extern int IsGtkNamedAction(NspObject *O);
extern NspGtkNamedAction *GetGtkNamedActionCopy (Stack stack, int i);
extern NspGtkNamedAction *GetGtkNamedAction (Stack stack, int i);

#endif /* NSP_INC_NspGtkNamedAction */ 

#ifdef NspGtkNamedAction_Private 
static int init_gtknamedaction(NspGtkNamedAction *o,NspTypeGtkNamedAction *type);
static char *nsp_gtknamedaction_type_as_string(void);
static char *nsp_gtknamedaction_type_short_string(NspObject *v);
static AttrTab gtknamedaction_attrs[];
static NspMethods *gtknamedaction_get_methods(void);
/* static int int_gtknamedaction_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkNamedAction_Private */
