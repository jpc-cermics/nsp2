/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkActivateAction
#define NSP_INC_NspGtkActivateAction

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

/* NspGtkActivateAction */

#include <nsp/gtk/gtkshortcutaction.h>

/*
 * NspGtkActivateAction inherits from GtkShortcutAction
 * just change some type attributes 
 */

typedef NspGtkShortcutAction NspGtkActivateAction ;
typedef NspTypeGtkShortcutAction NspTypeGtkActivateAction ;

extern int nsp_type_gtkactivateaction_id;
extern NspTypeGtkActivateAction *nsp_type_gtkactivateaction;

/* type instances for gtkshortcutaction */

NspTypeGtkActivateAction *new_type_gtkactivateaction(type_mode mode);

/* instance for NspGtkActivateAction */

NspGtkActivateAction *new_gtkactivateaction();

/*
 * Object methods redefined for gtkactivateaction 
 */

#define NULLGTKACTIVATEACTION (NspGtkActivateAction*) 0


/* from NspGtkActivateActionObj.c */

extern NspGtkActivateAction *nsp_gtkactivateaction_object (NspObject *O);
extern int IsGtkActivateActionObj (Stack stack, int i);
extern int IsGtkActivateAction(NspObject *O);
extern NspGtkActivateAction *GetGtkActivateActionCopy (Stack stack, int i);
extern NspGtkActivateAction *GetGtkActivateAction (Stack stack, int i);

#endif /* NSP_INC_NspGtkActivateAction */ 

#ifdef NspGtkActivateAction_Private 
static int init_gtkactivateaction(NspGtkActivateAction *o,NspTypeGtkActivateAction *type);
static char *nsp_gtkactivateaction_type_as_string(void);
static char *nsp_gtkactivateaction_type_short_string(NspObject *v);
static AttrTab gtkactivateaction_attrs[];
static NspMethods *gtkactivateaction_get_methods(void);
/* static int int_gtkactivateaction_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkActivateAction_Private */
