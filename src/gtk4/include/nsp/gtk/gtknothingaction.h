/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkNothingAction
#define NSP_INC_NspGtkNothingAction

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

/* NspGtkNothingAction */

#include <nsp/gtk/gtkshortcutaction.h>

/*
 * NspGtkNothingAction inherits from GtkShortcutAction
 * just change some type attributes 
 */

typedef NspGtkShortcutAction NspGtkNothingAction ;
typedef NspTypeGtkShortcutAction NspTypeGtkNothingAction ;

extern int nsp_type_gtknothingaction_id;
extern NspTypeGtkNothingAction *nsp_type_gtknothingaction;

/* type instances for gtkshortcutaction */

NspTypeGtkNothingAction *new_type_gtknothingaction(type_mode mode);

/* instance for NspGtkNothingAction */

NspGtkNothingAction *new_gtknothingaction();

/*
 * Object methods redefined for gtknothingaction 
 */

#define NULLGTKNOTHINGACTION (NspGtkNothingAction*) 0


/* from NspGtkNothingActionObj.c */

extern NspGtkNothingAction *nsp_gtknothingaction_object (NspObject *O);
extern int IsGtkNothingActionObj (Stack stack, int i);
extern int IsGtkNothingAction(NspObject *O);
extern NspGtkNothingAction *GetGtkNothingActionCopy (Stack stack, int i);
extern NspGtkNothingAction *GetGtkNothingAction (Stack stack, int i);

#endif /* NSP_INC_NspGtkNothingAction */ 

#ifdef NspGtkNothingAction_Private 
static int init_gtknothingaction(NspGtkNothingAction *o,NspTypeGtkNothingAction *type);
static char *nsp_gtknothingaction_type_as_string(void);
static char *nsp_gtknothingaction_type_short_string(NspObject *v);
static AttrTab gtknothingaction_attrs[];
static NspMethods *gtknothingaction_get_methods(void);
/* static int int_gtknothingaction_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkNothingAction_Private */
