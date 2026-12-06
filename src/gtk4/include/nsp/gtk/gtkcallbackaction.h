/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkCallbackAction
#define NSP_INC_NspGtkCallbackAction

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

/* NspGtkCallbackAction */

#include <nsp/gtk/gtkshortcutaction.h>

/*
 * NspGtkCallbackAction inherits from GtkShortcutAction
 * just change some type attributes 
 */

typedef NspGtkShortcutAction NspGtkCallbackAction ;
typedef NspTypeGtkShortcutAction NspTypeGtkCallbackAction ;

extern int nsp_type_gtkcallbackaction_id;
extern NspTypeGtkCallbackAction *nsp_type_gtkcallbackaction;

/* type instances for gtkshortcutaction */

NspTypeGtkCallbackAction *new_type_gtkcallbackaction(type_mode mode);

/* instance for NspGtkCallbackAction */

NspGtkCallbackAction *new_gtkcallbackaction();

/*
 * Object methods redefined for gtkcallbackaction 
 */

#define NULLGTKCALLBACKACTION (NspGtkCallbackAction*) 0


/* from NspGtkCallbackActionObj.c */

extern NspGtkCallbackAction *nsp_gtkcallbackaction_object (NspObject *O);
extern int IsGtkCallbackActionObj (Stack stack, int i);
extern int IsGtkCallbackAction(NspObject *O);
extern NspGtkCallbackAction *GetGtkCallbackActionCopy (Stack stack, int i);
extern NspGtkCallbackAction *GetGtkCallbackAction (Stack stack, int i);

#endif /* NSP_INC_NspGtkCallbackAction */ 

#ifdef NspGtkCallbackAction_Private 
static int init_gtkcallbackaction(NspGtkCallbackAction *o,NspTypeGtkCallbackAction *type);
static char *nsp_gtkcallbackaction_type_as_string(void);
static char *nsp_gtkcallbackaction_type_short_string(NspObject *v);
static AttrTab gtkcallbackaction_attrs[];
static NspMethods *gtkcallbackaction_get_methods(void);
/* static int int_gtkcallbackaction_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkCallbackAction_Private */
