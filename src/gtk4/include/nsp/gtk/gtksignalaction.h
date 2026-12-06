/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkSignalAction
#define NSP_INC_NspGtkSignalAction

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

/* NspGtkSignalAction */

#include <nsp/gtk/gtkshortcutaction.h>

/*
 * NspGtkSignalAction inherits from GtkShortcutAction
 * just change some type attributes 
 */

typedef NspGtkShortcutAction NspGtkSignalAction ;
typedef NspTypeGtkShortcutAction NspTypeGtkSignalAction ;

extern int nsp_type_gtksignalaction_id;
extern NspTypeGtkSignalAction *nsp_type_gtksignalaction;

/* type instances for gtkshortcutaction */

NspTypeGtkSignalAction *new_type_gtksignalaction(type_mode mode);

/* instance for NspGtkSignalAction */

NspGtkSignalAction *new_gtksignalaction();

/*
 * Object methods redefined for gtksignalaction 
 */

#define NULLGTKSIGNALACTION (NspGtkSignalAction*) 0


/* from NspGtkSignalActionObj.c */

extern NspGtkSignalAction *nsp_gtksignalaction_object (NspObject *O);
extern int IsGtkSignalActionObj (Stack stack, int i);
extern int IsGtkSignalAction(NspObject *O);
extern NspGtkSignalAction *GetGtkSignalActionCopy (Stack stack, int i);
extern NspGtkSignalAction *GetGtkSignalAction (Stack stack, int i);

#endif /* NSP_INC_NspGtkSignalAction */ 

#ifdef NspGtkSignalAction_Private 
static int init_gtksignalaction(NspGtkSignalAction *o,NspTypeGtkSignalAction *type);
static char *nsp_gtksignalaction_type_as_string(void);
static char *nsp_gtksignalaction_type_short_string(NspObject *v);
static AttrTab gtksignalaction_attrs[];
static NspMethods *gtksignalaction_get_methods(void);
/* static int int_gtksignalaction_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkSignalAction_Private */
