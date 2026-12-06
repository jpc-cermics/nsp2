/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkMnemonicAction
#define NSP_INC_NspGtkMnemonicAction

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

/* NspGtkMnemonicAction */

#include <nsp/gtk/gtkshortcutaction.h>

/*
 * NspGtkMnemonicAction inherits from GtkShortcutAction
 * just change some type attributes 
 */

typedef NspGtkShortcutAction NspGtkMnemonicAction ;
typedef NspTypeGtkShortcutAction NspTypeGtkMnemonicAction ;

extern int nsp_type_gtkmnemonicaction_id;
extern NspTypeGtkMnemonicAction *nsp_type_gtkmnemonicaction;

/* type instances for gtkshortcutaction */

NspTypeGtkMnemonicAction *new_type_gtkmnemonicaction(type_mode mode);

/* instance for NspGtkMnemonicAction */

NspGtkMnemonicAction *new_gtkmnemonicaction();

/*
 * Object methods redefined for gtkmnemonicaction 
 */

#define NULLGTKMNEMONICACTION (NspGtkMnemonicAction*) 0


/* from NspGtkMnemonicActionObj.c */

extern NspGtkMnemonicAction *nsp_gtkmnemonicaction_object (NspObject *O);
extern int IsGtkMnemonicActionObj (Stack stack, int i);
extern int IsGtkMnemonicAction(NspObject *O);
extern NspGtkMnemonicAction *GetGtkMnemonicActionCopy (Stack stack, int i);
extern NspGtkMnemonicAction *GetGtkMnemonicAction (Stack stack, int i);

#endif /* NSP_INC_NspGtkMnemonicAction */ 

#ifdef NspGtkMnemonicAction_Private 
static int init_gtkmnemonicaction(NspGtkMnemonicAction *o,NspTypeGtkMnemonicAction *type);
static char *nsp_gtkmnemonicaction_type_as_string(void);
static char *nsp_gtkmnemonicaction_type_short_string(NspObject *v);
static AttrTab gtkmnemonicaction_attrs[];
static NspMethods *gtkmnemonicaction_get_methods(void);
/* static int int_gtkmnemonicaction_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkMnemonicAction_Private */
