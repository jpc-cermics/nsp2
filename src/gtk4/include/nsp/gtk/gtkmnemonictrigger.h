/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkMnemonicTrigger
#define NSP_INC_NspGtkMnemonicTrigger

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

/* NspGtkMnemonicTrigger */

#include <nsp/gtk/gtkshortcuttrigger.h>

/*
 * NspGtkMnemonicTrigger inherits from GtkShortcutTrigger
 * just change some type attributes 
 */

typedef NspGtkShortcutTrigger NspGtkMnemonicTrigger ;
typedef NspTypeGtkShortcutTrigger NspTypeGtkMnemonicTrigger ;

extern int nsp_type_gtkmnemonictrigger_id;
extern NspTypeGtkMnemonicTrigger *nsp_type_gtkmnemonictrigger;

/* type instances for gtkshortcuttrigger */

NspTypeGtkMnemonicTrigger *new_type_gtkmnemonictrigger(type_mode mode);

/* instance for NspGtkMnemonicTrigger */

NspGtkMnemonicTrigger *new_gtkmnemonictrigger();

/*
 * Object methods redefined for gtkmnemonictrigger 
 */

#define NULLGTKMNEMONICTRIGGER (NspGtkMnemonicTrigger*) 0


/* from NspGtkMnemonicTriggerObj.c */

extern NspGtkMnemonicTrigger *nsp_gtkmnemonictrigger_object (NspObject *O);
extern int IsGtkMnemonicTriggerObj (Stack stack, int i);
extern int IsGtkMnemonicTrigger(NspObject *O);
extern NspGtkMnemonicTrigger *GetGtkMnemonicTriggerCopy (Stack stack, int i);
extern NspGtkMnemonicTrigger *GetGtkMnemonicTrigger (Stack stack, int i);

#endif /* NSP_INC_NspGtkMnemonicTrigger */ 

#ifdef NspGtkMnemonicTrigger_Private 
static int init_gtkmnemonictrigger(NspGtkMnemonicTrigger *o,NspTypeGtkMnemonicTrigger *type);
static char *nsp_gtkmnemonictrigger_type_as_string(void);
static char *nsp_gtkmnemonictrigger_type_short_string(NspObject *v);
static AttrTab gtkmnemonictrigger_attrs[];
static NspMethods *gtkmnemonictrigger_get_methods(void);
/* static int int_gtkmnemonictrigger_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkMnemonicTrigger_Private */
