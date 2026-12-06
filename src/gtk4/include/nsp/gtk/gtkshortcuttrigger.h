/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkShortcutTrigger
#define NSP_INC_NspGtkShortcutTrigger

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

/* NspGtkShortcutTrigger */

#include <nsp/gtk/gobject.h>

/*
 * NspGtkShortcutTrigger inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGtkShortcutTrigger ;
typedef NspTypeGObject NspTypeGtkShortcutTrigger ;

extern int nsp_type_gtkshortcuttrigger_id;
extern NspTypeGtkShortcutTrigger *nsp_type_gtkshortcuttrigger;

/* type instances for gobject */

NspTypeGtkShortcutTrigger *new_type_gtkshortcuttrigger(type_mode mode);

/* instance for NspGtkShortcutTrigger */

NspGtkShortcutTrigger *new_gtkshortcuttrigger();

/*
 * Object methods redefined for gtkshortcuttrigger 
 */

#define NULLGTKSHORTCUTTRIGGER (NspGtkShortcutTrigger*) 0


/* from NspGtkShortcutTriggerObj.c */

extern NspGtkShortcutTrigger *nsp_gtkshortcuttrigger_object (NspObject *O);
extern int IsGtkShortcutTriggerObj (Stack stack, int i);
extern int IsGtkShortcutTrigger(NspObject *O);
extern NspGtkShortcutTrigger *GetGtkShortcutTriggerCopy (Stack stack, int i);
extern NspGtkShortcutTrigger *GetGtkShortcutTrigger (Stack stack, int i);

#endif /* NSP_INC_NspGtkShortcutTrigger */ 

#ifdef NspGtkShortcutTrigger_Private 
static int init_gtkshortcuttrigger(NspGtkShortcutTrigger *o,NspTypeGtkShortcutTrigger *type);
static char *nsp_gtkshortcuttrigger_type_as_string(void);
static char *nsp_gtkshortcuttrigger_type_short_string(NspObject *v);
static AttrTab gtkshortcuttrigger_attrs[];
static NspMethods *gtkshortcuttrigger_get_methods(void);
/* static int int_gtkshortcuttrigger_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkShortcutTrigger_Private */
