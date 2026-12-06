/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkNeverTrigger
#define NSP_INC_NspGtkNeverTrigger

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

/* NspGtkNeverTrigger */

#include <nsp/gtk/gtkshortcuttrigger.h>

/*
 * NspGtkNeverTrigger inherits from GtkShortcutTrigger
 * just change some type attributes 
 */

typedef NspGtkShortcutTrigger NspGtkNeverTrigger ;
typedef NspTypeGtkShortcutTrigger NspTypeGtkNeverTrigger ;

extern int nsp_type_gtknevertrigger_id;
extern NspTypeGtkNeverTrigger *nsp_type_gtknevertrigger;

/* type instances for gtkshortcuttrigger */

NspTypeGtkNeverTrigger *new_type_gtknevertrigger(type_mode mode);

/* instance for NspGtkNeverTrigger */

NspGtkNeverTrigger *new_gtknevertrigger();

/*
 * Object methods redefined for gtknevertrigger 
 */

#define NULLGTKNEVERTRIGGER (NspGtkNeverTrigger*) 0


/* from NspGtkNeverTriggerObj.c */

extern NspGtkNeverTrigger *nsp_gtknevertrigger_object (NspObject *O);
extern int IsGtkNeverTriggerObj (Stack stack, int i);
extern int IsGtkNeverTrigger(NspObject *O);
extern NspGtkNeverTrigger *GetGtkNeverTriggerCopy (Stack stack, int i);
extern NspGtkNeverTrigger *GetGtkNeverTrigger (Stack stack, int i);

#endif /* NSP_INC_NspGtkNeverTrigger */ 

#ifdef NspGtkNeverTrigger_Private 
static int init_gtknevertrigger(NspGtkNeverTrigger *o,NspTypeGtkNeverTrigger *type);
static char *nsp_gtknevertrigger_type_as_string(void);
static char *nsp_gtknevertrigger_type_short_string(NspObject *v);
static AttrTab gtknevertrigger_attrs[];
static NspMethods *gtknevertrigger_get_methods(void);
/* static int int_gtknevertrigger_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkNeverTrigger_Private */
