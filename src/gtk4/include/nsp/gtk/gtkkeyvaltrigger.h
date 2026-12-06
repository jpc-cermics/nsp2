/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkKeyvalTrigger
#define NSP_INC_NspGtkKeyvalTrigger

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

/* NspGtkKeyvalTrigger */

#include <nsp/gtk/gtkshortcuttrigger.h>

/*
 * NspGtkKeyvalTrigger inherits from GtkShortcutTrigger
 * just change some type attributes 
 */

typedef NspGtkShortcutTrigger NspGtkKeyvalTrigger ;
typedef NspTypeGtkShortcutTrigger NspTypeGtkKeyvalTrigger ;

extern int nsp_type_gtkkeyvaltrigger_id;
extern NspTypeGtkKeyvalTrigger *nsp_type_gtkkeyvaltrigger;

/* type instances for gtkshortcuttrigger */

NspTypeGtkKeyvalTrigger *new_type_gtkkeyvaltrigger(type_mode mode);

/* instance for NspGtkKeyvalTrigger */

NspGtkKeyvalTrigger *new_gtkkeyvaltrigger();

/*
 * Object methods redefined for gtkkeyvaltrigger 
 */

#define NULLGTKKEYVALTRIGGER (NspGtkKeyvalTrigger*) 0


/* from NspGtkKeyvalTriggerObj.c */

extern NspGtkKeyvalTrigger *nsp_gtkkeyvaltrigger_object (NspObject *O);
extern int IsGtkKeyvalTriggerObj (Stack stack, int i);
extern int IsGtkKeyvalTrigger(NspObject *O);
extern NspGtkKeyvalTrigger *GetGtkKeyvalTriggerCopy (Stack stack, int i);
extern NspGtkKeyvalTrigger *GetGtkKeyvalTrigger (Stack stack, int i);

#endif /* NSP_INC_NspGtkKeyvalTrigger */ 

#ifdef NspGtkKeyvalTrigger_Private 
static int init_gtkkeyvaltrigger(NspGtkKeyvalTrigger *o,NspTypeGtkKeyvalTrigger *type);
static char *nsp_gtkkeyvaltrigger_type_as_string(void);
static char *nsp_gtkkeyvaltrigger_type_short_string(NspObject *v);
static AttrTab gtkkeyvaltrigger_attrs[];
static NspMethods *gtkkeyvaltrigger_get_methods(void);
/* static int int_gtkkeyvaltrigger_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkKeyvalTrigger_Private */
