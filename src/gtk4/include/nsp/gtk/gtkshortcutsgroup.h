/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkShortcutsGroup
#define NSP_INC_NspGtkShortcutsGroup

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

/* NspGtkShortcutsGroup */

#include <nsp/gtk/gtkbox.h>

/*
 * NspGtkShortcutsGroup inherits from GtkBox
 * just change some type attributes 
 */

typedef NspGtkBox NspGtkShortcutsGroup ;
typedef NspTypeGtkBox NspTypeGtkShortcutsGroup ;

extern int nsp_type_gtkshortcutsgroup_id;
extern NspTypeGtkShortcutsGroup *nsp_type_gtkshortcutsgroup;

/* type instances for gtkbox */

NspTypeGtkShortcutsGroup *new_type_gtkshortcutsgroup(type_mode mode);

/* instance for NspGtkShortcutsGroup */

NspGtkShortcutsGroup *new_gtkshortcutsgroup();

/*
 * Object methods redefined for gtkshortcutsgroup 
 */

#define NULLGTKSHORTCUTSGROUP (NspGtkShortcutsGroup*) 0


/* from NspGtkShortcutsGroupObj.c */

extern NspGtkShortcutsGroup *nsp_gtkshortcutsgroup_object (NspObject *O);
extern int IsGtkShortcutsGroupObj (Stack stack, int i);
extern int IsGtkShortcutsGroup(NspObject *O);
extern NspGtkShortcutsGroup *GetGtkShortcutsGroupCopy (Stack stack, int i);
extern NspGtkShortcutsGroup *GetGtkShortcutsGroup (Stack stack, int i);

#endif /* NSP_INC_NspGtkShortcutsGroup */ 

#ifdef NspGtkShortcutsGroup_Private 
static int init_gtkshortcutsgroup(NspGtkShortcutsGroup *o,NspTypeGtkShortcutsGroup *type);
static char *nsp_gtkshortcutsgroup_type_as_string(void);
static char *nsp_gtkshortcutsgroup_type_short_string(NspObject *v);
static AttrTab gtkshortcutsgroup_attrs[];
static NspMethods *gtkshortcutsgroup_get_methods(void);
/* static int int_gtkshortcutsgroup_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkShortcutsGroup_Private */
