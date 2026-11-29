/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkSourceSpaceDrawer
#define NSP_INC_NspGtkSourceSpaceDrawer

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

/* NspGtkSourceSpaceDrawer */

#include <nsp/gtk/gobject.h>

/*
 * NspGtkSourceSpaceDrawer inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGtkSourceSpaceDrawer ;
typedef NspTypeGObject NspTypeGtkSourceSpaceDrawer ;

extern int nsp_type_gtksourcespacedrawer_id;
extern NspTypeGtkSourceSpaceDrawer *nsp_type_gtksourcespacedrawer;

/* type instances for gobject */

NspTypeGtkSourceSpaceDrawer *new_type_gtksourcespacedrawer(type_mode mode);

/* instance for NspGtkSourceSpaceDrawer */

NspGtkSourceSpaceDrawer *new_gtksourcespacedrawer();

/*
 * Object methods redefined for gtksourcespacedrawer 
 */

#define NULLGTKSOURCESPACEDRAWER (NspGtkSourceSpaceDrawer*) 0


/* from NspGtkSourceSpaceDrawerObj.c */

extern NspGtkSourceSpaceDrawer *nsp_gtksourcespacedrawer_object (NspObject *O);
extern int IsGtkSourceSpaceDrawerObj (Stack stack, int i);
extern int IsGtkSourceSpaceDrawer(NspObject *O);
extern NspGtkSourceSpaceDrawer *GetGtkSourceSpaceDrawerCopy (Stack stack, int i);
extern NspGtkSourceSpaceDrawer *GetGtkSourceSpaceDrawer (Stack stack, int i);

#endif /* NSP_INC_NspGtkSourceSpaceDrawer */ 

#ifdef NspGtkSourceSpaceDrawer_Private 
static int init_gtksourcespacedrawer(NspGtkSourceSpaceDrawer *o,NspTypeGtkSourceSpaceDrawer *type);
static char *nsp_gtksourcespacedrawer_type_as_string(void);
static char *nsp_gtksourcespacedrawer_type_short_string(NspObject *v);
static AttrTab gtksourcespacedrawer_attrs[];
static NspMethods *gtksourcespacedrawer_get_methods(void);
/* static int int_gtksourcespacedrawer_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkSourceSpaceDrawer_Private */
