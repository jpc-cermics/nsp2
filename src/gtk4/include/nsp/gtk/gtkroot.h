/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkRoot
#define NSP_INC_NspGtkRoot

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

/* NspGtkRoot */

#include <nsp/gtk/gobject.h>

/*
 * NspGtkRoot inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGtkRoot ;
typedef NspTypeGObject NspTypeGtkRoot ;

extern int nsp_type_gtkroot_id;
extern NspTypeGtkRoot *nsp_type_gtkroot;

/* type instances for gobject */

NspTypeGtkRoot *new_type_gtkroot(type_mode mode);

/* instance for NspGtkRoot */

NspGtkRoot *new_gtkroot();

/*
 * Object methods redefined for gtkroot 
 */

#define NULLGTKROOT (NspGtkRoot*) 0


/* from NspGtkRootObj.c */

extern NspGtkRoot *nsp_gtkroot_object (NspObject *O);
extern int IsGtkRootObj (Stack stack, int i);
extern int IsGtkRoot(NspObject *O);
extern NspGtkRoot *GetGtkRootCopy (Stack stack, int i);
extern NspGtkRoot *GetGtkRoot (Stack stack, int i);

#endif /* NSP_INC_NspGtkRoot */ 

#ifdef NspGtkRoot_Private 
static int init_gtkroot(NspGtkRoot *o,NspTypeGtkRoot *type);
static char *nsp_gtkroot_type_as_string(void);
static char *nsp_gtkroot_type_short_string(NspObject *v);
static AttrTab gtkroot_attrs[];
static NspMethods *gtkroot_get_methods(void);
/* static int int_gtkroot_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkRoot_Private */
