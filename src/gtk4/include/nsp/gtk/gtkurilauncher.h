/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkUriLauncher
#define NSP_INC_NspGtkUriLauncher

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

/* NspGtkUriLauncher */

#include <nsp/gtk/gobject.h>

/*
 * NspGtkUriLauncher inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGtkUriLauncher ;
typedef NspTypeGObject NspTypeGtkUriLauncher ;

extern int nsp_type_gtkurilauncher_id;
extern NspTypeGtkUriLauncher *nsp_type_gtkurilauncher;

/* type instances for gobject */

NspTypeGtkUriLauncher *new_type_gtkurilauncher(type_mode mode);

/* instance for NspGtkUriLauncher */

NspGtkUriLauncher *new_gtkurilauncher();

/*
 * Object methods redefined for gtkurilauncher 
 */

#define NULLGTKURILAUNCHER (NspGtkUriLauncher*) 0


/* from NspGtkUriLauncherObj.c */

extern NspGtkUriLauncher *nsp_gtkurilauncher_object (NspObject *O);
extern int IsGtkUriLauncherObj (Stack stack, int i);
extern int IsGtkUriLauncher(NspObject *O);
extern NspGtkUriLauncher *GetGtkUriLauncherCopy (Stack stack, int i);
extern NspGtkUriLauncher *GetGtkUriLauncher (Stack stack, int i);

#endif /* NSP_INC_NspGtkUriLauncher */ 

#ifdef NspGtkUriLauncher_Private 
static int init_gtkurilauncher(NspGtkUriLauncher *o,NspTypeGtkUriLauncher *type);
static char *nsp_gtkurilauncher_type_as_string(void);
static char *nsp_gtkurilauncher_type_short_string(NspObject *v);
static AttrTab gtkurilauncher_attrs[];
static NspMethods *gtkurilauncher_get_methods(void);
/* static int int_gtkurilauncher_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkUriLauncher_Private */
