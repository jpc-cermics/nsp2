/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGdkToplevel
#define NSP_INC_NspGdkToplevel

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

/* NspGdkToplevel */

#include <nsp/gtk/gobject.h>

/*
 * NspGdkToplevel inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGdkToplevel ;
typedef NspTypeGObject NspTypeGdkToplevel ;

extern int nsp_type_gdktoplevel_id;
extern NspTypeGdkToplevel *nsp_type_gdktoplevel;

/* type instances for gobject */

NspTypeGdkToplevel *new_type_gdktoplevel(type_mode mode);

/* instance for NspGdkToplevel */

NspGdkToplevel *new_gdktoplevel();

/*
 * Object methods redefined for gdktoplevel 
 */

#define NULLGDKTOPLEVEL (NspGdkToplevel*) 0


/* from NspGdkToplevelObj.c */

extern NspGdkToplevel *nsp_gdktoplevel_object (NspObject *O);
extern int IsGdkToplevelObj (Stack stack, int i);
extern int IsGdkToplevel(NspObject *O);
extern NspGdkToplevel *GetGdkToplevelCopy (Stack stack, int i);
extern NspGdkToplevel *GetGdkToplevel (Stack stack, int i);

#endif /* NSP_INC_NspGdkToplevel */ 

#ifdef NspGdkToplevel_Private 
static int init_gdktoplevel(NspGdkToplevel *o,NspTypeGdkToplevel *type);
static char *nsp_gdktoplevel_type_as_string(void);
static char *nsp_gdktoplevel_type_short_string(NspObject *v);
static AttrTab gdktoplevel_attrs[];
static NspMethods *gdktoplevel_get_methods(void);
/* static int int_gdktoplevel_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGdkToplevel_Private */
