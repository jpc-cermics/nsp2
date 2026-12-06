/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkBuilderScope
#define NSP_INC_NspGtkBuilderScope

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

/* NspGtkBuilderScope */

#include <nsp/gtk/gobject.h>

/*
 * NspGtkBuilderScope inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGtkBuilderScope ;
typedef NspTypeGObject NspTypeGtkBuilderScope ;

extern int nsp_type_gtkbuilderscope_id;
extern NspTypeGtkBuilderScope *nsp_type_gtkbuilderscope;

/* type instances for gobject */

NspTypeGtkBuilderScope *new_type_gtkbuilderscope(type_mode mode);

/* instance for NspGtkBuilderScope */

NspGtkBuilderScope *new_gtkbuilderscope();

/*
 * Object methods redefined for gtkbuilderscope 
 */

#define NULLGTKBUILDERSCOPE (NspGtkBuilderScope*) 0


/* from NspGtkBuilderScopeObj.c */

extern NspGtkBuilderScope *nsp_gtkbuilderscope_object (NspObject *O);
extern int IsGtkBuilderScopeObj (Stack stack, int i);
extern int IsGtkBuilderScope(NspObject *O);
extern NspGtkBuilderScope *GetGtkBuilderScopeCopy (Stack stack, int i);
extern NspGtkBuilderScope *GetGtkBuilderScope (Stack stack, int i);

#endif /* NSP_INC_NspGtkBuilderScope */ 

#ifdef NspGtkBuilderScope_Private 
static int init_gtkbuilderscope(NspGtkBuilderScope *o,NspTypeGtkBuilderScope *type);
static char *nsp_gtkbuilderscope_type_as_string(void);
static char *nsp_gtkbuilderscope_type_short_string(NspObject *v);
static AttrTab gtkbuilderscope_attrs[];
static NspMethods *gtkbuilderscope_get_methods(void);
/* static int int_gtkbuilderscope_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkBuilderScope_Private */
