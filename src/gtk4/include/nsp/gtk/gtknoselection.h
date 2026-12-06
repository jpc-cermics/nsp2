/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkNoSelection
#define NSP_INC_NspGtkNoSelection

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

/* NspGtkNoSelection */

#include <nsp/gtk/gobject.h>

/*
 * NspGtkNoSelection inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGtkNoSelection ;
typedef NspTypeGObject NspTypeGtkNoSelection ;

extern int nsp_type_gtknoselection_id;
extern NspTypeGtkNoSelection *nsp_type_gtknoselection;

/* type instances for gobject */

NspTypeGtkNoSelection *new_type_gtknoselection(type_mode mode);

/* instance for NspGtkNoSelection */

NspGtkNoSelection *new_gtknoselection();

/*
 * Object methods redefined for gtknoselection 
 */

#define NULLGTKNOSELECTION (NspGtkNoSelection*) 0


/* from NspGtkNoSelectionObj.c */

extern NspGtkNoSelection *nsp_gtknoselection_object (NspObject *O);
extern int IsGtkNoSelectionObj (Stack stack, int i);
extern int IsGtkNoSelection(NspObject *O);
extern NspGtkNoSelection *GetGtkNoSelectionCopy (Stack stack, int i);
extern NspGtkNoSelection *GetGtkNoSelection (Stack stack, int i);

#endif /* NSP_INC_NspGtkNoSelection */ 

#ifdef NspGtkNoSelection_Private 
static int init_gtknoselection(NspGtkNoSelection *o,NspTypeGtkNoSelection *type);
static char *nsp_gtknoselection_type_as_string(void);
static char *nsp_gtknoselection_type_short_string(NspObject *v);
static AttrTab gtknoselection_attrs[];
static NspMethods *gtknoselection_get_methods(void);
/* static int int_gtknoselection_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkNoSelection_Private */
