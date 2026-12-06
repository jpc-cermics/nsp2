/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkSingleSelection
#define NSP_INC_NspGtkSingleSelection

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

/* NspGtkSingleSelection */

#include <nsp/gtk/gobject.h>

/*
 * NspGtkSingleSelection inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGtkSingleSelection ;
typedef NspTypeGObject NspTypeGtkSingleSelection ;

extern int nsp_type_gtksingleselection_id;
extern NspTypeGtkSingleSelection *nsp_type_gtksingleselection;

/* type instances for gobject */

NspTypeGtkSingleSelection *new_type_gtksingleselection(type_mode mode);

/* instance for NspGtkSingleSelection */

NspGtkSingleSelection *new_gtksingleselection();

/*
 * Object methods redefined for gtksingleselection 
 */

#define NULLGTKSINGLESELECTION (NspGtkSingleSelection*) 0


/* from NspGtkSingleSelectionObj.c */

extern NspGtkSingleSelection *nsp_gtksingleselection_object (NspObject *O);
extern int IsGtkSingleSelectionObj (Stack stack, int i);
extern int IsGtkSingleSelection(NspObject *O);
extern NspGtkSingleSelection *GetGtkSingleSelectionCopy (Stack stack, int i);
extern NspGtkSingleSelection *GetGtkSingleSelection (Stack stack, int i);

#endif /* NSP_INC_NspGtkSingleSelection */ 

#ifdef NspGtkSingleSelection_Private 
static int init_gtksingleselection(NspGtkSingleSelection *o,NspTypeGtkSingleSelection *type);
static char *nsp_gtksingleselection_type_as_string(void);
static char *nsp_gtksingleselection_type_short_string(NspObject *v);
static AttrTab gtksingleselection_attrs[];
static NspMethods *gtksingleselection_get_methods(void);
/* static int int_gtksingleselection_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkSingleSelection_Private */
