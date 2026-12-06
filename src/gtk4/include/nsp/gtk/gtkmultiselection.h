/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkMultiSelection
#define NSP_INC_NspGtkMultiSelection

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

/* NspGtkMultiSelection */

#include <nsp/gtk/gobject.h>

/*
 * NspGtkMultiSelection inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGtkMultiSelection ;
typedef NspTypeGObject NspTypeGtkMultiSelection ;

extern int nsp_type_gtkmultiselection_id;
extern NspTypeGtkMultiSelection *nsp_type_gtkmultiselection;

/* type instances for gobject */

NspTypeGtkMultiSelection *new_type_gtkmultiselection(type_mode mode);

/* instance for NspGtkMultiSelection */

NspGtkMultiSelection *new_gtkmultiselection();

/*
 * Object methods redefined for gtkmultiselection 
 */

#define NULLGTKMULTISELECTION (NspGtkMultiSelection*) 0


/* from NspGtkMultiSelectionObj.c */

extern NspGtkMultiSelection *nsp_gtkmultiselection_object (NspObject *O);
extern int IsGtkMultiSelectionObj (Stack stack, int i);
extern int IsGtkMultiSelection(NspObject *O);
extern NspGtkMultiSelection *GetGtkMultiSelectionCopy (Stack stack, int i);
extern NspGtkMultiSelection *GetGtkMultiSelection (Stack stack, int i);

#endif /* NSP_INC_NspGtkMultiSelection */ 

#ifdef NspGtkMultiSelection_Private 
static int init_gtkmultiselection(NspGtkMultiSelection *o,NspTypeGtkMultiSelection *type);
static char *nsp_gtkmultiselection_type_as_string(void);
static char *nsp_gtkmultiselection_type_short_string(NspObject *v);
static AttrTab gtkmultiselection_attrs[];
static NspMethods *gtkmultiselection_get_methods(void);
/* static int int_gtkmultiselection_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkMultiSelection_Private */
