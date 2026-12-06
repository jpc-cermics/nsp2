/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkColumnViewRow
#define NSP_INC_NspGtkColumnViewRow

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

/* NspGtkColumnViewRow */

#include <nsp/gtk/gobject.h>

/*
 * NspGtkColumnViewRow inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGtkColumnViewRow ;
typedef NspTypeGObject NspTypeGtkColumnViewRow ;

extern int nsp_type_gtkcolumnviewrow_id;
extern NspTypeGtkColumnViewRow *nsp_type_gtkcolumnviewrow;

/* type instances for gobject */

NspTypeGtkColumnViewRow *new_type_gtkcolumnviewrow(type_mode mode);

/* instance for NspGtkColumnViewRow */

NspGtkColumnViewRow *new_gtkcolumnviewrow();

/*
 * Object methods redefined for gtkcolumnviewrow 
 */

#define NULLGTKCOLUMNVIEWROW (NspGtkColumnViewRow*) 0


/* from NspGtkColumnViewRowObj.c */

extern NspGtkColumnViewRow *nsp_gtkcolumnviewrow_object (NspObject *O);
extern int IsGtkColumnViewRowObj (Stack stack, int i);
extern int IsGtkColumnViewRow(NspObject *O);
extern NspGtkColumnViewRow *GetGtkColumnViewRowCopy (Stack stack, int i);
extern NspGtkColumnViewRow *GetGtkColumnViewRow (Stack stack, int i);

#endif /* NSP_INC_NspGtkColumnViewRow */ 

#ifdef NspGtkColumnViewRow_Private 
static int init_gtkcolumnviewrow(NspGtkColumnViewRow *o,NspTypeGtkColumnViewRow *type);
static char *nsp_gtkcolumnviewrow_type_as_string(void);
static char *nsp_gtkcolumnviewrow_type_short_string(NspObject *v);
static AttrTab gtkcolumnviewrow_attrs[];
static NspMethods *gtkcolumnviewrow_get_methods(void);
/* static int int_gtkcolumnviewrow_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkColumnViewRow_Private */
