/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkTreeListRow
#define NSP_INC_NspGtkTreeListRow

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

/* NspGtkTreeListRow */

#include <nsp/gtk/gobject.h>

/*
 * NspGtkTreeListRow inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGtkTreeListRow ;
typedef NspTypeGObject NspTypeGtkTreeListRow ;

extern int nsp_type_gtktreelistrow_id;
extern NspTypeGtkTreeListRow *nsp_type_gtktreelistrow;

/* type instances for gobject */

NspTypeGtkTreeListRow *new_type_gtktreelistrow(type_mode mode);

/* instance for NspGtkTreeListRow */

NspGtkTreeListRow *new_gtktreelistrow();

/*
 * Object methods redefined for gtktreelistrow 
 */

#define NULLGTKTREELISTROW (NspGtkTreeListRow*) 0


/* from NspGtkTreeListRowObj.c */

extern NspGtkTreeListRow *nsp_gtktreelistrow_object (NspObject *O);
extern int IsGtkTreeListRowObj (Stack stack, int i);
extern int IsGtkTreeListRow(NspObject *O);
extern NspGtkTreeListRow *GetGtkTreeListRowCopy (Stack stack, int i);
extern NspGtkTreeListRow *GetGtkTreeListRow (Stack stack, int i);

#endif /* NSP_INC_NspGtkTreeListRow */ 

#ifdef NspGtkTreeListRow_Private 
static int init_gtktreelistrow(NspGtkTreeListRow *o,NspTypeGtkTreeListRow *type);
static char *nsp_gtktreelistrow_type_as_string(void);
static char *nsp_gtktreelistrow_type_short_string(NspObject *v);
static AttrTab gtktreelistrow_attrs[];
static NspMethods *gtktreelistrow_get_methods(void);
/* static int int_gtktreelistrow_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkTreeListRow_Private */
