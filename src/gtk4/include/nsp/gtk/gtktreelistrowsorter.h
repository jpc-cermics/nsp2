/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkTreeListRowSorter
#define NSP_INC_NspGtkTreeListRowSorter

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

/* NspGtkTreeListRowSorter */

#include <nsp/gtk/gtksorter.h>

/*
 * NspGtkTreeListRowSorter inherits from GtkSorter
 * just change some type attributes 
 */

typedef NspGtkSorter NspGtkTreeListRowSorter ;
typedef NspTypeGtkSorter NspTypeGtkTreeListRowSorter ;

extern int nsp_type_gtktreelistrowsorter_id;
extern NspTypeGtkTreeListRowSorter *nsp_type_gtktreelistrowsorter;

/* type instances for gtksorter */

NspTypeGtkTreeListRowSorter *new_type_gtktreelistrowsorter(type_mode mode);

/* instance for NspGtkTreeListRowSorter */

NspGtkTreeListRowSorter *new_gtktreelistrowsorter();

/*
 * Object methods redefined for gtktreelistrowsorter 
 */

#define NULLGTKTREELISTROWSORTER (NspGtkTreeListRowSorter*) 0


/* from NspGtkTreeListRowSorterObj.c */

extern NspGtkTreeListRowSorter *nsp_gtktreelistrowsorter_object (NspObject *O);
extern int IsGtkTreeListRowSorterObj (Stack stack, int i);
extern int IsGtkTreeListRowSorter(NspObject *O);
extern NspGtkTreeListRowSorter *GetGtkTreeListRowSorterCopy (Stack stack, int i);
extern NspGtkTreeListRowSorter *GetGtkTreeListRowSorter (Stack stack, int i);

#endif /* NSP_INC_NspGtkTreeListRowSorter */ 

#ifdef NspGtkTreeListRowSorter_Private 
static int init_gtktreelistrowsorter(NspGtkTreeListRowSorter *o,NspTypeGtkTreeListRowSorter *type);
static char *nsp_gtktreelistrowsorter_type_as_string(void);
static char *nsp_gtktreelistrowsorter_type_short_string(NspObject *v);
static AttrTab gtktreelistrowsorter_attrs[];
static NspMethods *gtktreelistrowsorter_get_methods(void);
/* static int int_gtktreelistrowsorter_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkTreeListRowSorter_Private */
