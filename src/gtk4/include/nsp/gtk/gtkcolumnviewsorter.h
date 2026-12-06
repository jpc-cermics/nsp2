/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkColumnViewSorter
#define NSP_INC_NspGtkColumnViewSorter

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

/* NspGtkColumnViewSorter */

#include <nsp/gtk/gtksorter.h>

/*
 * NspGtkColumnViewSorter inherits from GtkSorter
 * just change some type attributes 
 */

typedef NspGtkSorter NspGtkColumnViewSorter ;
typedef NspTypeGtkSorter NspTypeGtkColumnViewSorter ;

extern int nsp_type_gtkcolumnviewsorter_id;
extern NspTypeGtkColumnViewSorter *nsp_type_gtkcolumnviewsorter;

/* type instances for gtksorter */

NspTypeGtkColumnViewSorter *new_type_gtkcolumnviewsorter(type_mode mode);

/* instance for NspGtkColumnViewSorter */

NspGtkColumnViewSorter *new_gtkcolumnviewsorter();

/*
 * Object methods redefined for gtkcolumnviewsorter 
 */

#define NULLGTKCOLUMNVIEWSORTER (NspGtkColumnViewSorter*) 0


/* from NspGtkColumnViewSorterObj.c */

extern NspGtkColumnViewSorter *nsp_gtkcolumnviewsorter_object (NspObject *O);
extern int IsGtkColumnViewSorterObj (Stack stack, int i);
extern int IsGtkColumnViewSorter(NspObject *O);
extern NspGtkColumnViewSorter *GetGtkColumnViewSorterCopy (Stack stack, int i);
extern NspGtkColumnViewSorter *GetGtkColumnViewSorter (Stack stack, int i);

#endif /* NSP_INC_NspGtkColumnViewSorter */ 

#ifdef NspGtkColumnViewSorter_Private 
static int init_gtkcolumnviewsorter(NspGtkColumnViewSorter *o,NspTypeGtkColumnViewSorter *type);
static char *nsp_gtkcolumnviewsorter_type_as_string(void);
static char *nsp_gtkcolumnviewsorter_type_short_string(NspObject *v);
static AttrTab gtkcolumnviewsorter_attrs[];
static NspMethods *gtkcolumnviewsorter_get_methods(void);
/* static int int_gtkcolumnviewsorter_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkColumnViewSorter_Private */
