/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkNumericSorter
#define NSP_INC_NspGtkNumericSorter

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

/* NspGtkNumericSorter */

#include <nsp/gtk/gtksorter.h>

/*
 * NspGtkNumericSorter inherits from GtkSorter
 * just change some type attributes 
 */

typedef NspGtkSorter NspGtkNumericSorter ;
typedef NspTypeGtkSorter NspTypeGtkNumericSorter ;

extern int nsp_type_gtknumericsorter_id;
extern NspTypeGtkNumericSorter *nsp_type_gtknumericsorter;

/* type instances for gtksorter */

NspTypeGtkNumericSorter *new_type_gtknumericsorter(type_mode mode);

/* instance for NspGtkNumericSorter */

NspGtkNumericSorter *new_gtknumericsorter();

/*
 * Object methods redefined for gtknumericsorter 
 */

#define NULLGTKNUMERICSORTER (NspGtkNumericSorter*) 0


/* from NspGtkNumericSorterObj.c */

extern NspGtkNumericSorter *nsp_gtknumericsorter_object (NspObject *O);
extern int IsGtkNumericSorterObj (Stack stack, int i);
extern int IsGtkNumericSorter(NspObject *O);
extern NspGtkNumericSorter *GetGtkNumericSorterCopy (Stack stack, int i);
extern NspGtkNumericSorter *GetGtkNumericSorter (Stack stack, int i);

#endif /* NSP_INC_NspGtkNumericSorter */ 

#ifdef NspGtkNumericSorter_Private 
static int init_gtknumericsorter(NspGtkNumericSorter *o,NspTypeGtkNumericSorter *type);
static char *nsp_gtknumericsorter_type_as_string(void);
static char *nsp_gtknumericsorter_type_short_string(NspObject *v);
static AttrTab gtknumericsorter_attrs[];
static NspMethods *gtknumericsorter_get_methods(void);
/* static int int_gtknumericsorter_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkNumericSorter_Private */
