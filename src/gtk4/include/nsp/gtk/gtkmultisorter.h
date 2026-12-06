/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkMultiSorter
#define NSP_INC_NspGtkMultiSorter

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

/* NspGtkMultiSorter */

#include <nsp/gtk/gtksorter.h>

/*
 * NspGtkMultiSorter inherits from GtkSorter
 * just change some type attributes 
 */

typedef NspGtkSorter NspGtkMultiSorter ;
typedef NspTypeGtkSorter NspTypeGtkMultiSorter ;

extern int nsp_type_gtkmultisorter_id;
extern NspTypeGtkMultiSorter *nsp_type_gtkmultisorter;

/* type instances for gtksorter */

NspTypeGtkMultiSorter *new_type_gtkmultisorter(type_mode mode);

/* instance for NspGtkMultiSorter */

NspGtkMultiSorter *new_gtkmultisorter();

/*
 * Object methods redefined for gtkmultisorter 
 */

#define NULLGTKMULTISORTER (NspGtkMultiSorter*) 0


/* from NspGtkMultiSorterObj.c */

extern NspGtkMultiSorter *nsp_gtkmultisorter_object (NspObject *O);
extern int IsGtkMultiSorterObj (Stack stack, int i);
extern int IsGtkMultiSorter(NspObject *O);
extern NspGtkMultiSorter *GetGtkMultiSorterCopy (Stack stack, int i);
extern NspGtkMultiSorter *GetGtkMultiSorter (Stack stack, int i);

#endif /* NSP_INC_NspGtkMultiSorter */ 

#ifdef NspGtkMultiSorter_Private 
static int init_gtkmultisorter(NspGtkMultiSorter *o,NspTypeGtkMultiSorter *type);
static char *nsp_gtkmultisorter_type_as_string(void);
static char *nsp_gtkmultisorter_type_short_string(NspObject *v);
static AttrTab gtkmultisorter_attrs[];
static NspMethods *gtkmultisorter_get_methods(void);
/* static int int_gtkmultisorter_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkMultiSorter_Private */
