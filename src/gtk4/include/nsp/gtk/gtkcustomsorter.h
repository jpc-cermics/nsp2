/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkCustomSorter
#define NSP_INC_NspGtkCustomSorter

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

/* NspGtkCustomSorter */

#include <nsp/gtk/gtksorter.h>

/*
 * NspGtkCustomSorter inherits from GtkSorter
 * just change some type attributes 
 */

typedef NspGtkSorter NspGtkCustomSorter ;
typedef NspTypeGtkSorter NspTypeGtkCustomSorter ;

extern int nsp_type_gtkcustomsorter_id;
extern NspTypeGtkCustomSorter *nsp_type_gtkcustomsorter;

/* type instances for gtksorter */

NspTypeGtkCustomSorter *new_type_gtkcustomsorter(type_mode mode);

/* instance for NspGtkCustomSorter */

NspGtkCustomSorter *new_gtkcustomsorter();

/*
 * Object methods redefined for gtkcustomsorter 
 */

#define NULLGTKCUSTOMSORTER (NspGtkCustomSorter*) 0


/* from NspGtkCustomSorterObj.c */

extern NspGtkCustomSorter *nsp_gtkcustomsorter_object (NspObject *O);
extern int IsGtkCustomSorterObj (Stack stack, int i);
extern int IsGtkCustomSorter(NspObject *O);
extern NspGtkCustomSorter *GetGtkCustomSorterCopy (Stack stack, int i);
extern NspGtkCustomSorter *GetGtkCustomSorter (Stack stack, int i);

#endif /* NSP_INC_NspGtkCustomSorter */ 

#ifdef NspGtkCustomSorter_Private 
static int init_gtkcustomsorter(NspGtkCustomSorter *o,NspTypeGtkCustomSorter *type);
static char *nsp_gtkcustomsorter_type_as_string(void);
static char *nsp_gtkcustomsorter_type_short_string(NspObject *v);
static AttrTab gtkcustomsorter_attrs[];
static NspMethods *gtkcustomsorter_get_methods(void);
/* static int int_gtkcustomsorter_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkCustomSorter_Private */
