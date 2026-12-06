/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkSorter
#define NSP_INC_NspGtkSorter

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

/* NspGtkSorter */

#include <nsp/gtk/gobject.h>

/*
 * NspGtkSorter inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGtkSorter ;
typedef NspTypeGObject NspTypeGtkSorter ;

extern int nsp_type_gtksorter_id;
extern NspTypeGtkSorter *nsp_type_gtksorter;

/* type instances for gobject */

NspTypeGtkSorter *new_type_gtksorter(type_mode mode);

/* instance for NspGtkSorter */

NspGtkSorter *new_gtksorter();

/*
 * Object methods redefined for gtksorter 
 */

#define NULLGTKSORTER (NspGtkSorter*) 0


/* from NspGtkSorterObj.c */

extern NspGtkSorter *nsp_gtksorter_object (NspObject *O);
extern int IsGtkSorterObj (Stack stack, int i);
extern int IsGtkSorter(NspObject *O);
extern NspGtkSorter *GetGtkSorterCopy (Stack stack, int i);
extern NspGtkSorter *GetGtkSorter (Stack stack, int i);

#endif /* NSP_INC_NspGtkSorter */ 

#ifdef NspGtkSorter_Private 
static int init_gtksorter(NspGtkSorter *o,NspTypeGtkSorter *type);
static char *nsp_gtksorter_type_as_string(void);
static char *nsp_gtksorter_type_short_string(NspObject *v);
static AttrTab gtksorter_attrs[];
static NspMethods *gtksorter_get_methods(void);
/* static int int_gtksorter_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkSorter_Private */
