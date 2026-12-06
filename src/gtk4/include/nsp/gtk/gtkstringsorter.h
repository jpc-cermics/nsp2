/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkStringSorter
#define NSP_INC_NspGtkStringSorter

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

/* NspGtkStringSorter */

#include <nsp/gtk/gtksorter.h>

/*
 * NspGtkStringSorter inherits from GtkSorter
 * just change some type attributes 
 */

typedef NspGtkSorter NspGtkStringSorter ;
typedef NspTypeGtkSorter NspTypeGtkStringSorter ;

extern int nsp_type_gtkstringsorter_id;
extern NspTypeGtkStringSorter *nsp_type_gtkstringsorter;

/* type instances for gtksorter */

NspTypeGtkStringSorter *new_type_gtkstringsorter(type_mode mode);

/* instance for NspGtkStringSorter */

NspGtkStringSorter *new_gtkstringsorter();

/*
 * Object methods redefined for gtkstringsorter 
 */

#define NULLGTKSTRINGSORTER (NspGtkStringSorter*) 0


/* from NspGtkStringSorterObj.c */

extern NspGtkStringSorter *nsp_gtkstringsorter_object (NspObject *O);
extern int IsGtkStringSorterObj (Stack stack, int i);
extern int IsGtkStringSorter(NspObject *O);
extern NspGtkStringSorter *GetGtkStringSorterCopy (Stack stack, int i);
extern NspGtkStringSorter *GetGtkStringSorter (Stack stack, int i);

#endif /* NSP_INC_NspGtkStringSorter */ 

#ifdef NspGtkStringSorter_Private 
static int init_gtkstringsorter(NspGtkStringSorter *o,NspTypeGtkStringSorter *type);
static char *nsp_gtkstringsorter_type_as_string(void);
static char *nsp_gtkstringsorter_type_short_string(NspObject *v);
static AttrTab gtkstringsorter_attrs[];
static NspMethods *gtkstringsorter_get_methods(void);
/* static int int_gtkstringsorter_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkStringSorter_Private */
