/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkFilter
#define NSP_INC_NspGtkFilter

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

/* NspGtkFilter */

#include <nsp/gtk/gobject.h>

/*
 * NspGtkFilter inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGtkFilter ;
typedef NspTypeGObject NspTypeGtkFilter ;

extern int nsp_type_gtkfilter_id;
extern NspTypeGtkFilter *nsp_type_gtkfilter;

/* type instances for gobject */

NspTypeGtkFilter *new_type_gtkfilter(type_mode mode);

/* instance for NspGtkFilter */

NspGtkFilter *new_gtkfilter();

/*
 * Object methods redefined for gtkfilter 
 */

#define NULLGTKFILTER (NspGtkFilter*) 0


/* from NspGtkFilterObj.c */

extern NspGtkFilter *nsp_gtkfilter_object (NspObject *O);
extern int IsGtkFilterObj (Stack stack, int i);
extern int IsGtkFilter(NspObject *O);
extern NspGtkFilter *GetGtkFilterCopy (Stack stack, int i);
extern NspGtkFilter *GetGtkFilter (Stack stack, int i);

#endif /* NSP_INC_NspGtkFilter */ 

#ifdef NspGtkFilter_Private 
static int init_gtkfilter(NspGtkFilter *o,NspTypeGtkFilter *type);
static char *nsp_gtkfilter_type_as_string(void);
static char *nsp_gtkfilter_type_short_string(NspObject *v);
static AttrTab gtkfilter_attrs[];
static NspMethods *gtkfilter_get_methods(void);
/* static int int_gtkfilter_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkFilter_Private */
