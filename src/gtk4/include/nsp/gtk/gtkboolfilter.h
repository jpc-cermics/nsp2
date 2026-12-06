/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkBoolFilter
#define NSP_INC_NspGtkBoolFilter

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

/* NspGtkBoolFilter */

#include <nsp/gtk/gtkfilter.h>

/*
 * NspGtkBoolFilter inherits from GtkFilter
 * just change some type attributes 
 */

typedef NspGtkFilter NspGtkBoolFilter ;
typedef NspTypeGtkFilter NspTypeGtkBoolFilter ;

extern int nsp_type_gtkboolfilter_id;
extern NspTypeGtkBoolFilter *nsp_type_gtkboolfilter;

/* type instances for gtkfilter */

NspTypeGtkBoolFilter *new_type_gtkboolfilter(type_mode mode);

/* instance for NspGtkBoolFilter */

NspGtkBoolFilter *new_gtkboolfilter();

/*
 * Object methods redefined for gtkboolfilter 
 */

#define NULLGTKBOOLFILTER (NspGtkBoolFilter*) 0


/* from NspGtkBoolFilterObj.c */

extern NspGtkBoolFilter *nsp_gtkboolfilter_object (NspObject *O);
extern int IsGtkBoolFilterObj (Stack stack, int i);
extern int IsGtkBoolFilter(NspObject *O);
extern NspGtkBoolFilter *GetGtkBoolFilterCopy (Stack stack, int i);
extern NspGtkBoolFilter *GetGtkBoolFilter (Stack stack, int i);

#endif /* NSP_INC_NspGtkBoolFilter */ 

#ifdef NspGtkBoolFilter_Private 
static int init_gtkboolfilter(NspGtkBoolFilter *o,NspTypeGtkBoolFilter *type);
static char *nsp_gtkboolfilter_type_as_string(void);
static char *nsp_gtkboolfilter_type_short_string(NspObject *v);
static AttrTab gtkboolfilter_attrs[];
static NspMethods *gtkboolfilter_get_methods(void);
/* static int int_gtkboolfilter_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkBoolFilter_Private */
