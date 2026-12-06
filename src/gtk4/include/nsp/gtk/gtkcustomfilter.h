/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkCustomFilter
#define NSP_INC_NspGtkCustomFilter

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

/* NspGtkCustomFilter */

#include <nsp/gtk/gtkfilter.h>

/*
 * NspGtkCustomFilter inherits from GtkFilter
 * just change some type attributes 
 */

typedef NspGtkFilter NspGtkCustomFilter ;
typedef NspTypeGtkFilter NspTypeGtkCustomFilter ;

extern int nsp_type_gtkcustomfilter_id;
extern NspTypeGtkCustomFilter *nsp_type_gtkcustomfilter;

/* type instances for gtkfilter */

NspTypeGtkCustomFilter *new_type_gtkcustomfilter(type_mode mode);

/* instance for NspGtkCustomFilter */

NspGtkCustomFilter *new_gtkcustomfilter();

/*
 * Object methods redefined for gtkcustomfilter 
 */

#define NULLGTKCUSTOMFILTER (NspGtkCustomFilter*) 0


/* from NspGtkCustomFilterObj.c */

extern NspGtkCustomFilter *nsp_gtkcustomfilter_object (NspObject *O);
extern int IsGtkCustomFilterObj (Stack stack, int i);
extern int IsGtkCustomFilter(NspObject *O);
extern NspGtkCustomFilter *GetGtkCustomFilterCopy (Stack stack, int i);
extern NspGtkCustomFilter *GetGtkCustomFilter (Stack stack, int i);

#endif /* NSP_INC_NspGtkCustomFilter */ 

#ifdef NspGtkCustomFilter_Private 
static int init_gtkcustomfilter(NspGtkCustomFilter *o,NspTypeGtkCustomFilter *type);
static char *nsp_gtkcustomfilter_type_as_string(void);
static char *nsp_gtkcustomfilter_type_short_string(NspObject *v);
static AttrTab gtkcustomfilter_attrs[];
static NspMethods *gtkcustomfilter_get_methods(void);
/* static int int_gtkcustomfilter_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkCustomFilter_Private */
