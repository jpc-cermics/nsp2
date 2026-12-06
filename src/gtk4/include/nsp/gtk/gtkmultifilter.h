/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkMultiFilter
#define NSP_INC_NspGtkMultiFilter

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

/* NspGtkMultiFilter */

#include <nsp/gtk/gtkfilter.h>

/*
 * NspGtkMultiFilter inherits from GtkFilter
 * just change some type attributes 
 */

typedef NspGtkFilter NspGtkMultiFilter ;
typedef NspTypeGtkFilter NspTypeGtkMultiFilter ;

extern int nsp_type_gtkmultifilter_id;
extern NspTypeGtkMultiFilter *nsp_type_gtkmultifilter;

/* type instances for gtkfilter */

NspTypeGtkMultiFilter *new_type_gtkmultifilter(type_mode mode);

/* instance for NspGtkMultiFilter */

NspGtkMultiFilter *new_gtkmultifilter();

/*
 * Object methods redefined for gtkmultifilter 
 */

#define NULLGTKMULTIFILTER (NspGtkMultiFilter*) 0


/* from NspGtkMultiFilterObj.c */

extern NspGtkMultiFilter *nsp_gtkmultifilter_object (NspObject *O);
extern int IsGtkMultiFilterObj (Stack stack, int i);
extern int IsGtkMultiFilter(NspObject *O);
extern NspGtkMultiFilter *GetGtkMultiFilterCopy (Stack stack, int i);
extern NspGtkMultiFilter *GetGtkMultiFilter (Stack stack, int i);

#endif /* NSP_INC_NspGtkMultiFilter */ 

#ifdef NspGtkMultiFilter_Private 
static int init_gtkmultifilter(NspGtkMultiFilter *o,NspTypeGtkMultiFilter *type);
static char *nsp_gtkmultifilter_type_as_string(void);
static char *nsp_gtkmultifilter_type_short_string(NspObject *v);
static AttrTab gtkmultifilter_attrs[];
static NspMethods *gtkmultifilter_get_methods(void);
/* static int int_gtkmultifilter_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkMultiFilter_Private */
