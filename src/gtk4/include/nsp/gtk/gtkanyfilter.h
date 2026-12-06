/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkAnyFilter
#define NSP_INC_NspGtkAnyFilter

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

/* NspGtkAnyFilter */

#include <nsp/gtk/gtkmultifilter.h>

/*
 * NspGtkAnyFilter inherits from GtkMultiFilter
 * just change some type attributes 
 */

typedef NspGtkMultiFilter NspGtkAnyFilter ;
typedef NspTypeGtkMultiFilter NspTypeGtkAnyFilter ;

extern int nsp_type_gtkanyfilter_id;
extern NspTypeGtkAnyFilter *nsp_type_gtkanyfilter;

/* type instances for gtkmultifilter */

NspTypeGtkAnyFilter *new_type_gtkanyfilter(type_mode mode);

/* instance for NspGtkAnyFilter */

NspGtkAnyFilter *new_gtkanyfilter();

/*
 * Object methods redefined for gtkanyfilter 
 */

#define NULLGTKANYFILTER (NspGtkAnyFilter*) 0


/* from NspGtkAnyFilterObj.c */

extern NspGtkAnyFilter *nsp_gtkanyfilter_object (NspObject *O);
extern int IsGtkAnyFilterObj (Stack stack, int i);
extern int IsGtkAnyFilter(NspObject *O);
extern NspGtkAnyFilter *GetGtkAnyFilterCopy (Stack stack, int i);
extern NspGtkAnyFilter *GetGtkAnyFilter (Stack stack, int i);

#endif /* NSP_INC_NspGtkAnyFilter */ 

#ifdef NspGtkAnyFilter_Private 
static int init_gtkanyfilter(NspGtkAnyFilter *o,NspTypeGtkAnyFilter *type);
static char *nsp_gtkanyfilter_type_as_string(void);
static char *nsp_gtkanyfilter_type_short_string(NspObject *v);
static AttrTab gtkanyfilter_attrs[];
static NspMethods *gtkanyfilter_get_methods(void);
/* static int int_gtkanyfilter_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkAnyFilter_Private */
