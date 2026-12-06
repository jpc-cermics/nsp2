/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkStringFilter
#define NSP_INC_NspGtkStringFilter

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

/* NspGtkStringFilter */

#include <nsp/gtk/gtkfilter.h>

/*
 * NspGtkStringFilter inherits from GtkFilter
 * just change some type attributes 
 */

typedef NspGtkFilter NspGtkStringFilter ;
typedef NspTypeGtkFilter NspTypeGtkStringFilter ;

extern int nsp_type_gtkstringfilter_id;
extern NspTypeGtkStringFilter *nsp_type_gtkstringfilter;

/* type instances for gtkfilter */

NspTypeGtkStringFilter *new_type_gtkstringfilter(type_mode mode);

/* instance for NspGtkStringFilter */

NspGtkStringFilter *new_gtkstringfilter();

/*
 * Object methods redefined for gtkstringfilter 
 */

#define NULLGTKSTRINGFILTER (NspGtkStringFilter*) 0


/* from NspGtkStringFilterObj.c */

extern NspGtkStringFilter *nsp_gtkstringfilter_object (NspObject *O);
extern int IsGtkStringFilterObj (Stack stack, int i);
extern int IsGtkStringFilter(NspObject *O);
extern NspGtkStringFilter *GetGtkStringFilterCopy (Stack stack, int i);
extern NspGtkStringFilter *GetGtkStringFilter (Stack stack, int i);

#endif /* NSP_INC_NspGtkStringFilter */ 

#ifdef NspGtkStringFilter_Private 
static int init_gtkstringfilter(NspGtkStringFilter *o,NspTypeGtkStringFilter *type);
static char *nsp_gtkstringfilter_type_as_string(void);
static char *nsp_gtkstringfilter_type_short_string(NspObject *v);
static AttrTab gtkstringfilter_attrs[];
static NspMethods *gtkstringfilter_get_methods(void);
/* static int int_gtkstringfilter_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkStringFilter_Private */
