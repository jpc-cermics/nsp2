/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkEveryFilter
#define NSP_INC_NspGtkEveryFilter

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

/* NspGtkEveryFilter */

#include <nsp/gtk/gtkmultifilter.h>

/*
 * NspGtkEveryFilter inherits from GtkMultiFilter
 * just change some type attributes 
 */

typedef NspGtkMultiFilter NspGtkEveryFilter ;
typedef NspTypeGtkMultiFilter NspTypeGtkEveryFilter ;

extern int nsp_type_gtkeveryfilter_id;
extern NspTypeGtkEveryFilter *nsp_type_gtkeveryfilter;

/* type instances for gtkmultifilter */

NspTypeGtkEveryFilter *new_type_gtkeveryfilter(type_mode mode);

/* instance for NspGtkEveryFilter */

NspGtkEveryFilter *new_gtkeveryfilter();

/*
 * Object methods redefined for gtkeveryfilter 
 */

#define NULLGTKEVERYFILTER (NspGtkEveryFilter*) 0


/* from NspGtkEveryFilterObj.c */

extern NspGtkEveryFilter *nsp_gtkeveryfilter_object (NspObject *O);
extern int IsGtkEveryFilterObj (Stack stack, int i);
extern int IsGtkEveryFilter(NspObject *O);
extern NspGtkEveryFilter *GetGtkEveryFilterCopy (Stack stack, int i);
extern NspGtkEveryFilter *GetGtkEveryFilter (Stack stack, int i);

#endif /* NSP_INC_NspGtkEveryFilter */ 

#ifdef NspGtkEveryFilter_Private 
static int init_gtkeveryfilter(NspGtkEveryFilter *o,NspTypeGtkEveryFilter *type);
static char *nsp_gtkeveryfilter_type_as_string(void);
static char *nsp_gtkeveryfilter_type_short_string(NspObject *v);
static AttrTab gtkeveryfilter_attrs[];
static NspMethods *gtkeveryfilter_get_methods(void);
/* static int int_gtkeveryfilter_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkEveryFilter_Private */
