/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkListBoxRow
#define NSP_INC_NspGtkListBoxRow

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

/* NspGtkListBoxRow */

#include <nsp/gtk/gtkwidget.h>

/*
 * NspGtkListBoxRow inherits from GtkWidget
 * just change some type attributes 
 */

typedef NspGtkWidget NspGtkListBoxRow ;
typedef NspTypeGtkWidget NspTypeGtkListBoxRow ;

extern int nsp_type_gtklistboxrow_id;
extern NspTypeGtkListBoxRow *nsp_type_gtklistboxrow;

/* type instances for gtkwidget */

NspTypeGtkListBoxRow *new_type_gtklistboxrow(type_mode mode);

/* instance for NspGtkListBoxRow */

NspGtkListBoxRow *new_gtklistboxrow();

/*
 * Object methods redefined for gtklistboxrow 
 */

#define NULLGTKLISTBOXROW (NspGtkListBoxRow*) 0


/* from NspGtkListBoxRowObj.c */

extern NspGtkListBoxRow *nsp_gtklistboxrow_object (NspObject *O);
extern int IsGtkListBoxRowObj (Stack stack, int i);
extern int IsGtkListBoxRow(NspObject *O);
extern NspGtkListBoxRow *GetGtkListBoxRowCopy (Stack stack, int i);
extern NspGtkListBoxRow *GetGtkListBoxRow (Stack stack, int i);

#endif /* NSP_INC_NspGtkListBoxRow */ 

#ifdef NspGtkListBoxRow_Private 
static int init_gtklistboxrow(NspGtkListBoxRow *o,NspTypeGtkListBoxRow *type);
static char *nsp_gtklistboxrow_type_as_string(void);
static char *nsp_gtklistboxrow_type_short_string(NspObject *v);
static AttrTab gtklistboxrow_attrs[];
static NspMethods *gtklistboxrow_get_methods(void);
/* static int int_gtklistboxrow_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkListBoxRow_Private */
