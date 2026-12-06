/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkListBase
#define NSP_INC_NspGtkListBase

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

/* NspGtkListBase */

#include <nsp/gtk/gtkwidget.h>

/*
 * NspGtkListBase inherits from GtkWidget
 * just change some type attributes 
 */

typedef NspGtkWidget NspGtkListBase ;
typedef NspTypeGtkWidget NspTypeGtkListBase ;

extern int nsp_type_gtklistbase_id;
extern NspTypeGtkListBase *nsp_type_gtklistbase;

/* type instances for gtkwidget */

NspTypeGtkListBase *new_type_gtklistbase(type_mode mode);

/* instance for NspGtkListBase */

NspGtkListBase *new_gtklistbase();

/*
 * Object methods redefined for gtklistbase 
 */

#define NULLGTKLISTBASE (NspGtkListBase*) 0


/* from NspGtkListBaseObj.c */

extern NspGtkListBase *nsp_gtklistbase_object (NspObject *O);
extern int IsGtkListBaseObj (Stack stack, int i);
extern int IsGtkListBase(NspObject *O);
extern NspGtkListBase *GetGtkListBaseCopy (Stack stack, int i);
extern NspGtkListBase *GetGtkListBase (Stack stack, int i);

#endif /* NSP_INC_NspGtkListBase */ 

#ifdef NspGtkListBase_Private 
static int init_gtklistbase(NspGtkListBase *o,NspTypeGtkListBase *type);
static char *nsp_gtklistbase_type_as_string(void);
static char *nsp_gtklistbase_type_short_string(NspObject *v);
static AttrTab gtklistbase_attrs[];
static NspMethods *gtklistbase_get_methods(void);
/* static int int_gtklistbase_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkListBase_Private */
