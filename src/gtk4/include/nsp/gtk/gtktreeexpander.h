/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkTreeExpander
#define NSP_INC_NspGtkTreeExpander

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

/* NspGtkTreeExpander */

#include <nsp/gtk/gtkwidget.h>

/*
 * NspGtkTreeExpander inherits from GtkWidget
 * just change some type attributes 
 */

typedef NspGtkWidget NspGtkTreeExpander ;
typedef NspTypeGtkWidget NspTypeGtkTreeExpander ;

extern int nsp_type_gtktreeexpander_id;
extern NspTypeGtkTreeExpander *nsp_type_gtktreeexpander;

/* type instances for gtkwidget */

NspTypeGtkTreeExpander *new_type_gtktreeexpander(type_mode mode);

/* instance for NspGtkTreeExpander */

NspGtkTreeExpander *new_gtktreeexpander();

/*
 * Object methods redefined for gtktreeexpander 
 */

#define NULLGTKTREEEXPANDER (NspGtkTreeExpander*) 0


/* from NspGtkTreeExpanderObj.c */

extern NspGtkTreeExpander *nsp_gtktreeexpander_object (NspObject *O);
extern int IsGtkTreeExpanderObj (Stack stack, int i);
extern int IsGtkTreeExpander(NspObject *O);
extern NspGtkTreeExpander *GetGtkTreeExpanderCopy (Stack stack, int i);
extern NspGtkTreeExpander *GetGtkTreeExpander (Stack stack, int i);

#endif /* NSP_INC_NspGtkTreeExpander */ 

#ifdef NspGtkTreeExpander_Private 
static int init_gtktreeexpander(NspGtkTreeExpander *o,NspTypeGtkTreeExpander *type);
static char *nsp_gtktreeexpander_type_as_string(void);
static char *nsp_gtktreeexpander_type_short_string(NspObject *v);
static AttrTab gtktreeexpander_attrs[];
static NspMethods *gtktreeexpander_get_methods(void);
/* static int int_gtktreeexpander_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkTreeExpander_Private */
