/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkConstraint
#define NSP_INC_NspGtkConstraint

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

/* NspGtkConstraint */

#include <nsp/gtk/gobject.h>

/*
 * NspGtkConstraint inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGtkConstraint ;
typedef NspTypeGObject NspTypeGtkConstraint ;

extern int nsp_type_gtkconstraint_id;
extern NspTypeGtkConstraint *nsp_type_gtkconstraint;

/* type instances for gobject */

NspTypeGtkConstraint *new_type_gtkconstraint(type_mode mode);

/* instance for NspGtkConstraint */

NspGtkConstraint *new_gtkconstraint();

/*
 * Object methods redefined for gtkconstraint 
 */

#define NULLGTKCONSTRAINT (NspGtkConstraint*) 0


/* from NspGtkConstraintObj.c */

extern NspGtkConstraint *nsp_gtkconstraint_object (NspObject *O);
extern int IsGtkConstraintObj (Stack stack, int i);
extern int IsGtkConstraint(NspObject *O);
extern NspGtkConstraint *GetGtkConstraintCopy (Stack stack, int i);
extern NspGtkConstraint *GetGtkConstraint (Stack stack, int i);

#endif /* NSP_INC_NspGtkConstraint */ 

#ifdef NspGtkConstraint_Private 
static int init_gtkconstraint(NspGtkConstraint *o,NspTypeGtkConstraint *type);
static char *nsp_gtkconstraint_type_as_string(void);
static char *nsp_gtkconstraint_type_short_string(NspObject *v);
static AttrTab gtkconstraint_attrs[];
static NspMethods *gtkconstraint_get_methods(void);
/* static int int_gtkconstraint_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkConstraint_Private */
