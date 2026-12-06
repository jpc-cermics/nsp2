/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkConstraintTarget
#define NSP_INC_NspGtkConstraintTarget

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

/* NspGtkConstraintTarget */

#include <nsp/gtk/gobject.h>

/*
 * NspGtkConstraintTarget inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGtkConstraintTarget ;
typedef NspTypeGObject NspTypeGtkConstraintTarget ;

extern int nsp_type_gtkconstrainttarget_id;
extern NspTypeGtkConstraintTarget *nsp_type_gtkconstrainttarget;

/* type instances for gobject */

NspTypeGtkConstraintTarget *new_type_gtkconstrainttarget(type_mode mode);

/* instance for NspGtkConstraintTarget */

NspGtkConstraintTarget *new_gtkconstrainttarget();

/*
 * Object methods redefined for gtkconstrainttarget 
 */

#define NULLGTKCONSTRAINTTARGET (NspGtkConstraintTarget*) 0


/* from NspGtkConstraintTargetObj.c */

extern NspGtkConstraintTarget *nsp_gtkconstrainttarget_object (NspObject *O);
extern int IsGtkConstraintTargetObj (Stack stack, int i);
extern int IsGtkConstraintTarget(NspObject *O);
extern NspGtkConstraintTarget *GetGtkConstraintTargetCopy (Stack stack, int i);
extern NspGtkConstraintTarget *GetGtkConstraintTarget (Stack stack, int i);

#endif /* NSP_INC_NspGtkConstraintTarget */ 

#ifdef NspGtkConstraintTarget_Private 
static int init_gtkconstrainttarget(NspGtkConstraintTarget *o,NspTypeGtkConstraintTarget *type);
static char *nsp_gtkconstrainttarget_type_as_string(void);
static char *nsp_gtkconstrainttarget_type_short_string(NspObject *v);
static AttrTab gtkconstrainttarget_attrs[];
static NspMethods *gtkconstrainttarget_get_methods(void);
/* static int int_gtkconstrainttarget_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkConstraintTarget_Private */
