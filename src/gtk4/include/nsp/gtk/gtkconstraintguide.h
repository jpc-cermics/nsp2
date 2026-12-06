/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkConstraintGuide
#define NSP_INC_NspGtkConstraintGuide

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

/* NspGtkConstraintGuide */

#include <nsp/gtk/gobject.h>

/*
 * NspGtkConstraintGuide inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGtkConstraintGuide ;
typedef NspTypeGObject NspTypeGtkConstraintGuide ;

extern int nsp_type_gtkconstraintguide_id;
extern NspTypeGtkConstraintGuide *nsp_type_gtkconstraintguide;

/* type instances for gobject */

NspTypeGtkConstraintGuide *new_type_gtkconstraintguide(type_mode mode);

/* instance for NspGtkConstraintGuide */

NspGtkConstraintGuide *new_gtkconstraintguide();

/*
 * Object methods redefined for gtkconstraintguide 
 */

#define NULLGTKCONSTRAINTGUIDE (NspGtkConstraintGuide*) 0


/* from NspGtkConstraintGuideObj.c */

extern NspGtkConstraintGuide *nsp_gtkconstraintguide_object (NspObject *O);
extern int IsGtkConstraintGuideObj (Stack stack, int i);
extern int IsGtkConstraintGuide(NspObject *O);
extern NspGtkConstraintGuide *GetGtkConstraintGuideCopy (Stack stack, int i);
extern NspGtkConstraintGuide *GetGtkConstraintGuide (Stack stack, int i);

#endif /* NSP_INC_NspGtkConstraintGuide */ 

#ifdef NspGtkConstraintGuide_Private 
static int init_gtkconstraintguide(NspGtkConstraintGuide *o,NspTypeGtkConstraintGuide *type);
static char *nsp_gtkconstraintguide_type_as_string(void);
static char *nsp_gtkconstraintguide_type_short_string(NspObject *v);
static AttrTab gtkconstraintguide_attrs[];
static NspMethods *gtkconstraintguide_get_methods(void);
/* static int int_gtkconstraintguide_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkConstraintGuide_Private */
