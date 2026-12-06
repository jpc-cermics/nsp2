/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkSourceRegion
#define NSP_INC_NspGtkSourceRegion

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

/* NspGtkSourceRegion */

#include <nsp/gtk/gobject.h>

/*
 * NspGtkSourceRegion inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGtkSourceRegion ;
typedef NspTypeGObject NspTypeGtkSourceRegion ;

extern int nsp_type_gtksourceregion_id;
extern NspTypeGtkSourceRegion *nsp_type_gtksourceregion;

/* type instances for gobject */

NspTypeGtkSourceRegion *new_type_gtksourceregion(type_mode mode);

/* instance for NspGtkSourceRegion */

NspGtkSourceRegion *new_gtksourceregion();

/*
 * Object methods redefined for gtksourceregion 
 */

#define NULLGTKSOURCEREGION (NspGtkSourceRegion*) 0


/* from NspGtkSourceRegionObj.c */

extern NspGtkSourceRegion *nsp_gtksourceregion_object (NspObject *O);
extern int IsGtkSourceRegionObj (Stack stack, int i);
extern int IsGtkSourceRegion(NspObject *O);
extern NspGtkSourceRegion *GetGtkSourceRegionCopy (Stack stack, int i);
extern NspGtkSourceRegion *GetGtkSourceRegion (Stack stack, int i);

#endif /* NSP_INC_NspGtkSourceRegion */ 

#ifdef NspGtkSourceRegion_Private 
static int init_gtksourceregion(NspGtkSourceRegion *o,NspTypeGtkSourceRegion *type);
static char *nsp_gtksourceregion_type_as_string(void);
static char *nsp_gtksourceregion_type_short_string(NspObject *v);
static AttrTab gtksourceregion_attrs[];
static NspMethods *gtksourceregion_get_methods(void);
/* static int int_gtksourceregion_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkSourceRegion_Private */
