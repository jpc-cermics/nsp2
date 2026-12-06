/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkSymbolicPaintable
#define NSP_INC_NspGtkSymbolicPaintable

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

/* NspGtkSymbolicPaintable */

#include <nsp/gtk/gobject.h>

/*
 * NspGtkSymbolicPaintable inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGtkSymbolicPaintable ;
typedef NspTypeGObject NspTypeGtkSymbolicPaintable ;

extern int nsp_type_gtksymbolicpaintable_id;
extern NspTypeGtkSymbolicPaintable *nsp_type_gtksymbolicpaintable;

/* type instances for gobject */

NspTypeGtkSymbolicPaintable *new_type_gtksymbolicpaintable(type_mode mode);

/* instance for NspGtkSymbolicPaintable */

NspGtkSymbolicPaintable *new_gtksymbolicpaintable();

/*
 * Object methods redefined for gtksymbolicpaintable 
 */

#define NULLGTKSYMBOLICPAINTABLE (NspGtkSymbolicPaintable*) 0


/* from NspGtkSymbolicPaintableObj.c */

extern NspGtkSymbolicPaintable *nsp_gtksymbolicpaintable_object (NspObject *O);
extern int IsGtkSymbolicPaintableObj (Stack stack, int i);
extern int IsGtkSymbolicPaintable(NspObject *O);
extern NspGtkSymbolicPaintable *GetGtkSymbolicPaintableCopy (Stack stack, int i);
extern NspGtkSymbolicPaintable *GetGtkSymbolicPaintable (Stack stack, int i);

#endif /* NSP_INC_NspGtkSymbolicPaintable */ 

#ifdef NspGtkSymbolicPaintable_Private 
static int init_gtksymbolicpaintable(NspGtkSymbolicPaintable *o,NspTypeGtkSymbolicPaintable *type);
static char *nsp_gtksymbolicpaintable_type_as_string(void);
static char *nsp_gtksymbolicpaintable_type_short_string(NspObject *v);
static AttrTab gtksymbolicpaintable_attrs[];
static NspMethods *gtksymbolicpaintable_get_methods(void);
/* static int int_gtksymbolicpaintable_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkSymbolicPaintable_Private */
