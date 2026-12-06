/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGdkDrag
#define NSP_INC_NspGdkDrag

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

/* NspGdkDrag */

#include <nsp/gtk/gobject.h>

/*
 * NspGdkDrag inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGdkDrag ;
typedef NspTypeGObject NspTypeGdkDrag ;

extern int nsp_type_gdkdrag_id;
extern NspTypeGdkDrag *nsp_type_gdkdrag;

/* type instances for gobject */

NspTypeGdkDrag *new_type_gdkdrag(type_mode mode);

/* instance for NspGdkDrag */

NspGdkDrag *new_gdkdrag();

/*
 * Object methods redefined for gdkdrag 
 */

#define NULLGDKDRAG (NspGdkDrag*) 0


/* from NspGdkDragObj.c */

extern NspGdkDrag *nsp_gdkdrag_object (NspObject *O);
extern int IsGdkDragObj (Stack stack, int i);
extern int IsGdkDrag(NspObject *O);
extern NspGdkDrag *GetGdkDragCopy (Stack stack, int i);
extern NspGdkDrag *GetGdkDrag (Stack stack, int i);

#endif /* NSP_INC_NspGdkDrag */ 

#ifdef NspGdkDrag_Private 
static int init_gdkdrag(NspGdkDrag *o,NspTypeGdkDrag *type);
static char *nsp_gdkdrag_type_as_string(void);
static char *nsp_gdkdrag_type_short_string(NspObject *v);
static AttrTab gdkdrag_attrs[];
static NspMethods *gdkdrag_get_methods(void);
/* static int int_gdkdrag_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGdkDrag_Private */
