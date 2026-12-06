/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkStringObject
#define NSP_INC_NspGtkStringObject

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

/* NspGtkStringObject */

#include <nsp/gtk/gobject.h>

/*
 * NspGtkStringObject inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGtkStringObject ;
typedef NspTypeGObject NspTypeGtkStringObject ;

extern int nsp_type_gtkstringobject_id;
extern NspTypeGtkStringObject *nsp_type_gtkstringobject;

/* type instances for gobject */

NspTypeGtkStringObject *new_type_gtkstringobject(type_mode mode);

/* instance for NspGtkStringObject */

NspGtkStringObject *new_gtkstringobject();

/*
 * Object methods redefined for gtkstringobject 
 */

#define NULLGTKSTRINGOBJECT (NspGtkStringObject*) 0


/* from NspGtkStringObjectObj.c */

extern NspGtkStringObject *nsp_gtkstringobject_object (NspObject *O);
extern int IsGtkStringObjectObj (Stack stack, int i);
extern int IsGtkStringObject(NspObject *O);
extern NspGtkStringObject *GetGtkStringObjectCopy (Stack stack, int i);
extern NspGtkStringObject *GetGtkStringObject (Stack stack, int i);

#endif /* NSP_INC_NspGtkStringObject */ 

#ifdef NspGtkStringObject_Private 
static int init_gtkstringobject(NspGtkStringObject *o,NspTypeGtkStringObject *type);
static char *nsp_gtkstringobject_type_as_string(void);
static char *nsp_gtkstringobject_type_short_string(NspObject *v);
static AttrTab gtkstringobject_attrs[];
static NspMethods *gtkstringobject_get_methods(void);
/* static int int_gtkstringobject_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkStringObject_Private */
