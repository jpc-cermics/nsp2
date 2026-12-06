/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkNative
#define NSP_INC_NspGtkNative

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

/* NspGtkNative */

#include <nsp/gtk/gobject.h>

/*
 * NspGtkNative inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGtkNative ;
typedef NspTypeGObject NspTypeGtkNative ;

extern int nsp_type_gtknative_id;
extern NspTypeGtkNative *nsp_type_gtknative;

/* type instances for gobject */

NspTypeGtkNative *new_type_gtknative(type_mode mode);

/* instance for NspGtkNative */

NspGtkNative *new_gtknative();

/*
 * Object methods redefined for gtknative 
 */

#define NULLGTKNATIVE (NspGtkNative*) 0


/* from NspGtkNativeObj.c */

extern NspGtkNative *nsp_gtknative_object (NspObject *O);
extern int IsGtkNativeObj (Stack stack, int i);
extern int IsGtkNative(NspObject *O);
extern NspGtkNative *GetGtkNativeCopy (Stack stack, int i);
extern NspGtkNative *GetGtkNative (Stack stack, int i);

#endif /* NSP_INC_NspGtkNative */ 

#ifdef NspGtkNative_Private 
static int init_gtknative(NspGtkNative *o,NspTypeGtkNative *type);
static char *nsp_gtknative_type_as_string(void);
static char *nsp_gtknative_type_short_string(NspObject *v);
static AttrTab gtknative_attrs[];
static NspMethods *gtknative_get_methods(void);
/* static int int_gtknative_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkNative_Private */
