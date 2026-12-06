/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGdkDrop
#define NSP_INC_NspGdkDrop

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

/* NspGdkDrop */

#include <nsp/gtk/gobject.h>

/*
 * NspGdkDrop inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGdkDrop ;
typedef NspTypeGObject NspTypeGdkDrop ;

extern int nsp_type_gdkdrop_id;
extern NspTypeGdkDrop *nsp_type_gdkdrop;

/* type instances for gobject */

NspTypeGdkDrop *new_type_gdkdrop(type_mode mode);

/* instance for NspGdkDrop */

NspGdkDrop *new_gdkdrop();

/*
 * Object methods redefined for gdkdrop 
 */

#define NULLGDKDROP (NspGdkDrop*) 0


/* from NspGdkDropObj.c */

extern NspGdkDrop *nsp_gdkdrop_object (NspObject *O);
extern int IsGdkDropObj (Stack stack, int i);
extern int IsGdkDrop(NspObject *O);
extern NspGdkDrop *GetGdkDropCopy (Stack stack, int i);
extern NspGdkDrop *GetGdkDrop (Stack stack, int i);

#endif /* NSP_INC_NspGdkDrop */ 

#ifdef NspGdkDrop_Private 
static int init_gdkdrop(NspGdkDrop *o,NspTypeGdkDrop *type);
static char *nsp_gdkdrop_type_as_string(void);
static char *nsp_gdkdrop_type_short_string(NspObject *v);
static AttrTab gdkdrop_attrs[];
static NspMethods *gdkdrop_get_methods(void);
/* static int int_gdkdrop_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGdkDrop_Private */
