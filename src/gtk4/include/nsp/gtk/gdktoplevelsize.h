/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGdkToplevelSize
#define NSP_INC_NspGdkToplevelSize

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

/* NspGdkToplevelSize */

#include <nsp/gtk/gboxed.h>

/*
 * NspGdkToplevelSize inherits from GBoxed
 * just change some type attributes 
 */

typedef NspGBoxed NspGdkToplevelSize ;
typedef NspTypeGBoxed NspTypeGdkToplevelSize ;

extern int nsp_type_gdktoplevelsize_id;
extern NspTypeGdkToplevelSize *nsp_type_gdktoplevelsize;

/* type instances for gboxed */

NspTypeGdkToplevelSize *new_type_gdktoplevelsize(type_mode mode);

/* instance for NspGdkToplevelSize */

NspGdkToplevelSize *new_gdktoplevelsize();

/*
 * Object methods redefined for gdktoplevelsize 
 */

#define NULLGDKTOPLEVELSIZE (NspGdkToplevelSize*) 0


/* from NspGdkToplevelSizeObj.c */

extern NspGdkToplevelSize *nsp_gdktoplevelsize_object (NspObject *O);
extern int IsGdkToplevelSizeObj (Stack stack, int i);
extern int IsGdkToplevelSize(NspObject *O);
extern NspGdkToplevelSize *GetGdkToplevelSizeCopy (Stack stack, int i);
extern NspGdkToplevelSize *GetGdkToplevelSize (Stack stack, int i);

#endif /* NSP_INC_NspGdkToplevelSize */ 

#ifdef NspGdkToplevelSize_Private 
static int init_gdktoplevelsize(NspGdkToplevelSize *o,NspTypeGdkToplevelSize *type);
static char *nsp_gdktoplevelsize_type_as_string(void);
static char *nsp_gdktoplevelsize_type_short_string(NspObject *v);
static AttrTab gdktoplevelsize_attrs[];
static NspMethods *gdktoplevelsize_get_methods(void);
/* static int int_gdktoplevelsize_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGdkToplevelSize_Private */
