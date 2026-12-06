/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGdkDragSurfaceSize
#define NSP_INC_NspGdkDragSurfaceSize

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

/* NspGdkDragSurfaceSize */

#include <nsp/gtk/gboxed.h>

/*
 * NspGdkDragSurfaceSize inherits from GBoxed
 * just change some type attributes 
 */

typedef NspGBoxed NspGdkDragSurfaceSize ;
typedef NspTypeGBoxed NspTypeGdkDragSurfaceSize ;

extern int nsp_type_gdkdragsurfacesize_id;
extern NspTypeGdkDragSurfaceSize *nsp_type_gdkdragsurfacesize;

/* type instances for gboxed */

NspTypeGdkDragSurfaceSize *new_type_gdkdragsurfacesize(type_mode mode);

/* instance for NspGdkDragSurfaceSize */

NspGdkDragSurfaceSize *new_gdkdragsurfacesize();

/*
 * Object methods redefined for gdkdragsurfacesize 
 */

#define NULLGDKDRAGSURFACESIZE (NspGdkDragSurfaceSize*) 0


/* from NspGdkDragSurfaceSizeObj.c */

extern NspGdkDragSurfaceSize *nsp_gdkdragsurfacesize_object (NspObject *O);
extern int IsGdkDragSurfaceSizeObj (Stack stack, int i);
extern int IsGdkDragSurfaceSize(NspObject *O);
extern NspGdkDragSurfaceSize *GetGdkDragSurfaceSizeCopy (Stack stack, int i);
extern NspGdkDragSurfaceSize *GetGdkDragSurfaceSize (Stack stack, int i);

#endif /* NSP_INC_NspGdkDragSurfaceSize */ 

#ifdef NspGdkDragSurfaceSize_Private 
static int init_gdkdragsurfacesize(NspGdkDragSurfaceSize *o,NspTypeGdkDragSurfaceSize *type);
static char *nsp_gdkdragsurfacesize_type_as_string(void);
static char *nsp_gdkdragsurfacesize_type_short_string(NspObject *v);
static AttrTab gdkdragsurfacesize_attrs[];
static NspMethods *gdkdragsurfacesize_get_methods(void);
/* static int int_gdkdragsurfacesize_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGdkDragSurfaceSize_Private */
