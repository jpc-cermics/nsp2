/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGskTransform
#define NSP_INC_NspGskTransform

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

/* NspGskTransform */

#include <nsp/gtk/gboxed.h>

/*
 * NspGskTransform inherits from GBoxed
 * just change some type attributes 
 */

typedef NspGBoxed NspGskTransform ;
typedef NspTypeGBoxed NspTypeGskTransform ;

extern int nsp_type_gsktransform_id;
extern NspTypeGskTransform *nsp_type_gsktransform;

/* type instances for gboxed */

NspTypeGskTransform *new_type_gsktransform(type_mode mode);

/* instance for NspGskTransform */

NspGskTransform *new_gsktransform();

/*
 * Object methods redefined for gsktransform 
 */

#define NULLGSKTRANSFORM (NspGskTransform*) 0


/* from NspGskTransformObj.c */

extern NspGskTransform *nsp_gsktransform_object (NspObject *O);
extern int IsGskTransformObj (Stack stack, int i);
extern int IsGskTransform(NspObject *O);
extern NspGskTransform *GetGskTransformCopy (Stack stack, int i);
extern NspGskTransform *GetGskTransform (Stack stack, int i);

#endif /* NSP_INC_NspGskTransform */ 

#ifdef NspGskTransform_Private 
static int init_gsktransform(NspGskTransform *o,NspTypeGskTransform *type);
static char *nsp_gsktransform_type_as_string(void);
static char *nsp_gsktransform_type_short_string(NspObject *v);
static AttrTab gsktransform_attrs[];
static NspMethods *gsktransform_get_methods(void);
/* static int int_gsktransform_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGskTransform_Private */
