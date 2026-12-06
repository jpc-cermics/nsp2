/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGskPathPoint
#define NSP_INC_NspGskPathPoint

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

/* NspGskPathPoint */

#include <nsp/gtk/gboxed.h>

/*
 * NspGskPathPoint inherits from GBoxed
 * just change some type attributes 
 */

typedef NspGBoxed NspGskPathPoint ;
typedef NspTypeGBoxed NspTypeGskPathPoint ;

extern int nsp_type_gskpathpoint_id;
extern NspTypeGskPathPoint *nsp_type_gskpathpoint;

/* type instances for gboxed */

NspTypeGskPathPoint *new_type_gskpathpoint(type_mode mode);

/* instance for NspGskPathPoint */

NspGskPathPoint *new_gskpathpoint();

/*
 * Object methods redefined for gskpathpoint 
 */

#define NULLGSKPATHPOINT (NspGskPathPoint*) 0


/* from NspGskPathPointObj.c */

extern NspGskPathPoint *nsp_gskpathpoint_object (NspObject *O);
extern int IsGskPathPointObj (Stack stack, int i);
extern int IsGskPathPoint(NspObject *O);
extern NspGskPathPoint *GetGskPathPointCopy (Stack stack, int i);
extern NspGskPathPoint *GetGskPathPoint (Stack stack, int i);

#endif /* NSP_INC_NspGskPathPoint */ 

#ifdef NspGskPathPoint_Private 
static int init_gskpathpoint(NspGskPathPoint *o,NspTypeGskPathPoint *type);
static char *nsp_gskpathpoint_type_as_string(void);
static char *nsp_gskpathpoint_type_short_string(NspObject *v);
static AttrTab gskpathpoint_attrs[];
static NspMethods *gskpathpoint_get_methods(void);
/* static int int_gskpathpoint_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGskPathPoint_Private */
