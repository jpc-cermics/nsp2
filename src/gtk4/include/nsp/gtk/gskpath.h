/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGskPath
#define NSP_INC_NspGskPath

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

/* NspGskPath */

#include <nsp/gtk/gboxed.h>

/*
 * NspGskPath inherits from GBoxed
 * just change some type attributes 
 */

typedef NspGBoxed NspGskPath ;
typedef NspTypeGBoxed NspTypeGskPath ;

extern int nsp_type_gskpath_id;
extern NspTypeGskPath *nsp_type_gskpath;

/* type instances for gboxed */

NspTypeGskPath *new_type_gskpath(type_mode mode);

/* instance for NspGskPath */

NspGskPath *new_gskpath();

/*
 * Object methods redefined for gskpath 
 */

#define NULLGSKPATH (NspGskPath*) 0


/* from NspGskPathObj.c */

extern NspGskPath *nsp_gskpath_object (NspObject *O);
extern int IsGskPathObj (Stack stack, int i);
extern int IsGskPath(NspObject *O);
extern NspGskPath *GetGskPathCopy (Stack stack, int i);
extern NspGskPath *GetGskPath (Stack stack, int i);

#endif /* NSP_INC_NspGskPath */ 

#ifdef NspGskPath_Private 
static int init_gskpath(NspGskPath *o,NspTypeGskPath *type);
static char *nsp_gskpath_type_as_string(void);
static char *nsp_gskpath_type_short_string(NspObject *v);
static AttrTab gskpath_attrs[];
static NspMethods *gskpath_get_methods(void);
/* static int int_gskpath_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGskPath_Private */
