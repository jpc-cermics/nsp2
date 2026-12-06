/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGskPathBuilder
#define NSP_INC_NspGskPathBuilder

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

/* NspGskPathBuilder */

#include <nsp/gtk/gboxed.h>

/*
 * NspGskPathBuilder inherits from GBoxed
 * just change some type attributes 
 */

typedef NspGBoxed NspGskPathBuilder ;
typedef NspTypeGBoxed NspTypeGskPathBuilder ;

extern int nsp_type_gskpathbuilder_id;
extern NspTypeGskPathBuilder *nsp_type_gskpathbuilder;

/* type instances for gboxed */

NspTypeGskPathBuilder *new_type_gskpathbuilder(type_mode mode);

/* instance for NspGskPathBuilder */

NspGskPathBuilder *new_gskpathbuilder();

/*
 * Object methods redefined for gskpathbuilder 
 */

#define NULLGSKPATHBUILDER (NspGskPathBuilder*) 0


/* from NspGskPathBuilderObj.c */

extern NspGskPathBuilder *nsp_gskpathbuilder_object (NspObject *O);
extern int IsGskPathBuilderObj (Stack stack, int i);
extern int IsGskPathBuilder(NspObject *O);
extern NspGskPathBuilder *GetGskPathBuilderCopy (Stack stack, int i);
extern NspGskPathBuilder *GetGskPathBuilder (Stack stack, int i);

#endif /* NSP_INC_NspGskPathBuilder */ 

#ifdef NspGskPathBuilder_Private 
static int init_gskpathbuilder(NspGskPathBuilder *o,NspTypeGskPathBuilder *type);
static char *nsp_gskpathbuilder_type_as_string(void);
static char *nsp_gskpathbuilder_type_short_string(NspObject *v);
static AttrTab gskpathbuilder_attrs[];
static NspMethods *gskpathbuilder_get_methods(void);
/* static int int_gskpathbuilder_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGskPathBuilder_Private */
