/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGskShaderArgsBuilder
#define NSP_INC_NspGskShaderArgsBuilder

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

/* NspGskShaderArgsBuilder */

#include <nsp/gtk/gboxed.h>

/*
 * NspGskShaderArgsBuilder inherits from GBoxed
 * just change some type attributes 
 */

typedef NspGBoxed NspGskShaderArgsBuilder ;
typedef NspTypeGBoxed NspTypeGskShaderArgsBuilder ;

extern int nsp_type_gskshaderargsbuilder_id;
extern NspTypeGskShaderArgsBuilder *nsp_type_gskshaderargsbuilder;

/* type instances for gboxed */

NspTypeGskShaderArgsBuilder *new_type_gskshaderargsbuilder(type_mode mode);

/* instance for NspGskShaderArgsBuilder */

NspGskShaderArgsBuilder *new_gskshaderargsbuilder();

/*
 * Object methods redefined for gskshaderargsbuilder 
 */

#define NULLGSKSHADERARGSBUILDER (NspGskShaderArgsBuilder*) 0


/* from NspGskShaderArgsBuilderObj.c */

extern NspGskShaderArgsBuilder *nsp_gskshaderargsbuilder_object (NspObject *O);
extern int IsGskShaderArgsBuilderObj (Stack stack, int i);
extern int IsGskShaderArgsBuilder(NspObject *O);
extern NspGskShaderArgsBuilder *GetGskShaderArgsBuilderCopy (Stack stack, int i);
extern NspGskShaderArgsBuilder *GetGskShaderArgsBuilder (Stack stack, int i);

#endif /* NSP_INC_NspGskShaderArgsBuilder */ 

#ifdef NspGskShaderArgsBuilder_Private 
static int init_gskshaderargsbuilder(NspGskShaderArgsBuilder *o,NspTypeGskShaderArgsBuilder *type);
static char *nsp_gskshaderargsbuilder_type_as_string(void);
static char *nsp_gskshaderargsbuilder_type_short_string(NspObject *v);
static AttrTab gskshaderargsbuilder_attrs[];
static NspMethods *gskshaderargsbuilder_get_methods(void);
/* static int int_gskshaderargsbuilder_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGskShaderArgsBuilder_Private */
