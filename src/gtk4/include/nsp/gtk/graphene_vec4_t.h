/* -*- Mode: C -*- */
#ifndef NSP_INC_Nspgraphene_vec4_t
#define NSP_INC_Nspgraphene_vec4_t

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

/* Nspgraphene_vec4_t */

#include <nsp/gtk/gboxed.h>

/*
 * Nspgraphene_vec4_t inherits from GBoxed
 * just change some type attributes 
 */

typedef NspGBoxed Nspgraphene_vec4_t ;
typedef NspTypeGBoxed NspTypegraphene_vec4_t ;

extern int nsp_type_graphene_vec4_t_id;
extern NspTypegraphene_vec4_t *nsp_type_graphene_vec4_t;

/* type instances for gboxed */

NspTypegraphene_vec4_t *new_type_graphene_vec4_t(type_mode mode);

/* instance for Nspgraphene_vec4_t */

Nspgraphene_vec4_t *new_graphene_vec4_t();

/*
 * Object methods redefined for graphene_vec4_t 
 */

#define NULLGRAPHENE_VEC4_T (Nspgraphene_vec4_t*) 0


/* from Nspgraphene_vec4_tObj.c */

extern Nspgraphene_vec4_t *nsp_graphene_vec4_t_object (NspObject *O);
extern int Isgraphene_vec4_tObj (Stack stack, int i);
extern int Isgraphene_vec4_t(NspObject *O);
extern Nspgraphene_vec4_t *Getgraphene_vec4_tCopy (Stack stack, int i);
extern Nspgraphene_vec4_t *Getgraphene_vec4_t (Stack stack, int i);

#endif /* NSP_INC_Nspgraphene_vec4_t */ 

#ifdef Nspgraphene_vec4_t_Private 
static int init_graphene_vec4_t(Nspgraphene_vec4_t *o,NspTypegraphene_vec4_t *type);
static char *nsp_graphene_vec4_t_type_as_string(void);
static char *nsp_graphene_vec4_t_type_short_string(NspObject *v);
static AttrTab graphene_vec4_t_attrs[];
static NspMethods *graphene_vec4_t_get_methods(void);
/* static int int_graphene_vec4_t_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* Nspgraphene_vec4_t_Private */
