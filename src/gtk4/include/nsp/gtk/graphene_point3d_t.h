/* -*- Mode: C -*- */
#ifndef NSP_INC_Nspgraphene_point3d_t
#define NSP_INC_Nspgraphene_point3d_t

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

/* Nspgraphene_point3d_t */

#include <nsp/gtk/gboxed.h>

/*
 * Nspgraphene_point3d_t inherits from GBoxed
 * just change some type attributes 
 */

typedef NspGBoxed Nspgraphene_point3d_t ;
typedef NspTypeGBoxed NspTypegraphene_point3d_t ;

extern int nsp_type_graphene_point3d_t_id;
extern NspTypegraphene_point3d_t *nsp_type_graphene_point3d_t;

/* type instances for gboxed */

NspTypegraphene_point3d_t *new_type_graphene_point3d_t(type_mode mode);

/* instance for Nspgraphene_point3d_t */

Nspgraphene_point3d_t *new_graphene_point3d_t();

/*
 * Object methods redefined for graphene_point3d_t 
 */

#define NULLGRAPHENE_POINT3D_T (Nspgraphene_point3d_t*) 0


/* from Nspgraphene_point3d_tObj.c */

extern Nspgraphene_point3d_t *nsp_graphene_point3d_t_object (NspObject *O);
extern int Isgraphene_point3d_tObj (Stack stack, int i);
extern int Isgraphene_point3d_t(NspObject *O);
extern Nspgraphene_point3d_t *Getgraphene_point3d_tCopy (Stack stack, int i);
extern Nspgraphene_point3d_t *Getgraphene_point3d_t (Stack stack, int i);

#endif /* NSP_INC_Nspgraphene_point3d_t */ 

#ifdef Nspgraphene_point3d_t_Private 
static int init_graphene_point3d_t(Nspgraphene_point3d_t *o,NspTypegraphene_point3d_t *type);
static char *nsp_graphene_point3d_t_type_as_string(void);
static char *nsp_graphene_point3d_t_type_short_string(NspObject *v);
static AttrTab graphene_point3d_t_attrs[];
static NspMethods *graphene_point3d_t_get_methods(void);
/* static int int_graphene_point3d_t_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* Nspgraphene_point3d_t_Private */
