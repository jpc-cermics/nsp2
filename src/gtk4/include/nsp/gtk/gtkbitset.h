/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkBitset
#define NSP_INC_NspGtkBitset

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

/* NspGtkBitset */

#include <nsp/gtk/gboxed.h>

/*
 * NspGtkBitset inherits from GBoxed
 * just change some type attributes 
 */

typedef NspGBoxed NspGtkBitset ;
typedef NspTypeGBoxed NspTypeGtkBitset ;

extern int nsp_type_gtkbitset_id;
extern NspTypeGtkBitset *nsp_type_gtkbitset;

/* type instances for gboxed */

NspTypeGtkBitset *new_type_gtkbitset(type_mode mode);

/* instance for NspGtkBitset */

NspGtkBitset *new_gtkbitset();

/*
 * Object methods redefined for gtkbitset 
 */

#define NULLGTKBITSET (NspGtkBitset*) 0


/* from NspGtkBitsetObj.c */

extern NspGtkBitset *nsp_gtkbitset_object (NspObject *O);
extern int IsGtkBitsetObj (Stack stack, int i);
extern int IsGtkBitset(NspObject *O);
extern NspGtkBitset *GetGtkBitsetCopy (Stack stack, int i);
extern NspGtkBitset *GetGtkBitset (Stack stack, int i);

#endif /* NSP_INC_NspGtkBitset */ 

#ifdef NspGtkBitset_Private 
static int init_gtkbitset(NspGtkBitset *o,NspTypeGtkBitset *type);
static char *nsp_gtkbitset_type_as_string(void);
static char *nsp_gtkbitset_type_short_string(NspObject *v);
static AttrTab gtkbitset_attrs[];
static NspMethods *gtkbitset_get_methods(void);
/* static int int_gtkbitset_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkBitset_Private */
