/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkBitsetIter
#define NSP_INC_NspGtkBitsetIter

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

/* NspGtkBitsetIter */

#include <nsp/gtk/gboxed.h>

/*
 * NspGtkBitsetIter inherits from GBoxed
 * just change some type attributes 
 */

typedef NspGBoxed NspGtkBitsetIter ;
typedef NspTypeGBoxed NspTypeGtkBitsetIter ;

extern int nsp_type_gtkbitsetiter_id;
extern NspTypeGtkBitsetIter *nsp_type_gtkbitsetiter;

/* type instances for gboxed */

NspTypeGtkBitsetIter *new_type_gtkbitsetiter(type_mode mode);

/* instance for NspGtkBitsetIter */

NspGtkBitsetIter *new_gtkbitsetiter();

/*
 * Object methods redefined for gtkbitsetiter 
 */

#define NULLGTKBITSETITER (NspGtkBitsetIter*) 0


/* from NspGtkBitsetIterObj.c */

extern NspGtkBitsetIter *nsp_gtkbitsetiter_object (NspObject *O);
extern int IsGtkBitsetIterObj (Stack stack, int i);
extern int IsGtkBitsetIter(NspObject *O);
extern NspGtkBitsetIter *GetGtkBitsetIterCopy (Stack stack, int i);
extern NspGtkBitsetIter *GetGtkBitsetIter (Stack stack, int i);

#endif /* NSP_INC_NspGtkBitsetIter */ 

#ifdef NspGtkBitsetIter_Private 
static int init_gtkbitsetiter(NspGtkBitsetIter *o,NspTypeGtkBitsetIter *type);
static char *nsp_gtkbitsetiter_type_as_string(void);
static char *nsp_gtkbitsetiter_type_short_string(NspObject *v);
static AttrTab gtkbitsetiter_attrs[];
static NspMethods *gtkbitsetiter_get_methods(void);
/* static int int_gtkbitsetiter_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkBitsetIter_Private */
