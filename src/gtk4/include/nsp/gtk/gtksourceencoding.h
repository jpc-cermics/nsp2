/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkSourceEncoding
#define NSP_INC_NspGtkSourceEncoding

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

/* NspGtkSourceEncoding */

#include <nsp/gtk/gboxed.h>

/*
 * NspGtkSourceEncoding inherits from GBoxed
 * just change some type attributes 
 */

typedef NspGBoxed NspGtkSourceEncoding ;
typedef NspTypeGBoxed NspTypeGtkSourceEncoding ;

extern int nsp_type_gtksourceencoding_id;
extern NspTypeGtkSourceEncoding *nsp_type_gtksourceencoding;

/* type instances for gboxed */

NspTypeGtkSourceEncoding *new_type_gtksourceencoding(type_mode mode);

/* instance for NspGtkSourceEncoding */

NspGtkSourceEncoding *new_gtksourceencoding();

/*
 * Object methods redefined for gtksourceencoding 
 */

#define NULLGTKSOURCEENCODING (NspGtkSourceEncoding*) 0


/* from NspGtkSourceEncodingObj.c */

extern NspGtkSourceEncoding *nsp_gtksourceencoding_object (NspObject *O);
extern int IsGtkSourceEncodingObj (Stack stack, int i);
extern int IsGtkSourceEncoding(NspObject *O);
extern NspGtkSourceEncoding *GetGtkSourceEncodingCopy (Stack stack, int i);
extern NspGtkSourceEncoding *GetGtkSourceEncoding (Stack stack, int i);

#endif /* NSP_INC_NspGtkSourceEncoding */ 

#ifdef NspGtkSourceEncoding_Private 
static int init_gtksourceencoding(NspGtkSourceEncoding *o,NspTypeGtkSourceEncoding *type);
static char *nsp_gtksourceencoding_type_as_string(void);
static char *nsp_gtksourceencoding_type_short_string(NspObject *v);
static AttrTab gtksourceencoding_attrs[];
static NspMethods *gtksourceencoding_get_methods(void);
/* static int int_gtksourceencoding_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkSourceEncoding_Private */
