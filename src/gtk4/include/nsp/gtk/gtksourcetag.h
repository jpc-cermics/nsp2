/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkSourceTag
#define NSP_INC_NspGtkSourceTag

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

/* NspGtkSourceTag */

#include <nsp/gtk/gtktexttag.h>

/*
 * NspGtkSourceTag inherits from GtkTextTag
 * just change some type attributes 
 */

typedef NspGtkTextTag NspGtkSourceTag ;
typedef NspTypeGtkTextTag NspTypeGtkSourceTag ;

extern int nsp_type_gtksourcetag_id;
extern NspTypeGtkSourceTag *nsp_type_gtksourcetag;

/* type instances for gtktexttag */

NspTypeGtkSourceTag *new_type_gtksourcetag(type_mode mode);

/* instance for NspGtkSourceTag */

NspGtkSourceTag *new_gtksourcetag();

/*
 * Object methods redefined for gtksourcetag 
 */

#define NULLGTKSOURCETAG (NspGtkSourceTag*) 0


/* from NspGtkSourceTagObj.c */

extern NspGtkSourceTag *nsp_gtksourcetag_object (NspObject *O);
extern int IsGtkSourceTagObj (Stack stack, int i);
extern int IsGtkSourceTag(NspObject *O);
extern NspGtkSourceTag *GetGtkSourceTagCopy (Stack stack, int i);
extern NspGtkSourceTag *GetGtkSourceTag (Stack stack, int i);

#endif /* NSP_INC_NspGtkSourceTag */ 

#ifdef NspGtkSourceTag_Private 
static int init_gtksourcetag(NspGtkSourceTag *o,NspTypeGtkSourceTag *type);
static char *nsp_gtksourcetag_type_as_string(void);
static char *nsp_gtksourcetag_type_short_string(NspObject *v);
static AttrTab gtksourcetag_attrs[];
static NspMethods *gtksourcetag_get_methods(void);
/* static int int_gtksourcetag_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkSourceTag_Private */
