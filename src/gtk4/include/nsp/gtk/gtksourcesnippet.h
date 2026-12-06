/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkSourceSnippet
#define NSP_INC_NspGtkSourceSnippet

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

/* NspGtkSourceSnippet */

#include <nsp/gtk/gobject.h>

/*
 * NspGtkSourceSnippet inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGtkSourceSnippet ;
typedef NspTypeGObject NspTypeGtkSourceSnippet ;

extern int nsp_type_gtksourcesnippet_id;
extern NspTypeGtkSourceSnippet *nsp_type_gtksourcesnippet;

/* type instances for gobject */

NspTypeGtkSourceSnippet *new_type_gtksourcesnippet(type_mode mode);

/* instance for NspGtkSourceSnippet */

NspGtkSourceSnippet *new_gtksourcesnippet();

/*
 * Object methods redefined for gtksourcesnippet 
 */

#define NULLGTKSOURCESNIPPET (NspGtkSourceSnippet*) 0


/* from NspGtkSourceSnippetObj.c */

extern NspGtkSourceSnippet *nsp_gtksourcesnippet_object (NspObject *O);
extern int IsGtkSourceSnippetObj (Stack stack, int i);
extern int IsGtkSourceSnippet(NspObject *O);
extern NspGtkSourceSnippet *GetGtkSourceSnippetCopy (Stack stack, int i);
extern NspGtkSourceSnippet *GetGtkSourceSnippet (Stack stack, int i);

#endif /* NSP_INC_NspGtkSourceSnippet */ 

#ifdef NspGtkSourceSnippet_Private 
static int init_gtksourcesnippet(NspGtkSourceSnippet *o,NspTypeGtkSourceSnippet *type);
static char *nsp_gtksourcesnippet_type_as_string(void);
static char *nsp_gtksourcesnippet_type_short_string(NspObject *v);
static AttrTab gtksourcesnippet_attrs[];
static NspMethods *gtksourcesnippet_get_methods(void);
/* static int int_gtksourcesnippet_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkSourceSnippet_Private */
