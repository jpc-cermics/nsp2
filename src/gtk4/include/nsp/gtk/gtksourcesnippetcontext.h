/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkSourceSnippetContext
#define NSP_INC_NspGtkSourceSnippetContext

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

/* NspGtkSourceSnippetContext */

#include <nsp/gtk/gobject.h>

/*
 * NspGtkSourceSnippetContext inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGtkSourceSnippetContext ;
typedef NspTypeGObject NspTypeGtkSourceSnippetContext ;

extern int nsp_type_gtksourcesnippetcontext_id;
extern NspTypeGtkSourceSnippetContext *nsp_type_gtksourcesnippetcontext;

/* type instances for gobject */

NspTypeGtkSourceSnippetContext *new_type_gtksourcesnippetcontext(type_mode mode);

/* instance for NspGtkSourceSnippetContext */

NspGtkSourceSnippetContext *new_gtksourcesnippetcontext();

/*
 * Object methods redefined for gtksourcesnippetcontext 
 */

#define NULLGTKSOURCESNIPPETCONTEXT (NspGtkSourceSnippetContext*) 0


/* from NspGtkSourceSnippetContextObj.c */

extern NspGtkSourceSnippetContext *nsp_gtksourcesnippetcontext_object (NspObject *O);
extern int IsGtkSourceSnippetContextObj (Stack stack, int i);
extern int IsGtkSourceSnippetContext(NspObject *O);
extern NspGtkSourceSnippetContext *GetGtkSourceSnippetContextCopy (Stack stack, int i);
extern NspGtkSourceSnippetContext *GetGtkSourceSnippetContext (Stack stack, int i);

#endif /* NSP_INC_NspGtkSourceSnippetContext */ 

#ifdef NspGtkSourceSnippetContext_Private 
static int init_gtksourcesnippetcontext(NspGtkSourceSnippetContext *o,NspTypeGtkSourceSnippetContext *type);
static char *nsp_gtksourcesnippetcontext_type_as_string(void);
static char *nsp_gtksourcesnippetcontext_type_short_string(NspObject *v);
static AttrTab gtksourcesnippetcontext_attrs[];
static NspMethods *gtksourcesnippetcontext_get_methods(void);
/* static int int_gtksourcesnippetcontext_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkSourceSnippetContext_Private */
