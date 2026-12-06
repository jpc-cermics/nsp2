/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkSourceVimIMContext
#define NSP_INC_NspGtkSourceVimIMContext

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

/* NspGtkSourceVimIMContext */

#include <nsp/gtk/gtkimcontext.h>

/*
 * NspGtkSourceVimIMContext inherits from GtkIMContext
 * just change some type attributes 
 */

typedef NspGtkIMContext NspGtkSourceVimIMContext ;
typedef NspTypeGtkIMContext NspTypeGtkSourceVimIMContext ;

extern int nsp_type_gtksourcevimimcontext_id;
extern NspTypeGtkSourceVimIMContext *nsp_type_gtksourcevimimcontext;

/* type instances for gtkimcontext */

NspTypeGtkSourceVimIMContext *new_type_gtksourcevimimcontext(type_mode mode);

/* instance for NspGtkSourceVimIMContext */

NspGtkSourceVimIMContext *new_gtksourcevimimcontext();

/*
 * Object methods redefined for gtksourcevimimcontext 
 */

#define NULLGTKSOURCEVIMIMCONTEXT (NspGtkSourceVimIMContext*) 0


/* from NspGtkSourceVimIMContextObj.c */

extern NspGtkSourceVimIMContext *nsp_gtksourcevimimcontext_object (NspObject *O);
extern int IsGtkSourceVimIMContextObj (Stack stack, int i);
extern int IsGtkSourceVimIMContext(NspObject *O);
extern NspGtkSourceVimIMContext *GetGtkSourceVimIMContextCopy (Stack stack, int i);
extern NspGtkSourceVimIMContext *GetGtkSourceVimIMContext (Stack stack, int i);

#endif /* NSP_INC_NspGtkSourceVimIMContext */ 

#ifdef NspGtkSourceVimIMContext_Private 
static int init_gtksourcevimimcontext(NspGtkSourceVimIMContext *o,NspTypeGtkSourceVimIMContext *type);
static char *nsp_gtksourcevimimcontext_type_as_string(void);
static char *nsp_gtksourcevimimcontext_type_short_string(NspObject *v);
static AttrTab gtksourcevimimcontext_attrs[];
static NspMethods *gtksourcevimimcontext_get_methods(void);
/* static int int_gtksourcevimimcontext_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkSourceVimIMContext_Private */
