/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkSourceStyle
#define NSP_INC_NspGtkSourceStyle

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

/* NspGtkSourceStyle */

#include <nsp/gtk/gobject.h>

/*
 * NspGtkSourceStyle inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGtkSourceStyle ;
typedef NspTypeGObject NspTypeGtkSourceStyle ;

extern int nsp_type_gtksourcestyle_id;
extern NspTypeGtkSourceStyle *nsp_type_gtksourcestyle;

/* type instances for gobject */

NspTypeGtkSourceStyle *new_type_gtksourcestyle(type_mode mode);

/* instance for NspGtkSourceStyle */

NspGtkSourceStyle *new_gtksourcestyle();

/*
 * Object methods redefined for gtksourcestyle 
 */

#define NULLGTKSOURCESTYLE (NspGtkSourceStyle*) 0


/* from NspGtkSourceStyleObj.c */

extern NspGtkSourceStyle *nsp_gtksourcestyle_object (NspObject *O);
extern int IsGtkSourceStyleObj (Stack stack, int i);
extern int IsGtkSourceStyle(NspObject *O);
extern NspGtkSourceStyle *GetGtkSourceStyleCopy (Stack stack, int i);
extern NspGtkSourceStyle *GetGtkSourceStyle (Stack stack, int i);

#endif /* NSP_INC_NspGtkSourceStyle */ 

#ifdef NspGtkSourceStyle_Private 
static int init_gtksourcestyle(NspGtkSourceStyle *o,NspTypeGtkSourceStyle *type);
static char *nsp_gtksourcestyle_type_as_string(void);
static char *nsp_gtksourcestyle_type_short_string(NspObject *v);
static AttrTab gtksourcestyle_attrs[];
static NspMethods *gtksourcestyle_get_methods(void);
/* static int int_gtksourcestyle_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkSourceStyle_Private */
