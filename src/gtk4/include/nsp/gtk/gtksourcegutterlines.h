/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkSourceGutterLines
#define NSP_INC_NspGtkSourceGutterLines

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

/* NspGtkSourceGutterLines */

#include <nsp/gtk/gobject.h>

/*
 * NspGtkSourceGutterLines inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGtkSourceGutterLines ;
typedef NspTypeGObject NspTypeGtkSourceGutterLines ;

extern int nsp_type_gtksourcegutterlines_id;
extern NspTypeGtkSourceGutterLines *nsp_type_gtksourcegutterlines;

/* type instances for gobject */

NspTypeGtkSourceGutterLines *new_type_gtksourcegutterlines(type_mode mode);

/* instance for NspGtkSourceGutterLines */

NspGtkSourceGutterLines *new_gtksourcegutterlines();

/*
 * Object methods redefined for gtksourcegutterlines 
 */

#define NULLGTKSOURCEGUTTERLINES (NspGtkSourceGutterLines*) 0


/* from NspGtkSourceGutterLinesObj.c */

extern NspGtkSourceGutterLines *nsp_gtksourcegutterlines_object (NspObject *O);
extern int IsGtkSourceGutterLinesObj (Stack stack, int i);
extern int IsGtkSourceGutterLines(NspObject *O);
extern NspGtkSourceGutterLines *GetGtkSourceGutterLinesCopy (Stack stack, int i);
extern NspGtkSourceGutterLines *GetGtkSourceGutterLines (Stack stack, int i);

#endif /* NSP_INC_NspGtkSourceGutterLines */ 

#ifdef NspGtkSourceGutterLines_Private 
static int init_gtksourcegutterlines(NspGtkSourceGutterLines *o,NspTypeGtkSourceGutterLines *type);
static char *nsp_gtksourcegutterlines_type_as_string(void);
static char *nsp_gtksourcegutterlines_type_short_string(NspObject *v);
static AttrTab gtksourcegutterlines_attrs[];
static NspMethods *gtksourcegutterlines_get_methods(void);
/* static int int_gtksourcegutterlines_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkSourceGutterLines_Private */
