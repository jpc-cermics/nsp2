/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkSourceStyleSchemeChooser
#define NSP_INC_NspGtkSourceStyleSchemeChooser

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

/* NspGtkSourceStyleSchemeChooser */

#include <nsp/gtk/gobject.h>

/*
 * NspGtkSourceStyleSchemeChooser inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGtkSourceStyleSchemeChooser ;
typedef NspTypeGObject NspTypeGtkSourceStyleSchemeChooser ;

extern int nsp_type_gtksourcestyleschemechooser_id;
extern NspTypeGtkSourceStyleSchemeChooser *nsp_type_gtksourcestyleschemechooser;

/* type instances for gobject */

NspTypeGtkSourceStyleSchemeChooser *new_type_gtksourcestyleschemechooser(type_mode mode);

/* instance for NspGtkSourceStyleSchemeChooser */

NspGtkSourceStyleSchemeChooser *new_gtksourcestyleschemechooser();

/*
 * Object methods redefined for gtksourcestyleschemechooser 
 */

#define NULLGTKSOURCESTYLESCHEMECHOOSER (NspGtkSourceStyleSchemeChooser*) 0


/* from NspGtkSourceStyleSchemeChooserObj.c */

extern NspGtkSourceStyleSchemeChooser *nsp_gtksourcestyleschemechooser_object (NspObject *O);
extern int IsGtkSourceStyleSchemeChooserObj (Stack stack, int i);
extern int IsGtkSourceStyleSchemeChooser(NspObject *O);
extern NspGtkSourceStyleSchemeChooser *GetGtkSourceStyleSchemeChooserCopy (Stack stack, int i);
extern NspGtkSourceStyleSchemeChooser *GetGtkSourceStyleSchemeChooser (Stack stack, int i);

#endif /* NSP_INC_NspGtkSourceStyleSchemeChooser */ 

#ifdef NspGtkSourceStyleSchemeChooser_Private 
static int init_gtksourcestyleschemechooser(NspGtkSourceStyleSchemeChooser *o,NspTypeGtkSourceStyleSchemeChooser *type);
static char *nsp_gtksourcestyleschemechooser_type_as_string(void);
static char *nsp_gtksourcestyleschemechooser_type_short_string(NspObject *v);
static AttrTab gtksourcestyleschemechooser_attrs[];
static NspMethods *gtksourcestyleschemechooser_get_methods(void);
/* static int int_gtksourcestyleschemechooser_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkSourceStyleSchemeChooser_Private */
