/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkColumnViewColumn
#define NSP_INC_NspGtkColumnViewColumn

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

/* NspGtkColumnViewColumn */

#include <nsp/gtk/gobject.h>

/*
 * NspGtkColumnViewColumn inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGtkColumnViewColumn ;
typedef NspTypeGObject NspTypeGtkColumnViewColumn ;

extern int nsp_type_gtkcolumnviewcolumn_id;
extern NspTypeGtkColumnViewColumn *nsp_type_gtkcolumnviewcolumn;

/* type instances for gobject */

NspTypeGtkColumnViewColumn *new_type_gtkcolumnviewcolumn(type_mode mode);

/* instance for NspGtkColumnViewColumn */

NspGtkColumnViewColumn *new_gtkcolumnviewcolumn();

/*
 * Object methods redefined for gtkcolumnviewcolumn 
 */

#define NULLGTKCOLUMNVIEWCOLUMN (NspGtkColumnViewColumn*) 0


/* from NspGtkColumnViewColumnObj.c */

extern NspGtkColumnViewColumn *nsp_gtkcolumnviewcolumn_object (NspObject *O);
extern int IsGtkColumnViewColumnObj (Stack stack, int i);
extern int IsGtkColumnViewColumn(NspObject *O);
extern NspGtkColumnViewColumn *GetGtkColumnViewColumnCopy (Stack stack, int i);
extern NspGtkColumnViewColumn *GetGtkColumnViewColumn (Stack stack, int i);

#endif /* NSP_INC_NspGtkColumnViewColumn */ 

#ifdef NspGtkColumnViewColumn_Private 
static int init_gtkcolumnviewcolumn(NspGtkColumnViewColumn *o,NspTypeGtkColumnViewColumn *type);
static char *nsp_gtkcolumnviewcolumn_type_as_string(void);
static char *nsp_gtkcolumnviewcolumn_type_short_string(NspObject *v);
static AttrTab gtkcolumnviewcolumn_attrs[];
static NspMethods *gtkcolumnviewcolumn_get_methods(void);
/* static int int_gtkcolumnviewcolumn_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkColumnViewColumn_Private */
