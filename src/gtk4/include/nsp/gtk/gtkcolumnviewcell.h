/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkColumnViewCell
#define NSP_INC_NspGtkColumnViewCell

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

/* NspGtkColumnViewCell */

#include <nsp/gtk/gtklistitem.h>

/*
 * NspGtkColumnViewCell inherits from GtkListItem
 * just change some type attributes 
 */

typedef NspGtkListItem NspGtkColumnViewCell ;
typedef NspTypeGtkListItem NspTypeGtkColumnViewCell ;

extern int nsp_type_gtkcolumnviewcell_id;
extern NspTypeGtkColumnViewCell *nsp_type_gtkcolumnviewcell;

/* type instances for gtklistitem */

NspTypeGtkColumnViewCell *new_type_gtkcolumnviewcell(type_mode mode);

/* instance for NspGtkColumnViewCell */

NspGtkColumnViewCell *new_gtkcolumnviewcell();

/*
 * Object methods redefined for gtkcolumnviewcell 
 */

#define NULLGTKCOLUMNVIEWCELL (NspGtkColumnViewCell*) 0


/* from NspGtkColumnViewCellObj.c */

extern NspGtkColumnViewCell *nsp_gtkcolumnviewcell_object (NspObject *O);
extern int IsGtkColumnViewCellObj (Stack stack, int i);
extern int IsGtkColumnViewCell(NspObject *O);
extern NspGtkColumnViewCell *GetGtkColumnViewCellCopy (Stack stack, int i);
extern NspGtkColumnViewCell *GetGtkColumnViewCell (Stack stack, int i);

#endif /* NSP_INC_NspGtkColumnViewCell */ 

#ifdef NspGtkColumnViewCell_Private 
static int init_gtkcolumnviewcell(NspGtkColumnViewCell *o,NspTypeGtkColumnViewCell *type);
static char *nsp_gtkcolumnviewcell_type_as_string(void);
static char *nsp_gtkcolumnviewcell_type_short_string(NspObject *v);
static AttrTab gtkcolumnviewcell_attrs[];
static NspMethods *gtkcolumnviewcell_get_methods(void);
/* static int int_gtkcolumnviewcell_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkColumnViewCell_Private */
