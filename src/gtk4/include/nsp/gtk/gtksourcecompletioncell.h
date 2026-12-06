/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkSourceCompletionCell
#define NSP_INC_NspGtkSourceCompletionCell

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

/* NspGtkSourceCompletionCell */

#include <nsp/gtk/gtkwidget.h>

/*
 * NspGtkSourceCompletionCell inherits from GtkWidget
 * just change some type attributes 
 */

typedef NspGtkWidget NspGtkSourceCompletionCell ;
typedef NspTypeGtkWidget NspTypeGtkSourceCompletionCell ;

extern int nsp_type_gtksourcecompletioncell_id;
extern NspTypeGtkSourceCompletionCell *nsp_type_gtksourcecompletioncell;

/* type instances for gtkwidget */

NspTypeGtkSourceCompletionCell *new_type_gtksourcecompletioncell(type_mode mode);

/* instance for NspGtkSourceCompletionCell */

NspGtkSourceCompletionCell *new_gtksourcecompletioncell();

/*
 * Object methods redefined for gtksourcecompletioncell 
 */

#define NULLGTKSOURCECOMPLETIONCELL (NspGtkSourceCompletionCell*) 0


/* from NspGtkSourceCompletionCellObj.c */

extern NspGtkSourceCompletionCell *nsp_gtksourcecompletioncell_object (NspObject *O);
extern int IsGtkSourceCompletionCellObj (Stack stack, int i);
extern int IsGtkSourceCompletionCell(NspObject *O);
extern NspGtkSourceCompletionCell *GetGtkSourceCompletionCellCopy (Stack stack, int i);
extern NspGtkSourceCompletionCell *GetGtkSourceCompletionCell (Stack stack, int i);

#endif /* NSP_INC_NspGtkSourceCompletionCell */ 

#ifdef NspGtkSourceCompletionCell_Private 
static int init_gtksourcecompletioncell(NspGtkSourceCompletionCell *o,NspTypeGtkSourceCompletionCell *type);
static char *nsp_gtksourcecompletioncell_type_as_string(void);
static char *nsp_gtksourcecompletioncell_type_short_string(NspObject *v);
static AttrTab gtksourcecompletioncell_attrs[];
static NspMethods *gtksourcecompletioncell_get_methods(void);
/* static int int_gtksourcecompletioncell_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkSourceCompletionCell_Private */
