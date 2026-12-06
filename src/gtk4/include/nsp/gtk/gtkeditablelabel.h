/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkEditableLabel
#define NSP_INC_NspGtkEditableLabel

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

/* NspGtkEditableLabel */

#include <nsp/gtk/gtkwidget.h>

/*
 * NspGtkEditableLabel inherits from GtkWidget
 * just change some type attributes 
 */

typedef NspGtkWidget NspGtkEditableLabel ;
typedef NspTypeGtkWidget NspTypeGtkEditableLabel ;

extern int nsp_type_gtkeditablelabel_id;
extern NspTypeGtkEditableLabel *nsp_type_gtkeditablelabel;

/* type instances for gtkwidget */

NspTypeGtkEditableLabel *new_type_gtkeditablelabel(type_mode mode);

/* instance for NspGtkEditableLabel */

NspGtkEditableLabel *new_gtkeditablelabel();

/*
 * Object methods redefined for gtkeditablelabel 
 */

#define NULLGTKEDITABLELABEL (NspGtkEditableLabel*) 0


/* from NspGtkEditableLabelObj.c */

extern NspGtkEditableLabel *nsp_gtkeditablelabel_object (NspObject *O);
extern int IsGtkEditableLabelObj (Stack stack, int i);
extern int IsGtkEditableLabel(NspObject *O);
extern NspGtkEditableLabel *GetGtkEditableLabelCopy (Stack stack, int i);
extern NspGtkEditableLabel *GetGtkEditableLabel (Stack stack, int i);

#endif /* NSP_INC_NspGtkEditableLabel */ 

#ifdef NspGtkEditableLabel_Private 
static int init_gtkeditablelabel(NspGtkEditableLabel *o,NspTypeGtkEditableLabel *type);
static char *nsp_gtkeditablelabel_type_as_string(void);
static char *nsp_gtkeditablelabel_type_short_string(NspObject *v);
static AttrTab gtkeditablelabel_attrs[];
static NspMethods *gtkeditablelabel_get_methods(void);
/* static int int_gtkeditablelabel_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkEditableLabel_Private */
