/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkCenterBox
#define NSP_INC_NspGtkCenterBox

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

/* NspGtkCenterBox */

#include <nsp/gtk/gtkwidget.h>

/*
 * NspGtkCenterBox inherits from GtkWidget
 * just change some type attributes 
 */

typedef NspGtkWidget NspGtkCenterBox ;
typedef NspTypeGtkWidget NspTypeGtkCenterBox ;

extern int nsp_type_gtkcenterbox_id;
extern NspTypeGtkCenterBox *nsp_type_gtkcenterbox;

/* type instances for gtkwidget */

NspTypeGtkCenterBox *new_type_gtkcenterbox(type_mode mode);

/* instance for NspGtkCenterBox */

NspGtkCenterBox *new_gtkcenterbox();

/*
 * Object methods redefined for gtkcenterbox 
 */

#define NULLGTKCENTERBOX (NspGtkCenterBox*) 0


/* from NspGtkCenterBoxObj.c */

extern NspGtkCenterBox *nsp_gtkcenterbox_object (NspObject *O);
extern int IsGtkCenterBoxObj (Stack stack, int i);
extern int IsGtkCenterBox(NspObject *O);
extern NspGtkCenterBox *GetGtkCenterBoxCopy (Stack stack, int i);
extern NspGtkCenterBox *GetGtkCenterBox (Stack stack, int i);

#endif /* NSP_INC_NspGtkCenterBox */ 

#ifdef NspGtkCenterBox_Private 
static int init_gtkcenterbox(NspGtkCenterBox *o,NspTypeGtkCenterBox *type);
static char *nsp_gtkcenterbox_type_as_string(void);
static char *nsp_gtkcenterbox_type_short_string(NspObject *v);
static AttrTab gtkcenterbox_attrs[];
static NspMethods *gtkcenterbox_get_methods(void);
/* static int int_gtkcenterbox_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkCenterBox_Private */
