/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkMediaControls
#define NSP_INC_NspGtkMediaControls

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

/* NspGtkMediaControls */

#include <nsp/gtk/gtkwidget.h>

/*
 * NspGtkMediaControls inherits from GtkWidget
 * just change some type attributes 
 */

typedef NspGtkWidget NspGtkMediaControls ;
typedef NspTypeGtkWidget NspTypeGtkMediaControls ;

extern int nsp_type_gtkmediacontrols_id;
extern NspTypeGtkMediaControls *nsp_type_gtkmediacontrols;

/* type instances for gtkwidget */

NspTypeGtkMediaControls *new_type_gtkmediacontrols(type_mode mode);

/* instance for NspGtkMediaControls */

NspGtkMediaControls *new_gtkmediacontrols();

/*
 * Object methods redefined for gtkmediacontrols 
 */

#define NULLGTKMEDIACONTROLS (NspGtkMediaControls*) 0


/* from NspGtkMediaControlsObj.c */

extern NspGtkMediaControls *nsp_gtkmediacontrols_object (NspObject *O);
extern int IsGtkMediaControlsObj (Stack stack, int i);
extern int IsGtkMediaControls(NspObject *O);
extern NspGtkMediaControls *GetGtkMediaControlsCopy (Stack stack, int i);
extern NspGtkMediaControls *GetGtkMediaControls (Stack stack, int i);

#endif /* NSP_INC_NspGtkMediaControls */ 

#ifdef NspGtkMediaControls_Private 
static int init_gtkmediacontrols(NspGtkMediaControls *o,NspTypeGtkMediaControls *type);
static char *nsp_gtkmediacontrols_type_as_string(void);
static char *nsp_gtkmediacontrols_type_short_string(NspObject *v);
static AttrTab gtkmediacontrols_attrs[];
static NspMethods *gtkmediacontrols_get_methods(void);
/* static int int_gtkmediacontrols_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkMediaControls_Private */
