/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkWindowControls
#define NSP_INC_NspGtkWindowControls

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

/* NspGtkWindowControls */

#include <nsp/gtk/gtkwidget.h>

/*
 * NspGtkWindowControls inherits from GtkWidget
 * just change some type attributes 
 */

typedef NspGtkWidget NspGtkWindowControls ;
typedef NspTypeGtkWidget NspTypeGtkWindowControls ;

extern int nsp_type_gtkwindowcontrols_id;
extern NspTypeGtkWindowControls *nsp_type_gtkwindowcontrols;

/* type instances for gtkwidget */

NspTypeGtkWindowControls *new_type_gtkwindowcontrols(type_mode mode);

/* instance for NspGtkWindowControls */

NspGtkWindowControls *new_gtkwindowcontrols();

/*
 * Object methods redefined for gtkwindowcontrols 
 */

#define NULLGTKWINDOWCONTROLS (NspGtkWindowControls*) 0


/* from NspGtkWindowControlsObj.c */

extern NspGtkWindowControls *nsp_gtkwindowcontrols_object (NspObject *O);
extern int IsGtkWindowControlsObj (Stack stack, int i);
extern int IsGtkWindowControls(NspObject *O);
extern NspGtkWindowControls *GetGtkWindowControlsCopy (Stack stack, int i);
extern NspGtkWindowControls *GetGtkWindowControls (Stack stack, int i);

#endif /* NSP_INC_NspGtkWindowControls */ 

#ifdef NspGtkWindowControls_Private 
static int init_gtkwindowcontrols(NspGtkWindowControls *o,NspTypeGtkWindowControls *type);
static char *nsp_gtkwindowcontrols_type_as_string(void);
static char *nsp_gtkwindowcontrols_type_short_string(NspObject *v);
static AttrTab gtkwindowcontrols_attrs[];
static NspMethods *gtkwindowcontrols_get_methods(void);
/* static int int_gtkwindowcontrols_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkWindowControls_Private */
