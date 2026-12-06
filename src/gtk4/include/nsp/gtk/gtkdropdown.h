/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkDropDown
#define NSP_INC_NspGtkDropDown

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

/* NspGtkDropDown */

#include <nsp/gtk/gtkwidget.h>

/*
 * NspGtkDropDown inherits from GtkWidget
 * just change some type attributes 
 */

typedef NspGtkWidget NspGtkDropDown ;
typedef NspTypeGtkWidget NspTypeGtkDropDown ;

extern int nsp_type_gtkdropdown_id;
extern NspTypeGtkDropDown *nsp_type_gtkdropdown;

/* type instances for gtkwidget */

NspTypeGtkDropDown *new_type_gtkdropdown(type_mode mode);

/* instance for NspGtkDropDown */

NspGtkDropDown *new_gtkdropdown();

/*
 * Object methods redefined for gtkdropdown 
 */

#define NULLGTKDROPDOWN (NspGtkDropDown*) 0


/* from NspGtkDropDownObj.c */

extern NspGtkDropDown *nsp_gtkdropdown_object (NspObject *O);
extern int IsGtkDropDownObj (Stack stack, int i);
extern int IsGtkDropDown(NspObject *O);
extern NspGtkDropDown *GetGtkDropDownCopy (Stack stack, int i);
extern NspGtkDropDown *GetGtkDropDown (Stack stack, int i);

#endif /* NSP_INC_NspGtkDropDown */ 

#ifdef NspGtkDropDown_Private 
static int init_gtkdropdown(NspGtkDropDown *o,NspTypeGtkDropDown *type);
static char *nsp_gtkdropdown_type_as_string(void);
static char *nsp_gtkdropdown_type_short_string(NspObject *v);
static AttrTab gtkdropdown_attrs[];
static NspMethods *gtkdropdown_get_methods(void);
/* static int int_gtkdropdown_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkDropDown_Private */
