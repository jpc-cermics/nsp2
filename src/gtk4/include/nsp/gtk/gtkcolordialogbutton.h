/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkColorDialogButton
#define NSP_INC_NspGtkColorDialogButton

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

/* NspGtkColorDialogButton */

#include <nsp/gtk/gtkwidget.h>

/*
 * NspGtkColorDialogButton inherits from GtkWidget
 * just change some type attributes 
 */

typedef NspGtkWidget NspGtkColorDialogButton ;
typedef NspTypeGtkWidget NspTypeGtkColorDialogButton ;

extern int nsp_type_gtkcolordialogbutton_id;
extern NspTypeGtkColorDialogButton *nsp_type_gtkcolordialogbutton;

/* type instances for gtkwidget */

NspTypeGtkColorDialogButton *new_type_gtkcolordialogbutton(type_mode mode);

/* instance for NspGtkColorDialogButton */

NspGtkColorDialogButton *new_gtkcolordialogbutton();

/*
 * Object methods redefined for gtkcolordialogbutton 
 */

#define NULLGTKCOLORDIALOGBUTTON (NspGtkColorDialogButton*) 0


/* from NspGtkColorDialogButtonObj.c */

extern NspGtkColorDialogButton *nsp_gtkcolordialogbutton_object (NspObject *O);
extern int IsGtkColorDialogButtonObj (Stack stack, int i);
extern int IsGtkColorDialogButton(NspObject *O);
extern NspGtkColorDialogButton *GetGtkColorDialogButtonCopy (Stack stack, int i);
extern NspGtkColorDialogButton *GetGtkColorDialogButton (Stack stack, int i);

#endif /* NSP_INC_NspGtkColorDialogButton */ 

#ifdef NspGtkColorDialogButton_Private 
static int init_gtkcolordialogbutton(NspGtkColorDialogButton *o,NspTypeGtkColorDialogButton *type);
static char *nsp_gtkcolordialogbutton_type_as_string(void);
static char *nsp_gtkcolordialogbutton_type_short_string(NspObject *v);
static AttrTab gtkcolordialogbutton_attrs[];
static NspMethods *gtkcolordialogbutton_get_methods(void);
/* static int int_gtkcolordialogbutton_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkColorDialogButton_Private */
