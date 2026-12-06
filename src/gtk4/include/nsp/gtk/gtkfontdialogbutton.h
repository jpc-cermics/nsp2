/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkFontDialogButton
#define NSP_INC_NspGtkFontDialogButton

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

/* NspGtkFontDialogButton */

#include <nsp/gtk/gtkwidget.h>

/*
 * NspGtkFontDialogButton inherits from GtkWidget
 * just change some type attributes 
 */

typedef NspGtkWidget NspGtkFontDialogButton ;
typedef NspTypeGtkWidget NspTypeGtkFontDialogButton ;

extern int nsp_type_gtkfontdialogbutton_id;
extern NspTypeGtkFontDialogButton *nsp_type_gtkfontdialogbutton;

/* type instances for gtkwidget */

NspTypeGtkFontDialogButton *new_type_gtkfontdialogbutton(type_mode mode);

/* instance for NspGtkFontDialogButton */

NspGtkFontDialogButton *new_gtkfontdialogbutton();

/*
 * Object methods redefined for gtkfontdialogbutton 
 */

#define NULLGTKFONTDIALOGBUTTON (NspGtkFontDialogButton*) 0


/* from NspGtkFontDialogButtonObj.c */

extern NspGtkFontDialogButton *nsp_gtkfontdialogbutton_object (NspObject *O);
extern int IsGtkFontDialogButtonObj (Stack stack, int i);
extern int IsGtkFontDialogButton(NspObject *O);
extern NspGtkFontDialogButton *GetGtkFontDialogButtonCopy (Stack stack, int i);
extern NspGtkFontDialogButton *GetGtkFontDialogButton (Stack stack, int i);

#endif /* NSP_INC_NspGtkFontDialogButton */ 

#ifdef NspGtkFontDialogButton_Private 
static int init_gtkfontdialogbutton(NspGtkFontDialogButton *o,NspTypeGtkFontDialogButton *type);
static char *nsp_gtkfontdialogbutton_type_as_string(void);
static char *nsp_gtkfontdialogbutton_type_short_string(NspObject *v);
static AttrTab gtkfontdialogbutton_attrs[];
static NspMethods *gtkfontdialogbutton_get_methods(void);
/* static int int_gtkfontdialogbutton_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkFontDialogButton_Private */
