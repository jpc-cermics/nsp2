/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkColorDialog
#define NSP_INC_NspGtkColorDialog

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

/* NspGtkColorDialog */

#include <nsp/gtk/gobject.h>

/*
 * NspGtkColorDialog inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGtkColorDialog ;
typedef NspTypeGObject NspTypeGtkColorDialog ;

extern int nsp_type_gtkcolordialog_id;
extern NspTypeGtkColorDialog *nsp_type_gtkcolordialog;

/* type instances for gobject */

NspTypeGtkColorDialog *new_type_gtkcolordialog(type_mode mode);

/* instance for NspGtkColorDialog */

NspGtkColorDialog *new_gtkcolordialog();

/*
 * Object methods redefined for gtkcolordialog 
 */

#define NULLGTKCOLORDIALOG (NspGtkColorDialog*) 0


/* from NspGtkColorDialogObj.c */

extern NspGtkColorDialog *nsp_gtkcolordialog_object (NspObject *O);
extern int IsGtkColorDialogObj (Stack stack, int i);
extern int IsGtkColorDialog(NspObject *O);
extern NspGtkColorDialog *GetGtkColorDialogCopy (Stack stack, int i);
extern NspGtkColorDialog *GetGtkColorDialog (Stack stack, int i);

#endif /* NSP_INC_NspGtkColorDialog */ 

#ifdef NspGtkColorDialog_Private 
static int init_gtkcolordialog(NspGtkColorDialog *o,NspTypeGtkColorDialog *type);
static char *nsp_gtkcolordialog_type_as_string(void);
static char *nsp_gtkcolordialog_type_short_string(NspObject *v);
static AttrTab gtkcolordialog_attrs[];
static NspMethods *gtkcolordialog_get_methods(void);
/* static int int_gtkcolordialog_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkColorDialog_Private */
