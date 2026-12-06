/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkFontDialog
#define NSP_INC_NspGtkFontDialog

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

/* NspGtkFontDialog */

#include <nsp/gtk/gobject.h>

/*
 * NspGtkFontDialog inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGtkFontDialog ;
typedef NspTypeGObject NspTypeGtkFontDialog ;

extern int nsp_type_gtkfontdialog_id;
extern NspTypeGtkFontDialog *nsp_type_gtkfontdialog;

/* type instances for gobject */

NspTypeGtkFontDialog *new_type_gtkfontdialog(type_mode mode);

/* instance for NspGtkFontDialog */

NspGtkFontDialog *new_gtkfontdialog();

/*
 * Object methods redefined for gtkfontdialog 
 */

#define NULLGTKFONTDIALOG (NspGtkFontDialog*) 0


/* from NspGtkFontDialogObj.c */

extern NspGtkFontDialog *nsp_gtkfontdialog_object (NspObject *O);
extern int IsGtkFontDialogObj (Stack stack, int i);
extern int IsGtkFontDialog(NspObject *O);
extern NspGtkFontDialog *GetGtkFontDialogCopy (Stack stack, int i);
extern NspGtkFontDialog *GetGtkFontDialog (Stack stack, int i);

#endif /* NSP_INC_NspGtkFontDialog */ 

#ifdef NspGtkFontDialog_Private 
static int init_gtkfontdialog(NspGtkFontDialog *o,NspTypeGtkFontDialog *type);
static char *nsp_gtkfontdialog_type_as_string(void);
static char *nsp_gtkfontdialog_type_short_string(NspObject *v);
static AttrTab gtkfontdialog_attrs[];
static NspMethods *gtkfontdialog_get_methods(void);
/* static int int_gtkfontdialog_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkFontDialog_Private */
