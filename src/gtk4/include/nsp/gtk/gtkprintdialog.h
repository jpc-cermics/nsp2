/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkPrintDialog
#define NSP_INC_NspGtkPrintDialog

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

/* NspGtkPrintDialog */

#include <nsp/gtk/gobject.h>

/*
 * NspGtkPrintDialog inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGtkPrintDialog ;
typedef NspTypeGObject NspTypeGtkPrintDialog ;

extern int nsp_type_gtkprintdialog_id;
extern NspTypeGtkPrintDialog *nsp_type_gtkprintdialog;

/* type instances for gobject */

NspTypeGtkPrintDialog *new_type_gtkprintdialog(type_mode mode);

/* instance for NspGtkPrintDialog */

NspGtkPrintDialog *new_gtkprintdialog();

/*
 * Object methods redefined for gtkprintdialog 
 */

#define NULLGTKPRINTDIALOG (NspGtkPrintDialog*) 0


/* from NspGtkPrintDialogObj.c */

extern NspGtkPrintDialog *nsp_gtkprintdialog_object (NspObject *O);
extern int IsGtkPrintDialogObj (Stack stack, int i);
extern int IsGtkPrintDialog(NspObject *O);
extern NspGtkPrintDialog *GetGtkPrintDialogCopy (Stack stack, int i);
extern NspGtkPrintDialog *GetGtkPrintDialog (Stack stack, int i);

#endif /* NSP_INC_NspGtkPrintDialog */ 

#ifdef NspGtkPrintDialog_Private 
static int init_gtkprintdialog(NspGtkPrintDialog *o,NspTypeGtkPrintDialog *type);
static char *nsp_gtkprintdialog_type_as_string(void);
static char *nsp_gtkprintdialog_type_short_string(NspObject *v);
static AttrTab gtkprintdialog_attrs[];
static NspMethods *gtkprintdialog_get_methods(void);
/* static int int_gtkprintdialog_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkPrintDialog_Private */
