/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkPrintUnixDialog
#define NSP_INC_NspGtkPrintUnixDialog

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

/* NspGtkPrintUnixDialog */

#include <nsp/gtk/gtkdialog.h>

/*
 * NspGtkPrintUnixDialog inherits from GtkDialog
 * just change some type attributes 
 */

typedef NspGtkDialog NspGtkPrintUnixDialog ;
typedef NspTypeGtkDialog NspTypeGtkPrintUnixDialog ;

extern int nsp_type_gtkprintunixdialog_id;
extern NspTypeGtkPrintUnixDialog *nsp_type_gtkprintunixdialog;

/* type instances for gtkdialog */

NspTypeGtkPrintUnixDialog *new_type_gtkprintunixdialog(type_mode mode);

/* instance for NspGtkPrintUnixDialog */

NspGtkPrintUnixDialog *new_gtkprintunixdialog();

/*
 * Object methods redefined for gtkprintunixdialog 
 */

#define NULLGTKPRINTUNIXDIALOG (NspGtkPrintUnixDialog*) 0


/* from NspGtkPrintUnixDialogObj.c */

extern NspGtkPrintUnixDialog *nsp_gtkprintunixdialog_object (NspObject *O);
extern int IsGtkPrintUnixDialogObj (Stack stack, int i);
extern int IsGtkPrintUnixDialog(NspObject *O);
extern NspGtkPrintUnixDialog *GetGtkPrintUnixDialogCopy (Stack stack, int i);
extern NspGtkPrintUnixDialog *GetGtkPrintUnixDialog (Stack stack, int i);

#endif /* NSP_INC_NspGtkPrintUnixDialog */ 

#ifdef NspGtkPrintUnixDialog_Private 
static int init_gtkprintunixdialog(NspGtkPrintUnixDialog *o,NspTypeGtkPrintUnixDialog *type);
static char *nsp_gtkprintunixdialog_type_as_string(void);
static char *nsp_gtkprintunixdialog_type_short_string(NspObject *v);
static AttrTab gtkprintunixdialog_attrs[];
static NspMethods *gtkprintunixdialog_get_methods(void);
/* static int int_gtkprintunixdialog_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkPrintUnixDialog_Private */
