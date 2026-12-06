/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkPageSetupUnixDialog
#define NSP_INC_NspGtkPageSetupUnixDialog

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

/* NspGtkPageSetupUnixDialog */

#include <nsp/gtk/gtkdialog.h>

/*
 * NspGtkPageSetupUnixDialog inherits from GtkDialog
 * just change some type attributes 
 */

typedef NspGtkDialog NspGtkPageSetupUnixDialog ;
typedef NspTypeGtkDialog NspTypeGtkPageSetupUnixDialog ;

extern int nsp_type_gtkpagesetupunixdialog_id;
extern NspTypeGtkPageSetupUnixDialog *nsp_type_gtkpagesetupunixdialog;

/* type instances for gtkdialog */

NspTypeGtkPageSetupUnixDialog *new_type_gtkpagesetupunixdialog(type_mode mode);

/* instance for NspGtkPageSetupUnixDialog */

NspGtkPageSetupUnixDialog *new_gtkpagesetupunixdialog();

/*
 * Object methods redefined for gtkpagesetupunixdialog 
 */

#define NULLGTKPAGESETUPUNIXDIALOG (NspGtkPageSetupUnixDialog*) 0


/* from NspGtkPageSetupUnixDialogObj.c */

extern NspGtkPageSetupUnixDialog *nsp_gtkpagesetupunixdialog_object (NspObject *O);
extern int IsGtkPageSetupUnixDialogObj (Stack stack, int i);
extern int IsGtkPageSetupUnixDialog(NspObject *O);
extern NspGtkPageSetupUnixDialog *GetGtkPageSetupUnixDialogCopy (Stack stack, int i);
extern NspGtkPageSetupUnixDialog *GetGtkPageSetupUnixDialog (Stack stack, int i);

#endif /* NSP_INC_NspGtkPageSetupUnixDialog */ 

#ifdef NspGtkPageSetupUnixDialog_Private 
static int init_gtkpagesetupunixdialog(NspGtkPageSetupUnixDialog *o,NspTypeGtkPageSetupUnixDialog *type);
static char *nsp_gtkpagesetupunixdialog_type_as_string(void);
static char *nsp_gtkpagesetupunixdialog_type_short_string(NspObject *v);
static AttrTab gtkpagesetupunixdialog_attrs[];
static NspMethods *gtkpagesetupunixdialog_get_methods(void);
/* static int int_gtkpagesetupunixdialog_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkPageSetupUnixDialog_Private */
