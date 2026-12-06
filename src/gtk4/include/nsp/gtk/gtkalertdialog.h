/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkAlertDialog
#define NSP_INC_NspGtkAlertDialog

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

/* NspGtkAlertDialog */

#include <nsp/gtk/gobject.h>

/*
 * NspGtkAlertDialog inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGtkAlertDialog ;
typedef NspTypeGObject NspTypeGtkAlertDialog ;

extern int nsp_type_gtkalertdialog_id;
extern NspTypeGtkAlertDialog *nsp_type_gtkalertdialog;

/* type instances for gobject */

NspTypeGtkAlertDialog *new_type_gtkalertdialog(type_mode mode);

/* instance for NspGtkAlertDialog */

NspGtkAlertDialog *new_gtkalertdialog();

/*
 * Object methods redefined for gtkalertdialog 
 */

#define NULLGTKALERTDIALOG (NspGtkAlertDialog*) 0


/* from NspGtkAlertDialogObj.c */

extern NspGtkAlertDialog *nsp_gtkalertdialog_object (NspObject *O);
extern int IsGtkAlertDialogObj (Stack stack, int i);
extern int IsGtkAlertDialog(NspObject *O);
extern NspGtkAlertDialog *GetGtkAlertDialogCopy (Stack stack, int i);
extern NspGtkAlertDialog *GetGtkAlertDialog (Stack stack, int i);

#endif /* NSP_INC_NspGtkAlertDialog */ 

#ifdef NspGtkAlertDialog_Private 
static int init_gtkalertdialog(NspGtkAlertDialog *o,NspTypeGtkAlertDialog *type);
static char *nsp_gtkalertdialog_type_as_string(void);
static char *nsp_gtkalertdialog_type_short_string(NspObject *v);
static AttrTab gtkalertdialog_attrs[];
static NspMethods *gtkalertdialog_get_methods(void);
/* static int int_gtkalertdialog_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkAlertDialog_Private */
