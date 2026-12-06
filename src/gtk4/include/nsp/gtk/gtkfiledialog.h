/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkFileDialog
#define NSP_INC_NspGtkFileDialog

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

/* NspGtkFileDialog */

#include <nsp/gtk/gobject.h>

/*
 * NspGtkFileDialog inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGtkFileDialog ;
typedef NspTypeGObject NspTypeGtkFileDialog ;

extern int nsp_type_gtkfiledialog_id;
extern NspTypeGtkFileDialog *nsp_type_gtkfiledialog;

/* type instances for gobject */

NspTypeGtkFileDialog *new_type_gtkfiledialog(type_mode mode);

/* instance for NspGtkFileDialog */

NspGtkFileDialog *new_gtkfiledialog();

/*
 * Object methods redefined for gtkfiledialog 
 */

#define NULLGTKFILEDIALOG (NspGtkFileDialog*) 0


/* from NspGtkFileDialogObj.c */

extern NspGtkFileDialog *nsp_gtkfiledialog_object (NspObject *O);
extern int IsGtkFileDialogObj (Stack stack, int i);
extern int IsGtkFileDialog(NspObject *O);
extern NspGtkFileDialog *GetGtkFileDialogCopy (Stack stack, int i);
extern NspGtkFileDialog *GetGtkFileDialog (Stack stack, int i);

#endif /* NSP_INC_NspGtkFileDialog */ 

#ifdef NspGtkFileDialog_Private 
static int init_gtkfiledialog(NspGtkFileDialog *o,NspTypeGtkFileDialog *type);
static char *nsp_gtkfiledialog_type_as_string(void);
static char *nsp_gtkfiledialog_type_short_string(NspObject *v);
static AttrTab gtkfiledialog_attrs[];
static NspMethods *gtkfiledialog_get_methods(void);
/* static int int_gtkfiledialog_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkFileDialog_Private */
