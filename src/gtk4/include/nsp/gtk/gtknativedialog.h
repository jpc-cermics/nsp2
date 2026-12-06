/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkNativeDialog
#define NSP_INC_NspGtkNativeDialog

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

/* NspGtkNativeDialog */

#include <nsp/gtk/gobject.h>

/*
 * NspGtkNativeDialog inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGtkNativeDialog ;
typedef NspTypeGObject NspTypeGtkNativeDialog ;

extern int nsp_type_gtknativedialog_id;
extern NspTypeGtkNativeDialog *nsp_type_gtknativedialog;

/* type instances for gobject */

NspTypeGtkNativeDialog *new_type_gtknativedialog(type_mode mode);

/* instance for NspGtkNativeDialog */

NspGtkNativeDialog *new_gtknativedialog();

/*
 * Object methods redefined for gtknativedialog 
 */

#define NULLGTKNATIVEDIALOG (NspGtkNativeDialog*) 0


/* from NspGtkNativeDialogObj.c */

extern NspGtkNativeDialog *nsp_gtknativedialog_object (NspObject *O);
extern int IsGtkNativeDialogObj (Stack stack, int i);
extern int IsGtkNativeDialog(NspObject *O);
extern NspGtkNativeDialog *GetGtkNativeDialogCopy (Stack stack, int i);
extern NspGtkNativeDialog *GetGtkNativeDialog (Stack stack, int i);

#endif /* NSP_INC_NspGtkNativeDialog */ 

#ifdef NspGtkNativeDialog_Private 
static int init_gtknativedialog(NspGtkNativeDialog *o,NspTypeGtkNativeDialog *type);
static char *nsp_gtknativedialog_type_as_string(void);
static char *nsp_gtknativedialog_type_short_string(NspObject *v);
static AttrTab gtknativedialog_attrs[];
static NspMethods *gtknativedialog_get_methods(void);
/* static int int_gtknativedialog_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkNativeDialog_Private */
