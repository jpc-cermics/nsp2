/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkPrinter
#define NSP_INC_NspGtkPrinter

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

/* NspGtkPrinter */

#include <nsp/gtk/gobject.h>

/*
 * NspGtkPrinter inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGtkPrinter ;
typedef NspTypeGObject NspTypeGtkPrinter ;

extern int nsp_type_gtkprinter_id;
extern NspTypeGtkPrinter *nsp_type_gtkprinter;

/* type instances for gobject */

NspTypeGtkPrinter *new_type_gtkprinter(type_mode mode);

/* instance for NspGtkPrinter */

NspGtkPrinter *new_gtkprinter();

/*
 * Object methods redefined for gtkprinter 
 */

#define NULLGTKPRINTER (NspGtkPrinter*) 0


/* from NspGtkPrinterObj.c */

extern NspGtkPrinter *nsp_gtkprinter_object (NspObject *O);
extern int IsGtkPrinterObj (Stack stack, int i);
extern int IsGtkPrinter(NspObject *O);
extern NspGtkPrinter *GetGtkPrinterCopy (Stack stack, int i);
extern NspGtkPrinter *GetGtkPrinter (Stack stack, int i);

#endif /* NSP_INC_NspGtkPrinter */ 

#ifdef NspGtkPrinter_Private 
static int init_gtkprinter(NspGtkPrinter *o,NspTypeGtkPrinter *type);
static char *nsp_gtkprinter_type_as_string(void);
static char *nsp_gtkprinter_type_short_string(NspObject *v);
static AttrTab gtkprinter_attrs[];
static NspMethods *gtkprinter_get_methods(void);
/* static int int_gtkprinter_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkPrinter_Private */
