/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkPopoverBin
#define NSP_INC_NspGtkPopoverBin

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

/* NspGtkPopoverBin */

#include <nsp/gtk/gtkwidget.h>

/*
 * NspGtkPopoverBin inherits from GtkWidget
 * just change some type attributes 
 */

typedef NspGtkWidget NspGtkPopoverBin ;
typedef NspTypeGtkWidget NspTypeGtkPopoverBin ;

extern int nsp_type_gtkpopoverbin_id;
extern NspTypeGtkPopoverBin *nsp_type_gtkpopoverbin;

/* type instances for gtkwidget */

NspTypeGtkPopoverBin *new_type_gtkpopoverbin(type_mode mode);

/* instance for NspGtkPopoverBin */

NspGtkPopoverBin *new_gtkpopoverbin();

/*
 * Object methods redefined for gtkpopoverbin 
 */

#define NULLGTKPOPOVERBIN (NspGtkPopoverBin*) 0


/* from NspGtkPopoverBinObj.c */

extern NspGtkPopoverBin *nsp_gtkpopoverbin_object (NspObject *O);
extern int IsGtkPopoverBinObj (Stack stack, int i);
extern int IsGtkPopoverBin(NspObject *O);
extern NspGtkPopoverBin *GetGtkPopoverBinCopy (Stack stack, int i);
extern NspGtkPopoverBin *GetGtkPopoverBin (Stack stack, int i);

#endif /* NSP_INC_NspGtkPopoverBin */ 

#ifdef NspGtkPopoverBin_Private 
static int init_gtkpopoverbin(NspGtkPopoverBin *o,NspTypeGtkPopoverBin *type);
static char *nsp_gtkpopoverbin_type_as_string(void);
static char *nsp_gtkpopoverbin_type_short_string(NspObject *v);
static AttrTab gtkpopoverbin_attrs[];
static NspMethods *gtkpopoverbin_get_methods(void);
/* static int int_gtkpopoverbin_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkPopoverBin_Private */
