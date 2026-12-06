/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkPrintSetup
#define NSP_INC_NspGtkPrintSetup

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

/* NspGtkPrintSetup */

#include <nsp/gtk/gboxed.h>

/*
 * NspGtkPrintSetup inherits from GBoxed
 * just change some type attributes 
 */

typedef NspGBoxed NspGtkPrintSetup ;
typedef NspTypeGBoxed NspTypeGtkPrintSetup ;

extern int nsp_type_gtkprintsetup_id;
extern NspTypeGtkPrintSetup *nsp_type_gtkprintsetup;

/* type instances for gboxed */

NspTypeGtkPrintSetup *new_type_gtkprintsetup(type_mode mode);

/* instance for NspGtkPrintSetup */

NspGtkPrintSetup *new_gtkprintsetup();

/*
 * Object methods redefined for gtkprintsetup 
 */

#define NULLGTKPRINTSETUP (NspGtkPrintSetup*) 0


/* from NspGtkPrintSetupObj.c */

extern NspGtkPrintSetup *nsp_gtkprintsetup_object (NspObject *O);
extern int IsGtkPrintSetupObj (Stack stack, int i);
extern int IsGtkPrintSetup(NspObject *O);
extern NspGtkPrintSetup *GetGtkPrintSetupCopy (Stack stack, int i);
extern NspGtkPrintSetup *GetGtkPrintSetup (Stack stack, int i);

#endif /* NSP_INC_NspGtkPrintSetup */ 

#ifdef NspGtkPrintSetup_Private 
static int init_gtkprintsetup(NspGtkPrintSetup *o,NspTypeGtkPrintSetup *type);
static char *nsp_gtkprintsetup_type_as_string(void);
static char *nsp_gtkprintsetup_type_short_string(NspObject *v);
static AttrTab gtkprintsetup_attrs[];
static NspMethods *gtkprintsetup_get_methods(void);
/* static int int_gtkprintsetup_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkPrintSetup_Private */
