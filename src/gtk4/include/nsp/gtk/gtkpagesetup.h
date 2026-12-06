/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkPageSetup
#define NSP_INC_NspGtkPageSetup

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

/* NspGtkPageSetup */

#include <nsp/gtk/gobject.h>

/*
 * NspGtkPageSetup inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGtkPageSetup ;
typedef NspTypeGObject NspTypeGtkPageSetup ;

extern int nsp_type_gtkpagesetup_id;
extern NspTypeGtkPageSetup *nsp_type_gtkpagesetup;

/* type instances for gobject */

NspTypeGtkPageSetup *new_type_gtkpagesetup(type_mode mode);

/* instance for NspGtkPageSetup */

NspGtkPageSetup *new_gtkpagesetup();

/*
 * Object methods redefined for gtkpagesetup 
 */

#define NULLGTKPAGESETUP (NspGtkPageSetup*) 0


/* from NspGtkPageSetupObj.c */

extern NspGtkPageSetup *nsp_gtkpagesetup_object (NspObject *O);
extern int IsGtkPageSetupObj (Stack stack, int i);
extern int IsGtkPageSetup(NspObject *O);
extern NspGtkPageSetup *GetGtkPageSetupCopy (Stack stack, int i);
extern NspGtkPageSetup *GetGtkPageSetup (Stack stack, int i);

#endif /* NSP_INC_NspGtkPageSetup */ 

#ifdef NspGtkPageSetup_Private 
static int init_gtkpagesetup(NspGtkPageSetup *o,NspTypeGtkPageSetup *type);
static char *nsp_gtkpagesetup_type_as_string(void);
static char *nsp_gtkpagesetup_type_short_string(NspObject *v);
static AttrTab gtkpagesetup_attrs[];
static NspMethods *gtkpagesetup_get_methods(void);
/* static int int_gtkpagesetup_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkPageSetup_Private */
