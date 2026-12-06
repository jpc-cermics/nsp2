/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGdkPopup
#define NSP_INC_NspGdkPopup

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

/* NspGdkPopup */

#include <nsp/gtk/gobject.h>

/*
 * NspGdkPopup inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGdkPopup ;
typedef NspTypeGObject NspTypeGdkPopup ;

extern int nsp_type_gdkpopup_id;
extern NspTypeGdkPopup *nsp_type_gdkpopup;

/* type instances for gobject */

NspTypeGdkPopup *new_type_gdkpopup(type_mode mode);

/* instance for NspGdkPopup */

NspGdkPopup *new_gdkpopup();

/*
 * Object methods redefined for gdkpopup 
 */

#define NULLGDKPOPUP (NspGdkPopup*) 0


/* from NspGdkPopupObj.c */

extern NspGdkPopup *nsp_gdkpopup_object (NspObject *O);
extern int IsGdkPopupObj (Stack stack, int i);
extern int IsGdkPopup(NspObject *O);
extern NspGdkPopup *GetGdkPopupCopy (Stack stack, int i);
extern NspGdkPopup *GetGdkPopup (Stack stack, int i);

#endif /* NSP_INC_NspGdkPopup */ 

#ifdef NspGdkPopup_Private 
static int init_gdkpopup(NspGdkPopup *o,NspTypeGdkPopup *type);
static char *nsp_gdkpopup_type_as_string(void);
static char *nsp_gdkpopup_type_short_string(NspObject *v);
static AttrTab gdkpopup_attrs[];
static NspMethods *gdkpopup_get_methods(void);
/* static int int_gdkpopup_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGdkPopup_Private */
