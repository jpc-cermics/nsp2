/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGdkClipboard
#define NSP_INC_NspGdkClipboard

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

/* NspGdkClipboard */

#include <nsp/gtk/gobject.h>

/*
 * NspGdkClipboard inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGdkClipboard ;
typedef NspTypeGObject NspTypeGdkClipboard ;

extern int nsp_type_gdkclipboard_id;
extern NspTypeGdkClipboard *nsp_type_gdkclipboard;

/* type instances for gobject */

NspTypeGdkClipboard *new_type_gdkclipboard(type_mode mode);

/* instance for NspGdkClipboard */

NspGdkClipboard *new_gdkclipboard();

/*
 * Object methods redefined for gdkclipboard 
 */

#define NULLGDKCLIPBOARD (NspGdkClipboard*) 0


/* from NspGdkClipboardObj.c */

extern NspGdkClipboard *nsp_gdkclipboard_object (NspObject *O);
extern int IsGdkClipboardObj (Stack stack, int i);
extern int IsGdkClipboard(NspObject *O);
extern NspGdkClipboard *GetGdkClipboardCopy (Stack stack, int i);
extern NspGdkClipboard *GetGdkClipboard (Stack stack, int i);

#endif /* NSP_INC_NspGdkClipboard */ 

#ifdef NspGdkClipboard_Private 
static int init_gdkclipboard(NspGdkClipboard *o,NspTypeGdkClipboard *type);
static char *nsp_gdkclipboard_type_as_string(void);
static char *nsp_gdkclipboard_type_short_string(NspObject *v);
static AttrTab gdkclipboard_attrs[];
static NspMethods *gdkclipboard_get_methods(void);
/* static int int_gdkclipboard_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGdkClipboard_Private */
