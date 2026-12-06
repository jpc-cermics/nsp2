/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGdkDevicePad
#define NSP_INC_NspGdkDevicePad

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

/* NspGdkDevicePad */

#include <nsp/gtk/gobject.h>

/*
 * NspGdkDevicePad inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGdkDevicePad ;
typedef NspTypeGObject NspTypeGdkDevicePad ;

extern int nsp_type_gdkdevicepad_id;
extern NspTypeGdkDevicePad *nsp_type_gdkdevicepad;

/* type instances for gobject */

NspTypeGdkDevicePad *new_type_gdkdevicepad(type_mode mode);

/* instance for NspGdkDevicePad */

NspGdkDevicePad *new_gdkdevicepad();

/*
 * Object methods redefined for gdkdevicepad 
 */

#define NULLGDKDEVICEPAD (NspGdkDevicePad*) 0


/* from NspGdkDevicePadObj.c */

extern NspGdkDevicePad *nsp_gdkdevicepad_object (NspObject *O);
extern int IsGdkDevicePadObj (Stack stack, int i);
extern int IsGdkDevicePad(NspObject *O);
extern NspGdkDevicePad *GetGdkDevicePadCopy (Stack stack, int i);
extern NspGdkDevicePad *GetGdkDevicePad (Stack stack, int i);

#endif /* NSP_INC_NspGdkDevicePad */ 

#ifdef NspGdkDevicePad_Private 
static int init_gdkdevicepad(NspGdkDevicePad *o,NspTypeGdkDevicePad *type);
static char *nsp_gdkdevicepad_type_as_string(void);
static char *nsp_gdkdevicepad_type_short_string(NspObject *v);
static AttrTab gdkdevicepad_attrs[];
static NspMethods *gdkdevicepad_get_methods(void);
/* static int int_gdkdevicepad_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGdkDevicePad_Private */
