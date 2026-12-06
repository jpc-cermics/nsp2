/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGdkSeat
#define NSP_INC_NspGdkSeat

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

/* NspGdkSeat */

#include <nsp/gtk/gobject.h>

/*
 * NspGdkSeat inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGdkSeat ;
typedef NspTypeGObject NspTypeGdkSeat ;

extern int nsp_type_gdkseat_id;
extern NspTypeGdkSeat *nsp_type_gdkseat;

/* type instances for gobject */

NspTypeGdkSeat *new_type_gdkseat(type_mode mode);

/* instance for NspGdkSeat */

NspGdkSeat *new_gdkseat();

/*
 * Object methods redefined for gdkseat 
 */

#define NULLGDKSEAT (NspGdkSeat*) 0


/* from NspGdkSeatObj.c */

extern NspGdkSeat *nsp_gdkseat_object (NspObject *O);
extern int IsGdkSeatObj (Stack stack, int i);
extern int IsGdkSeat(NspObject *O);
extern NspGdkSeat *GetGdkSeatCopy (Stack stack, int i);
extern NspGdkSeat *GetGdkSeat (Stack stack, int i);

#endif /* NSP_INC_NspGdkSeat */ 

#ifdef NspGdkSeat_Private 
static int init_gdkseat(NspGdkSeat *o,NspTypeGdkSeat *type);
static char *nsp_gdkseat_type_as_string(void);
static char *nsp_gdkseat_type_short_string(NspObject *v);
static AttrTab gdkseat_attrs[];
static NspMethods *gdkseat_get_methods(void);
/* static int int_gdkseat_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGdkSeat_Private */
