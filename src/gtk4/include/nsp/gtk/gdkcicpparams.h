/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGdkCicpParams
#define NSP_INC_NspGdkCicpParams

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

/* NspGdkCicpParams */

#include <nsp/gtk/gobject.h>

/*
 * NspGdkCicpParams inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGdkCicpParams ;
typedef NspTypeGObject NspTypeGdkCicpParams ;

extern int nsp_type_gdkcicpparams_id;
extern NspTypeGdkCicpParams *nsp_type_gdkcicpparams;

/* type instances for gobject */

NspTypeGdkCicpParams *new_type_gdkcicpparams(type_mode mode);

/* instance for NspGdkCicpParams */

NspGdkCicpParams *new_gdkcicpparams();

/*
 * Object methods redefined for gdkcicpparams 
 */

#define NULLGDKCICPPARAMS (NspGdkCicpParams*) 0


/* from NspGdkCicpParamsObj.c */

extern NspGdkCicpParams *nsp_gdkcicpparams_object (NspObject *O);
extern int IsGdkCicpParamsObj (Stack stack, int i);
extern int IsGdkCicpParams(NspObject *O);
extern NspGdkCicpParams *GetGdkCicpParamsCopy (Stack stack, int i);
extern NspGdkCicpParams *GetGdkCicpParams (Stack stack, int i);

#endif /* NSP_INC_NspGdkCicpParams */ 

#ifdef NspGdkCicpParams_Private 
static int init_gdkcicpparams(NspGdkCicpParams *o,NspTypeGdkCicpParams *type);
static char *nsp_gdkcicpparams_type_as_string(void);
static char *nsp_gdkcicpparams_type_short_string(NspObject *v);
static AttrTab gdkcicpparams_attrs[];
static NspMethods *gdkcicpparams_get_methods(void);
/* static int int_gdkcicpparams_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGdkCicpParams_Private */
