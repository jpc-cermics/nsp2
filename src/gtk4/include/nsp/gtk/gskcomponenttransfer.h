/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGskComponentTransfer
#define NSP_INC_NspGskComponentTransfer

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

/* NspGskComponentTransfer */

#include <nsp/gtk/gboxed.h>

/*
 * NspGskComponentTransfer inherits from GBoxed
 * just change some type attributes 
 */

typedef NspGBoxed NspGskComponentTransfer ;
typedef NspTypeGBoxed NspTypeGskComponentTransfer ;

extern int nsp_type_gskcomponenttransfer_id;
extern NspTypeGskComponentTransfer *nsp_type_gskcomponenttransfer;

/* type instances for gboxed */

NspTypeGskComponentTransfer *new_type_gskcomponenttransfer(type_mode mode);

/* instance for NspGskComponentTransfer */

NspGskComponentTransfer *new_gskcomponenttransfer();

/*
 * Object methods redefined for gskcomponenttransfer 
 */

#define NULLGSKCOMPONENTTRANSFER (NspGskComponentTransfer*) 0


/* from NspGskComponentTransferObj.c */

extern NspGskComponentTransfer *nsp_gskcomponenttransfer_object (NspObject *O);
extern int IsGskComponentTransferObj (Stack stack, int i);
extern int IsGskComponentTransfer(NspObject *O);
extern NspGskComponentTransfer *GetGskComponentTransferCopy (Stack stack, int i);
extern NspGskComponentTransfer *GetGskComponentTransfer (Stack stack, int i);

#endif /* NSP_INC_NspGskComponentTransfer */ 

#ifdef NspGskComponentTransfer_Private 
static int init_gskcomponenttransfer(NspGskComponentTransfer *o,NspTypeGskComponentTransfer *type);
static char *nsp_gskcomponenttransfer_type_as_string(void);
static char *nsp_gskcomponenttransfer_type_short_string(NspObject *v);
static AttrTab gskcomponenttransfer_attrs[];
static NspMethods *gskcomponenttransfer_get_methods(void);
/* static int int_gskcomponenttransfer_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGskComponentTransfer_Private */
