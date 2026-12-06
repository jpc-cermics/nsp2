/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkMountOperation
#define NSP_INC_NspGtkMountOperation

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

/* NspGtkMountOperation */

#include <nsp/gtk/gmountoperation.h>

/*
 * NspGtkMountOperation inherits from GMountOperation
 * just change some type attributes 
 */

typedef NspGMountOperation NspGtkMountOperation ;
typedef NspTypeGMountOperation NspTypeGtkMountOperation ;

extern int nsp_type_gtkmountoperation_id;
extern NspTypeGtkMountOperation *nsp_type_gtkmountoperation;

/* type instances for gmountoperation */

NspTypeGtkMountOperation *new_type_gtkmountoperation(type_mode mode);

/* instance for NspGtkMountOperation */

NspGtkMountOperation *new_gtkmountoperation();

/*
 * Object methods redefined for gtkmountoperation 
 */

#define NULLGTKMOUNTOPERATION (NspGtkMountOperation*) 0


/* from NspGtkMountOperationObj.c */

extern NspGtkMountOperation *nsp_gtkmountoperation_object (NspObject *O);
extern int IsGtkMountOperationObj (Stack stack, int i);
extern int IsGtkMountOperation(NspObject *O);
extern NspGtkMountOperation *GetGtkMountOperationCopy (Stack stack, int i);
extern NspGtkMountOperation *GetGtkMountOperation (Stack stack, int i);

#endif /* NSP_INC_NspGtkMountOperation */ 

#ifdef NspGtkMountOperation_Private 
static int init_gtkmountoperation(NspGtkMountOperation *o,NspTypeGtkMountOperation *type);
static char *nsp_gtkmountoperation_type_as_string(void);
static char *nsp_gtkmountoperation_type_short_string(NspObject *v);
static AttrTab gtkmountoperation_attrs[];
static NspMethods *gtkmountoperation_get_methods(void);
/* static int int_gtkmountoperation_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkMountOperation_Private */
