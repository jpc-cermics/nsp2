/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkSliceListModel
#define NSP_INC_NspGtkSliceListModel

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

/* NspGtkSliceListModel */

#include <nsp/gtk/gobject.h>

/*
 * NspGtkSliceListModel inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGtkSliceListModel ;
typedef NspTypeGObject NspTypeGtkSliceListModel ;

extern int nsp_type_gtkslicelistmodel_id;
extern NspTypeGtkSliceListModel *nsp_type_gtkslicelistmodel;

/* type instances for gobject */

NspTypeGtkSliceListModel *new_type_gtkslicelistmodel(type_mode mode);

/* instance for NspGtkSliceListModel */

NspGtkSliceListModel *new_gtkslicelistmodel();

/*
 * Object methods redefined for gtkslicelistmodel 
 */

#define NULLGTKSLICELISTMODEL (NspGtkSliceListModel*) 0


/* from NspGtkSliceListModelObj.c */

extern NspGtkSliceListModel *nsp_gtkslicelistmodel_object (NspObject *O);
extern int IsGtkSliceListModelObj (Stack stack, int i);
extern int IsGtkSliceListModel(NspObject *O);
extern NspGtkSliceListModel *GetGtkSliceListModelCopy (Stack stack, int i);
extern NspGtkSliceListModel *GetGtkSliceListModel (Stack stack, int i);

#endif /* NSP_INC_NspGtkSliceListModel */ 

#ifdef NspGtkSliceListModel_Private 
static int init_gtkslicelistmodel(NspGtkSliceListModel *o,NspTypeGtkSliceListModel *type);
static char *nsp_gtkslicelistmodel_type_as_string(void);
static char *nsp_gtkslicelistmodel_type_short_string(NspObject *v);
static AttrTab gtkslicelistmodel_attrs[];
static NspMethods *gtkslicelistmodel_get_methods(void);
/* static int int_gtkslicelistmodel_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkSliceListModel_Private */
