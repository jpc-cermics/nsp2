/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkFlattenListModel
#define NSP_INC_NspGtkFlattenListModel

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

/* NspGtkFlattenListModel */

#include <nsp/gtk/gobject.h>

/*
 * NspGtkFlattenListModel inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGtkFlattenListModel ;
typedef NspTypeGObject NspTypeGtkFlattenListModel ;

extern int nsp_type_gtkflattenlistmodel_id;
extern NspTypeGtkFlattenListModel *nsp_type_gtkflattenlistmodel;

/* type instances for gobject */

NspTypeGtkFlattenListModel *new_type_gtkflattenlistmodel(type_mode mode);

/* instance for NspGtkFlattenListModel */

NspGtkFlattenListModel *new_gtkflattenlistmodel();

/*
 * Object methods redefined for gtkflattenlistmodel 
 */

#define NULLGTKFLATTENLISTMODEL (NspGtkFlattenListModel*) 0


/* from NspGtkFlattenListModelObj.c */

extern NspGtkFlattenListModel *nsp_gtkflattenlistmodel_object (NspObject *O);
extern int IsGtkFlattenListModelObj (Stack stack, int i);
extern int IsGtkFlattenListModel(NspObject *O);
extern NspGtkFlattenListModel *GetGtkFlattenListModelCopy (Stack stack, int i);
extern NspGtkFlattenListModel *GetGtkFlattenListModel (Stack stack, int i);

#endif /* NSP_INC_NspGtkFlattenListModel */ 

#ifdef NspGtkFlattenListModel_Private 
static int init_gtkflattenlistmodel(NspGtkFlattenListModel *o,NspTypeGtkFlattenListModel *type);
static char *nsp_gtkflattenlistmodel_type_as_string(void);
static char *nsp_gtkflattenlistmodel_type_short_string(NspObject *v);
static AttrTab gtkflattenlistmodel_attrs[];
static NspMethods *gtkflattenlistmodel_get_methods(void);
/* static int int_gtkflattenlistmodel_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkFlattenListModel_Private */
