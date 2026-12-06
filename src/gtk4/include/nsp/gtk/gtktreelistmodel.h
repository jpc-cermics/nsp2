/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkTreeListModel
#define NSP_INC_NspGtkTreeListModel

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

/* NspGtkTreeListModel */

#include <nsp/gtk/gobject.h>

/*
 * NspGtkTreeListModel inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGtkTreeListModel ;
typedef NspTypeGObject NspTypeGtkTreeListModel ;

extern int nsp_type_gtktreelistmodel_id;
extern NspTypeGtkTreeListModel *nsp_type_gtktreelistmodel;

/* type instances for gobject */

NspTypeGtkTreeListModel *new_type_gtktreelistmodel(type_mode mode);

/* instance for NspGtkTreeListModel */

NspGtkTreeListModel *new_gtktreelistmodel();

/*
 * Object methods redefined for gtktreelistmodel 
 */

#define NULLGTKTREELISTMODEL (NspGtkTreeListModel*) 0


/* from NspGtkTreeListModelObj.c */

extern NspGtkTreeListModel *nsp_gtktreelistmodel_object (NspObject *O);
extern int IsGtkTreeListModelObj (Stack stack, int i);
extern int IsGtkTreeListModel(NspObject *O);
extern NspGtkTreeListModel *GetGtkTreeListModelCopy (Stack stack, int i);
extern NspGtkTreeListModel *GetGtkTreeListModel (Stack stack, int i);

#endif /* NSP_INC_NspGtkTreeListModel */ 

#ifdef NspGtkTreeListModel_Private 
static int init_gtktreelistmodel(NspGtkTreeListModel *o,NspTypeGtkTreeListModel *type);
static char *nsp_gtktreelistmodel_type_as_string(void);
static char *nsp_gtktreelistmodel_type_short_string(NspObject *v);
static AttrTab gtktreelistmodel_attrs[];
static NspMethods *gtktreelistmodel_get_methods(void);
/* static int int_gtktreelistmodel_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkTreeListModel_Private */
