/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGListModel
#define NSP_INC_NspGListModel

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

/* NspGListModel */

#include <nsp/gtk/gobject.h>

/*
 * NspGListModel inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGListModel ;
typedef NspTypeGObject NspTypeGListModel ;

extern int nsp_type_glistmodel_id;
extern NspTypeGListModel *nsp_type_glistmodel;

/* type instances for gobject */

NspTypeGListModel *new_type_glistmodel(type_mode mode);

/* instance for NspGListModel */

NspGListModel *new_glistmodel();

/*
 * Object methods redefined for glistmodel 
 */

#define NULLGLISTMODEL (NspGListModel*) 0


/* from NspGListModelObj.c */

extern NspGListModel *nsp_glistmodel_object (NspObject *O);
extern int IsGListModelObj (Stack stack, int i);
extern int IsGListModel(NspObject *O);
extern NspGListModel *GetGListModelCopy (Stack stack, int i);
extern NspGListModel *GetGListModel (Stack stack, int i);

#endif /* NSP_INC_NspGListModel */ 

#ifdef NspGListModel_Private 
static int init_glistmodel(NspGListModel *o,NspTypeGListModel *type);
static char *nsp_glistmodel_type_as_string(void);
static char *nsp_glistmodel_type_short_string(NspObject *v);
static AttrTab glistmodel_attrs[];
static NspMethods *glistmodel_get_methods(void);
/* static int int_glistmodel_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGListModel_Private */
