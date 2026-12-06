/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkSortListModel
#define NSP_INC_NspGtkSortListModel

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

/* NspGtkSortListModel */

#include <nsp/gtk/gobject.h>

/*
 * NspGtkSortListModel inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGtkSortListModel ;
typedef NspTypeGObject NspTypeGtkSortListModel ;

extern int nsp_type_gtksortlistmodel_id;
extern NspTypeGtkSortListModel *nsp_type_gtksortlistmodel;

/* type instances for gobject */

NspTypeGtkSortListModel *new_type_gtksortlistmodel(type_mode mode);

/* instance for NspGtkSortListModel */

NspGtkSortListModel *new_gtksortlistmodel();

/*
 * Object methods redefined for gtksortlistmodel 
 */

#define NULLGTKSORTLISTMODEL (NspGtkSortListModel*) 0


/* from NspGtkSortListModelObj.c */

extern NspGtkSortListModel *nsp_gtksortlistmodel_object (NspObject *O);
extern int IsGtkSortListModelObj (Stack stack, int i);
extern int IsGtkSortListModel(NspObject *O);
extern NspGtkSortListModel *GetGtkSortListModelCopy (Stack stack, int i);
extern NspGtkSortListModel *GetGtkSortListModel (Stack stack, int i);

#endif /* NSP_INC_NspGtkSortListModel */ 

#ifdef NspGtkSortListModel_Private 
static int init_gtksortlistmodel(NspGtkSortListModel *o,NspTypeGtkSortListModel *type);
static char *nsp_gtksortlistmodel_type_as_string(void);
static char *nsp_gtksortlistmodel_type_short_string(NspObject *v);
static AttrTab gtksortlistmodel_attrs[];
static NspMethods *gtksortlistmodel_get_methods(void);
/* static int int_gtksortlistmodel_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkSortListModel_Private */
