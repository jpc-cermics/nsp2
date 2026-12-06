/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkFilterListModel
#define NSP_INC_NspGtkFilterListModel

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

/* NspGtkFilterListModel */

#include <nsp/gtk/gobject.h>

/*
 * NspGtkFilterListModel inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGtkFilterListModel ;
typedef NspTypeGObject NspTypeGtkFilterListModel ;

extern int nsp_type_gtkfilterlistmodel_id;
extern NspTypeGtkFilterListModel *nsp_type_gtkfilterlistmodel;

/* type instances for gobject */

NspTypeGtkFilterListModel *new_type_gtkfilterlistmodel(type_mode mode);

/* instance for NspGtkFilterListModel */

NspGtkFilterListModel *new_gtkfilterlistmodel();

/*
 * Object methods redefined for gtkfilterlistmodel 
 */

#define NULLGTKFILTERLISTMODEL (NspGtkFilterListModel*) 0


/* from NspGtkFilterListModelObj.c */

extern NspGtkFilterListModel *nsp_gtkfilterlistmodel_object (NspObject *O);
extern int IsGtkFilterListModelObj (Stack stack, int i);
extern int IsGtkFilterListModel(NspObject *O);
extern NspGtkFilterListModel *GetGtkFilterListModelCopy (Stack stack, int i);
extern NspGtkFilterListModel *GetGtkFilterListModel (Stack stack, int i);

#endif /* NSP_INC_NspGtkFilterListModel */ 

#ifdef NspGtkFilterListModel_Private 
static int init_gtkfilterlistmodel(NspGtkFilterListModel *o,NspTypeGtkFilterListModel *type);
static char *nsp_gtkfilterlistmodel_type_as_string(void);
static char *nsp_gtkfilterlistmodel_type_short_string(NspObject *v);
static AttrTab gtkfilterlistmodel_attrs[];
static NspMethods *gtkfilterlistmodel_get_methods(void);
/* static int int_gtkfilterlistmodel_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkFilterListModel_Private */
