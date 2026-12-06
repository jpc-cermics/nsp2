/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkMapListModel
#define NSP_INC_NspGtkMapListModel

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

/* NspGtkMapListModel */

#include <nsp/gtk/gobject.h>

/*
 * NspGtkMapListModel inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGtkMapListModel ;
typedef NspTypeGObject NspTypeGtkMapListModel ;

extern int nsp_type_gtkmaplistmodel_id;
extern NspTypeGtkMapListModel *nsp_type_gtkmaplistmodel;

/* type instances for gobject */

NspTypeGtkMapListModel *new_type_gtkmaplistmodel(type_mode mode);

/* instance for NspGtkMapListModel */

NspGtkMapListModel *new_gtkmaplistmodel();

/*
 * Object methods redefined for gtkmaplistmodel 
 */

#define NULLGTKMAPLISTMODEL (NspGtkMapListModel*) 0


/* from NspGtkMapListModelObj.c */

extern NspGtkMapListModel *nsp_gtkmaplistmodel_object (NspObject *O);
extern int IsGtkMapListModelObj (Stack stack, int i);
extern int IsGtkMapListModel(NspObject *O);
extern NspGtkMapListModel *GetGtkMapListModelCopy (Stack stack, int i);
extern NspGtkMapListModel *GetGtkMapListModel (Stack stack, int i);

#endif /* NSP_INC_NspGtkMapListModel */ 

#ifdef NspGtkMapListModel_Private 
static int init_gtkmaplistmodel(NspGtkMapListModel *o,NspTypeGtkMapListModel *type);
static char *nsp_gtkmaplistmodel_type_as_string(void);
static char *nsp_gtkmaplistmodel_type_short_string(NspObject *v);
static AttrTab gtkmaplistmodel_attrs[];
static NspMethods *gtkmaplistmodel_get_methods(void);
/* static int int_gtkmaplistmodel_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkMapListModel_Private */
