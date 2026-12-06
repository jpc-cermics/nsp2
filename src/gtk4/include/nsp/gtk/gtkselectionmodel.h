/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkSelectionModel
#define NSP_INC_NspGtkSelectionModel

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

/* NspGtkSelectionModel */

#include <nsp/gtk/gobject.h>

/*
 * NspGtkSelectionModel inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGtkSelectionModel ;
typedef NspTypeGObject NspTypeGtkSelectionModel ;

extern int nsp_type_gtkselectionmodel_id;
extern NspTypeGtkSelectionModel *nsp_type_gtkselectionmodel;

/* type instances for gobject */

NspTypeGtkSelectionModel *new_type_gtkselectionmodel(type_mode mode);

/* instance for NspGtkSelectionModel */

NspGtkSelectionModel *new_gtkselectionmodel();

/*
 * Object methods redefined for gtkselectionmodel 
 */

#define NULLGTKSELECTIONMODEL (NspGtkSelectionModel*) 0


/* from NspGtkSelectionModelObj.c */

extern NspGtkSelectionModel *nsp_gtkselectionmodel_object (NspObject *O);
extern int IsGtkSelectionModelObj (Stack stack, int i);
extern int IsGtkSelectionModel(NspObject *O);
extern NspGtkSelectionModel *GetGtkSelectionModelCopy (Stack stack, int i);
extern NspGtkSelectionModel *GetGtkSelectionModel (Stack stack, int i);

#endif /* NSP_INC_NspGtkSelectionModel */ 

#ifdef NspGtkSelectionModel_Private 
static int init_gtkselectionmodel(NspGtkSelectionModel *o,NspTypeGtkSelectionModel *type);
static char *nsp_gtkselectionmodel_type_as_string(void);
static char *nsp_gtkselectionmodel_type_short_string(NspObject *v);
static AttrTab gtkselectionmodel_attrs[];
static NspMethods *gtkselectionmodel_get_methods(void);
/* static int int_gtkselectionmodel_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkSelectionModel_Private */
