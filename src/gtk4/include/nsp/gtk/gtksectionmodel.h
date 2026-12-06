/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkSectionModel
#define NSP_INC_NspGtkSectionModel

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

/* NspGtkSectionModel */

#include <nsp/gtk/gobject.h>

/*
 * NspGtkSectionModel inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGtkSectionModel ;
typedef NspTypeGObject NspTypeGtkSectionModel ;

extern int nsp_type_gtksectionmodel_id;
extern NspTypeGtkSectionModel *nsp_type_gtksectionmodel;

/* type instances for gobject */

NspTypeGtkSectionModel *new_type_gtksectionmodel(type_mode mode);

/* instance for NspGtkSectionModel */

NspGtkSectionModel *new_gtksectionmodel();

/*
 * Object methods redefined for gtksectionmodel 
 */

#define NULLGTKSECTIONMODEL (NspGtkSectionModel*) 0


/* from NspGtkSectionModelObj.c */

extern NspGtkSectionModel *nsp_gtksectionmodel_object (NspObject *O);
extern int IsGtkSectionModelObj (Stack stack, int i);
extern int IsGtkSectionModel(NspObject *O);
extern NspGtkSectionModel *GetGtkSectionModelCopy (Stack stack, int i);
extern NspGtkSectionModel *GetGtkSectionModel (Stack stack, int i);

#endif /* NSP_INC_NspGtkSectionModel */ 

#ifdef NspGtkSectionModel_Private 
static int init_gtksectionmodel(NspGtkSectionModel *o,NspTypeGtkSectionModel *type);
static char *nsp_gtksectionmodel_type_as_string(void);
static char *nsp_gtksectionmodel_type_short_string(NspObject *v);
static AttrTab gtksectionmodel_attrs[];
static NspMethods *gtksectionmodel_get_methods(void);
/* static int int_gtksectionmodel_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkSectionModel_Private */
