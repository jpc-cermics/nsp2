/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkSelectionFilterModel
#define NSP_INC_NspGtkSelectionFilterModel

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

/* NspGtkSelectionFilterModel */

#include <nsp/gtk/gobject.h>

/*
 * NspGtkSelectionFilterModel inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGtkSelectionFilterModel ;
typedef NspTypeGObject NspTypeGtkSelectionFilterModel ;

extern int nsp_type_gtkselectionfiltermodel_id;
extern NspTypeGtkSelectionFilterModel *nsp_type_gtkselectionfiltermodel;

/* type instances for gobject */

NspTypeGtkSelectionFilterModel *new_type_gtkselectionfiltermodel(type_mode mode);

/* instance for NspGtkSelectionFilterModel */

NspGtkSelectionFilterModel *new_gtkselectionfiltermodel();

/*
 * Object methods redefined for gtkselectionfiltermodel 
 */

#define NULLGTKSELECTIONFILTERMODEL (NspGtkSelectionFilterModel*) 0


/* from NspGtkSelectionFilterModelObj.c */

extern NspGtkSelectionFilterModel *nsp_gtkselectionfiltermodel_object (NspObject *O);
extern int IsGtkSelectionFilterModelObj (Stack stack, int i);
extern int IsGtkSelectionFilterModel(NspObject *O);
extern NspGtkSelectionFilterModel *GetGtkSelectionFilterModelCopy (Stack stack, int i);
extern NspGtkSelectionFilterModel *GetGtkSelectionFilterModel (Stack stack, int i);

#endif /* NSP_INC_NspGtkSelectionFilterModel */ 

#ifdef NspGtkSelectionFilterModel_Private 
static int init_gtkselectionfiltermodel(NspGtkSelectionFilterModel *o,NspTypeGtkSelectionFilterModel *type);
static char *nsp_gtkselectionfiltermodel_type_as_string(void);
static char *nsp_gtkselectionfiltermodel_type_short_string(NspObject *v);
static AttrTab gtkselectionfiltermodel_attrs[];
static NspMethods *gtkselectionfiltermodel_get_methods(void);
/* static int int_gtkselectionfiltermodel_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkSelectionFilterModel_Private */
