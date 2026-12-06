/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkPrintSettings
#define NSP_INC_NspGtkPrintSettings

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

/* NspGtkPrintSettings */

#include <nsp/gtk/gobject.h>

/*
 * NspGtkPrintSettings inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGtkPrintSettings ;
typedef NspTypeGObject NspTypeGtkPrintSettings ;

extern int nsp_type_gtkprintsettings_id;
extern NspTypeGtkPrintSettings *nsp_type_gtkprintsettings;

/* type instances for gobject */

NspTypeGtkPrintSettings *new_type_gtkprintsettings(type_mode mode);

/* instance for NspGtkPrintSettings */

NspGtkPrintSettings *new_gtkprintsettings();

/*
 * Object methods redefined for gtkprintsettings 
 */

#define NULLGTKPRINTSETTINGS (NspGtkPrintSettings*) 0


/* from NspGtkPrintSettingsObj.c */

extern NspGtkPrintSettings *nsp_gtkprintsettings_object (NspObject *O);
extern int IsGtkPrintSettingsObj (Stack stack, int i);
extern int IsGtkPrintSettings(NspObject *O);
extern NspGtkPrintSettings *GetGtkPrintSettingsCopy (Stack stack, int i);
extern NspGtkPrintSettings *GetGtkPrintSettings (Stack stack, int i);

#endif /* NSP_INC_NspGtkPrintSettings */ 

#ifdef NspGtkPrintSettings_Private 
static int init_gtkprintsettings(NspGtkPrintSettings *o,NspTypeGtkPrintSettings *type);
static char *nsp_gtkprintsettings_type_as_string(void);
static char *nsp_gtkprintsettings_type_short_string(NspObject *v);
static AttrTab gtkprintsettings_attrs[];
static NspMethods *gtkprintsettings_get_methods(void);
/* static int int_gtkprintsettings_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkPrintSettings_Private */
