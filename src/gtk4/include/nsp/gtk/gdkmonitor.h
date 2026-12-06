/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGdkMonitor
#define NSP_INC_NspGdkMonitor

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

/* NspGdkMonitor */

#include <nsp/gtk/gobject.h>

/*
 * NspGdkMonitor inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGdkMonitor ;
typedef NspTypeGObject NspTypeGdkMonitor ;

extern int nsp_type_gdkmonitor_id;
extern NspTypeGdkMonitor *nsp_type_gdkmonitor;

/* type instances for gobject */

NspTypeGdkMonitor *new_type_gdkmonitor(type_mode mode);

/* instance for NspGdkMonitor */

NspGdkMonitor *new_gdkmonitor();

/*
 * Object methods redefined for gdkmonitor 
 */

#define NULLGDKMONITOR (NspGdkMonitor*) 0


/* from NspGdkMonitorObj.c */

extern NspGdkMonitor *nsp_gdkmonitor_object (NspObject *O);
extern int IsGdkMonitorObj (Stack stack, int i);
extern int IsGdkMonitor(NspObject *O);
extern NspGdkMonitor *GetGdkMonitorCopy (Stack stack, int i);
extern NspGdkMonitor *GetGdkMonitor (Stack stack, int i);

#endif /* NSP_INC_NspGdkMonitor */ 

#ifdef NspGdkMonitor_Private 
static int init_gdkmonitor(NspGdkMonitor *o,NspTypeGdkMonitor *type);
static char *nsp_gdkmonitor_type_as_string(void);
static char *nsp_gdkmonitor_type_short_string(NspObject *v);
static AttrTab gdkmonitor_attrs[];
static NspMethods *gdkmonitor_get_methods(void);
/* static int int_gdkmonitor_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGdkMonitor_Private */
