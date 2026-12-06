/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkPrintJob
#define NSP_INC_NspGtkPrintJob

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

/* NspGtkPrintJob */

#include <nsp/gtk/gobject.h>

/*
 * NspGtkPrintJob inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGtkPrintJob ;
typedef NspTypeGObject NspTypeGtkPrintJob ;

extern int nsp_type_gtkprintjob_id;
extern NspTypeGtkPrintJob *nsp_type_gtkprintjob;

/* type instances for gobject */

NspTypeGtkPrintJob *new_type_gtkprintjob(type_mode mode);

/* instance for NspGtkPrintJob */

NspGtkPrintJob *new_gtkprintjob();

/*
 * Object methods redefined for gtkprintjob 
 */

#define NULLGTKPRINTJOB (NspGtkPrintJob*) 0


/* from NspGtkPrintJobObj.c */

extern NspGtkPrintJob *nsp_gtkprintjob_object (NspObject *O);
extern int IsGtkPrintJobObj (Stack stack, int i);
extern int IsGtkPrintJob(NspObject *O);
extern NspGtkPrintJob *GetGtkPrintJobCopy (Stack stack, int i);
extern NspGtkPrintJob *GetGtkPrintJob (Stack stack, int i);

#endif /* NSP_INC_NspGtkPrintJob */ 

#ifdef NspGtkPrintJob_Private 
static int init_gtkprintjob(NspGtkPrintJob *o,NspTypeGtkPrintJob *type);
static char *nsp_gtkprintjob_type_as_string(void);
static char *nsp_gtkprintjob_type_short_string(NspObject *v);
static AttrTab gtkprintjob_attrs[];
static NspMethods *gtkprintjob_get_methods(void);
/* static int int_gtkprintjob_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkPrintJob_Private */
