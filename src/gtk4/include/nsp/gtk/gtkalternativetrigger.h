/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkAlternativeTrigger
#define NSP_INC_NspGtkAlternativeTrigger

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

/* NspGtkAlternativeTrigger */

#include <nsp/gtk/gtkshortcuttrigger.h>

/*
 * NspGtkAlternativeTrigger inherits from GtkShortcutTrigger
 * just change some type attributes 
 */

typedef NspGtkShortcutTrigger NspGtkAlternativeTrigger ;
typedef NspTypeGtkShortcutTrigger NspTypeGtkAlternativeTrigger ;

extern int nsp_type_gtkalternativetrigger_id;
extern NspTypeGtkAlternativeTrigger *nsp_type_gtkalternativetrigger;

/* type instances for gtkshortcuttrigger */

NspTypeGtkAlternativeTrigger *new_type_gtkalternativetrigger(type_mode mode);

/* instance for NspGtkAlternativeTrigger */

NspGtkAlternativeTrigger *new_gtkalternativetrigger();

/*
 * Object methods redefined for gtkalternativetrigger 
 */

#define NULLGTKALTERNATIVETRIGGER (NspGtkAlternativeTrigger*) 0


/* from NspGtkAlternativeTriggerObj.c */

extern NspGtkAlternativeTrigger *nsp_gtkalternativetrigger_object (NspObject *O);
extern int IsGtkAlternativeTriggerObj (Stack stack, int i);
extern int IsGtkAlternativeTrigger(NspObject *O);
extern NspGtkAlternativeTrigger *GetGtkAlternativeTriggerCopy (Stack stack, int i);
extern NspGtkAlternativeTrigger *GetGtkAlternativeTrigger (Stack stack, int i);

#endif /* NSP_INC_NspGtkAlternativeTrigger */ 

#ifdef NspGtkAlternativeTrigger_Private 
static int init_gtkalternativetrigger(NspGtkAlternativeTrigger *o,NspTypeGtkAlternativeTrigger *type);
static char *nsp_gtkalternativetrigger_type_as_string(void);
static char *nsp_gtkalternativetrigger_type_short_string(NspObject *v);
static AttrTab gtkalternativetrigger_attrs[];
static NspMethods *gtkalternativetrigger_get_methods(void);
/* static int int_gtkalternativetrigger_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkAlternativeTrigger_Private */
