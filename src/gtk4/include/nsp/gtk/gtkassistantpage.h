/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkAssistantPage
#define NSP_INC_NspGtkAssistantPage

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

/* NspGtkAssistantPage */

#include <nsp/gtk/gobject.h>

/*
 * NspGtkAssistantPage inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGtkAssistantPage ;
typedef NspTypeGObject NspTypeGtkAssistantPage ;

extern int nsp_type_gtkassistantpage_id;
extern NspTypeGtkAssistantPage *nsp_type_gtkassistantpage;

/* type instances for gobject */

NspTypeGtkAssistantPage *new_type_gtkassistantpage(type_mode mode);

/* instance for NspGtkAssistantPage */

NspGtkAssistantPage *new_gtkassistantpage();

/*
 * Object methods redefined for gtkassistantpage 
 */

#define NULLGTKASSISTANTPAGE (NspGtkAssistantPage*) 0


/* from NspGtkAssistantPageObj.c */

extern NspGtkAssistantPage *nsp_gtkassistantpage_object (NspObject *O);
extern int IsGtkAssistantPageObj (Stack stack, int i);
extern int IsGtkAssistantPage(NspObject *O);
extern NspGtkAssistantPage *GetGtkAssistantPageCopy (Stack stack, int i);
extern NspGtkAssistantPage *GetGtkAssistantPage (Stack stack, int i);

#endif /* NSP_INC_NspGtkAssistantPage */ 

#ifdef NspGtkAssistantPage_Private 
static int init_gtkassistantpage(NspGtkAssistantPage *o,NspTypeGtkAssistantPage *type);
static char *nsp_gtkassistantpage_type_as_string(void);
static char *nsp_gtkassistantpage_type_short_string(NspObject *v);
static AttrTab gtkassistantpage_attrs[];
static NspMethods *gtkassistantpage_get_methods(void);
/* static int int_gtkassistantpage_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkAssistantPage_Private */
