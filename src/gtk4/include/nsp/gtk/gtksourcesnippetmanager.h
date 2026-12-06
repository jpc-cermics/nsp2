/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkSourceSnippetManager
#define NSP_INC_NspGtkSourceSnippetManager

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

/* NspGtkSourceSnippetManager */

#include <nsp/gtk/gobject.h>

/*
 * NspGtkSourceSnippetManager inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGtkSourceSnippetManager ;
typedef NspTypeGObject NspTypeGtkSourceSnippetManager ;

extern int nsp_type_gtksourcesnippetmanager_id;
extern NspTypeGtkSourceSnippetManager *nsp_type_gtksourcesnippetmanager;

/* type instances for gobject */

NspTypeGtkSourceSnippetManager *new_type_gtksourcesnippetmanager(type_mode mode);

/* instance for NspGtkSourceSnippetManager */

NspGtkSourceSnippetManager *new_gtksourcesnippetmanager();

/*
 * Object methods redefined for gtksourcesnippetmanager 
 */

#define NULLGTKSOURCESNIPPETMANAGER (NspGtkSourceSnippetManager*) 0


/* from NspGtkSourceSnippetManagerObj.c */

extern NspGtkSourceSnippetManager *nsp_gtksourcesnippetmanager_object (NspObject *O);
extern int IsGtkSourceSnippetManagerObj (Stack stack, int i);
extern int IsGtkSourceSnippetManager(NspObject *O);
extern NspGtkSourceSnippetManager *GetGtkSourceSnippetManagerCopy (Stack stack, int i);
extern NspGtkSourceSnippetManager *GetGtkSourceSnippetManager (Stack stack, int i);

#endif /* NSP_INC_NspGtkSourceSnippetManager */ 

#ifdef NspGtkSourceSnippetManager_Private 
static int init_gtksourcesnippetmanager(NspGtkSourceSnippetManager *o,NspTypeGtkSourceSnippetManager *type);
static char *nsp_gtksourcesnippetmanager_type_as_string(void);
static char *nsp_gtksourcesnippetmanager_type_short_string(NspObject *v);
static AttrTab gtksourcesnippetmanager_attrs[];
static NspMethods *gtksourcesnippetmanager_get_methods(void);
/* static int int_gtksourcesnippetmanager_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkSourceSnippetManager_Private */
