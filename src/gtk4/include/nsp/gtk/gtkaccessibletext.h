/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkAccessibleText
#define NSP_INC_NspGtkAccessibleText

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

/* NspGtkAccessibleText */

#include <nsp/gtk/gobject.h>

/*
 * NspGtkAccessibleText inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGtkAccessibleText ;
typedef NspTypeGObject NspTypeGtkAccessibleText ;

extern int nsp_type_gtkaccessibletext_id;
extern NspTypeGtkAccessibleText *nsp_type_gtkaccessibletext;

/* type instances for gobject */

NspTypeGtkAccessibleText *new_type_gtkaccessibletext(type_mode mode);

/* instance for NspGtkAccessibleText */

NspGtkAccessibleText *new_gtkaccessibletext();

/*
 * Object methods redefined for gtkaccessibletext 
 */

#define NULLGTKACCESSIBLETEXT (NspGtkAccessibleText*) 0


/* from NspGtkAccessibleTextObj.c */

extern NspGtkAccessibleText *nsp_gtkaccessibletext_object (NspObject *O);
extern int IsGtkAccessibleTextObj (Stack stack, int i);
extern int IsGtkAccessibleText(NspObject *O);
extern NspGtkAccessibleText *GetGtkAccessibleTextCopy (Stack stack, int i);
extern NspGtkAccessibleText *GetGtkAccessibleText (Stack stack, int i);

#endif /* NSP_INC_NspGtkAccessibleText */ 

#ifdef NspGtkAccessibleText_Private 
static int init_gtkaccessibletext(NspGtkAccessibleText *o,NspTypeGtkAccessibleText *type);
static char *nsp_gtkaccessibletext_type_as_string(void);
static char *nsp_gtkaccessibletext_type_short_string(NspObject *v);
static AttrTab gtkaccessibletext_attrs[];
static NspMethods *gtkaccessibletext_get_methods(void);
/* static int int_gtkaccessibletext_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkAccessibleText_Private */
