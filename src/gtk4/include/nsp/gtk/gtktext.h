/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkText
#define NSP_INC_NspGtkText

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

/* NspGtkText */

#include <nsp/gtk/gtkwidget.h>

/*
 * NspGtkText inherits from GtkWidget
 * just change some type attributes 
 */

typedef NspGtkWidget NspGtkText ;
typedef NspTypeGtkWidget NspTypeGtkText ;

extern int nsp_type_gtktext_id;
extern NspTypeGtkText *nsp_type_gtktext;

/* type instances for gtkwidget */

NspTypeGtkText *new_type_gtktext(type_mode mode);

/* instance for NspGtkText */

NspGtkText *new_gtktext();

/*
 * Object methods redefined for gtktext 
 */

#define NULLGTKTEXT (NspGtkText*) 0


/* from NspGtkTextObj.c */

extern NspGtkText *nsp_gtktext_object (NspObject *O);
extern int IsGtkTextObj (Stack stack, int i);
extern int IsGtkText(NspObject *O);
extern NspGtkText *GetGtkTextCopy (Stack stack, int i);
extern NspGtkText *GetGtkText (Stack stack, int i);

#endif /* NSP_INC_NspGtkText */ 

#ifdef NspGtkText_Private 
static int init_gtktext(NspGtkText *o,NspTypeGtkText *type);
static char *nsp_gtktext_type_as_string(void);
static char *nsp_gtktext_type_short_string(NspObject *v);
static AttrTab gtktext_attrs[];
static NspMethods *gtktext_get_methods(void);
/* static int int_gtktext_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkText_Private */
