/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkEmojiChooser
#define NSP_INC_NspGtkEmojiChooser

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

/* NspGtkEmojiChooser */

#include <nsp/gtk/gtkpopover.h>

/*
 * NspGtkEmojiChooser inherits from GtkPopover
 * just change some type attributes 
 */

typedef NspGtkPopover NspGtkEmojiChooser ;
typedef NspTypeGtkPopover NspTypeGtkEmojiChooser ;

extern int nsp_type_gtkemojichooser_id;
extern NspTypeGtkEmojiChooser *nsp_type_gtkemojichooser;

/* type instances for gtkpopover */

NspTypeGtkEmojiChooser *new_type_gtkemojichooser(type_mode mode);

/* instance for NspGtkEmojiChooser */

NspGtkEmojiChooser *new_gtkemojichooser();

/*
 * Object methods redefined for gtkemojichooser 
 */

#define NULLGTKEMOJICHOOSER (NspGtkEmojiChooser*) 0


/* from NspGtkEmojiChooserObj.c */

extern NspGtkEmojiChooser *nsp_gtkemojichooser_object (NspObject *O);
extern int IsGtkEmojiChooserObj (Stack stack, int i);
extern int IsGtkEmojiChooser(NspObject *O);
extern NspGtkEmojiChooser *GetGtkEmojiChooserCopy (Stack stack, int i);
extern NspGtkEmojiChooser *GetGtkEmojiChooser (Stack stack, int i);

#endif /* NSP_INC_NspGtkEmojiChooser */ 

#ifdef NspGtkEmojiChooser_Private 
static int init_gtkemojichooser(NspGtkEmojiChooser *o,NspTypeGtkEmojiChooser *type);
static char *nsp_gtkemojichooser_type_as_string(void);
static char *nsp_gtkemojichooser_type_short_string(NspObject *v);
static AttrTab gtkemojichooser_attrs[];
static NspMethods *gtkemojichooser_get_methods(void);
/* static int int_gtkemojichooser_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkEmojiChooser_Private */
