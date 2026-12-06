/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkBinLayout
#define NSP_INC_NspGtkBinLayout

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

/* NspGtkBinLayout */

#include <nsp/gtk/gtklayoutmanager.h>

/*
 * NspGtkBinLayout inherits from GtkLayoutManager
 * just change some type attributes 
 */

typedef NspGtkLayoutManager NspGtkBinLayout ;
typedef NspTypeGtkLayoutManager NspTypeGtkBinLayout ;

extern int nsp_type_gtkbinlayout_id;
extern NspTypeGtkBinLayout *nsp_type_gtkbinlayout;

/* type instances for gtklayoutmanager */

NspTypeGtkBinLayout *new_type_gtkbinlayout(type_mode mode);

/* instance for NspGtkBinLayout */

NspGtkBinLayout *new_gtkbinlayout();

/*
 * Object methods redefined for gtkbinlayout 
 */

#define NULLGTKBINLAYOUT (NspGtkBinLayout*) 0


/* from NspGtkBinLayoutObj.c */

extern NspGtkBinLayout *nsp_gtkbinlayout_object (NspObject *O);
extern int IsGtkBinLayoutObj (Stack stack, int i);
extern int IsGtkBinLayout(NspObject *O);
extern NspGtkBinLayout *GetGtkBinLayoutCopy (Stack stack, int i);
extern NspGtkBinLayout *GetGtkBinLayout (Stack stack, int i);

#endif /* NSP_INC_NspGtkBinLayout */ 

#ifdef NspGtkBinLayout_Private 
static int init_gtkbinlayout(NspGtkBinLayout *o,NspTypeGtkBinLayout *type);
static char *nsp_gtkbinlayout_type_as_string(void);
static char *nsp_gtkbinlayout_type_short_string(NspObject *v);
static AttrTab gtkbinlayout_attrs[];
static NspMethods *gtkbinlayout_get_methods(void);
/* static int int_gtkbinlayout_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkBinLayout_Private */
