/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkExpressionWatch
#define NSP_INC_NspGtkExpressionWatch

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

/* NspGtkExpressionWatch */

#include <nsp/gtk/gboxed.h>

/*
 * NspGtkExpressionWatch inherits from GBoxed
 * just change some type attributes 
 */

typedef NspGBoxed NspGtkExpressionWatch ;
typedef NspTypeGBoxed NspTypeGtkExpressionWatch ;

extern int nsp_type_gtkexpressionwatch_id;
extern NspTypeGtkExpressionWatch *nsp_type_gtkexpressionwatch;

/* type instances for gboxed */

NspTypeGtkExpressionWatch *new_type_gtkexpressionwatch(type_mode mode);

/* instance for NspGtkExpressionWatch */

NspGtkExpressionWatch *new_gtkexpressionwatch();

/*
 * Object methods redefined for gtkexpressionwatch 
 */

#define NULLGTKEXPRESSIONWATCH (NspGtkExpressionWatch*) 0


/* from NspGtkExpressionWatchObj.c */

extern NspGtkExpressionWatch *nsp_gtkexpressionwatch_object (NspObject *O);
extern int IsGtkExpressionWatchObj (Stack stack, int i);
extern int IsGtkExpressionWatch(NspObject *O);
extern NspGtkExpressionWatch *GetGtkExpressionWatchCopy (Stack stack, int i);
extern NspGtkExpressionWatch *GetGtkExpressionWatch (Stack stack, int i);

#endif /* NSP_INC_NspGtkExpressionWatch */ 

#ifdef NspGtkExpressionWatch_Private 
static int init_gtkexpressionwatch(NspGtkExpressionWatch *o,NspTypeGtkExpressionWatch *type);
static char *nsp_gtkexpressionwatch_type_as_string(void);
static char *nsp_gtkexpressionwatch_type_short_string(NspObject *v);
static AttrTab gtkexpressionwatch_attrs[];
static NspMethods *gtkexpressionwatch_get_methods(void);
/* static int int_gtkexpressionwatch_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkExpressionWatch_Private */
