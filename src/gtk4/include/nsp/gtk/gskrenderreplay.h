/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGskRenderReplay
#define NSP_INC_NspGskRenderReplay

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

/* NspGskRenderReplay */

#include <nsp/gtk/gboxed.h>

/*
 * NspGskRenderReplay inherits from GBoxed
 * just change some type attributes 
 */

typedef NspGBoxed NspGskRenderReplay ;
typedef NspTypeGBoxed NspTypeGskRenderReplay ;

extern int nsp_type_gskrenderreplay_id;
extern NspTypeGskRenderReplay *nsp_type_gskrenderreplay;

/* type instances for gboxed */

NspTypeGskRenderReplay *new_type_gskrenderreplay(type_mode mode);

/* instance for NspGskRenderReplay */

NspGskRenderReplay *new_gskrenderreplay();

/*
 * Object methods redefined for gskrenderreplay 
 */

#define NULLGSKRENDERREPLAY (NspGskRenderReplay*) 0


/* from NspGskRenderReplayObj.c */

extern NspGskRenderReplay *nsp_gskrenderreplay_object (NspObject *O);
extern int IsGskRenderReplayObj (Stack stack, int i);
extern int IsGskRenderReplay(NspObject *O);
extern NspGskRenderReplay *GetGskRenderReplayCopy (Stack stack, int i);
extern NspGskRenderReplay *GetGskRenderReplay (Stack stack, int i);

#endif /* NSP_INC_NspGskRenderReplay */ 

#ifdef NspGskRenderReplay_Private 
static int init_gskrenderreplay(NspGskRenderReplay *o,NspTypeGskRenderReplay *type);
static char *nsp_gskrenderreplay_type_as_string(void);
static char *nsp_gskrenderreplay_type_short_string(NspObject *v);
static AttrTab gskrenderreplay_attrs[];
static NspMethods *gskrenderreplay_get_methods(void);
/* static int int_gskrenderreplay_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGskRenderReplay_Private */
