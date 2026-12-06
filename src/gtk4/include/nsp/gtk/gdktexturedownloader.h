/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGdkTextureDownloader
#define NSP_INC_NspGdkTextureDownloader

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

/* NspGdkTextureDownloader */

#include <nsp/gtk/gboxed.h>

/*
 * NspGdkTextureDownloader inherits from GBoxed
 * just change some type attributes 
 */

typedef NspGBoxed NspGdkTextureDownloader ;
typedef NspTypeGBoxed NspTypeGdkTextureDownloader ;

extern int nsp_type_gdktexturedownloader_id;
extern NspTypeGdkTextureDownloader *nsp_type_gdktexturedownloader;

/* type instances for gboxed */

NspTypeGdkTextureDownloader *new_type_gdktexturedownloader(type_mode mode);

/* instance for NspGdkTextureDownloader */

NspGdkTextureDownloader *new_gdktexturedownloader();

/*
 * Object methods redefined for gdktexturedownloader 
 */

#define NULLGDKTEXTUREDOWNLOADER (NspGdkTextureDownloader*) 0


/* from NspGdkTextureDownloaderObj.c */

extern NspGdkTextureDownloader *nsp_gdktexturedownloader_object (NspObject *O);
extern int IsGdkTextureDownloaderObj (Stack stack, int i);
extern int IsGdkTextureDownloader(NspObject *O);
extern NspGdkTextureDownloader *GetGdkTextureDownloaderCopy (Stack stack, int i);
extern NspGdkTextureDownloader *GetGdkTextureDownloader (Stack stack, int i);

#endif /* NSP_INC_NspGdkTextureDownloader */ 

#ifdef NspGdkTextureDownloader_Private 
static int init_gdktexturedownloader(NspGdkTextureDownloader *o,NspTypeGdkTextureDownloader *type);
static char *nsp_gdktexturedownloader_type_as_string(void);
static char *nsp_gdktexturedownloader_type_short_string(NspObject *v);
static AttrTab gdktexturedownloader_attrs[];
static NspMethods *gdktexturedownloader_get_methods(void);
/* static int int_gdktexturedownloader_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGdkTextureDownloader_Private */
