/* Nsp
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
 *
 * Graphic library
 * jpc@cermics.enpc.fr
 * Gtk/Cairo driver 
 *--------------------------------------------------------------------------*/

#define PERICAIRO 1
#define PERI_PRIVATE_CAIRO 1
#define PERIGTK3GL
#define WITH_EPOXY

#include <stdbool.h>
#include <nsp/config.h>
#ifdef NSP_GTK4
/* gtk4 includes graphene: use it */
#include <graphene.h>
#else
/* a local copy of the needed part of graphene */
#include "graphene-matrix.h"
#endif

#include "periGtkstd.c" 

