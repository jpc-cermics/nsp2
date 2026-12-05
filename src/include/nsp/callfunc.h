#ifndef NSP_CALLFUNC
#define NSP_CALLFUNC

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
 */

#include "nsp/interf.h" /* for function */

typedef int  (sci_interface) (int num,Stack stack,int rhs,int opt,int lhs);
typedef void  (interface_info) (int num,char **fname,function **f);

typedef  struct  {
  sci_interface *fonc;
  interface_info *info;
  int main_thread; /* TRUE if the functions must be executed in the gtk main thread */
} InterfTab ;

/* value of the main_thread field for interfaces which use gtk or graphics:
 * when they are called by an interpreter running in a secondary thread
 * (thread_eval) the call is relayed to the gtk main thread.
 */
#define NSP_MAIN_THREAD TRUE

extern InterfTab Interfaces[];



#endif 
