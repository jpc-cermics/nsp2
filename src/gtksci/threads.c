/* Nsp
 * Copyright (C) 2012-2019 Jean-Philippe Chancelier Enpc/Cermics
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
 * jpc@cermics.enpc.fr
 *--------------------------------------------------------------------------*/

#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <nsp/nspthreads.h>

void nsp_check_threads(const char *str)
{
#ifdef NSP_WITH_MAIN_GTK_THREAD
  if ( g_thread_self() != thmain )
    {
      printf("Warning: nsp_check_threads was called outside thmain thread. %s\n",str);
    }
#endif
}

/*
 * When a secondary interpreter (running in its own thread) calls an
 * interface or a method which must be executed in the gtk main thread,
 * the call is sent to the main thread through g_idle_add and the
 * calling thread waits for the result on an async queue (one queue
 * for each call). The main thread switches to the interpreter of the
 * calling thread during the call (nsp_interp_set_id) so that errors and
 * output go to the calling interpreter. This is safe since the calling
 * thread is blocked during the call.
 */

/**
 * nsp_interface_idle_in_main_thread:
 * @user_data: a gpointer
 *
 * Utility function executed once by gtk main thread through
 * a idle_add.
 *
 * Returns: FALSE
 **/

static gboolean nsp_interface_idle_in_main_thread(gpointer user_data)
{
  nsp_thread_interface *data = user_data;
  int old = nsp_interp_set_id(data->interp_id);
  data->ans = (*(data->fun))(*(data->stack), data->rhs, data->opt, data->lhs);
  nsp_interp_set_id(old);
  g_async_queue_push(data->queue,data);
  return FALSE;
}

/**
 * nsp_interface_executed_in_main_thread:
 * @i: integer
 * @f: interface function
 * @stack: nsp execution stack
 * @rhs: integer
 * @opt: integer
 * @lhs: integer
 *
 * call an nsp interface but the call is executed through g_idle_add
 * to force the execution in the main gtk thread.
 *
 * Returns: an integer
 **/

int nsp_interface_executed_in_main_thread(int i, function f,Stack *stack, int rhs, int opt, int lhs)
{
  nsp_thread_interface data = {stack,f,i,rhs,opt,lhs,0,NULL,nsp_interp_get_id()};
  /* checks if we are already in gtk thread */
  if ( g_thread_self() == nsp_gtk_main_thread())
    {
      return (*f)(*stack,rhs,opt,lhs);
    }
  data.queue = g_async_queue_new ();
  g_idle_add( nsp_interface_idle_in_main_thread,(gpointer) &data);
  /* block until the main thread has executed the interface */
  g_async_queue_pop(data.queue);
  g_async_queue_unref(data.queue);
  return data.ans;
}

/**
 * nsp_method_idle_in_main_thread:
 * @user_data: a gpointer
 *
 * Utility function executed once by gtk main thread through
 * a idle_add.
 *
 * Returns: FALSE
 **/

static gboolean nsp_method_idle_in_main_thread(gpointer user_data)
{
  nsp_thread_method *data = user_data;
  int old = nsp_interp_set_id(data->interp_id);
  data->ans = (*(data->fun))(data->Obj,*(data->stack), data->rhs, data->opt, data->lhs);
  nsp_interp_set_id(old);
  g_async_queue_push(data->queue,data);
  return FALSE;
}

/**
 * nsp_method_executed_in_main_thread:
 * @i: integer
 * @f: method function
 * @stack: nsp execution stack
 * @rhs: integer
 * @opt: integer
 * @lhs: integer
 *
 * call an nsp method but the call is executed through g_idle_add
 * to force the execution in the main gtk thread.
 *
 * Returns: an integer
 **/

int nsp_method_executed_in_main_thread(NspObject *Ob, nsp_method f,Stack *stack,
				       int rhs, int opt, int lhs)
{
  nsp_thread_method data = {stack,Ob,f,rhs,opt,lhs,0,NULL,nsp_interp_get_id()};
  /* checks if we are already in gtk thread */
  if ( g_thread_self() == nsp_gtk_main_thread())
    {
      return (*f)(Ob,*stack,rhs,opt,lhs);
    }
  data.queue = g_async_queue_new ();
  g_idle_add( nsp_method_idle_in_main_thread,(gpointer) &data);
  /* block until the main thread has executed the method */
  g_async_queue_pop(data.queue);
  g_async_queue_unref(data.queue);
  return data.ans;
}

/**
 * nsp_gtk_main_thread:
 * @void:
 *
 * return the value of the main gtk thread.
 *
 * Returns: a #GThread pointer
 **/

GThread *nsp_gtk_main_thread(void)
{
#ifdef NSP_WITH_MAIN_GTK_THREAD
  return thmain;
#else
  return nsp_interp_main_thread();
#endif
}
