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
#include <nsp/sciio.h>
#include <nsp/graphics-new/Graphics.h>

/**
 * nsp_in_main_thread:
 *
 * Returns: %TRUE if the calling thread is the gtk main thread.
 **/

int nsp_in_main_thread(void)
{
  return g_thread_self() == nsp_gtk_main_thread();
}

/**
 * nsp_check_threads:
 * @str: a string describing the operation
 *
 * safety net for gtk or graphic code which is reached from a
 * secondary thread without being relayed to the main thread.
 *
 * Returns: %OK if the calling thread is the gtk main thread, else
 * an nsp error is raised and %FAIL is returned.
 **/

int nsp_check_threads(const char *str)
{
  if ( nsp_in_main_thread() ) return OK;
  Scierror("Error: %s cannot be executed in a thread (thread_eval)\n",str);
  return FAIL;
}

/*
 * When a secondary interpreter (running in its own thread) calls an
 * interface, a method or an attribute which must be executed in the
 * gtk main thread, the call is sent to the main thread through
 * g_idle_add and the calling thread waits for the result on an
 * async queue (one queue for each call). The main thread switches
 * to the interpreter of the calling thread during the call
 * (nsp_interp_set_id) so that errors and output go to the calling
 * interpreter. This is safe since the calling thread is blocked
 * during the call.
 *
 * The main thread must run its main loop for the call to be executed:
 * this is the case when the gtk main loop is running and when the
 * main interpreter waits in thread_join.
 */

typedef struct _nsp_main_thread_call nsp_main_thread_call;

struct _nsp_main_thread_call {
  nsp_main_thread_func *f;
  void *data;
  GAsyncQueue *queue;
  int interp_id; /* interpreter of the calling thread */
};

/*
 * Each interpreter has its own current graphic window. The current window
 * is the first element of the (global) list of graphic windows and the
 * current figure (nsp_get_current_figure) is another global which must
 * follow it. During a call made on behalf of an interpreter running in a
 * thread, the window of this interpreter is put in front of the list (and
 * its figure becomes the current figure), and what was the current window
 * (the one of the main interpreter, or of the previous call) is put back
 * afterwards. The window of an interpreter which has not selected one yet
 * is the one which is current at its first call. A window which does not
 * exist any more is ignored.
 */

extern void *nsp_check_for_figure(BCG *Xgc,int set_current); /* returns a NspFigure, not used here */

static void nsp_select_window(int win)
{
  BCG *Xgc = window_list_win_to_front(win);
  if ( Xgc != NULL ) nsp_check_for_figure(Xgc,TRUE);
}

static gboolean nsp_idle_in_main_thread(gpointer user_data)
{
  nsp_main_thread_call *call = user_data;
  int old = nsp_interp_set_id(call->interp_id);
  int *curwin = nsp_interp_curwin_slot();
  BCG *first = window_list_get_first();
  int prev = ( first != NULL ) ? first->CurWindow : -1;
  if ( *curwin >= 0 && *curwin != prev ) nsp_select_window(*curwin);
  call->f(call->data);
  /* the window of the interpreter after the call (it may have changed) */
  first = window_list_get_first();
  if ( first != NULL ) *curwin = first->CurWindow;
  if ( prev >= 0 && first != NULL && prev != first->CurWindow ) nsp_select_window(prev);
  nsp_interp_set_id(old);
  g_async_queue_push(call->queue,call);
  return FALSE;
}

/**
 * nsp_executed_in_main_thread:
 * @f: a function
 * @data: argument of @f
 *
 * executes @f(@data) in the gtk main thread with the interpreter of
 * the calling thread. The function returns when @f has been executed.
 * If the calling thread is the main thread @f is called directly.
 **/

void nsp_executed_in_main_thread(nsp_main_thread_func *f, void *data)
{
  nsp_main_thread_call call = {f,data,NULL,nsp_interp_get_id()};
  if ( nsp_in_main_thread() )
    {
      f(data);
      return;
    }
  call.queue = g_async_queue_new ();
  g_idle_add(nsp_idle_in_main_thread,(gpointer) &call);
  /* block until the main thread has executed the call */
  g_async_queue_pop(call.queue);
  g_async_queue_unref(call.queue);
}

/* interfaces with signature function */

typedef struct {
  function *f;
  Stack *stack;
  int rhs, opt, lhs, ans;
} nsp_interface_call;

static void nsp_interface_call_exec(void *data)
{
  nsp_interface_call *c = data;
  c->ans = (*(c->f))(*(c->stack),c->rhs,c->opt,c->lhs);
}

/**
 * nsp_interface_executed_in_main_thread:
 * @i: integer (unused)
 * @f: interface function
 * @stack: nsp execution stack
 * @rhs: integer
 * @opt: integer
 * @lhs: integer
 *
 * calls an nsp interface in the gtk main thread.
 *
 * Returns: the value returned by the interface.
 **/

int nsp_interface_executed_in_main_thread(int i, function f,Stack *stack, int rhs, int opt, int lhs)
{
  nsp_interface_call c = {f,stack,rhs,opt,lhs,0};
  if ( nsp_in_main_thread() ) return (*f)(*stack,rhs,opt,lhs);
  nsp_executed_in_main_thread(nsp_interface_call_exec,&c);
  return c.ans;
}

/* interfaces of the Interfaces table (with a function number) */

typedef struct {
  int (*f)(int num,Stack stack,int rhs,int opt,int lhs);
  int num;
  Stack *stack;
  int rhs, opt, lhs, ans;
} nsp_num_interface_call;

static void nsp_num_interface_call_exec(void *data)
{
  nsp_num_interface_call *c = data;
  c->ans = (*(c->f))(c->num,*(c->stack),c->rhs,c->opt,c->lhs);
}

/**
 * nsp_num_interface_executed_in_main_thread:
 * @f: interface of the Interfaces table
 * @num: function number in the interface
 * @stack: nsp execution stack
 * @rhs: integer
 * @opt: integer
 * @lhs: integer
 *
 * calls function @num of interface @f in the gtk main thread.
 *
 * Returns: the value returned by the interface.
 **/

int nsp_num_interface_executed_in_main_thread(int (*f)(int num,Stack stack,int rhs,int opt,int lhs),
					      int num, Stack *stack, int rhs, int opt, int lhs)
{
  nsp_num_interface_call c = {f,num,stack,rhs,opt,lhs,0};
  if ( nsp_in_main_thread() ) return (*f)(num,*stack,rhs,opt,lhs);
  nsp_executed_in_main_thread(nsp_num_interface_call_exec,&c);
  return c.ans;
}

/* methods */

typedef struct {
  nsp_method *f;
  NspObject *Obj;
  Stack *stack;
  int rhs, opt, lhs, ans;
} nsp_method_call;

static void nsp_method_call_exec(void *data)
{
  nsp_method_call *c = data;
  c->ans = (*(c->f))(c->Obj,*(c->stack),c->rhs,c->opt,c->lhs);
}

/**
 * nsp_method_executed_in_main_thread:
 * @Ob: the object
 * @f: method function
 * @stack: nsp execution stack
 * @rhs: integer
 * @opt: integer
 * @lhs: integer
 *
 * calls an nsp method in the gtk main thread.
 *
 * Returns: the value returned by the method.
 **/

int nsp_method_executed_in_main_thread(NspObject *Ob, nsp_method f,Stack *stack,
				       int rhs, int opt, int lhs)
{
  nsp_method_call c = {f,Ob,stack,rhs,opt,lhs,0};
  if ( nsp_in_main_thread() ) return (*f)(Ob,*stack,rhs,opt,lhs);
  nsp_executed_in_main_thread(nsp_method_call_exec,&c);
  return c.ans;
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
  return nsp_interp_main_thread();
}
