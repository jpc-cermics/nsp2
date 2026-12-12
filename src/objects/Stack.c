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

#include <nsp/nsp.h>
#include <nsp/stack.h>
#include <nsp/interf.h>
#include <nsp/system.h> /* FSIZE */
#include <nsp/smatrix.h>
#include <nsp/nspthreads.h>

#include <gtk/gtk.h>
#include <gdk/gdkkeysyms.h>

static void error(Stack *stack,char *fmt,...);

typedef struct _nsp_interp nsp_interp; 
struct _nsp_interp {
  GThread *thread;
  Stack stack;
  void *datas;
  void *io;     /* output state, see nsp_io.c */
  int curwin;   /* current graphic window of the interpreter, -1: not set yet (see threads.c) */
  int used;
};

/* table of interpreters: slot 0 is the main interpreter.
 * Each thread records the slot of its interpreter in a thread
 * local variable. Threads which never called nsp_new_interp
 * use slot 0 (main interpreter).
 */

#define NSP_MAX_INTERP 128
static nsp_interp nsp_data_interp[NSP_MAX_INTERP];
static __thread int nsp_interp_id = 0;
static GThread *nsp_main_thread = NULL; /* thread of the main interpreter */
G_LOCK_DEFINE_STATIC(nsp_interp_table);

/**
 * nsp_new_interp:
 * @thread: the thread which will use the interpreter
 * @argc: length of @argv
 * @argv: array of strings used for %argv
 *
 * creates a new interpreter (evaluation stack and frames) and
 * attach it to the calling thread. The first call creates the
 * main interpreter (slot 0).
 *
 * Returns: the slot number of the new interpreter or -1
 **/

int nsp_new_interp(GThread *thread,int argc, char **argv)
{
  int i, id = -1;
  G_LOCK (nsp_interp_table);
  for ( i = 0 ; i < NSP_MAX_INTERP ; i++)
    {
      if ( nsp_data_interp[i].used == FALSE )
	{
	  nsp_data_interp[i].used = TRUE;
	  id = i;
	  break;
	}
    }
  G_UNLOCK (nsp_interp_table);
  if ( id == -1 ) return -1;
  nsp_data_interp[id].thread= thread;
  nsp_data_interp[id].curwin = -1;
  if ( id == 0 ) nsp_main_thread = g_thread_self();
  nsp_interp_id = id;
  nsp_init_stack(&nsp_data_interp[id].stack);
  nsp_init_frames(&nsp_data_interp[id].datas,argc,argv);
  return id;
}

/**
 * nsp_free_interp:
 *
 * releases the interpreter attached to the calling thread
 * (which must not be the main interpreter).
 **/

void nsp_free_interp(void)
{
  int id = nsp_interp_id;
  Stack *stack;
  if ( id == 0 ) return;
  stack = &nsp_data_interp[id].stack;
  nsp_free_frames(&nsp_data_interp[id].datas);
  nsp_interp_io_free(nsp_data_interp[id].io);
  nsp_data_interp[id].io = NULL;
  if ( stack->val != NULL )
    {
      if ( stack->val->error_msg != NULL) nsp_object_destroy(&stack->val->error_msg);
      FREE(stack->val->S);
      FREE(stack->val->current_exec_dir);
      FREE(stack->val);
    }
  nsp_interp_id = 0;
  G_LOCK (nsp_interp_table);
  nsp_data_interp[id].thread = NULL;
  nsp_data_interp[id].used = FALSE;
  G_UNLOCK (nsp_interp_table);
}

/**
 * nsp_interp_get_id:
 *
 * Returns: the slot number of the interpreter used by the calling thread.
 **/

int nsp_interp_get_id(void)
{
  return nsp_interp_id;
}

/**
 * nsp_interp_set_id:
 * @id: slot number of an interpreter
 *
 * changes the interpreter used by the calling thread. This is used
 * when a thread executes code on behalf of another interpreter
 * (for example the gtk main thread executing an interface called
 * by an interpreter running in a secondary thread).
 * The interpreter @id must not be used at the same time by its own thread.
 *
 * Returns: the previous slot number.
 **/

int nsp_interp_set_id(int id)
{
  int old = nsp_interp_id;
  if ( id >= 0 && id < NSP_MAX_INTERP ) nsp_interp_id = id;
  return old;
}

/**
 * nsp_interp_main_thread:
 *
 * Returns: the thread in which the main interpreter was created.
 **/

GThread *nsp_interp_main_thread(void)
{
  return nsp_main_thread;
}

/**
 * nsp_interp_io_slot:
 *
 * Returns: the address where the output state of the current
 * interpreter is stored (see nsp_io.c).
 **/

void **nsp_interp_io_slot(void)
{
  return &nsp_data_interp[nsp_interp_id].io;
}

/**
 * nsp_interp_curwin_slot:
 *
 * Returns: the address where the number of the current graphic window
 * of the current interpreter is stored (-1 when not set yet).
 **/

int *nsp_interp_curwin_slot(void)
{
  return &nsp_data_interp[nsp_interp_id].curwin;
}

Stack *nsp_get_stack()
{
  return &nsp_data_interp[nsp_interp_id].stack;
}

void *nsp_get_datas()
{
  return nsp_data_interp[nsp_interp_id].datas;
}

void nsp_init_stack(Stack *stack)
{
  stack->first = 0;
  stack->fname = NULL;
  stack->file_name = NULL;
  stack->dollar = -1;
  /* XXX : should check here that stack->val != NULL */
  stack->val = calloc(1,sizeof(Stack_ref));
  stack->val->S = calloc(STACK_SIZE, sizeof(NspObject *));
  stack->val->L = stack->val->S + STACK_SIZE; /* tag for end of stack */
  if ( stack->val->error_msg == NULL) 
    stack->val->error_msg = (NspObject *) nsp_smatrix_create(NVOID,0,0,NULL,0);
  stack->val->error = error;
  stack->val->errcatch = FALSE;
  stack->val->pause = TRUE;
  stack->val->symbols = NULL;
  stack->val->current_exec_dir = calloc(FSIZE+1,sizeof(char));
}

/* store object o at position pos (relative from first ) */ 

void StackStore(Stack stack, NspObject * o,int pos)
{
  NthObj(pos) = o;
}

static void error(Stack *stack,char *fmt,...)
{
  const int size=256;
  char buf[size];
  int n;
  va_list ap;
  va_start(ap,fmt); 
  n=  vsnprintf(buf,size, fmt, ap );
  if ( n > -1 ) 
    {
      nsp_row_smatrix_append_string((NspSMatrix *) stack->val->error_msg,buf);
      va_end(ap);
    }
}

/* counts number of lines in error messages 
 *
 */

int nsp_error_count_lines(Stack *stack)
{
  if ( stack->val->error_msg == NULL) 
    return 0;
  else 
    return ((NspSMatrix *) stack->val->error_msg)->m;
}
