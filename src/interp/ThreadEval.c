/* Nsp
 * Copyright (C) 2026 Jean-Philippe Chancelier Enpc/Cermics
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
 * Evaluation of nsp code in a separate thread with its own
 * interpreter (evaluation stack and frames).
 *
 *   id = thread_eval(code, env=H, display=%f, stack_size=64)
 *   [H, ok, err, out] = thread_join(id)
 *
 * - code is a string matrix evaluated as with execstr.
 * - env is an optional hash table whose contents are copied
 *   in the top level frame of the new interpreter.
 * - stack_size is the size (in Mo) of the C stack of the thread.
 * - thread_join waits for the end of the evaluation and returns
 *   the variables of the top level frame of the thread (H), a
 *   boolean (ok), the error message (err) and the output (out)
 *   produced by the thread.
 *
 * Graphics and gtk functions, methods and attributes can be used
 * in the thread: they are executed by the gtk main thread on behalf
 * of the thread interpreter (see src/gtksci/threads.c). The main
 * thread must then run its main loop (gtk main loop or thread_join).
 * Gtk signals cannot be connected from a thread.
 *
 * Restrictions: functions which read on stdin (pause, input, ...)
 * must not be used in the thread. quit/exit terminate the whole
 * process.
 *--------------------------------------------------------------------------*/

#include <pthread.h>
#include <signal.h>
#include <glib.h>

#include <nsp/nsp.h>
#include <nsp/objects.h>
#include <nsp/interf.h>
#include <nsp/datas.h>
#include <nsp/eval.h>
#include <nsp/plist.h>
#include <nsp/parse.h>
#include <nsp/sciio.h>
#include <nsp/nspthreads.h>

typedef struct _nsp_thread_job nsp_thread_job;

struct _nsp_thread_job {
  int id;
  pthread_t thread;
  NspSMatrix *code;   /* code to evaluate (owned) */
  NspHash *env;       /* initial variables (owned) or NULL */
  int display;
  /* results */
  int rep;
  NspHash *vars;
  NspSMatrix *err;
  NspSMatrix *out;
  gint done;          /* set to 1 when the evaluation is finished */
};

static GHashTable *nsp_thread_jobs = NULL;
static int nsp_thread_job_count = 0;
G_LOCK_DEFINE_STATIC(nsp_thread_jobs);

static void nsp_thread_eval_job(nsp_thread_job *job);

static void *nsp_thread_eval_run(void *args)
{
  nsp_thread_job *job = args;
  nsp_thread_eval_job(job);
  /* wake up the main thread if it waits in thread_join */
  g_atomic_int_set(&job->done,1);
  g_main_context_wakeup(NULL);
  return NULL;
}

static void nsp_thread_eval_job(nsp_thread_job *job)
{
#ifndef _WIN32
  /* signals (Ctrl-C) are handled by the main thread
   * (on Windows Ctrl-C is not delivered to threads)
   */
  sigset_t set;
  sigfillset(&set);
  pthread_sigmask(SIG_BLOCK, &set, NULL);
#endif
  job->rep = -1;
  if ( nsp_new_interp(g_thread_self(),0,NULL) == -1 )
    {
      job->err = nsp_smatrix_create(NVOID,1,1,"Error: too many nsp interpreters\n",1);
      return;
    }
  /* output of the thread is collected in a string matrix */
  SetScilabIO(nsp_print_capture);
  if ( job->env != NULL )
    {
      if ( nsp_frame_insert_hash_contents(job->env) == FAIL )
	Scierror("Error: inserting values in environment failed\n");
      nsp_hash_destroy(job->env);
      job->env = NULL;
    }
  job->rep = nsp_parse_eval_from_smat(job->code,job->display,FALSE,TRUE,FALSE);
  job->vars = nsp_current_frame_to_hash();
  job->err = nsp_lasterror_steal();
  job->out = nsp_print_capture_reset();
  /* the output state is released with the interpreter */
  nsp_free_interp();
  nsp_smatrix_destroy(job->code);
  job->code = NULL;
}

/*
 * id = thread_eval(code, env=H, display=%f, stack_size=64)
 */

int int_thread_eval(Stack stack, int rhs, int opt, int lhs)
{
  pthread_attr_t attr;
  nsp_thread_job *job;
  NspSMatrix *S;
  NspHash *E = NULL;
  int display = FALSE, stack_size = 64, err;
  nsp_option opts[] ={{ "display",s_bool,NULLOBJ,-1},
		      { "env", obj_check,NULLOBJ,-1},
		      { "stack_size",s_int,NULLOBJ,-1},
		      { NULL,t_end,NULLOBJ,-1}};
  CheckStdRhs(1,1);
  CheckLhs(0,1);
  if ((S = GetSMat(stack,1)) == NULLSMAT) return RET_BUG;
  if ( get_optional_args(stack,rhs,opt,opts,&display,&nsp_type_hash,&E,&stack_size) == FAIL)
    return RET_BUG;
  if ( stack_size < 1 )
    {
      Scierror("Error: stack_size should be a positive number of Mo\n");
      return RET_BUG;
    }
  if ((job = calloc(1,sizeof(nsp_thread_job))) == NULL) return RET_BUG;
  job->display = display;
  /* copies are made in the calling thread: objects are not shared */
  if ((job->code = nsp_smatrix_copy(S)) == NULLSMAT) goto fail;
  if ( E != NULL && (job->env = nsp_hash_copy(E)) == NULLHASH) goto fail;
  pthread_attr_init(&attr);
  pthread_attr_setstacksize(&attr,((size_t) stack_size)*1024*1024);
  G_LOCK(nsp_thread_jobs);
  if ( nsp_thread_jobs == NULL)
    nsp_thread_jobs = g_hash_table_new(g_direct_hash,g_direct_equal);
  job->id = ++nsp_thread_job_count;
  g_hash_table_insert(nsp_thread_jobs,GINT_TO_POINTER(job->id),job);
  G_UNLOCK(nsp_thread_jobs);
  err = pthread_create(&job->thread,&attr,nsp_thread_eval_run,job);
  pthread_attr_destroy(&attr);
  if ( err != 0 )
    {
      G_LOCK(nsp_thread_jobs);
      g_hash_table_remove(nsp_thread_jobs,GINT_TO_POINTER(job->id));
      G_UNLOCK(nsp_thread_jobs);
      Scierror("Error: %s: thread creation failed (%s)\n",NspFname(stack),g_strerror(err));
      goto fail;
    }
  if ( nsp_move_double(stack,1,(double) job->id) == FAIL) return RET_BUG;
  return 1;
 fail:
  if ( job->code != NULL) nsp_smatrix_destroy(job->code);
  if ( job->env != NULL) nsp_hash_destroy(job->env);
  free(job);
  return RET_BUG;
}

/*
 * [H, ok, err, out] = thread_join(id)
 */

int int_thread_join(Stack stack, int rhs, int opt, int lhs)
{
  nsp_thread_job *job;
  NspObject *H, *Err, *Out;
  int id;
  CheckRhs(1,1);
  CheckLhs(0,4);
  if ( GetScalarInt(stack,1,&id) == FAIL) return RET_BUG;
  G_LOCK(nsp_thread_jobs);
  job = (nsp_thread_jobs == NULL) ? NULL
    : g_hash_table_lookup(nsp_thread_jobs,GINT_TO_POINTER(id));
  if ( job != NULL) g_hash_table_remove(nsp_thread_jobs,GINT_TO_POINTER(id));
  G_UNLOCK(nsp_thread_jobs);
  if ( job == NULL )
    {
      Scierror("Error: %s: %d is not a running thread_eval identifier\n",NspFname(stack),id);
      return RET_BUG;
    }
  if ( g_thread_self() == nsp_interp_main_thread() )
    {
      /* the thread can send calls to the main thread
       * (see nsp_interface_executed_in_main_thread): the main
       * loop must run while we are waiting.
       */
      while ( g_atomic_int_get(&job->done) == 0 )
	g_main_context_iteration(NULL,TRUE);
    }
  pthread_join(job->thread,NULL);
  H = (job->vars != NULL) ? NSP_OBJECT(job->vars) : NSP_OBJECT(nsp_hash_create(NVOID,1));
  Err = (job->err != NULL) ? NSP_OBJECT(job->err) : NSP_OBJECT(nsp_smatrix_create(NVOID,0,0,NULL,0));
  Out = (job->out != NULL) ? NSP_OBJECT(job->out) : NSP_OBJECT(nsp_smatrix_create(NVOID,0,0,NULL,0));
  MoveObj(stack,1,H);
  if ( lhs >= 2 ) nsp_move_boolean(stack,2, job->rep >= 0);
  if ( lhs >= 3 ) MoveObj(stack,3,Err); else nsp_object_destroy(&Err);
  if ( lhs >= 4 ) MoveObj(stack,4,Out); else nsp_object_destroy(&Out);
  free(job);
  return Max(lhs,1);
}
