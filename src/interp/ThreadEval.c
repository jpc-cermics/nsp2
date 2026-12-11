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
 *   id = thread_eval(code, env=H, display=%f, stack_size=64, detach=%f)
 *   [H, ok, err, out] = thread_join(id)
 *   b = thread_done(ids)
 *   [id, H, ok, err, out] = thread_wait_any(ids)
 *   thread_cancel(ids)
 *   [ids, state, detached] = thread_list()
 *   n = nsp_ncpus()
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
 * - with detach=%t the thread releases all its resources by itself when
 *   it ends: there is nothing to join. Its results (variables, error
 *   message, output) are lost, thread_join and thread_wait_any refuse it,
 *   thread_cancel and thread_done work as long as it runs (after its
 *   end the identifier is unknown).
 *
 * - thread_done is non blocking: it returns for each identifier
 *   true if the evaluation is finished.
 * - thread_wait_any waits until one of the given threads is finished
 *   and joins it.
 * - thread_cancel asks the threads to stop: while and for loops of
 *   the thread interpreter stop with an error which cannot be caught
 *   by try/catch. Long computations inside a C function and calls
 *   executed by the main thread are not interrupted. The threads must
 *   still be joined.
 *
 * - thread_list returns the identifiers (a column, increasing order) of
 *   the threads which are known: not joined yet, or detached and still
 *   running. state gives for each of them "running", "cancelling"
 *   (thread_cancel was called and the thread runs) or "done" (finished,
 *   waiting for thread_join) and detached tells which ones are detached.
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
#include <nsp/file.h>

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
  int done;           /* set to 1 when the evaluation is finished */
  int claimed;        /* a thread is waiting for this job */
  int cancel;         /* thread_cancel was called */
  int detached;       /* the thread frees the job itself when it ends */
  Stack_ref *val;     /* stack of the job interpreter while it runs */
};

/* the job table and the fields done, claimed, cancel and val
 * are protected by nsp_thread_lock.
 */
static GHashTable *nsp_thread_jobs = NULL;
static int nsp_thread_job_count = 0;
static GMutex nsp_thread_lock;
static GCond nsp_thread_cond;

static void nsp_thread_eval_job(nsp_thread_job *job);

static void *nsp_thread_eval_run(void *args)
{
  nsp_thread_job *job = args;
  nsp_thread_eval_job(job);
  /* the sprintf buffer of this thread (thread local) */
  nsp_sprintf_buffer_free();
  if ( job->detached )
    {
      /* nobody will join: the job leaves the table (the other functions
       * use a job with the lock held only) and everything is released */
      g_mutex_lock(&nsp_thread_lock);
      g_hash_table_remove(nsp_thread_jobs,GINT_TO_POINTER(job->id));
      g_mutex_unlock(&nsp_thread_lock);
      if ( job->vars != NULL ) nsp_hash_destroy(job->vars);
      if ( job->err != NULL ) nsp_smatrix_destroy(job->err);
      if ( job->out != NULL ) nsp_smatrix_destroy(job->out);
      free(job);
      pthread_detach(pthread_self());
      g_main_context_wakeup(NULL);
      return NULL;
    }
  g_mutex_lock(&nsp_thread_lock);
  job->done = 1;
  g_cond_broadcast(&nsp_thread_cond);
  g_mutex_unlock(&nsp_thread_lock);
  /* wake up the main thread if it waits in thread_join */
  g_main_context_wakeup(NULL);
  return NULL;
}

static void nsp_thread_eval_job(nsp_thread_job *job)
{
  int cancelled;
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
  /* make the interpreter visible to thread_cancel */
  g_mutex_lock(&nsp_thread_lock);
  job->val = nsp_get_stack()->val;
  if ( job->cancel ) g_atomic_int_set(&job->val->interrupt,1);
  g_mutex_unlock(&nsp_thread_lock);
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
  g_mutex_lock(&nsp_thread_lock);
  cancelled = g_atomic_int_get(&job->val->interrupt);
  job->val = NULL;
  g_mutex_unlock(&nsp_thread_lock);
  job->vars = nsp_current_frame_to_hash();
  job->err = nsp_lasterror_steal();
  if ( cancelled && job->rep < 0 )
    {
      if ( job->err != NULL ) nsp_smatrix_destroy(job->err);
      job->err = nsp_smatrix_create(NVOID,1,1,"Error: evaluation cancelled by thread_cancel\n",1);
    }
  job->out = nsp_print_capture_reset();
  /* the output state is released with the interpreter */
  nsp_free_interp();
  nsp_smatrix_destroy(job->code);
  job->code = NULL;
}

/*
 * id = thread_eval(code, env=H, display=%f, stack_size=64, detach=%f)
 */

int int_thread_eval(Stack stack, int rhs, int opt, int lhs)
{
  pthread_attr_t attr;
  nsp_thread_job *job;
  NspSMatrix *S;
  NspHash *E = NULL;
  int display = FALSE, stack_size = 64, err, detach = FALSE, id;
  nsp_option opts[] ={{ "display",s_bool,NULLOBJ,-1},
		      { "env", obj_check,NULLOBJ,-1},
		      { "stack_size",s_int,NULLOBJ,-1},
		      { "detach",s_bool,NULLOBJ,-1},
		      { NULL,t_end,NULLOBJ,-1}};
  CheckStdRhs(1,1);
  CheckLhs(0,1);
  if ((S = GetSMat(stack,1)) == NULLSMAT) return RET_BUG;
  if ( get_optional_args(stack,rhs,opt,opts,&display,&nsp_type_hash,&E,&stack_size,&detach) == FAIL)
    return RET_BUG;
  if ( stack_size < 1 )
    {
      Scierror("Error: stack_size should be a positive number of Mo\n");
      return RET_BUG;
    }
  if ((job = calloc(1,sizeof(nsp_thread_job))) == NULL) return RET_BUG;
  job->display = display;
  job->detached = detach;
  /* copies are made in the calling thread: objects are not shared */
  if ((job->code = nsp_smatrix_copy(S)) == NULLSMAT) goto fail;
  if ( E != NULL && (job->env = nsp_hash_copy(E)) == NULLHASH) goto fail;
  pthread_attr_init(&attr);
  pthread_attr_setstacksize(&attr,((size_t) stack_size)*1024*1024);
  g_mutex_lock(&nsp_thread_lock);
  if ( nsp_thread_jobs == NULL)
    nsp_thread_jobs = g_hash_table_new(g_direct_hash,g_direct_equal);
  job->id = id = ++nsp_thread_job_count;
  g_hash_table_insert(nsp_thread_jobs,GINT_TO_POINTER(job->id),job);
  g_mutex_unlock(&nsp_thread_lock);
  err = pthread_create(&job->thread,&attr,nsp_thread_eval_run,job);
  pthread_attr_destroy(&attr);
  if ( err != 0 )
    {
      g_mutex_lock(&nsp_thread_lock);
      g_hash_table_remove(nsp_thread_jobs,GINT_TO_POINTER(job->id));
      g_mutex_unlock(&nsp_thread_lock);
      Scierror("Error: %s: thread creation failed (%s)\n",NspFname(stack),g_strerror(err));
      goto fail;
    }
  /* a detached job can already be freed by its thread: use id */
  if ( nsp_move_double(stack,1,(double) id) == FAIL) return RET_BUG;
  return 1;
 fail:
  if ( job->code != NULL) nsp_smatrix_destroy(job->code);
  if ( job->env != NULL) nsp_hash_destroy(job->env);
  free(job);
  return RET_BUG;
}

/* lookup of job identifiers given at position pos of stack.
 * Must be called with nsp_thread_lock held. Returns an array of
 * n jobs (to be freed with g_free) or NULL.
 */

static nsp_thread_job **nsp_thread_lookup(Stack stack,int pos,int *n)
{
  nsp_thread_job **jobs;
  NspMatrix *M;
  int i;
  if ((M = GetRealMat(stack,pos)) == NULLMAT) return NULL;
  *n = M->mn;
  jobs = g_new0(nsp_thread_job *,Max(M->mn,1));
  for ( i = 0 ; i < M->mn ; i++)
    {
      int id = (int) M->R[i];
      jobs[i] = (nsp_thread_jobs == NULL || id != M->R[i]) ? NULL
	: g_hash_table_lookup(nsp_thread_jobs,GINT_TO_POINTER(id));
      if ( jobs[i] == NULL )
	{
	  Scierror("Error: %s: %g is not a running thread_eval identifier\n",NspFname(stack),M->R[i]);
	  g_free(jobs);
	  return NULL;
	}
    }
  return jobs;
}

/* waits until one of the n jobs is done. Must be called with
 * nsp_thread_lock held; returns with the lock held.
 */

static nsp_thread_job *nsp_thread_wait(nsp_thread_job **jobs,int n)
{
  int i;
  int main_thread = ( g_thread_self() == nsp_interp_main_thread() );
  while (1)
    {
      for ( i = 0 ; i < n ; i++)
	if ( jobs[i]->done ) return jobs[i];
      if ( main_thread )
	{
	  /* the threads can send calls to the main thread
	   * (see nsp_executed_in_main_thread): the main
	   * loop must run while we are waiting.
	   */
	  g_mutex_unlock(&nsp_thread_lock);
	  g_main_context_iteration(NULL,TRUE);
	  g_mutex_lock(&nsp_thread_lock);
	}
      else
	{
	  g_cond_wait(&nsp_thread_cond,&nsp_thread_lock);
	}
    }
}

/* joins a finished job (already removed from the table),
 * returns [H, ok, err, out] at position first of stack and frees job.
 */

static int nsp_thread_finish(Stack stack,int first,int lhs,nsp_thread_job *job)
{
  NspObject *H, *Err, *Out;
  int ok = ( job->rep >= 0 );
  lhs = Max(lhs,1);
  pthread_join(job->thread,NULL);
  H = (job->vars != NULL) ? NSP_OBJECT(job->vars) : NSP_OBJECT(nsp_hash_create(NVOID,1));
  Err = (job->err != NULL) ? NSP_OBJECT(job->err) : NSP_OBJECT(nsp_smatrix_create(NVOID,0,0,NULL,0));
  Out = (job->out != NULL) ? NSP_OBJECT(job->out) : NSP_OBJECT(nsp_smatrix_create(NVOID,0,0,NULL,0));
  free(job);
  if ( lhs >= first ) MoveObj(stack,first,H); else nsp_object_destroy(&H);
  if ( lhs >= first+1 ) nsp_move_boolean(stack,first+1, ok);
  if ( lhs >= first+2 ) MoveObj(stack,first+2,Err); else nsp_object_destroy(&Err);
  if ( lhs >= first+3 ) MoveObj(stack,first+3,Out); else nsp_object_destroy(&Out);
  return lhs;
}

/* waits for one of the jobs given at position 1, joins it and
 * returns its results at position first.
 */

static int nsp_thread_wait_and_join(Stack stack,int first,int lhs)
{
  nsp_thread_job **jobs, *job;
  int i, n;
  g_mutex_lock(&nsp_thread_lock);
  if ((jobs = nsp_thread_lookup(stack,1,&n)) == NULL) goto fail;
  if ( n == 0 )
    {
      Scierror("Error: %s: no thread identifier given\n",NspFname(stack));
      goto fail;
    }
  for ( i = 0 ; i < n ; i++)
    if ( jobs[i]->detached )
      {
	Scierror("Error: %s: thread %d is detached: it cannot be joined\n",NspFname(stack),jobs[i]->id);
	goto fail;
      }
  for ( i = 0 ; i < n ; i++)
    if ( jobs[i]->claimed )
      {
	Scierror("Error: %s: thread %d is already waited for\n",NspFname(stack),jobs[i]->id);
	goto fail;
      }
  for ( i = 0 ; i < n ; i++) jobs[i]->claimed = 1;
  job = nsp_thread_wait(jobs,n);
  for ( i = 0 ; i < n ; i++) jobs[i]->claimed = 0;
  g_hash_table_remove(nsp_thread_jobs,GINT_TO_POINTER(job->id));
  g_mutex_unlock(&nsp_thread_lock);
  g_free(jobs);
  if ( first == 2 && nsp_move_double(stack,1,(double) job->id) == FAIL) return RET_BUG;
  return nsp_thread_finish(stack,first,lhs,job);
 fail:
  g_mutex_unlock(&nsp_thread_lock);
  g_free(jobs);
  return RET_BUG;
}

/*
 * [H, ok, err, out] = thread_join(id)
 */

int int_thread_join(Stack stack, int rhs, int opt, int lhs)
{
  int id;
  CheckRhs(1,1);
  CheckLhs(0,4);
  if ( GetScalarInt(stack,1,&id) == FAIL) return RET_BUG;
  return nsp_thread_wait_and_join(stack,1,lhs);
}

/*
 * [id, H, ok, err, out] = thread_wait_any(ids)
 */

int int_thread_wait_any(Stack stack, int rhs, int opt, int lhs)
{
  CheckRhs(1,1);
  CheckLhs(0,5);
  return nsp_thread_wait_and_join(stack,2,lhs);
}

/*
 * b = thread_done(ids)
 */

int int_thread_done(Stack stack, int rhs, int opt, int lhs)
{
  nsp_thread_job **jobs;
  NspMatrix *M;
  NspBMatrix *B;
  int i, n;
  CheckRhs(1,1);
  CheckLhs(0,1);
  if ((M = GetRealMat(stack,1)) == NULLMAT) return RET_BUG;
  if ((B = nsp_bmatrix_create(NVOID,M->m,M->n)) == NULLBMAT) return RET_BUG;
  g_mutex_lock(&nsp_thread_lock);
  if ((jobs = nsp_thread_lookup(stack,1,&n)) == NULL)
    {
      g_mutex_unlock(&nsp_thread_lock);
      nsp_bmatrix_destroy(B);
      return RET_BUG;
    }
  for ( i = 0 ; i < n ; i++) B->B[i] = jobs[i]->done;
  g_mutex_unlock(&nsp_thread_lock);
  g_free(jobs);
  MoveObj(stack,1,NSP_OBJECT(B));
  return 1;
}

/*
 * thread_cancel(ids)
 */

int int_thread_cancel(Stack stack, int rhs, int opt, int lhs)
{
  nsp_thread_job **jobs;
  int i, n;
  CheckRhs(1,1);
  CheckLhs(0,1);
  g_mutex_lock(&nsp_thread_lock);
  if ((jobs = nsp_thread_lookup(stack,1,&n)) == NULL)
    {
      g_mutex_unlock(&nsp_thread_lock);
      return RET_BUG;
    }
  for ( i = 0 ; i < n ; i++)
    {
      jobs[i]->cancel = 1;
      if ( jobs[i]->val != NULL ) g_atomic_int_set(&jobs[i]->val->interrupt,1);
    }
  g_mutex_unlock(&nsp_thread_lock);
  g_free(jobs);
  return 0;
}

/*
 * [ids, state, detached] = thread_list()
 */

static gint nsp_thread_cmp_id(gconstpointer a, gconstpointer b)
{
  return GPOINTER_TO_INT(a) - GPOINTER_TO_INT(b);
}

int int_thread_list(Stack stack, int rhs, int opt, int lhs)
{
  NspMatrix *Ids = NULL;
  NspSMatrix *State = NULL;
  NspBMatrix *Det = NULL;
  GList *keys, *l;
  int n = 0, i = 0;
  CheckRhs(0,0);
  CheckLhs(0,3);
  g_mutex_lock(&nsp_thread_lock);
  keys = ( nsp_thread_jobs == NULL ) ? NULL : g_hash_table_get_keys(nsp_thread_jobs);
  keys = g_list_sort(keys,nsp_thread_cmp_id);
  n = g_list_length(keys);
  if ((Ids = nsp_matrix_create(NVOID,'r',n,1)) == NULLMAT) goto fail;
  if ((State = nsp_smatrix_create_with_length(NVOID,n,1,-1)) == NULLSMAT) goto fail;
  if ((Det = nsp_bmatrix_create(NVOID,n,1)) == NULLBMAT) goto fail;
  for ( l = keys ; l != NULL ; l = l->next, i++)
    {
      nsp_thread_job *job = g_hash_table_lookup(nsp_thread_jobs,l->data);
      const char *st = job->done ? "done" : ( job->cancel ? "cancelling" : "running" );
      Ids->R[i] = GPOINTER_TO_INT(l->data);
      if ((State->S[i] = nsp_string_copy(st)) == NULL) goto fail;
      Det->B[i] = job->detached;
    }
  g_mutex_unlock(&nsp_thread_lock);
  g_list_free(keys);
  MoveObj(stack,1,NSP_OBJECT(Ids));
  if ( lhs >= 2 ) MoveObj(stack,2,NSP_OBJECT(State)); else nsp_smatrix_destroy(State);
  if ( lhs >= 3 ) MoveObj(stack,3,NSP_OBJECT(Det)); else nsp_bmatrix_destroy(Det);
  return Max(lhs,1);
 fail:
  g_mutex_unlock(&nsp_thread_lock);
  g_list_free(keys);
  if ( Ids != NULL ) nsp_matrix_destroy(Ids);
  if ( State != NULL ) nsp_smatrix_destroy(State);
  if ( Det != NULL ) nsp_bmatrix_destroy(Det);
  return RET_BUG;
}

/*
 * n = nsp_ncpus(): number of processors available to the process
 */

int int_nsp_ncpus(Stack stack, int rhs, int opt, int lhs)
{
  CheckRhs(0,0);
  CheckLhs(0,1);
  if ( nsp_move_double(stack,1,(double) g_get_num_processors()) == FAIL) return RET_BUG;
  return 1;
}
