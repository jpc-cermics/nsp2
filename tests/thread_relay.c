/* Nsp
 * Copyright (C) 2026 Jean-Philippe Chancelier Enpc/Cermics
 *
 * This program is free software; you can redistribute it and/or modify
 * it under the terms of the GNU General Public License as published by
 * the Free Software Foundation; either version 2 of the License, or
 * (at your option) any later version.
 *
 * Interfaces used by thread_relay.tst to test the execution of an
 * interface in the main thread on behalf of an interpreter running
 * in a secondary thread (see thread_eval and src/gtksci/threads.c).
 */

#include <stdio.h>
#include <nsp/nsp.h>
#include <nsp/objects.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* executed in the main thread on behalf of the calling interpreter */

static int int_relay_inner(Stack stack, int rhs, int opt, int lhs)
{
  double x;
  int in_main = (g_thread_self() == nsp_interp_main_thread());
  if ( GetScalarDouble(stack,1,&x) == FAIL) return RET_BUG;
  Sciprintf("relay: in_main=%d interp=%d\n",in_main,nsp_interp_get_id());
  if ( x < 0 )
    {
      Scierror("Error: relay error requested\n");
      return RET_BUG;
    }
  if ( nsp_move_boolean(stack,1,in_main) == FAIL) return RET_BUG;
  if ( lhs >= 2 && nsp_move_double(stack,2,(double) nsp_interp_get_id()) == FAIL)
    return RET_BUG;
  return Max(lhs,1);
}

/* [in_main, id] = relay_test(x): in_main is %t if the call was executed
 * in the main thread, id is the interpreter used during the call.
 * An error is raised when x < 0.
 */

int int_relay_test(Stack stack, int rhs, int opt, int lhs)
{
  CheckRhs(1,1);
  CheckLhs(0,2);
  return nsp_interface_executed_in_main_thread(0,int_relay_inner,&stack,rhs,opt,lhs);
}

/* id = interp_id(): interpreter used by the calling thread */

int int_interp_id(Stack stack, int rhs, int opt, int lhs)
{
  CheckRhs(0,0);
  CheckLhs(0,1);
  if ( nsp_move_double(stack,1,(double) nsp_interp_get_id()) == FAIL) return RET_BUG;
  return 1;
}

/* c_sleep(ms): a C function which does not return for ms milliseconds
 * (used to check that the main loop runs while a thread is busy in C code).
 */

int int_c_sleep(Stack stack, int rhs, int opt, int lhs)
{
  int ms;
  CheckRhs(1,1);
  CheckLhs(0,1);
  if ( GetScalarInt(stack,1,&ms) == FAIL) return RET_BUG;
  g_usleep(((gulong) ms)*1000);
  return 0;
}

static OpTab libthread_relay_func[]={
  {"relay_test",int_relay_test},
  {"interp_id",int_interp_id},
  {"c_sleep",int_c_sleep},
  {(char *) 0, NULL}
};

int libthread_relay_Interf(int i, Stack stack, int rhs, int opt, int lhs)
{
  return (*(libthread_relay_func[i].fonc))(stack,rhs,opt,lhs);
}

void libthread_relay_Interf_Info(int i, char **fname, function (**f))
{
  *fname = libthread_relay_func[i].name;
  *f = libthread_relay_func[i].fonc;
}
