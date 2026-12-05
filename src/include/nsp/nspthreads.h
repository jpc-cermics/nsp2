#ifndef NSP_INC_NSPTHREADS
#define NSP_INC_NSPTHREADS

#include <gtk/gtk.h>
#include <nsp/nsp.h>
#include <nsp/interf.h>

/* utilities to send the execution of interfaces, methods and
 * attributes to the gtk main thread when they are called by an
 * interpreter running in a secondary thread (see thread_eval).
 */

typedef void (nsp_main_thread_func)(void *data);

/* should be moved in config.h */
#if 0
#define NSP_WITH_MAIN_GTK_THREAD 
#endif

#ifdef NSP_WITH_MAIN_GTK_THREAD
extern GThread *thread1,*thread2,*thmain;
#endif 

extern int nsp_check_threads(const char *str);
extern int nsp_in_main_thread(void);
extern void nsp_executed_in_main_thread(nsp_main_thread_func *f, void *data);
extern GThread *nsp_gtk_main_thread(void);
extern int nsp_interface_executed_in_main_thread(int i, function f,Stack *stack, 
						 int rhs, int opt, int lhs);
extern int nsp_new_interp(GThread *thread,int argc,char **argv);
extern void nsp_free_interp(void);
extern GThread *nsp_interp_main_thread(void);

extern int nsp_method_executed_in_main_thread(NspObject *Ob, nsp_method f,
					      Stack *stack, int rhs, int opt, int lhs);
extern int nsp_num_interface_executed_in_main_thread(int (*f)(int num,Stack stack,int rhs,int opt,int lhs),
						     int num, Stack *stack, int rhs, int opt, int lhs);

#endif 




