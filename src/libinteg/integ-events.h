#ifndef NSP_INC_INTEG_EVENTS
#define NSP_INC_INTEG_EVENTS

extern int int_ode_events(Stack stack, int dae, NspObject *f, NspObject *jac, NspObject *g,
			  NspObject *args, NspMatrix *y0, double t0, NspMatrix *time,
			  double rtol, NspMatrix *Matol, int task, Boolean warn, int lhs,
			  NspHash *odeoptions, int ng);

#endif
