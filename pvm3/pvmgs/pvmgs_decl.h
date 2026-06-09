
/* Id: pvmgs_decl.h,v 1.1.1.1 2004/04/26 15:36:58 stochopt Exp $ */

/*
 *         PVM version 3.4:  Parallel Virtual Machine System
 *               University of Tennessee, Knoxville TN.
 *           Oak Ridge National Laboratory, Oak Ridge TN.
 *                   Emory University, Atlanta GA.
 *      Authors:  J. J. Dongarra, G. E. Fagg, M. Fischer
 *          G. A. Geist, J. A. Kohl, R. J. Manchek, P. Mucci,
 *         P. M. Papadopoulos, S. L. Scott, and V. S. Sunderam
 *                   (C) 1997 All Rights Reserved
 *
 *                              NOTICE
 *
 * Permission to use, copy, modify, and distribute this software and
 * its documentation for any purpose and without fee is hereby granted
 * provided that the above copyright notice appear in all copies and
 * that both the copyright notice and this permission notice appear in
 * supporting documentation.
 *
 * Neither the Institutions (Emory University, Oak Ridge National
 * Laboratory, and University of Tennessee) nor the Authors make any
 * representations about the suitability of this software for any
 * purpose.  This software is provided ``as is'' without express or
 * implied warranty.
 *
 * PVM version 3 was funded in part by the U.S. Department of Energy,
 * the National Science Foundation and the State of Tennessee.
 */

int gs_init (GROUP_LIST_PTR hash_list, int *ngroups);
int gs_hash_init(GROUP_LIST_PTR hash_list);
int gs_sgroup_init();
GROUP_STRUCT_PTR gs_struct_init(char *groupname);
int gs_struct_destroy(GROUP_STRUCT_PTR group);
GROUP_LIST_PTR gs_hash_name(char *name, GROUP_LIST_PTR hash_list, int *ngroups, int create);
GROUP_LIST_PTR gs_list_insert(GROUP_STRUCT_PTR group, GROUP_LIST_PTR prev, GROUP_LIST_PTR current);
GROUP_STRUCT_PTR gs_group(char *groupname, GROUP_LIST_PTR hash_list, int *ngroups, int create);
int gs_delete_group(char *groupname, GROUP_LIST_PTR hash_list, int *ngroups);
int gs_handle(GROUP_LIST_PTR hash_list,  int *ngroups, int *gstid);
int gs_pstate( char *name, GROUP_LIST_PTR hash_list, int *ngroups);
int gs_join( char *gname, int tid, GROUP_LIST_PTR hash_list, int *ngroups);
int gs_leave(char *gname, int tid, GROUP_LIST_PTR hash_list, int *ngroups);
int gs_barrier(char *gname, int msgtag, int cnt, int tid, GROUP_LIST_PTR hash_list, int *ngroups);
int gs_deadtid(int tid, GROUP_LIST_PTR hash_list, int *ngroups);
int gs_tidlist(char *gname, int holes_not_allowed, GROUP_LIST_PTR hash_list, int *ngroups,int *gstate);
int gs_gsize(char *gname, GROUP_LIST_PTR hash_list, int *ngroups, int *gstate);
int gs_gettid(char *gname, int inst, GROUP_LIST_PTR hash_list, int *ngroups,int  *gstate);
int gs_pstate( char *name, GROUP_LIST_PTR hash_list, int *ngroups);
int gs_ls( GROUP_LIST_PTR hash_list, int *ngroups);
int gs_uniquename();
int gs_static(char *gname, int size, int tid, GROUP_LIST_PTR hash_list, int *ngroups);
int gs_pkstaticinfo(GROUP_STRUCT_PTR group);
int gs_newstaticcache(int tid, char *groupname, GROUP_LIST_PTR hash_list, int *ngroups, char *caller);
int *gs_realloc_int_array(int nelems, int *maxelems, int *array, int inc, int init, char *caller);
int gs_binsearch( int *array, int  nitems, int target, int (*mapfunc)(int));
int gs_newhost(GROUP_STRUCT_PTR group, int index);
int gs_delhost(GROUP_STRUCT_PTR group, int index);
int gs_host_char(char *gname, GROUP_LIST_PTR hash_list, int *ngroups, int hosttid, int *pcoord, int *nmem_onhost,
		  int *nhosts, int *gstate);
int gs_host_all(char *gname, GROUP_LIST_PTR hash_list, int *ngroups, int **pcoordv, int **nmem_onhostv, int *nhosts,
		int *gstate);
int gs_retint(int arg);
int gs_tidtohost(int tid);
int gs_hash_clear(GROUP_LIST_PTR hash_list, int *ngroups, int size);

