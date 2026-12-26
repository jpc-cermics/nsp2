/* 
 * Maxplus interface 
 * Copyright (C) 2005-2019 Gaubert, Quadrat, Chancelier Inria/Enpc 
 *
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

#include <math.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <nsp/nsp.h>
#include <nsp/object.h> 
#include <nsp/matrix.h> 
#include <nsp/bmatrix.h> 
#include <nsp/smatrix.h> 
#include <nsp/imatrix.h> 
#include <nsp/sprowmatrix.h> 
#include <nsp/spcolmatrix.h> 
#include <nsp/matint.h> 
#include <nsp/interf.h>

#include "maxplus.h"

/* check the description of a graph: nnodes must be positive and ij must be 
 * a 2 x narcs matrix of node numbers in [1,nnodes]. To be called before
 * converting ij to int.
 */

static int check_graph(Stack stack,const NspMatrix *Ij,int narcs,int nnodes)
{
  int i;
  if ( nnodes < 1 )
    {
      Scierror("%s: number of nodes must be a positive integer\n",NspFname(stack));
      return FAIL;
    }
  if ( Ij->mn != 2*narcs || ( Ij->mn != 0 && Ij->m != 2 ))
    {
      Scierror("%s: first argument should be a 2x%d matrix, one column per weight\n",
	       NspFname(stack),narcs);
      return FAIL;
    }
  for( i=0 ; i < Ij->mn ; i++)
    {
      double node = Ij->R[i];
      if ( !(node >= 1 && node <= nnodes && node == floor(node)) )
	{
	  Scierror("%s: node numbers should be integers in [1,%d]\n",NspFname(stack),nnodes);
	  return FAIL;
	}
    }
  return OK;
}

static int int_maxp_howard(Stack stack, int rhs, int opt, int lhs)
{ 
  NspMatrix *Ij,*a,*Chi,*V,*Pi,*NIterations,*NComponents;
  int i,nnodes,ncolumns=1,verbosemode=0,errorflag;
  int *ij=NULL;

  CheckRhs(3,3);
  CheckLhs(5,5);

  if ((Ij = GetRealMatCopy(stack,1)) == NULLMAT)  return RET_BUG;
  if ((a = GetRealMatCopy(stack,2)) == NULLMAT)  return RET_BUG;
  if ( GetScalarInt(stack,3,&nnodes) == FAIL) return RET_BUG;
  if ( check_graph(stack,Ij,a->mn,nnodes) == FAIL) return RET_BUG;
  if ((Ij = Mat2int(Ij))  == NULLMAT)  return RET_BUG;
  ij = (int *) Ij->R;
  /* in Howard... matrices are numbered starting from zero */
  for( i=0 ; i < Ij->mn ; i++) ij[i]--;
  if ((Chi = nsp_matrix_create(NVOID,'r',nnodes,ncolumns)) == NULLMAT) return RET_BUG;
  if ((V = nsp_matrix_create(NVOID,'r',nnodes,ncolumns)) == NULLMAT) return RET_BUG;
  if ((Pi = nsp_matrix_create(NVOID,'r',nnodes,ncolumns)) == NULLMAT) return RET_BUG;
  if ((NIterations = nsp_matrix_create(NVOID,'r',ncolumns,ncolumns)) == NULLMAT) return RET_BUG;
  if ((NComponents = nsp_matrix_create(NVOID,'r',ncolumns,ncolumns)) == NULLMAT) return RET_BUG;
  /* these three matrices are used as int * */
  Pi->convert = 'i'; NIterations->convert = 'i' ; NComponents->convert = 'i';

  errorflag =Howard(ij,a->R,nnodes,a->mn,Chi->R,V->R,(int *) Pi->R,
		    (int *) NIterations->R,(int *) NComponents->R,verbosemode);
  switch (errorflag)
    {
    case 1:
      Scierror("%s: input matrix has one empty row\n",NspFname(stack));
      return RET_BUG;
    case 3:
      Scierror("%s: number of nodes must be a positive integer\n",NspFname(stack));
      return RET_BUG;
    case 4:
      Scierror("%s: number of arcs must be a positive integer\n",NspFname(stack));
      return RET_BUG;
    case 5:
      Scierror("%s: maximal number of iterations is reached\n",NspFname(stack));
      return RET_BUG;
    }

  NthObj(4) = NSP_OBJECT(Chi) ;  
  NthObj(5) = NSP_OBJECT(V) ;  
  NthObj(6) = NSP_OBJECT(Pi) ; 
  NthObj(7) = NSP_OBJECT(NComponents) ; 
  NthObj(8) = NSP_OBJECT(NIterations) ; 

  for ( i = 0 ; i < lhs ; i++) NthObj(4+i)->ret_pos = i+1;
  return lhs;
}

/* HOWARD ALGORITHM FOR DETERMINISTIC SEMI MARKOV PROCESSES */

static int int_maxp_semi_howard(Stack stack, int rhs, int opt, int lhs)
{ 
  NspMatrix *Ij,*a,*Chi,*V,*Pi,*NIterations,*NComponents,*T;
  int *ij=NULL,i,nnodes,ncolumns=1,verbosemode=0,errorflag;
  CheckRhs(4,4);
  CheckLhs(5,5);

  if ((Ij = GetRealMatCopy(stack,1)) == NULLMAT)  return RET_BUG;
  if ((a = GetRealMatCopy(stack,2)) == NULLMAT)  return RET_BUG;
  if ( GetScalarInt(stack,3,&nnodes) == FAIL) return RET_BUG;
  if ((T = GetRealMatCopy(stack,4)) == NULLMAT)  return RET_BUG;
  if ( T->mn != a->mn )
    {
      Scierror("%s: second and fourth arguments should have the same size\n",NspFname(stack));
      return RET_BUG;
    }
  if ( check_graph(stack,Ij,a->mn,nnodes) == FAIL) return RET_BUG;
  if ((Ij = Mat2int(Ij))  == NULLMAT)  return RET_BUG;
  ij = (int *) Ij->R;
  /* in Howard... matrices are numbered starting from zero */
  for( i=0 ; i < Ij->mn ; i++) ij[i]--;

  if ((Chi = nsp_matrix_create(NVOID,'r',nnodes,ncolumns)) == NULLMAT) return RET_BUG;
  if ((V = nsp_matrix_create(NVOID,'r',nnodes,ncolumns)) == NULLMAT) return RET_BUG;
  if ((Pi = nsp_matrix_create(NVOID,'r',nnodes,ncolumns)) == NULLMAT) return RET_BUG;
  if ((NIterations = nsp_matrix_create(NVOID,'r',ncolumns,ncolumns)) == NULLMAT) return RET_BUG;
  if ((NComponents = nsp_matrix_create(NVOID,'r',ncolumns,ncolumns)) == NULLMAT) return RET_BUG;
  /* these three matrices are used as int * */
  Pi->convert = 'i'; NIterations->convert = 'i' ; NComponents->convert = 'i';

  errorflag =Semi_Howard(ij,a->R,T->R,nnodes,a->mn,Chi->R,V->R,(int *) Pi->R,
			 (int *) NIterations->R,(int *) NComponents->R,verbosemode);
  switch (errorflag)
    {
    case 1:
      Scierror("%s: input matrix has one empty row\n",NspFname(stack));
      return RET_BUG;
    case 2: 
      Scierror("%s: weight matrix has a circuit with non positive weight\n",NspFname(stack));
      return RET_BUG;
    case 3:
      Scierror("%s: number of nodes must be a positive integer\n",NspFname(stack));
      return RET_BUG;
    case 4:
      Scierror("%s: number of arcs must be a positive integer\n",NspFname(stack));
      return RET_BUG;
    case 5:
      Scierror("%s: maximal number of iterations is reached\n",NspFname(stack));
      return RET_BUG;
    }

  NthObj(5) = NSP_OBJECT(Chi) ;  
  NthObj(6) = NSP_OBJECT(V) ;  
  NthObj(7) = NSP_OBJECT(Pi) ; 
  NthObj(8) = NSP_OBJECT(NComponents) ; 
  NthObj(9) = NSP_OBJECT(NIterations) ; 

  for ( i = 0 ; i < lhs ; i++) NthObj(5+i)->ret_pos = i+1;
  return lhs;

}


/*
 * version for a standard Matrix 
 */

static int int_maxp_karp(Stack stack, int rhs, int opt, int lhs)
{ 
  NspMatrix *A;
  double res;
  int entry=1;
  CheckRhs(1,2);
  CheckLhs(1,1);
  if ((A = GetRealMat(stack,1)) == NULLMAT)  return RET_BUG;
  if ( rhs == 2 ) 
    {
      if ( GetScalarInt(stack,2,&entry) == FAIL) return RET_BUG;
    }
  if ( maxplus_matrix_karp(A,entry-1,&res) == FAIL)
    {
      return RET_BUG;
    }
  if ( nsp_move_double(stack,1,res )== FAIL) return RET_BUG;
  return 1;
}

/*
 * version for a sparse Matrix 
 */

static int int_maxp_sp_karp(Stack stack, int rhs, int opt, int lhs)
{ 
  NspSpRowMatrix *A;
  double res;
  int entry=1;
  CheckRhs(1,2);
  CheckLhs(1,1);
  if ((A = GetRealSpRow(stack,1)) == NULL)  return RET_BUG;
  if ( rhs == 2 ) 
    {
      if ( GetScalarInt(stack,2,&entry) == FAIL) return RET_BUG;
    }
  if ( maxplus_spmatrix_karp(A,entry-1,&res) == FAIL) return RET_BUG;
  if ( nsp_move_double(stack,1,res )== FAIL) return RET_BUG;
  return 1;
}


static int int_maxp_sparse2full(Stack stack, int rhs, int opt, int lhs)
{ 
  NspMatrix *Ij,*a,*Res;
  int *ij=NULL,I, nnodes,narcs;
  CheckRhs(3,3);
  CheckLhs(1,1);

  if ((Ij = GetRealMatCopy(stack,1)) == NULLMAT)  return RET_BUG;
  if ((a = GetRealMatCopy(stack,2)) == NULLMAT)  return RET_BUG;
  if ( GetScalarInt(stack,3,&nnodes) == FAIL) return RET_BUG;
  narcs=a->mn;
  if ( check_graph(stack,Ij,narcs,nnodes) == FAIL) return RET_BUG;
  if ((Ij = Mat2int(Ij))  == NULLMAT)  return RET_BUG;
  ij = (int *) Ij->R;
  if ((Res = nsp_matrix_create(NVOID,'r',nnodes,nnodes)) == NULLMAT) return RET_BUG;
  for (I=0; I< Res->mn; I++ ) Res->R[I] = -HUGE_VAL;
  for (I=0; I< narcs; I++)
    {
       Res->R[(ij[2*I]-1)+ (ij[2*I+1]-1)*nnodes]=a->R[I];
    }
  MoveObj(stack,1,(NspObject *) Res);
  return 1;
}


static int int_maxp_in_span(Stack stack, int rhs, int opt, int lhs)
{ 
  int is ; 
  double precision ;
  NspMatrix *A,*B;
  CheckRhs(3,3);
  CheckLhs(1,1);
  if ((A = GetRealMatCopy(stack,1)) == NULLMAT)  return RET_BUG;
  if ((B = GetRealMatCopy(stack,2)) == NULLMAT)  return RET_BUG;
  if ( GetScalarDouble(stack,3,&precision)  == FAIL)  return RET_BUG;
  if ( B->mn != A->m )
    {
      Scierror("%s: second argument should be a vector of size %d\n",NspFname(stack),A->m);
      return RET_BUG;
    }
  is =in_span(A->R,A->m,A->n,B->R,precision);
  if ( nsp_move_double(stack,1,(double)is) == FAIL) return RET_BUG;
  return 1;
}


static int int_maxp_weakbasis(Stack stack, int rhs, int opt, int lhs)
{ 
  int q,i;
  double *S;
  double precision; 

  NspMatrix *A,*Res;
  CheckRhs(2,2);
  CheckLhs(1,1);

  if ((A = GetRealMatCopy(stack,1)) == NULLMAT)  return RET_BUG;
  if ((GetScalarDouble(stack,2,&precision)) == FAIL)  return RET_BUG;
  if ( A->m < 1 || A->n < 1 )
    {
      Scierror("%s: first argument should be a non empty matrix\n",NspFname(stack));
      return RET_BUG;
    }
  weakbasis(A->R,A->m,A->n,&S,&q,precision);
  if ((Res = nsp_matrix_create(NVOID,'r',A->m,q)) == NULLMAT) return RET_BUG;
  for (i=0; i< Res->mn; i++) Res->R[i]= S[i];
  MoveObj(stack,1,(NspObject *) Res);
  free(S);
  return 1;
}


static int int_maxp_weakbasis2(Stack stack, int rhs, int opt, int lhs)
{ 
  int q,i;
  double *S;
  double precision; 

  NspMatrix *A,*Res;
  CheckRhs(2,2);
  CheckLhs(1,1);

  if ((A = GetRealMatCopy(stack,1)) == NULLMAT)  return RET_BUG;
  if ((GetScalarDouble(stack,2,&precision)) == FAIL)  return RET_BUG;
  if ( A->m < 1 || A->n < 1 )
    {
      Scierror("%s: first argument should be a non empty matrix\n",NspFname(stack));
      return RET_BUG;
    }
  weakbasis2(A->R,A->m,A->n,&S,&q,precision);

  if ((Res = nsp_matrix_create(NVOID,'r',A->m,q)) == NULLMAT) return RET_BUG;
  for (i=0; i< Res->mn; i++) Res->R[i]= S[i];
  MoveObj(stack,1,(NspObject *) Res);
  free(S);
  return 1;
}



static int int_maxp_include_span(Stack stack, int rhs, int opt, int lhs)
{ 
  int is ; 
  double precision ;
  NspMatrix *A,*B;
  CheckRhs(3,3);
  CheckLhs(1,1);
  if ((A = GetRealMatCopy(stack,1)) == NULLMAT)  return RET_BUG;
  if ((B = GetRealMatCopy(stack,2)) == NULLMAT)  return RET_BUG;
  if ((GetScalarDouble(stack,3,&precision)) == FAIL)  return RET_BUG;
  CheckDimProp(NspFname(stack),1,2, A->m != B->m );
  is =include_span(A->R,A->m,A->n,B->R,B->n,precision);
  if ( nsp_move_double(stack,1,(double)is) == FAIL) return RET_BUG;
  return 1;
}


static int int_maxp_product(Stack stack, int rhs, int opt, int lhs)
{ 
  NspMatrix *A,*B,*Res;
  CheckRhs(2,2);
  CheckLhs(1,1);
  if ((A = GetRealMatCopy(stack,1)) == NULLMAT)  return RET_BUG;
  if ((B = GetRealMatCopy(stack,2)) == NULLMAT)  return RET_BUG;
  CheckDimProp(NspFname(stack),1,2, A->n != B->m );
  if ((Res = nsp_matrix_create(NVOID,'r',A->m,B->n)) == NULLMAT) return RET_BUG;
  product(A->R,A->m,A->n,B->R,B->n,Res->R);
  MoveObj(stack,1,(NspObject *) Res);
  return 1;
}



static int int_maxp_rowbasis(Stack stack, int rhs, int opt, int lhs)
{ 
  int q,i;
  double *U = NULL; /* not set when there is no generator */
  double precision; 
  NspMatrix *A,*B,*Res;

  CheckRhs(3,3);
  CheckLhs(1,1);

  if ((A = GetRealMatCopy(stack,1)) == NULLMAT)  return RET_BUG;
  if ((B = GetRealMatCopy(stack,2)) == NULLMAT)  return RET_BUG;
  if ((GetScalarDouble(stack,3,&precision)) == FAIL)  return RET_BUG;
  if ( A->mn != B->mn )
    {
      Scierror("%s: first and second arguments should have the same size\n",NspFname(stack));
      return RET_BUG;
    }

  rowbasis(A->R,A->mn,B->R,&U,&q,precision);
  if ((Res = nsp_matrix_create(NVOID,'r',A->mn,q)) == NULLMAT) return RET_BUG;
  for (i=0; i < Res->mn; i++) Res->R[i]= U[i];
  MoveObj(stack,1,(NspObject *) Res);
  free(U);
  return 1;
}



static int int_maxp_solve2(Stack stack, int rhs, int opt, int lhs)
{ 
  int q,i;
  double *S = NULL; /* not set when there is no solution */
  double precision; 

  NspMatrix *A,*B,*Res;
  CheckRhs(3,3);
  CheckLhs(1,1);

  if ((A = GetRealMatCopy(stack,1)) == NULLMAT)  return RET_BUG;
  if ((B = GetRealMatCopy(stack,2)) == NULLMAT)  return RET_BUG;
  if ((GetScalarDouble(stack,3,&precision)) == FAIL)  return RET_BUG;
  CheckSameDims(NspFname(stack),1,2,A,B);
  if ( A->mn == 0 )
    {
      Scierror("%s: first argument should be a non empty matrix\n",NspFname(stack));
      return RET_BUG;
    }

  q=maxp_solve2(A->R,A->m,A->n,B->R,&S,precision);
  if ((Res = nsp_matrix_create(NVOID,'r',A->n,q)) == NULLMAT) return RET_BUG;
  for (i=0; i< Res->mn; i++) Res->R[i]= S[i];
  MoveObj(stack,1,(NspObject *) Res);
  free(S);
  return 1;
}



static int int_maxp_solve3(Stack stack, int rhs, int opt, int lhs)
{ 
  int q,i;
  double *S = NULL; /* not set when there is no solution */
  double precision; 

  NspMatrix *A,*B, *Res;
  CheckRhs(3,3);
  CheckLhs(1,1);

  if ((A = GetRealMatCopy(stack,1)) == NULLMAT)  return RET_BUG;
  if ((B = GetRealMatCopy(stack,2)) == NULLMAT)  return RET_BUG;
  if ((GetScalarDouble(stack,3,&precision)) == FAIL)  return RET_BUG;
  CheckSameDims(NspFname(stack),1,2,A,B);
  if ( A->mn == 0 )
    {
      Scierror("%s: first argument should be a non empty matrix\n",NspFname(stack));
      return RET_BUG;
    }

  q=maxp_solve3(A->R,A->m,A->n,B->R,&S,precision);
  if ((Res = nsp_matrix_create(NVOID,'r',A->n,q)) == NULLMAT) return RET_BUG;
  for (i=0; i< Res->mn; i++) Res->R[i]= S[i];
  MoveObj(stack,1,(NspObject *) Res);
  free(S);
  return 1;
}



static int int_maxp_star(Stack stack, int rhs, int opt, int lhs)
{ 
  NspMatrix *A,*Res;
  CheckRhs(1,1);
  CheckLhs(1,1);
  if ((A = GetRealMatCopy(stack,1)) == NULLMAT)  return RET_BUG;
  CheckSquare(NspFname(stack),1,A);
  if ((Res = nsp_matrix_create(NVOID,'r',A->m,A->n)) == NULLMAT) return RET_BUG;
  matrix_star(A->R,A->m,Res->R);
  MoveObj(stack,1,(NspObject *) Res);
  return 1;
}


static int int_maxp_plus(Stack stack, int rhs, int opt, int lhs)
{ 
  NspMatrix *A,*Res;
  CheckRhs(1,1);
  CheckLhs(1,1);
  if ((A = GetRealMatCopy(stack,1)) == NULLMAT)  return RET_BUG;
  CheckSquare(NspFname(stack),1,A);
  if ((Res = nsp_matrix_create(NVOID,'r',A->m,A->n)) == NULLMAT) return RET_BUG;
  matrix_plus(A->R,A->m,Res->R);
  MoveObj(stack,1,(NspObject *) Res);
  return 1;
}



static int int_maxp_ford_bellman(Stack stack, int rhs, int opt, int lhs)
{ 
  NspMatrix *Ij,*a,*A,*Pi,*B;
  int i,nnodes,ncolumns=1,errorflag, *ij=NULL, *pi=NULL,entry=0;

  CheckRhs(4,4);
  CheckLhs(1,3);

  if ((Ij = GetRealMatCopy(stack,1)) == NULLMAT)  return RET_BUG;
  if ((a = GetRealMatCopy(stack,2)) == NULLMAT)  return RET_BUG;
  if ( GetScalarInt(stack,3,&nnodes) == FAIL) return RET_BUG;
  if ( GetScalarInt(stack,4,&entry) == FAIL) return RET_BUG;

  if ( check_graph(stack,Ij,a->mn,nnodes) == FAIL) return RET_BUG;
  if ((Ij = Mat2int(Ij))  == NULLMAT)  return RET_BUG;
  ij = (int *) Ij->R;
  /* in Howard... matrices are numbered starting from zero */
  for( i=0 ; i < Ij->mn ; i++) ij[i]--;

  if ((A = nsp_matrix_create(NVOID,'r',nnodes,ncolumns)) == NULLMAT) return RET_BUG;
  if ((Pi = nsp_matrix_create(NVOID,'r',nnodes,ncolumns)) == NULLMAT) return RET_BUG;
  if ((B = nsp_matrix_create(NVOID,'r',ncolumns,ncolumns)) == NULLMAT) return RET_BUG;

  /* these three matrices are used as int * */
  Pi->convert = 'i'; B->convert = 'i' ;  pi = (int *) Pi->R;

  errorflag =FordBellman(ij,a->R,nnodes,a->mn,entry-1,A->R,pi,(int *) B->R);

  switch (errorflag)
    {
    case 2:
      Scierror("%s: initial point is out of range\n",NspFname(stack));
      return RET_BUG;
    case 1:
      Scierror("%s: the digraph has a circuit with positive weight\n",NspFname(stack));
      return RET_BUG;
    }
  for (i=0 ; i < Pi->mn ; i++) pi[i]++;

  NthObj(5) = NSP_OBJECT(A) ;  
  NthObj(6) = NSP_OBJECT(Pi) ; 
  NthObj(7) = NSP_OBJECT(B) ; 

  for ( i = 0 ; i < lhs ; i++) NthObj(5+i)->ret_pos = i+1;
  return lhs;
}


/*
 * interface 
 */

static OpTab Maxplus_func[]={
  {"hhoward",      int_maxp_howard},	
  {"hsemihoward",  int_maxp_semi_howard},	
  {"karp_m",	   int_maxp_karp},		
  {"karp_sp",      int_maxp_sp_karp},
  {"Max_Full",	   int_maxp_sparse2full},	
  {"hin_span",	   int_maxp_in_span},	
  {"hweakbasis",   int_maxp_weakbasis},	
  {"hinclude_span",int_maxp_include_span},  	
  {"hproduct",	   int_maxp_product},	    	
  {"hrowbasis",	   int_maxp_rowbasis},	    
  {"hsolve",	   int_maxp_solve2},	    
  {"hsolve3",	   int_maxp_solve3},	    
  {"hweakbasis2",  int_maxp_weakbasis2},    
  {"hstar",	   int_maxp_star},	    	
  {"hplus",	   int_maxp_plus},	    	
  {"hFordBellman", int_maxp_ford_bellman},  	
  {(char *) 0, NULL}
};

int Maxplus_Interf(int i, Stack stack, int rhs, int opt, int lhs)
{
  return (*(Maxplus_func[i].fonc))(stack,rhs,opt,lhs);
}

/** used to walk through the interface table 
    (for adding or removing functions) **/

void Maxplus_Interf_Info(int i, char **fname, function (**f))
{
  *fname = Maxplus_func[i].name;
  *f = Maxplus_func[i].fonc;
}




