// -*- Mode: nsp -*-
// Copyright (C) 2026 J.P Chancelier Cermics/Enpc
//
// This program is free software; you can redistribute it and/or modify
// it under the terms of the GNU General Public License as published by
// the Free Software Foundation; either version 2 of the License, or
// (at your option) any later version.

//=========================================================================
// MANUAL: compilation of a subset of nsp to C (macros/ast/ast_ccode.sci)
//=========================================================================
//
// 1. Purpose
// ----------
// ast_ccode and ast_cbuild translate a nsp function written in a restricted
// subset (real scalars and real matrices/vectors of fixed size) into C code.
// The translation works on the ast of the function (pl2ast) and the C code
// is compiled and loaded with the tools used for dynamic interfaces
// (ilib_build). The compiled function must give the same result as the nsp
// function: this is what this file checks.
//
// 2. Usage
// --------
//   [name,cfile]=ast_cbuild(f, dir, shapes, bounds=%t, wlimit=256)
//       generates in directory dir the files f_c.c (kernel + interface),
//       Makelib, loader.sce..., builds the shared library, loads it, and
//       creates the nsp function  f_c  with the same calling sequence as f.
//       The files are kept: cfile is the full name of f_c.c, which contains
//       one static C function per compiled function (the functions called
//       first, then f) followed by the interface; read it to see the code.
//       shapes is a hash giving the sizes [m,n] of the matrix inputs, for
//       example hash(A=[3,3],x=[3,1]). An input which is not in shapes is a
//       scalar. When dir is omitted $TMPDIR/ast_cbuild is used.
//       A library cannot be rebuilt in place while it is loaded: use another
//       directory to compile a function a second time under the same name.
//
//   [code,ins,outs,shin,shout]=ast_ccode(f, shapes, bounds=%t)
//       only generates the C code (a string column) with the names of the
//       inputs/outputs and their sizes. Useful to look at the C code.
//
//   Example:
//     function y=g(A,x), y = A*x + 2*x; endfunction
//     ast_cbuild(g,'/tmp/essai',hash(A=[3,3],x=[3,1]));
//     y = g_c(A,x);          // same as g(A,x)
//
// After a modification of macros/ast/ast_ccode.sci run  make -C macros/ast
// (the macros are loaded from the .bin files).
//
// 3. Supported subset
// -------------------
//   - Variables: real scalars and real matrices. The size (m,n) of every
//     variable is inferred at compile time from the sizes of the inputs and
//     can not change: y = zeros(2,2); y = zeros(3,1) is an error.
//     Matrices are stored by columns, like in nsp. A matrix input is read
//     only (it can be used but not modified).
//   - Statements: assignment, for i=a:b do ... end, for i=a:step:b do ... end
//     (step a non zero numeric constant, possibly negative), while ... end,
//     break, continue (inside a loop only), if ... else ... end.
//     A loop variable can not be modified in the body of its loop. The
//     index of a for loop with a step is incremented by the step, so a step
//     which is not an integer (0:0.1:1) can give a different number of turns
//     than nsp because of rounding errors. The condition of a while is a
//     scalar; the matrix expressions it uses are recomputed at each turn.
//   - Operators: + - * / .* ./ ' unary - ; comparisons and & | on scalars
//     only. A scalar is broadcast in elementwise operations
//     (2*x, x+1, z./(1+abs(z))). * between two matrices is the matrix
//     product (sizes are checked), / needs a scalar denominator.
//   - Functions: sin cos sqrt abs exp log (elementwise), zeros(m,n) and
//     ones(m,n), eye(m,n) and eye(n) (m and n numeric constants or
//     size(A,k)), diag(v) (vector -> square matrix), diag(A) (matrix ->
//     column vector of its diagonal; diag(A,k) is not supported),
//     size(A,1), size(A,2) (compile time constants), size(A) (1x2 vector),
//     length(A).
//   - Indexing, for reading and for writing: a(i), a(i,j), a(:), a(:,j),
//     a(i,:), a(:,:) and ranges with constant bounds a(2:3,1). size(A,k) is
//     a constant: for i=1:size(A,1) has constant bounds.
//   - Matrix literals: [1,2;3,4], [a,b], [x;y], [A,B] (blocks, sizes checked).
//   - Calls of other nsp functions: y=g(x) and [a,b]=g(x). g is found by its
//     name and is compiled for the sizes of the arguments (one C function
//     per function and per set of sizes). Recursive calls are rejected.
//   Anything else is rejected at compile time by an error giving the line
//   in the function (select, strings, cells, for steps which are not
//   constants, ranges with non constant bounds, empty matrices [] ...).
//
// 4. Run time checks of the indices (bounds=%t, the default)
// -----------------------------------------------------------
// The C code checks that each index is in range and the interface returns
// an error such as  x: index 4 out of range [1,3] (line 19)  (the line is
// the line in the function). The check is not generated when it can be done
// at compile time: a constant index out of range is rejected when compiling,
// and a loop variable whose bounds are constants does not need a check.
// With bounds=%f no check is generated (faster, but an index out of range
// writes or reads out of the arrays).
//
// 5. Structure of the generated code
// ----------------------------------
// For a function f the file f_c.c contains, in this order: the kernels of the
// called functions, the kernel of f
//     static int f_kernel(inputs, double *out_, ..., char *err__)
// (inputs: double x for a scalar, const double *A for a matrix; outputs by
// pointer; the result is 0, or 1 with a message in err__ when an index is out
// of range) and the interface int int_f_c(Stack,rhs,opt,lhs) which checks the
// number and the sizes of the arguments, calls the kernel and returns the
// outputs. Every operation on matrices works on a temporary array t1__,
// t2__... (no optimization of the temporaries for the moment).
// The C stack is small (8 Mo), so the arrays (variables and temporaries) with
// more than wlimit elements (256 by default, option wlimit of ast_ccode and
// ast_cbuild) are not declared in the kernel: they are taken in a work array
// double *w__ which is an extra argument of the kernel (before err__), for
// example  double *t3__ = w__ + 10000;  A kernel which calls another one
// gives it a part of its own work array. The size is known when compiling
// (sixth output wsize of ast_ccode, 0 when the kernel has no w__): the
// interface creates the work array with nsp_matrix_create and destroys it
// after the call, also when the kernel returns an error. With wlimit=0 all
// the arrays are in the work array (used by the tests); a scicos block
// could allocate it once, when it is initialized.
// The product of two matrices with m*n*k >= blimit multiplications (8000 by
// default, option blimit of ast_ccode and ast_cbuild) is done by the BLAS:
// dgemm, or dgemv for a matrix by a vector and a row vector by a matrix
// (100x100 by 100x100: about 10 times faster than the loops). The C file
// then uses C2F(dgemm) and C2F(dgemv) declared in <nsp/blas.h>, which the
// interface of ast_cbuild includes. blimit=0 uses the BLAS for all the
// products of non scalar matrices (used by the tests).
//
// 6. What is tested below
// -----------------------
//   scalars, loop, if/else, math function; matrices and vectors; wrong size
//   of an argument at call; non square product, transposition; sub matrices,
//   size and length; while, break, continue, steps in for loops, eye and
//   diag; matrix literals and calls of other functions (several
//   sizes, several outputs, error in a called function); run time check of
//   the indices with bounds=%t and bounds=%f; the work array (wlimit=0, an
//   error in a kernel with a work array, a 1000x1000 matrix which overflowed
//   the C stack); products by the BLAS (blimit=0 and the default limit);
//   errors detected when compiling.
//   Each compiled function is compared with the nsp function and each
//   expected error is checked on its message with fails(code,pattern).
//
// 7. Not done yet
// ---------------
//   a:b:c in indices and as a value, ranges with non constant bounds in an
//   index,
//   concatenation with [], optimization of the temporaries (an operation
//   could write directly in its destination), complex numbers, integer
//   or boolean variables.
//
// 8. Possible extensions (proposed, not decided; list of 2026-12-10)
// ---------------------------------------------------------------
// Language:
//   - done on 2026-12-11: while, break, continue, a:step:b in for loops,
//     eye(m,n), eye(n), diag(v), diag(A);
//   - other constructors like diag(A,k), eye(size(A));
//   - a:b:c in indices and as a value, ranges with non constant bounds
//     in an index (the size of the result is then not known at compile
//     time: it could be accepted when the size can be deduced from the
//     bounds, or rejected as now);
//   - the empty matrix [] to initialize and [x,[]] concatenations;
//   - [m,n]=size(A) (several outputs for size) and size(A,'*');
//   - done on 2026-12-12: the elementwise functions tan atan asin acos
//     sinh cosh tanh sign floor ceil round and mod(x,y) (asin and acos
//     give NaN outside of [-1,1], where nsp returns complex numbers, as
//     sqrt and log of negative numbers);
//   - done on 2026-12-12: sum, prod, mean, min, max of all the elements or
//     by columns ('r', 1) or rows ('c', 2), min(A,B) and max(A,B)
//     elementwise, norm(x), norm(x,1|2|'inf'|'fro') of a vector and
//     norm(A,1|'inf'|'fro') of a matrix (not the 2-norm norm(A) of a matrix,
//     which needs the singular values), [m,n]=size(A), size(A,'*');
//     min and max have no index output: [m,k]=max(A) is rejected;
//   - A\b for small fixed sizes (unrolled solvers);
//   - a variable assigned only in one branch of an if and used after is
//     accepted today (it is initialized to zero): a warning or an error
//     "may be used before being defined" would be safer;
//   - complex numbers, integer and boolean variables, strings are
//     out of reach for the moment.
// Interface:
//   - sizes of the inputs deduced from example values, e.g.
//     ast_cbuild(f,dir,list(A,x)), instead of the hash of sizes;
//   - an option to show the warnings of the C compiler when the
//     compilation succeeds (see ilib_compile);
//   - a cache: do not rebuild when the function and the sizes are the same;
//   - generation of a C function usable directly by a scicos computational
//     function (the real purpose of this work), without the nsp interface.
// Quality of the generated code:
//   - optimization of the temporaries: an operation could write directly
//     in the destination of the assignment (y = A*x + 2*x needs 3 temporary
//     arrays today), fusion of the elementwise loops, unrolling of the
//     loops on small constant sizes;
//   - checks of the indices can be hoisted out of the loops when the
//     bounds of the loop are known.
// To measure before going further:
//   - the speed up on real functions (for example the functions of scicos
//     blocks) compared to the interpreted nsp: it will tell which of the
//     items above matter.
//
// To look at the generated C code:  code = ast_ccode(g, hash(A=[3,3],x=[3,1]));
//                                   printf("%s\n",code);
//=========================================================================

// test of ast_ccode and ast_cbuild: each compiled function f_c must give
// the same result as the nsp function f.

function r=Err(x),r=norm(x,1),endfunction

function ok=fails(code,pattern)
// code must fail with an error message containing pattern
  ok=%f;
  if execstr(code,errcatch=%t) then return;end
  ok = ~isempty(strindex(catenate(lasterror(),sep=' '),pattern));
endfunction

dir=file('join',[getenv('TMPDIR','/tmp'),'nsp_ast_ccode_test']);

// scalars, loop, if/else, math function
function y=f(x)
  y=0;
  for i=1:3 do
    if x > i then y = y + x*i; else y = y - sin(x); end
  end
endfunction
ast_cbuild(f,dir);
for x=[0.5,2.5,10] do
  if Err(f(x)-f_c(x)) > 10*%eps then pause,end
end

// matrices and vectors
function [y,n]=g(A,x)
  y = A*x + 2*x;
  z = zeros(3,1);
  for i=1:3 do
    z(i) = y(i)*y(i) - A(i,1);
  end
  n = x'*x + z'*z;
  y = y - z./(1+abs(z));
endfunction
A=[1 2 3;4 5 6;7 8 10]; x=[1;-2;0.5];
ast_cbuild(g,dir,hash(A=[3,3],x=[3,1]));
[y1,n1]=g(A,x); [y2,n2]=g_c(A,x);
if Err(y1-y2) > 100*%eps | Err(n1-n2) > 100*%eps then pause,end
// wrong size of an argument at call
if ~fails('g_c(A,[1;2])','must be 3x1') then pause,end

// non square product, transposition, row and column vectors
function r=h(B,u)
  r = (B'*u)';
endfunction
B=[1 2;3 4;5 6]; u=[1;0;-1];
ast_cbuild(h,dir,hash(B=[3,2],u=[3,1]));
if Err(h(B,u)-h_c(B,u)) > 100*%eps then pause,end

// run time check of indices (default) and no check with bounds=%f
function y=k(x,m)
  y = 0;
  for i=1:m do
    y = y + x(i);
  end
endfunction
x=[1;2;3];
ast_cbuild(k,dir,hash(x=[3,1]));
if Err(k(x,3)-k_c(x,3)) > 10*%eps then pause,end
if ~fails('k_c(x,5)','out of range') then pause,end
// another directory: a library cannot be rebuilt in place while it is loaded
ast_cbuild(k,dir+'_nobounds',hash(x=[3,1]),bounds=%f);
if Err(k(x,3)-k_c(x,3)) > 10*%eps then pause,end

// sub matrices, size and length
function [y,z,w,v,B,n,s]=m(A,j)
  y = A(:,j);
  z = A(2:3,1);
  w = A(:);
  v = A(2,:);
  B = zeros(3,3);
  B(:,2) = y;
  B(1,:) = 7;
  B(2:3,3) = z + 1;
  for i=1:size(A,1) do
    B(i,1) = A(i,i) + B(i,1);
  end
  B(2,:) = v;
  n = size(A,1)*10 + size(A,2) + length(A);
  s = size(A);
endfunction
ast_cbuild(m,dir,hash(A=[3,3]));
[y1,z1,w1,v1,B1,n1,s1]=m(A,2);
[y2,z2,w2,v2,B2,n2,s2]=m_c(A,2);
if Err(y1-y2)+Err(z1-z2)+Err(w1-w2)+Err(v1-v2)+Err(B1-B2)+Err(s1-s2) > 100*%eps then pause,end
if n1<>n2 | or(size(v2)<>[1,3]) | or(size(w2)<>[9,1]) then pause,end
// column index out of range at run time
if ~fails('m_c(A,5)','out of range') then pause,end

// matrix literals and calls of other functions (compiled for the sizes of
// the arguments: sp is used with vectors, sq with scalars)
function y=sq(x), y = x*x; endfunction
function [s,p]=sp(a,b), s = a+b; p = a.*b; endfunction
function r=dot3(u,v), r = u'*v; endfunction
function [r,B2,c]=top(A,x)
  B = [1,2;3,4];
  v = [x(1); x(2)];
  w = [v', x(3)];
  [s,p] = sp(v,v);
  c = [A, [1;2;3]];
  r = sq(3) + dot3(s,p) + sq(x(1)) + w(3);
  B2 = [B; v'];
endfunction
ast_cbuild(top,dir,hash(A=[3,3],x=[3,1]));
[r1,B1,c1]=top(A,x);
[r2,B2,c2]=top_c(A,x);
if abs(r1-r2) > 100*%eps | Err(B1-B2) > 100*%eps | Err(c1-c2) > 100*%eps then pause,end
// an index error in a called function is reported
function y=idx(x,i), y = x(i); endfunction
function y=callidx(x,i), y = idx(x,i); endfunction
ast_cbuild(callidx,dir,hash(x=[3,1]));
if ~fails('callidx_c(x,7)','out of range') then pause,end

// chain of calls: a callee compiled while the caller has pending
// temporaries (arguments computed with matrix operations), a callee which
// calls another function, the same callee for two sizes, inside a loop
function y=lev3(x), y = 2*x + 1; endfunction
function y=lev2(x), z = lev3(x); y = z.*x + lev3(x(1)); endfunction
function [y,s]=lev1(A,x)
  y = zeros(3,1);
  for i=1:3
    y = y + lev2(A*x + [i;0;0]);
  end
  s = lev3(sq(x(2))) + lev3(A(1,1)*2);
endfunction
ast_cbuild(lev1,dir,hash(A=[3,3],x=[3,1]));
[y1,s1]=lev1(A,x);[y2,s2]=lev1_c(A,x);
if Err(y1-y2) > 100*%eps | abs(s1-s2) > 100*%eps then pause,end
// break and continue after the compilation of a called function in the loop
function y=bc(x)
  y=0; k=0;
  while k < 10
    k=k+1;
    z=lev3(x);
    if k==2 then continue; end
    if k==6 then break; end
    y=y+z;
  end
endfunction
ast_cbuild(bc,dir);
if abs(bc(1.5)-bc_c(1.5)) > 10*%eps then pause,end
// indirect recursion and error in a called function at compile time
function y=ia(x), y = ib(x); endfunction
function y=ib(x), y = ia(x); endfunction
if ~fails('ast_ccode(ia)','recursive') then pause,end
function y=bad2(x), y = x(5); endfunction
function y=callbad(x), z = 2*x; y = bad2(z); endfunction
if ~fails('ast_ccode(callbad,hash(x=[3,1]))','out of range') then pause,end
// the compilation can be done again after an error
code=ast_ccode(lev1,hash(A=[3,3],x=[3,1]));
if size(code,'*') < 20 then pause,end

// while, break, continue
function y=fw(x)
  y=0; k=0;
  while k < 10
    k=k+1;
    if k==2 then continue; end
    if k==7 then break; end
    y=y+k*x;
  end
endfunction
ast_cbuild(fw,dir);
for x=[0.5,2] do
  if Err(fw(x)-fw_c(x)) > 10*%eps then pause,end
end
// the matrix expression of the condition is recomputed at each turn
function [y,k]=fwm2(A,x)
  k=0; z=x;
  while ones(1,2)*(A*z) < 100
    z=z+1; k=k+1;
  end
  y=z;
endfunction
A2=[1,2;3,4]; x2=[1;1];
ast_cbuild(fwm2,dir,hash(A=[2,2],x=[2,1]));
[y1,k1]=fwm2(A2,x2); [y2,k2]=fwm2_c(A2,x2);
if Err(y1-y2) > 10*%eps | k1<>k2 | k1 < 5 then pause,end
// break and continue in nested loops
function y=fnest(n)
  y=0;
  for i=1:3
    j=0;
    while j<4
      j=j+1;
      if j==3 then continue; end
      if i==2 then break; end
      y=y+10*i+j;
    end
  end
endfunction
ast_cbuild(fnest,dir);
if fnest(1) <> fnest_c(1) then pause,end

// a:step:b in for loops
function y=fstep(x)
  y=0;
  for i=10:-2:1, y=y+i*x; end
  for i=1:3:10, y=y+i; end
  for i=3:-1:1, y=y+100*i; end
endfunction
ast_cbuild(fstep,dir);
for x=[0.5,2] do
  if Err(fstep(x)-fstep_c(x)) > 10*%eps then pause,end
end

// eye and diag
function [E,D,d,s]=fed2(v,A)
  E=eye(2,3);
  D=diag(v);
  d=diag(A);
  F=eye(3);
  s=F(2,2)+eye(1,1)+diag(2);
endfunction
v=[1;2;3];A=[1,2,3;4,5,6];
ast_cbuild(fed2,dir,hash(v=[3,1],A=[2,3]));
[E1,D1,d1,s1]=fed2(v,A);[E2,D2,d2,s2]=fed2_c(v,A);
if Err(E1-E2)+Err(D1-D2)+Err(d1-d2)+abs(s1-s2) > 10*%eps then pause,end
// diag of a row vector and of a square matrix
function [D,d]=fed3(r,B)
  D=diag(r); d=diag(B);
endfunction
ast_cbuild(fed3,dir,hash(r=[1,2],B=[2,2]));
[D1,d1]=fed3([1,2],[1,2;3,4]);[D2,d2]=fed3_c([1,2],[1,2;3,4]);
if Err(D1-D2)+Err(d1-d2) > 10*%eps then pause,end

// work array: the arrays with more than wlimit elements are taken in a work
// array allocated by the interface (the C stack is small). wlimit=0 puts all
// the arrays there, which tests the mechanism on the functions above
dirw=dir+'_w';
Aw=[1 2 3;4 5 6;7 8 10]; xw=[1;-2;0.5];
ast_cbuild(g,dirw,hash(A=[3,3],x=[3,1]),wlimit=0);
[y1,n1]=g(Aw,xw); [y2,n2]=g_c(Aw,xw);
if Err(y1-y2) > 100*%eps | Err(n1-n2) > 100*%eps then pause,end
ast_cbuild(top,dirw,hash(A=[3,3],x=[3,1]),wlimit=0);
[r1,B1,c1]=top(Aw,xw); [r2,B2,c2]=top_c(Aw,xw);
if abs(r1-r2) > 100*%eps | Err(B1-B2) > 100*%eps | Err(c1-c2) > 100*%eps then pause,end
// callees share the work array of the caller
ast_cbuild(lev1,dirw,hash(A=[3,3],x=[3,1]),wlimit=0);
[y1,s1]=lev1(Aw,xw);[y2,s2]=lev1_c(Aw,xw);
if Err(y1-y2) > 100*%eps | abs(s1-s2) > 100*%eps then pause,end
[code,ins,outs,shin,shout,ws]=ast_ccode(lev1,hash(A=[3,3],x=[3,1]),wlimit=0);
if ws <= 0 then pause,end
[code,ins,outs,shin,shout,ws0]=ast_ccode(lev1,hash(A=[3,3],x=[3,1]));
if ws0 <> 0 then pause,end
// an error in the kernel with a work array: the interface frees everything
ast_cbuild(callidx,dirw,hash(x=[3,1]),wlimit=0);
if ~fails('callidx_c(xw,7)','out of range') then pause,end
if abs(callidx_c(xw,2)-xw(2)) > 0 then pause,end
// big matrices: the temporaries (8 Mo each) would overflow the C stack
function y=bigf(A,x)
  B = A + A;
  y = B*x + x;
endfunction
NB=1000; AB=rand(NB,NB)/NB; xb=ones(NB,1);
ast_cbuild(bigf,dir+'_big',hash(A=[NB,NB],x=[NB,1]));
if Err(bigf(AB,xb)-bigf_c(AB,xb)) > 1e-9*NB then pause,end

// products by the BLAS: matrix by matrix, matrix by vector, row vector by
// matrix, row by column (blimit=0 forces the BLAS), and a call
function [y,z,w,v]=fblas(A,B,x,r)
  y = A*B;
  z = A*x;
  w = r*B;
  v = r*x;
endfunction
function y=fblas2(A,B)
  y = fblas1(A,B) + A*B;
endfunction
function y=fblas1(A,B)
  y = 2*A*B;
endfunction
shb=hash(A=[30,40],B=[40,20],x=[40,1],r=[1,40]);
Ab=rand(30,40);Bb=rand(40,20);xb2=rand(40,1);rb=rand(1,40);
dirb=dir+'_blas';
code=ast_ccode(fblas,shb,blimit=0);
if size(strindex(catenate(code,sep=' '),'C2F(dg'),'*') <> 4 then pause,end
ast_cbuild(fblas,dirb,shb,blimit=0);
[y1,z1,w1,v1]=fblas(Ab,Bb,xb2,rb);[y2,z2,w2,v2]=fblas_c(Ab,Bb,xb2,rb);
if Err(y1-y2)+Err(z1-z2)+Err(w1-w2)+abs(v1-v2) > 1e-12 then pause,end
// default limit: 30*40*20 = 24000 >= 8000 uses the BLAS, a 3x3 product does not
code=ast_ccode(fblas,shb);
if isempty(strindex(catenate(code,sep=' '),'C2F(dgemm)')) then pause,end
code=ast_ccode(g,hash(A=[3,3],x=[3,1]));
if ~isempty(strindex(catenate(code,sep=' '),'C2F(dg')) then pause,end
// a called function uses the BLAS too
ast_cbuild(fblas2,dirb+'2',hash(A=[30,40],B=[40,20]),blimit=0);
if Err(fblas2(Ab,Bb)-fblas2_c(Ab,Bb)) > 1e-12 then pause,end

// more elementwise functions: trigonometric, hyperbolic, sign floor ceil
// round (on half integers and negative numbers) and mod with scalars,
// matrices and a zero divisor
function [a,b,c,d,e,f,g,h]=fel(A,u,x)
  a = tan(A) + atan(A) + sinh(A) + cosh(A) + tanh(A);
  b = asin(u) + acos(u);
  c = sign(A); d = floor(A); e = ceil(A); f = round(A);
  g = mod(A,2) + mod(A,-3) + mod(x,A+0.5);
  h = mod(x,3) + mod(7,x) + sign(x) + round(x) + floor(x) + ceil(x) + asin(0.5);
endfunction
Ael=[-2.5,-1.5,-0.5;0,0.5,1.5;2.5,-0.2,0.2]; uel=[-1,-0.5,0;0.25,0.5,1];
shel=hash(A=[3,3],u=[2,3]);
direl=dir+'_el';
ast_cbuild(fel,direl,shel);
[a1,b1,c1,d1,e1,f1,g1,h1]=fel(Ael,uel,-2.5);
[a2,b2,c2,d2,e2,f2,g2,h2]=fel_c(Ael,uel,-2.5);
if Err(a1-a2) > 1000*%eps | Err(b1-b2) > 100*%eps then pause,end
if Err(c1-c2)+Err(d1-d2)+Err(e1-e2)+Err(f1-f2) <> 0 then pause,end
if Err(g1-g2) > 100*%eps | abs(h1-h2) > 100*%eps then pause,end
// mod of matrices with a zero in the divisor (nsp returns x)
function y=fmod2(A,B), y = mod(A,B); endfunction
ast_cbuild(fmod2,direl,hash(A=[2,2],B=[2,2]));
if Err(fmod2([5,-5;5.5,7],[0,3;-2,0])-fmod2_c([5,-5;5.5,7],[0,3;-2,0])) > 100*%eps then pause,end
function y=e9(A,B), y = mod(A,B); endfunction
if ~fails('ast_ccode(e9,hash(A=[2,3],B=[3,2]))','incompatible sizes') then pause,end
function y=e10(A), y = mod(A); endfunction
if ~fails('ast_ccode(e10,hash(A=[2,3]))','two arguments') then pause,end

// reductions: sum prod mean min max (all the elements, by columns 'r' or 1,
// by rows 'c' or 2), min and max of two arguments, norm, [m,n]=size(A) and
// size(A,'*')
function [a,b,c,d,e,f,g,h,i,j]=fr(A,x)
  [m,n]=size(A);
  a=sum(A)+m*100+n*1000+size(A,'*'); b=sum(A,'r'); c=sum(A,'c');
  d=prod(A,1)+mean(A,'r'); e=min(A)+max(A)+mean(A);
  f=max(A,'r'); g=min(A,'c');
  h=[norm(x),norm(x,1),norm(x,'inf'),norm(A,1),norm(A,'inf'),norm(A,'fro'),norm(x,'fro')];
  i=max(A,0)+min(A,A*0+1)+max(2,A)+min(A,1);
  j=prod(A)+sum(x)+sum(A,2)'*[1;2];
endfunction
Ar=[1,-2,3;4,5,-6]; xr=[3;-4];
ast_cbuild(fr,direl+'r',hash(A=[2,3],x=[2,1]));
[a1,b1,c1,d1,e1,f1,g1,h1,i1,j1]=fr(Ar,xr);
[a2,b2,c2,d2,e2,f2,g2,h2,i2,j2]=fr_c(Ar,xr);
if Err(a1-a2)+Err(b1-b2)+Err(c1-c2)+Err(d1-d2)+Err(e1-e2) > 100*%eps then pause,end
if Err(f1-f2)+Err(g1-g2)+Err(h1-h2)+Err(i1-i2)+Err(j1-j2) > 100*%eps then pause,end
// reductions of a row vector, of a scalar and used in a loop
function y=fr2(r,s)
  y = 0;
  for k=1:3 do y = y + sum(r)*k + max(r) - sum(min(r,s)) + norm(r) + prod(s) + mean(r,'c'); end
endfunction
ast_cbuild(fr2,direl+'r2',hash(r=[1,4]));
if abs(fr2([1,-2,3,0.5],0.25)-fr2_c([1,-2,3,0.5],0.25)) > 100*%eps then pause,end
// linspace with a constant n (n=1 gives b, default n is 100)
function y=fl(a,b),
  x = linspace(a,b,5); z = linspace(a,b,1); w = linspace(0,1);
  y = [sum(x.*x), z, sum(w), x(5), size(w,2)];
endfunction
ast_cbuild(fl,direl+"l",hash(1));
if norm(fl(-1.5,2.25)-fl_c(-1.5,2.25),1) > 1000*%eps then pause,end
function y=fl2(a,b), y = linspace(a,b,3)'; endfunction
ast_cbuild(fl2,direl+"l2",hash(1));
if norm(fl2(1,4)-fl2_c(1,4),1) > 100*%eps then pause,end
function y=e15(a), n = 3; y = linspace(0,a,n+a); endfunction
if ~fails("ast_ccode(e15)","numeric constant") then pause,end
function y=e16(a), y = linspace(0,a,0); endfunction
if ~fails("ast_ccode(e16)","positive integer") then pause,end
function y=e11(A), y = norm(A); endfunction
if ~fails('ast_ccode(e11,hash(A=[2,3]))','2-norm') then pause,end
function y=e12(A), y = sum(A,3); endfunction
if ~fails('ast_ccode(e12,hash(A=[2,3]))','dimension') then pause,end
function [y,k]=e13(A), [y,k] = max(A); endfunction
if ~fails('ast_ccode(e13,hash(A=[2,3]))','several left hand sides') then pause,end
function y=e14(A), y = max(A,'x'); endfunction
if ~fails('ast_ccode(e14,hash(A=[2,3]))','dimension') then pause,end

// errors detected when compiling
function y=e1(A), y = A*A; endfunction
if ~fails('ast_ccode(e1,hash(A=[2,3]))','product of') then pause,end
function y=e2(x), y = x(4); endfunction
if ~fails('ast_ccode(e2,hash(x=[3,1]))','out of range') then pause,end
function y=e3(x), y = zeros(2,2); y = zeros(3,1); endfunction
if ~fails('ast_ccode(e3)','cannot change') then pause,end
// an input matrix which is modified is copied in a local array
function y=e4(x), x(1) = 2; y = x; endfunction
code=ast_ccode(e4,hash(x=[3,1]));
if isempty(strindex(catenate(code,sep=" "),"x_in__")) then pause,end
function y=e4b(x), x = 2*x; y = x; endfunction
code=ast_ccode(e4b,hash(x=[3,1]));
if isempty(strindex(catenate(code,sep=" "),"x_in__")) then pause,end
function y=e4c(A), y = inv(A); endfunction
if ~fails("ast_ccode(e4c,hash(A=[2,3]))","non square") then pause,end
function y=e4d(A), y = A^2; endfunction
if ~fails("ast_ccode(e4d,hash(A=[2,2]))","matrix power") then pause,end
function y=e4e(A,x), y = A.^2 + x^2 + atan(A,2) + inv(A); endfunction
code=catenate(ast_ccode(e4e,hash(A=[2,2])),sep=" ");
if isempty(strindex(code,"pow")) || isempty(strindex(code,"atan2")) || isempty(strindex(code,"dgetri")) then pause,end
function y=e5(x), y = foo(x); endfunction
if ~fails('ast_ccode(e5)','not supported') then pause,end
function y=e6(x), y = 0; for i=1:x:3 do y = y+i; end; endfunction
if ~fails('ast_ccode(e6)','constant') then pause,end
function y=e7(x), y = 0; for i=1:3 do i = 2; end; endfunction
if ~fails('ast_ccode(e7)','loop variable') then pause,end

function y=e8(A), y = A(2:5,1); endfunction
if ~fails('ast_ccode(e8,hash(A=[3,3]))','out of range') then pause,end
function y=e9(A,j), y = A(1:j,1); endfunction
if ~fails('ast_ccode(e9,hash(A=[3,3]))','constants') then pause,end
function y=e10(A), y = A; y(:,1) = A(1:2,1); endfunction
if ~fails('ast_ccode(e10,hash(A=[3,3]))','cannot assign') then pause,end

function y=e11(x), y = x; break; endfunction
if ~fails('ast_ccode(e11)','outside of a loop') then pause,end
function y=e12(x), y = x; continue; endfunction
if ~fails('ast_ccode(e12)','outside of a loop') then pause,end
function y=e13(A), y = A; while A, y = 1; end; endfunction
if ~fails('ast_ccode(e13,hash(A=[2,2]))','condition must be a scalar') then pause,end
function y=e14(x), y = 0; for i=1:0:3 do y = y+i; end; endfunction
if ~fails('ast_ccode(e14)','zero') then pause,end
function y=e15(x), y = eye(x,2); endfunction
if ~fails('ast_ccode(e15)','constant') then pause,end
function y=e16(A), y = diag(A,1); endfunction
if ~fails('ast_ccode(e16,hash(A=[2,2]))','diag needs one argument') then pause,end

function y=rec(x), y = rec(x); endfunction
if ~fails('ast_ccode(rec)','recursive') then pause,end
function y=badcall(x), y = sq(x,x); endfunction
if ~fails('ast_ccode(badcall)','wrong number') then pause,end
function y=badlit(x), y = [x, [1;2]]; endfunction
if ~fails('ast_ccode(badlit)','numbers of rows') then pause,end

// zeros(n) and ones(n) (n by n matrices), double(x) (the identity)
function y=zn1(x), z = zeros(3); o = ones(2); y = x + sum(z) + sum(o) + size(z,1)*size(o,2); endfunction
ast_cbuild(zn1,dir);
if Err(zn1(1.5)-zn1_c(1.5)) > 10*%eps then pause,end
function y=zn2(), z = ones(2,3); z(2,2) = 5; y = sum(z); endfunction
ast_cbuild(zn2,dir);
if Err(zn2()-zn2_c()) > 10*%eps then pause,end
function y=zd1(x), a = double(ones(2)); y = sum(a) + double(x); endfunction
ast_cbuild(zd1,dir);
if Err(zd1(1.5)-zd1_c(1.5)) > 10*%eps then pause,end
// zeros/ones need one or two numeric constants (no internal error)
function y=zn3(x), z = zeros(x); y = 1; endfunction
if ~fails('ast_ccode(zn3)','one or two numeric constants') then pause,end
function y=zn4(x), z = ones(x,2); y = 1; endfunction
if ~fails('ast_ccode(zn4)','one or two numeric constants') then pause,end
function y=zn5(x), z = zeros(1,2,3); y = 1; endfunction
if ~fails('ast_ccode(zn5)','one or two numeric constants') then pause,end
// the other conversions are not supported
function y=zd2(x), y = int8(x); endfunction
if ~fails('ast_ccode(zd2)','not supported') then pause,end

system('rm -rf '+dir+' '+dir+'_nobounds '+dir+'_w '+dir+'_big');
