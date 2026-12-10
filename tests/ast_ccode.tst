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
//   ast_cbuild(f, dir, shapes, bounds=%t)
//       generates in directory dir the files f_c.c (kernel + interface),
//       Makelib, loader.sce..., builds the shared library, loads it, and
//       creates the nsp function  f_c  with the same calling sequence as f.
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
//   - Statements: assignment, for i=a:b do ... end, if ... else ... end.
//     A loop variable can not be modified in the body of its loop.
//   - Operators: + - * / .* ./ ' unary - ; comparisons and & | on scalars
//     only. A scalar is broadcast in elementwise operations
//     (2*x, x+1, z./(1+abs(z))). * between two matrices is the matrix
//     product (sizes are checked), / needs a scalar denominator.
//   - Functions: sin cos sqrt abs exp log (elementwise), zeros(m,n) and
//     ones(m,n) (m and n numeric constants), size(A,1), size(A,2) (compile
//     time constants), size(A) (1x2 vector), length(A).
//   - Indexing, for reading and for writing: a(i), a(i,j), a(:), a(:,j),
//     a(i,:), a(:,:) and ranges with constant bounds a(2:3,1). size(A,k) is
//     a constant: for i=1:size(A,1) has constant bounds.
//   - Matrix literals: [1,2;3,4], [a,b], [x;y], [A,B] (blocks, sizes checked).
//   - Calls of other nsp functions: y=g(x) and [a,b]=g(x). g is found by its
//     name and is compiled for the sizes of the arguments (one C function
//     per function and per set of sizes). Recursive calls are rejected.
//   Anything else is rejected at compile time by an error giving the line
//   in the function (while, select, strings, cells, a:b:c, ranges with
//   non constant bounds, empty matrices [] ...).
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
//
// 6. What is tested below
// -----------------------
//   scalars, loop, if/else, math function; matrices and vectors; wrong size
//   of an argument at call; non square product, transposition; sub matrices,
//   size and length; matrix literals and calls of other functions (several
//   sizes, several outputs, error in a called function); run time check of
//   the indices with bounds=%t and bounds=%f; errors detected when compiling.
//   Each compiled function is compared with the nsp function and each
//   expected error is checked on its message with fails(code,pattern).
//
// 7. Not done yet
// ---------------
//   while, eye, diag, a:b:c, ranges with non constant bounds in an index,
//   concatenation with [], optimization of the temporaries (an operation
//   could write directly in its destination), complex numbers, integer
//   or boolean variables.
//
// 8. Possible extensions (proposed, not decided; list of 2026-12-10)
// ---------------------------------------------------------------
// Language:
//   - while loops (the bounds can not be checked at compile time, but the
//     index checks of section 4 still apply) and break/continue;
//   - eye(n), diag(v) and diag(A), rand-free constructors like linspace;
//   - a:b:c in for loops and in indices, ranges with non constant bounds
//     in an index (the size of the result is then not known at compile
//     time: it could be accepted when the size can be deduced from the
//     bounds, or rejected as now);
//   - the empty matrix [] to initialize and [x,[]] concatenations;
//   - [m,n]=size(A) (several outputs for size) and size(A,'*');
//   - more elementwise functions: tan atan asin acos sinh cosh tanh sign
//     floor ceil round mod; and reductions: sum, prod, min, max, norm,
//     mean (with an optional argument for the dimension), A\b for small
//     fixed sizes (unrolled solvers);
//   - a variable assigned only in one branch of an if and used after is
//     accepted today (it is initialized to zero): a warning or an error
//     "may be used before being defined" would be safer;
//   - complex numbers, integer and boolean variables, strings are
//     out of reach for the moment.
// Interface:
//   - sizes of the inputs deduced from example values, e.g.
//     ast_cbuild(f,dir,list(A,x)), instead of the hash of sizes;
//   - an option to keep the C file and to show the warnings of the C
//     compiler when the compilation succeeds (see ilib_compile);
//   - a cache: do not rebuild when the function and the sizes are the same;
//   - generation of a C function usable directly by a scicos computational
//     function (the real purpose of this work), without the nsp interface.
// Quality of the generated code:
//   - optimization of the temporaries: an operation could write directly
//     in the destination of the assignment (y = A*x + 2*x needs 3 temporary
//     arrays today), fusion of the elementwise loops, unrolling of the
//     loops on small constant sizes;
//   - calls to BLAS (dgemm, dgemv) for the large matrix products;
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

// errors detected when compiling
function y=e1(A), y = A*A; endfunction
if ~fails('ast_ccode(e1,hash(A=[2,3]))','product of') then pause,end
function y=e2(x), y = x(4); endfunction
if ~fails('ast_ccode(e2,hash(x=[3,1]))','out of range') then pause,end
function y=e3(x), y = zeros(2,2); y = zeros(3,1); endfunction
if ~fails('ast_ccode(e3)','cannot change') then pause,end
function y=e4(x), x(1) = 2; y = x; endfunction
if ~fails('ast_ccode(e4,hash(x=[3,1]))','read only') then pause,end
function y=e5(x), y = foo(x); endfunction
if ~fails('ast_ccode(e5)','not supported') then pause,end
function y=e6(x), y = 0; while x > 0 do x = x-1; end; endfunction
if ~fails('ast_ccode(e6)','not supported') then pause,end
function y=e7(x), y = 0; for i=1:3 do i = 2; end; endfunction
if ~fails('ast_ccode(e7)','loop variable') then pause,end

function y=e8(A), y = A(2:5,1); endfunction
if ~fails('ast_ccode(e8,hash(A=[3,3]))','out of range') then pause,end
function y=e9(A,j), y = A(1:j,1); endfunction
if ~fails('ast_ccode(e9,hash(A=[3,3]))','constants') then pause,end
function y=e10(A), y = A; y(:,1) = A(1:2,1); endfunction
if ~fails('ast_ccode(e10,hash(A=[3,3]))','cannot assign') then pause,end

function y=rec(x), y = rec(x); endfunction
if ~fails('ast_ccode(rec)','recursive') then pause,end
function y=badcall(x), y = sq(x,x); endfunction
if ~fails('ast_ccode(badcall)','wrong number') then pause,end
function y=badlit(x), y = [x, [1;2]]; endfunction
if ~fails('ast_ccode(badlit)','numbers of rows') then pause,end

system('rm -rf '+dir+' '+dir+'_nobounds');
