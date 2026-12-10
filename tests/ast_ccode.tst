// -*- Mode: nsp -*-
// Copyright (C) 2026 J.P Chancelier Cermics/Enpc
//
// This program is free software; you can redistribute it and/or modify
// it under the terms of the GNU General Public License as published by
// the Free Software Foundation; either version 2 of the License, or
// (at your option) any later version.

// test of ast_ccode and ast_cbuild: compilation to C of a subset of nsp
// (real scalars and matrices of fixed size). Each compiled function
// f_c must give the same result as the nsp function f.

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
