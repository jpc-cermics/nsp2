// -*- Mode: nsp -*-
// Test of the prototype JIT of for loops (jit_enable, macros/ast/jit_for.sci):
// each loop is run interpreted then compiled, the results must be equal.

function [s,y]=l1(n)
  s=0; y=zeros(1,n); y(1)=1;
  for i=2:n, y(i)=0.5*y(i-1)+1/i; s=s+sin(y(i))*i; end
endfunction

function [A,i]=l2()
  A=zeros(10,10);
  for i=1:100
    if i>90 then break; end
    A(mod(i-1,10)+1,floor((i-1)/10)+1)=i;
  end
endfunction

function r=l3()
  s=0;
  for i=1:30, for j=1:30, s=s+i*j; end; end
  r=s;
endfunction

// refused: the loop creates a variable (t) used after it
function r=l4()
  s=0; for i=1:100, t=i*2; s=s+t; end; r=[s,t,i];
endfunction

// refused: unsupported call inside the loop
function r=l5()
  s=0; for i=1:100, if i==500 then printf('x\n'); end; s=s+i; end; r=s;
endfunction

global jit_cache
jit_cache=hash(10);

jit_enable(%f);
[s0,y0]=l1(5000); [A0,i0]=l2(); r30=l3(); r40=l4(); r50=l5();
x=rand(1,50); t0=0; for k=1:50, t0=t0+x(k)^2; end

jit_enable(%t,10);
[s1,y1]=l1(5000); [A1,i1]=l2(); r31=l3(); r41=l4(); r51=l5();
t1=0; for k=1:50, t1=t1+x(k)^2; end
jit_enable(%f);

if s0<>s1 | ~y0.equal[y1] then pause;end
if ~A0.equal[A1] | i0<>i1 then pause;end
if r30<>r31 | ~r40.equal[r41] | r50<>r51 | t0<>t1 then pause;end

// the loops l1, l2, l3 and the top level loop were really compiled
n=0;
K=jit_cache.__keys;
for k=1:size(K,'*') do
  if part(K(k),1)<>'a' then
    if jit_cache(K(k))<>'' then n=n+1;end
  end
end
if n < 4 then pause;end
