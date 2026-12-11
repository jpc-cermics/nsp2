// -*- Mode: nsp -*-
// Copyright (C) 2026 J.P Chancelier Cermics/Enpc
//
// This program is free software; you can redistribute it and/or modify
// it under the terms of the GNU General Public License as published by
// the Free Software Foundation; either version 2 of the License, or
// (at your option) any later version.

// A rather big example for the compilation of nsp to C (ast_ccode, see
// the manual at the top of ast_ccode.tst): a chain of 4 masses and springs
// with damping, integrated with a Runge-Kutta 4 method. It uses nested
// calls of functions (energy, deriv, rk4), a while loop with break and
// continue, for loops with a step, eye, diag, matrix literals, sub
// matrices, size and run time checks of the indices.
// The compiled function is compared with the nsp one (results must agree)
// and the times are printed in the .dia file.

function r=Err(x),r=norm(x,1),endfunction

dir=file('join',[getenv('TMPDIR','/tmp'),'nsp_ast_big_test']);

// total energy of the state x=[q;v] (4 positions, 4 velocities)
function e=energy(K,x)
  q = x(1:4);
  v = x(5:8);
  e = 0.5*(v'*v + q'*(K*q));
endfunction

// derivative of the state: q' = v, v' = -K q - C v
function dx=deriv(K,C,x)
  q = x(1:4);
  v = x(5:8);
  a = -K*q - C*v;
  dx = [v; a];
endfunction

// one step of Runge-Kutta 4
function xn=rk4(K,C,x,dt)
  k1 = deriv(K,C,x);
  k2 = deriv(K,C,x+0.5*dt*k1);
  k3 = deriv(K,C,x+0.5*dt*k2);
  k4 = deriv(K,C,x+dt*k3);
  xn = x + dt/6*(k1+2*k2+2*k3+k4);
endfunction

// simulation: stops after nmax steps or when the energy is under emin.
// E contains the energy every 10 steps (20 values at most).
function [xf,E,ns,mx]=chain(kv,x0,dt,nmax,emin)
  Lap = [2,-1,0,0; -1,2,-1,0; 0,-1,2,-1; 0,0,-1,2];
  K = Lap*diag(kv) + 0.1*eye(4,4);
  C = 0.05*eye(4);
  x = x0;
  E = zeros(1,20);
  ns = 0; m = 0; j = 0;
  while ns < nmax
    ns = ns + 1;
    x = rk4(K,C,x,dt);
    m = m + 1;
    if m < 10 then continue; end
    m = 0;
    j = j + 1;
    if j <= 20 then E(j) = energy(K,x); end
    if energy(K,x) < emin then break; end
  end
  // largest displacement or velocity, looking at the odd components only
  mx = 0;
  for i=1:2:8
    if abs(x(i)) > mx then mx = abs(x(i)); end
  end
  for i=8:-2:2
    if abs(x(i)) > mx then mx = abs(x(i)); end
  end
  xf = x;
endfunction

kv = [1;1.5;2;0.5]; x0 = [1;0;0;0;0;0;0;0]; dt = 0.01;
[nm_,cfile]=ast_cbuild(chain,dir,hash(kv=[4,1],x0=[8,1]));

// results: the energy must decrease and both versions must agree
nmax = 3000; emin = 0.6;
[xf1,E1,ns1,mx1]=chain(kv,x0,dt,nmax,emin);
[xf2,E2,ns2,mx2]=chain_c(kv,x0,dt,nmax,emin);
if ns1 <> ns2 then pause,end
ns1_break = ns1;
if ns1 >= nmax | ns1 < 100 then pause,end      // the break must be reached
if Err(xf1-xf2) > 1e-9 | Err(E1-E2) > 1e-9 | abs(mx1-mx2) > 1e-9 then pause,end
if E1(1) <= E1(5) then pause,end               // damped system
// without break: all the steps are done
[xf1,E1,ns1,mx1]=chain(kv,x0,dt,200,0);
[xf2,E2,ns2,mx2]=chain_c(kv,x0,dt,200,0);
if ns1 <> 200 | ns2 <> 200 then pause,end
if Err(xf1-xf2) > 1e-9 | Err(E1-E2) > 1e-9 then pause,end

// speed: the same simulation (1000 steps without break) several times
nrep = 5; nm = 1000;
timer();
for k=1:nrep do [a1,a2,a3,a4]=chain(kv,x0,dt,nm,0); end
t_nsp = timer()/nrep;
nrepc = 200;
timer();
for k=1:nrepc do [b1,b2,b3,b4]=chain_c(kv,x0,dt,nm,0); end
t_c = timer()/nrepc;
printf('chain, %d RK4 steps: nsp %.1f ms, compiled %.3f ms, ratio %.0f\n',nm,1e3*t_nsp,1e3*t_c,t_nsp/t_c);
if Err(a1-b1) > 1e-9 then pause,end
printf('chain stopped by the energy after %d steps (nmax=%d)\n',ns1_break,nmax);

// the generated C file (kernels of energy, deriv, rk4 and chain, then the
// interface) is kept in the directory dir to be read
fd=fopen(cfile,mode='r'); Ctxt=fd.get_smatrix[]; fd.close[];
printf('C file kept: %s (%d lines)\n',cfile,size(Ctxt,'*'));
