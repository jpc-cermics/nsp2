// -*- Mode: nsp -*-
// Copyright (C) 2026 J.P Chancelier Cermics/Enpc
//
// This program is free software; you can redistribute it and/or modify
// it under the terms of the GNU General Public License as published by
// the Free Software Foundation; either version 2 of the License, or
// (at your option) any later version.

//=========================================================================
// EXAMPLE: optimization of a neural network controller, with a cost
// function compiled to C by ast_cbuild (macros/ast/ast_ccode.sci)
//=========================================================================
//
// The system is an inverted pendulum (no cart), torque limited:
//     theta'' = 9.81 sin(theta) - 0.1 theta' + u ,   |u| <= 8
// The controller is a perceptron 2-6-1 with tanh, u = 8 tanh(NN(theta,omega)),
// its 25 parameters are in a vector p:
//     p(1:12)  = W1 (6x2, by columns)   p(13:18) = b1
//     p(19:24) = W2 (1x6)               p(25)    = b2
// The cost J(p) is obtained by simulating (RK4, step 0.02, 200 steps) the
// closed loop from 5 initial states and integrating
//     theta^2 + 0.1 omega^2 + 0.01 u^2 .
// J is minimized by optim (quasi-Newton, alg="qn") with a gradient obtained
// by centered finite differences: 2*25 simulations for one gradient.
//
// Why compile: the simulation is a loop of small operations, which is slow
// in the interpreter. The same nsp function cout compiled by ast_cbuild gives
// the same value (to the last digit) and is about 100 times faster here. The
// complete optimization (about 80 calls to the gradient) takes about
// 80 s with cout and less than 1 s with cout_c.
//
// What had to be written for the compiler (see ast_ccode.tst, section 3):
//   - no matrix(p,6,2): W1 is built with [p(1:6),p(7:12)];
//   - the bounds of the slices of p are constants (the size of the network
//     is fixed in the function);
//   - the sizes of the arguments are given to ast_cbuild: p is 25x1 and
//     the initial states X0 are 2x5;
//   - the functions called (nn, dyn) are compiled with cout.
//
// Note on the starting point: the cost is not convex and 60 iterations of
// the quasi-Newton method do not always reach the same minimum. From 4
// deterministic starting points of the same family the final cost was 1.06,
// 1.07, 12.9 and 15.4 (starting from about 1500). The test uses one which
// reaches 1.06; this example shows the speed of the compiled cost, not the
// robustness of the optimization (several starts, or a method without
// gradient, would be needed for that).
//
// The test checks that cout_c = cout and that the gradients are the same,
// that the compiled function is much faster (the factor is about 100, the
// test only asks for 10), and that the optimization with cout_c finds a
// controller with a small cost.
//=========================================================================

function u=nn(p,x)
  W1=[p(1:6),p(7:12)]; b1=p(13:18);
  W2=p(19:24)'; b2=p(25);
  u=8*tanh(W2*tanh(W1*x+b1)+b2);
endfunction

function dx=dyn(x,u)
  dx=[x(2); 9.81*sin(x(1))-0.1*x(2)+u];
endfunction

function J=cout(p,X0)
  dt=0.02; N=200; J=0;
  for k=1:size(X0,2)
    x=X0(:,k);
    for i=1:N
      u=nn(p,x);
      J=J+dt*(x(1)*x(1)+0.1*x(2)*x(2)+0.01*u*u);
      k1=dyn(x,u); k2=dyn(x+dt/2*k1,u);
      k3=dyn(x+dt/2*k2,u); k4=dyn(x+dt*k3,u);
      x=x+dt/6*(k1+2*k2+2*k3+k4);
      // the trajectory is stopped when the pendulum falls
      if abs(x(1))>3 then J=J+100*(N-i)*dt; break; end
    end
  end
endfunction

dir=file('join',[getenv('TMPDIR','/tmp'),'nsp_ast_ccode_nn']);
X0=[0.3 -0.3 0.6 -0.6 0.1; 0 0 0 0 0.5];
ast_cbuild(cout,dir,hash(p=[25,1],X0=[2,5]));

// the compiled cost is the same as the nsp cost
// deterministic starting point (see the note on the starting point above)
p0=0.3*sin(3*(1:25)'.*(1:25)'+3);
if abs(cout(p0,X0)-cout_c(p0,X0)) > 1000*%eps*abs(cout(p0,X0)) then pause,end

// cost and gradient by finite differences (the cost function is a parameter)
function [fv,g]=costgrad(cf,p,X0)
  fv=cf(p,X0); g=zeros(size(p,1),1); h=1e-5;
  for i=1:size(p,'*')
    e=zeros(size(p,1),1); e(i)=h;
    g(i)=(cf(p+e,X0)-cf(p-e,X0))/(2*h);
  end
endfunction
[f1,g1]=costgrad(cout,p0,X0);
[f2,g2]=costgrad(cout_c,p0,X0);
if abs(f1-f2) > 1000*%eps*abs(f1) then pause,end
if norm(g1-g2,'inf') > 1e-6*(1+norm(g1,'inf')) then pause,end

// the compiled function is much faster (factor about 100, 10 is asked)
tic(); for i=1:20, J1=cout(p0,X0); end; t1=toc();
tic(); for i=1:20, J2=cout_c(p0,X0); end; t2=toc();
if t1 < 10*t2 then pause,end

// optimization of the controller with the compiled cost
function [fv,g,ind]=costf_c(p,ind,A)
  [fv,g]=costgrad(cout_c,p,A(1));
endfunction
pc=optim(costf_c,p0,alg="qn",itermax=60,simmax=200,imp=0,args=list(X0));
Jc=cout_c(pc,X0);
// the pendulum is stabilized: the cost decreases by a factor more than 100
if Jc > cout_c(p0,X0)/100 then pause,end
if Jc > 5 then pause,end

system('rm -rf '+dir);
