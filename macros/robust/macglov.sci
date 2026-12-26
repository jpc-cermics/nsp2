// Copyright (C) INRIA - F. Delebecque
//
// Derived from Scilab (https://www.scilab.org), file
// modules/cacsd/macros/macglov.sci
// This file is licensed under the CeCILL v2.1 (http://www.cecill.info).
// Pursuant to article 5.3.4 of the CeCILL v2.1, it is distributed in nsp
// under the GNU GPL, version 2 or any later version.

function [P,r]=macglov(Sl)
//[P,r]=macglov(Sl)
//Standard plant for the Glover-McFarlane problem:
// for this problem mu_optimal = 1-hankel_norm([N,M])
// with [N,M]=LCF(Sl) (Normalized coprime factorization)
// gama_optimal = 1/sqrt(mu_optimal)
//!
//FD.
// Copyright INRIA
  flag=0;
  if type(Sl,'short')=='r' then Sl=tf2ss(Sl),flag=1;end
  [A,B,C,D]=abcd(Sl);[n,nb]=size(B);[nc,n]=size(C);
  r=size(D);
  [Z,H]=gfare(Sl);
  R1=eye(size(D*D'))+D*D';
  R12=sqrtm(R1);
  Ap=A;
  Bp=[-H*R12,B];
  Cp=[C;0*ones(nb,n);C];
  Dp=[R12,0*C*B;
      0*ones(nb,nc),eye(nb,nb);
      R12,D];
  P=syslin('c',Ap,Bp,Cp,Dp);
  if flag==1 then P=ss2tf(P);end
endfunction
