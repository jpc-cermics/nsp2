// Copyright (C) INRIA - F. Delebecque
//
// Derived from Scilab (https://www.scilab.org), file
// modules/cacsd/macros/lcf.sci
// This file is licensed under the CeCILL v2.1 (http://www.cecill.info).
// Pursuant to article 5.3.4 of the CeCILL v2.1, it is distributed in nsp
// under the GNU GPL, version 2 or any later version.

function [N,M]=lcf(Sl)
//Compute Normalized coprime factorization of a linear dynamic system
//%Syntax and parameters description
//     [N,M]=lcf(Sl)
//
//  SL  : linear dynamic system given in state space or transfer function.
//       see syslin
//  N,M : is realization of Sl: Sl = M^-1 N
//!
//FD.
// Copyright INRIA
  flag=0;
  if type(Sl,'short')=='r' then Sl=tf2ss(Sl),flag=1;end
  [A,B,C,D]=abcd(Sl);[nw,nb]=size(B);[nc,nw]=size(C);
  R=eye(size(D*D'))+D*D';
  [Z,H]=gfare(Sl);
  Ar=A+H*C;
  Bn=B+H*D;Bm=H;
  Rm12=inv(sqrtm(R));
  Cr=Rm12*C;Dn=Rm12*D;Dm=Rm12;
  N=syslin('c',Ar,Bn,Cr,Dn);
  M=syslin('c',Ar,Bm,Cr,Dm);
  if flag==1 then N=ss2tf(N);M=ss2tf(M);end
endfunction
