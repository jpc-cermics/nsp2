// Copyright (C) INRIA
//
// Derived from Scilab (https://www.scilab.org), file
// modules/cacsd/macros/lqg2stan.sci
// This file is licensed under the CeCILL v2.1 (http://www.cecill.info).
// Pursuant to article 5.3.4 of the CeCILL v2.1, it is distributed in nsp
// under the GNU GPL, version 2 or any later version.

function [P,m]=lqg2stan(P22,Q,R)
  //P = standard plant for LQG control problem
  //described by the triple (A,B,C)
  //  . 
  //  x = Ax + w1 + Bu   (resp x[n+1]= ... if dom='d')
  //  
  //  y = Cx + w2
  //
  //  cov(w1,w2)=R;
  //
  //  mininize (x,u)'Q(x,u)
  //
  // Copyright INRIA
  flag=0;
  if type(P22,'short')=='r' then
    P22=tf2ss(P22);flag=1;
  end
  P22=-P22;
  [A,B,C,D22]=abcd(P22);
  [nx,nu]=size(B);
  [ny,nx]=size(C);
  Qhalf=real(sqrtm(Q));
  Rhalf=real(sqrtm(R));
  B1=Rhalf(1:nx,:);D21=Rhalf(nx+1:nx+ny,:);
  B2=B;
  C1=Qhalf(:,1:nx);D12=Qhalf(:,nx+1:nx+nu);
  C2=C;
  D11=0*C1*B1;
  dom=P22(7);
  if isempty(dom) then
    printf("Warning: in lqg2stan, time domain assumed to be continuous\n");dom='c';end
  P=syslin(dom,A,real([B1,B2]),real([C1;C2]),real([D11,D12;D21,D22]));
  m=size(C2*B2);
  if flag==1 then
    P=ss2tf(P);
  end
endfunction
