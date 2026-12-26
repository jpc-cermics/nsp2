// Copyright (C) INRIA
//
// Derived from Scilab (https://www.scilab.org), file
// modules/cacsd/macros/unobs.sci
// This file is licensed under the CeCILL v2.1 (http://www.cecill.info).
// Pursuant to article 5.3.4 of the CeCILL v2.1, it is distributed in nsp
// under the GNU GPL, version 2 or any later version.

function [dim,x]=unobs(A,C,tol)
  // n first columns of x span the unobservable
  // subspace of (A,C):
  //          dim  
  //          [*,*]
  // X'*A*X = [0,*]
  // 
  //    C*X = [0,*]
  // Copyright INRIA
  [p,vp]=size(A);tol=1.E-10*norm([A;C],1);
  [n,w]=contr(A',C',tol);
  x=[w(:,n+1:p),w(:,1:n)];
  dim=p-n;
endfunction
