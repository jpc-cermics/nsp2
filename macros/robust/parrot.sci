// Copyright (C) INRIA - F. Delebecque
//
// Derived from Scilab (https://www.scilab.org), file
// modules/cacsd/macros/parrot.sci
// This file is licensed under the CeCILL v2.1 (http://www.cecill.info).
// Pursuant to article 5.3.4 of the CeCILL v2.1, it is distributed in nsp
// under the GNU GPL, version 2 or any later version.

function [Kopt,gamaopt]=parrot(D,r)
//Given a matrix D partionned as [D11 D12
//                                D21 D22]
//where size(D22)=r=[r1,r2]
//compute a matrix K such that
//largest singular value of [D11 D12
//                           D21 D22+K]
//is minimal (Parrot's theorem)
//F.D. (1990)
//!
// Copyright INRIA
  [l,k]=size(D);
  l1=1:(l-r(1));
  l2=(l-r(1)+1):l;
  k1=1:(k-r(2))
  k2=(k-r(2)+1):k;
  D11=D(l1,k1);
  D12=D(l1,k2);
  D21=D(l2,k1);
  D22=D(l2,k2);
  D1=[D11,D12];D2=[D11;D21];
  gamaopt=max( max(svd(D1)),max(svd(D2)) );
  Kopt=-D22-D21*inv(gamaopt*gamaopt*eye(size(D11'*D11))-D11'*D11)*D11'*D12;
endfunction
