// Copyright (C) INRIA
//
// Derived from Scilab (https://www.scilab.org), file
// modules/cacsd/macros/sm2des.sci
// This file is licensed under the CeCILL v2.1 (http://www.cecill.info).
// Pursuant to article 5.3.4 of the CeCILL v2.1, it is distributed in nsp
// under the GNU GPL, version 2 or any later version.

function des=sm2des(sysmat,n)
  // Generalized system-matrix to descriptor
  // sysmat=[-s E + A , B; C , D]
  // des=list('des',A,B,C,D,E)
  // n=size(A) (assumed square) (optional parameter)
  // Copyright INRIA

  [nl,nc]=size(sysmat);
  E=-coeff(sysmat,1);
  if nargin==1 then
    k=nc;n=k;
    while E(:,k)==0*E(:,k) do
      k=k-1;n=k;
    end
    l=nl;n1=l;
    while E(l,:)==0*E(l,:) do
      l=l-1;n1=l;
    end
  end
  if n1 <> n then printf("Warning:cannot find n!\n");end
  E=E(1:n,1:n);
  A=coeff(sysmat(1:n,1:n),0);
  B=coeff(sysmat(1:n,n+1:nc),0);
  C=coeff(sysmat(n+1:nl,1:n),0);
  D=coeff(sysmat(n+1:nl,n+1:nc),0);
  des=tlist(['des','A','B','C','D','E'],A,B,C,D,E);
endfunction
