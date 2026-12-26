// Copyright (C) INRIA - Serge Steer
//
// Derived from Scilab (https://www.scilab.org), file
// modules/cacsd/macros/imrep2ss.sci
// This file is licensed under the CeCILL v2.1 (http://www.cecill.info).
// Pursuant to article 5.3.4 of the CeCILL v2.1, it is distributed in nsp
// under the GNU GPL, version 2 or any later version.

function sl=imrep2ss(v,deg)
  // Copyright INRIA

  // hankel
  [no,nv]=size(v);
  n=nv/2;
  ns1=no-1;n2=n-1;
  l=1;
  h=0*ones(n,n);
  for k=1:n do h(l:l+ns1,:)=v(:,k:k+n2),l=l+no,end
  //factorization
  if nargin==1 then [u,h1,v1,deg]=svd(h);else [u,h1,v1]=svd(h);end
  //extraction
  obs=u(:,1:deg);con=h1*v1';con=con(1:deg,:);
  //shift
  obstild=obs(no+1:n*no,:);obstild(n*no,deg)=0;
  sl=syslin('d',obs'*obstild,con(:,1),obs(1:no,:))
endfunction
