// Copyright (C) 2000- 2016 INRIA
//
// Derived from Scilab (https://www.scilab.org), file
// modules/cacsd/macros/smga.sci
// This file is licensed under the CeCILL v2.1 (http://www.cecill.info).
// Pursuant to article 5.3.4 of the CeCILL v2.1, it is distributed in nsp
// under the GNU GPL, version 2 or any later version.

function [a,b1,b2,c1,c2,d11,d12,d21,d22]=smga(slp,r)
// Matrix extractions (for use with h_inf,lft and other);
// Utility function
// Copyright INRIA
  if type(slp,'short')=='linearsys' then
    p=r(2),r=r(1),
    [s1,s2,t]=size(slp);
    [a,b,c,d]=abcd(slp);
    d=slp(5); // if it is of degree 0 we want a matrix.
    b1=b(:,1:s2-p),b2=b(:,s2-p+1:s2),
    c1=c(1:s1-r,:),c2=c(s1-r+1:s1,:),
    d11=coeff(d(1:s1-r,1:s2-p),0),
    d12=coeff(d(1:s1-r,s2-p+1:s2),0),
    d21=coeff(d(s1-r+1:s1,1:s2-p),0),
    d22=coeff(d(s1-r+1:s1,s2-p+1:s2),0)
  elseif type(slp,'short')=='r' then
    [nl,nk]=size(slp);
    k1=1:nl-r(1);
    k2=nl-r(1)+1:nl;
    m1=1:nk-r(2);
    m2=nk-r(2)+1:nk;
    a=slp(k1,m1);  //p11
    b1=slp(k1,m2); //p12
    b2=slp(k2,m1); //p21
    c1=slp(k2,m2); //p22
  end
endfunction
