// Copyright (C) INRIA
//
// Derived from Scilab (https://www.scilab.org), file
// modules/cacsd/macros/specfact.sci
// This file is licensed under the CeCILL v2.1 (http://www.cecill.info).
// Pursuant to article 5.3.4 of the CeCILL v2.1, it is distributed in nsp
// under the GNU GPL, version 2 or any later version.

function [w0,l]=specfact(a,b,c,d)
  // Copyright INRIA
  r=d+d';w0=sqrtm(r);
  p=ricc(a-b/r*c,-b/r*b',c'/r*c,'cont');
  //a'*p+p*a+(c'-p*b)*inv(r)*(c-b'*p) is zero
  l=w0\(c-b'*p)
endfunction
