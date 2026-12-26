// Copyright (C) INRIA
//
// Derived from Scilab (https://www.scilab.org), file
// modules/cacsd/macros/dcf.sci
// This file is licensed under the CeCILL v2.1 (http://www.cecill.info).
// Pursuant to article 5.3.4 of the CeCILL v2.1, it is distributed in nsp
// under the GNU GPL, version 2 or any later version.

function [n,m,x,y,nt,mt,xt,yt]=dcf(g,polf,polc,tol)
//[n,m,x,y,nt,mt,xt,yt]=dcf(g,[polf,polc,[tol]]) returns eight
//stable systems (n,m,x,y,nt,mt,xt,yt) for the doubly coprime factorization
//
//                 !xt  -yt! ! m  y !
//                 !       !*!      ! = eye
//                 !-nt  mt! ! n  x !
// G must be stabilizable and detectable.
// See copfac for a description of parameters.
//!
// Copyright INRIA

  n1=contr(g(2),g(3)),n2=contr(g(2)',g(4)'),
  select nargin,
   case 1 then
    polc=-ones(1,n1),polf=-ones(1,n2),tol=1000*%eps,
   case 2 then
    tol=polf,polc=-ones(1,n1),polf=-ones(1,n2),
   case 3 then tol=1000*%eps,
  end,
  [n,m,xt,yt]=copfac(g,polf,polc,tol),
  [nt,mt,x,y]=copfac(g',polc,polf,tol),
  nt=nt',mt=mt',x=x',y=y',
endfunction
