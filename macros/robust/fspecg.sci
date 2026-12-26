// Copyright (C) INRIA
//
// Derived from Scilab (https://www.scilab.org), file
// modules/cacsd/macros/fspecg.sci
// This file is licensed under the CeCILL v2.1 (http://www.cecill.info).
// Pursuant to article 5.3.4 of the CeCILL v2.1, it is distributed in nsp
// under the GNU GPL, version 2 or any later version.

function [gm]=fspecg(g)
// gm=fspecg(g) : stable factorization.
// g and gm are continuous-time linear systems in state-space form.
//       gtild(g)*g = gtild(gm)*gm
//with gm stable.
// Imaginary-axis poles are forbidden.
//
//!
// Copyright INRIA
  [a,b,c,d]=abcd(g);
  a=-a;
  b=-b;
  h=[-a',c'*c;
     0*eye(a),a];
  x=ric_desc(h);h=[]
  gm=syslin('c',-a'+c'*c*x,-c',b'-d'*c*x,d')';
endfunction
