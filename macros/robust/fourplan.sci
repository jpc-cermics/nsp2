// Copyright (C) INRIA
//
// Derived from Scilab (https://www.scilab.org), file
// modules/cacsd/macros/fourplan.sci
// This file is licensed under the CeCILL v2.1 (http://www.cecill.info).
// Pursuant to article 5.3.4 of the CeCILL v2.1, it is distributed in nsp
// under the GNU GPL, version 2 or any later version.

function [P11,P12,P21,P22]=fourplan(P,r)
//returns the four plants associated with the augmented plant P.
// r is the size of P22 and P=[P11,P12;P21,P22].
// Copyright INRIA
  [A,B1,B2,C1,C2,D11,D12,D21,D22]=smga(P,r);
  dom=P(7);
  P11=syslin(dom,A,B1,C1,D11);
  P12=syslin(dom,A,B2,C1,D12);
  P21=syslin(dom,A,B1,C2,D21);
  P22=syslin(dom,A,B2,C2,D22);
endfunction
