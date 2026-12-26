// Copyright (C) INRIA
//
// Derived from Scilab (https://www.scilab.org), file
// modules/cacsd/macros/leqe.sci
// This file is licensed under the CeCILL v2.1 (http://www.cecill.info).
// Pursuant to article 5.3.4 of the CeCILL v2.1, it is distributed in nsp
// under the GNU GPL, version 2 or any later version.

function [K,Y,err]=leqe(P21,Qx)
// Copyright INRIA
  [A,B1,C2,D21]=abcd(P21);
  dom=P21.dom;
  [KT,Y,err]=leqr(syslin(dom,A',C2',B1',D21'),Qx);
  K=KT';
endfunction
