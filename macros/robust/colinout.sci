// Copyright (C) INRIA
//
// Derived from Scilab (https://www.scilab.org), file
// modules/cacsd/macros/colinout.sci
// This file is licensed under the CeCILL v2.1 (http://www.cecill.info).
// Pursuant to article 5.3.4 of the CeCILL v2.1, it is distributed in nsp
// under the GNU GPL, version 2 or any later version.

function [Inn,X,Gbar]=colinout(G)
// Copyright INRIA
  [Innt,Xt,Gbart]=rowinout(G');
  Inn=Innt';X=Xt';Gbar=Gbart';
endfunction
