// Copyright (C) INRIA
//
// Derived from Scilab (https://www.scilab.org), file
// modules/cacsd/macros/dbphi.sci
// This file is licensed under the CeCILL v2.1 (http://www.cecill.info).
// Pursuant to article 5.3.4 of the CeCILL v2.1, it is distributed in nsp
// under the GNU GPL, version 2 or any later version.

function [db,phi]=dbphi(repf,mod)
  // Copyright INRIA
  if nargin==1 then mod='c',end
  phi=phasemag(repf,mod);
  db=20*log(abs(repf))/log(10);
endfunction
