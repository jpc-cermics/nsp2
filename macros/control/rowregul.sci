// Copyright (C) INRIA
//
// Derived from Scilab (https://www.scilab.org), file
// modules/cacsd/macros/rowregul.sci
// This file is licensed under the CeCILL v2.1 (http://www.cecill.info).
// Pursuant to article 5.3.4 of the CeCILL v2.1, it is distributed in nsp
// under the GNU GPL, version 2 or any later version.

function [Stmp,Ws]=rowregul(Sl,Alfa,Beta)
  //[Stmp,Ws]=regul(Sl) computes a polynomial-state-space postfilter 
  //Ws such that Stmp=Ws*Sl is proper and has D full rank
  //Poles at infinity of Sl are moved to -Alfa;
  //Zeros at infinity of Sl are moved to -Beta;
  //Sl is asummed right invertible i.e. ss2tf(Sl) full row rank
  //!
  // Copyright INRIA
  [Stmp,Ws]=colregul(Sl',Alfa,Beta);
  Stmp=Stmp';Ws=Ws';
endfunction
