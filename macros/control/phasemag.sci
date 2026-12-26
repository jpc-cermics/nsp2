// Copyright (C) INRIA
//
// Derived from Scilab (https://www.scilab.org), file
// modules/cacsd/macros/phasemag.sci
// This file is licensed under the CeCILL v2.1 (http://www.cecill.info).
// Pursuant to article 5.3.4 of the CeCILL v2.1, it is distributed in nsp
// under the GNU GPL, version 2 or any later version.

function [phi,db]=phasemag(z,mod)
  //
  // Copyright INRIA
  mod_def='c';//continuous representation
  //mod_def='m'   //representation modulo 360 degrees

  if nargout==2 then
    db=20*log(abs(z))/log(10),
  end
  if nargin <= 1 then
    mod=mod_def
  end
  //compute first phase value in  (-pi, pi]
  phi1=atan(imag(z(:,1)),real(z(:,1)))
  //compute phase increments in (-pi, pi]
  z=z(:,2:$) ./z(:,1:$-1)
  dphi=atan(imag(z),real(z))
  phi=cumsum([phi1,dphi],2)

  if part(mod,1) <> 'c' then
    // reset modulo 360
    phi=modulo(phi,2*%pi)
  end
  phi=phi*180/%pi;//transform in degree
endfunction
