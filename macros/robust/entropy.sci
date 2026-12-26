// Copyright (C) INRIA
//
// Derived from Scilab 5.5.2 (https://www.scilab.org), file
// modules/cacsd/macros/entropy.sci
// This file is licensed under the CeCILL v2.1 (http://www.cecill.info).
// Pursuant to article 5.3.4 of the CeCILL v2.1, it is distributed in nsp
// under the GNU GPL, version 2 or any later version.

function [enx,X,Y,eny]=entropy(S,gama)
// Computation of the entropy at gama of a linear system S
// [enx,X,Y,eny]=entropy(S,gama)
// Copyright INRIA
  if type(S,'short')=='r' then S=tf2ss(S);end
  [A,B,C,D]=abcd(S);
  g1=1/gama;
  H=[A,g1*B*B';-g1*C'*C,-A'];
  [X,zero]=ric_desc(H);             //zero=A'*X+X*A+g1*g1*X*B*B'*X+C'*C;
  enx=sum(diag(X*B*B'));
  J=[A',g1*C'*C;-g1*B*B',-A];
  [Y,zero]=ric_desc(J);            //zero=A*Y+Y*A'+g1*g1*Y*C'*C*Y+B*B'
  eny=sum(diag(Y*C'*C));
endfunction
