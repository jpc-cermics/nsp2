// -*- Mode: nsp -*-
// Copyright (C) 2026 J.P Chancelier Cermics/Enpc
//
// This program is free software; you can redistribute it and/or modify
// it under the terms of the GNU General Public License as published by
// the Free Software Foundation; either version 2 of the License, or
// (at your option) any later version.

// An error raised by a function called as an operand of a concatenation
// [C;f(x)] where C is a local variable: the operand C stayed on the stack
// after the error and pointed to the object destroyed when the frame of the
// function was deleted (invalid free reported by valgrind, segmentation
// fault later). Best checked with:
//  G_SLICE=always-malloc valgrind ../bin/scilex -ns -nw -e "exec('error_stack.tst');quit"

function C=st(x,ind), error('boom'); endfunction
function C=sts(L,ind)
  C=m2s([]);
  for k=1:length(L) do C=[C;st(L(k),ind)]; end
endfunction

for i=1:20 do
  ok = execstr('sts(list(1,2),0)',errcatch=%t);
  if ok then pause,end
  x=['p','q'];y=[x,x];
  if ~and(y==['p','q','p','q']) then pause,end
end
