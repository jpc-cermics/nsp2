// -*- Mode: nsp -*-
// Copyright (C) 2026 J.P Chancelier Cermics/Enpc
//
// This program is free software; you can redistribute it and/or modify
// it under the terms of the GNU General Public License as published by
// the Free Software Foundation; either version 2 of the License, or
// (at your option) any later version.

// Indexing of matrices in several threads: the work arrays used for the
// index vectors were shared by all the threads and an element could be
// read with the index of another thread.

code=['bad=0;';
      'c=[0.5;1.5];';
      'for i=1:20000';
      '  v=[i;i+1];';
      '  if v(1)<>i | v(2)<>i+1 then bad=bad+1; end';
      '  a=c(1); b=c(2);';
      '  if a<>0.5 | b<>1.5 then bad=bad+1; end';
      'end'];
ids=[];
for k=1:4
  ids(k)=thread_eval(code);
end
for k=1:4
  [H,ok,err]=thread_join(ids(k));
  if ~ok | H.bad <> 0 then pause,end
end
