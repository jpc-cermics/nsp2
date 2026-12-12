// -*- Mode: nsp -*-
// Copyright (C) 2026 J.P Chancelier Cermics/Enpc
//
// This program is free software; you can redistribute it and/or modify
// it under the terms of the GNU General Public License as published by
// the Free Software Foundation; either version 2 of the License, or
// (at your option) any later version.

// Each interpreter has its own current graphic window: threads which
// draw in different windows do not mix their drawings and do not change
// the current window of the main interpreter.

// a thread changing its window does not change the one of the main interpreter
xset('window',5);
[H,ok,err]=thread_join(thread_eval('xset(''window'',7); w=xget(''window'');'));
if ~ok | H.w <> 7 then pause,end
if xget('window') <> 5 then pause,end
xdel(winsid());

// three threads draw n arcs each, in their own window, while the main
// interpreter has its own current window (9)
xset('window',9);
n=40;
code='xset(''window'',%d); for j=1:%d, xarc(0,1,1,1,0,360*64); end; w=xget(''window'');';
ids=[];
for k=1:3
  ids(k)=thread_eval(sprintf(code,k,n+k));
end
for k=1:3
  [H,ok,err]=thread_join(ids(k));
  if ~ok | H.w <> k then pause,end
end
// the main interpreter still has its window and nothing was drawn in it
if xget('window') <> 9 then pause,end
F=get_current_figure[];
if size(F.children,'*') <> 0 then pause,end
if size(winsid(),'*') <> 4 then pause,end
// each window contains the arcs of its thread only
for k=1:3
  xset('window',k);
  F=get_current_figure[];
  A=F.children(1);
  if size(A.children,'*') <> n+k then pause,end
end
xdel(winsid());
