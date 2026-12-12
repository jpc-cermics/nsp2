// -*- Mode: nsp -*-
// Copyright (C) 2026 J.P Chancelier Cermics/Enpc
//
// This program is free software; you can redistribute it and/or modify
// it under the terms of the GNU General Public License as published by
// the Free Software Foundation; either version 2 of the License, or
// (at your option) any later version.

// get_current_figure returns an object which stays valid when the current
// figure changes (it used to be the global current figure, destroyed when
// another figure becomes the current one).

xset('window',1);
xarc([0;1;1;1;0;360*64]);
F1=get_current_figure[];
xset('window',2);
F2=get_current_figure[];
xset('window',1);
xset('window',2);
xset('window',1);
// F1 and F2 are still usable
if F1.id <> 1 then pause,end
if F2.id <> 2 then pause,end
F1=0;F2=0;

// a thread gets the current figure while the current figure is changed
// again and again (by the main thread when it relays the calls of the thread)
code=['bad=0;';
      'for i=1:300';
      '  xset(''window'',1+modulo(i,2));';
      '  F=get_current_figure[];';
      '  if F.id < 1 | F.id > 2 then bad=bad+1; end';
      'end'];
id1=thread_eval(code);
id2=thread_eval(code);
for id=[id1,id2]
  [H,ok,err]=thread_join(id);
  if ~ok then printf("thread error: %s\n",catenate(err,sep=' | ')); pause,end
end
xdel(winsid());
