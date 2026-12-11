// -*- Mode: nsp -*-
// Copyright (C) 2026 J.P Chancelier Cermics/Enpc
//
// This program is free software; you can redistribute it and/or modify
// it under the terms of the GNU General Public License as published by
// the Free Software Foundation; either version 2 of the License, or
// (at your option) any later version.

// [ids,state,detached]=thread_list(): the threads which are known.

function k=pos(ids,id)
  k=find(ids==id);
  if isempty(k) then k=0; end
endfunction

[ids,state,det]=thread_list();
if size(ids,'*') <> 0 | size(state,'*') <> 0 | size(det,'*') <> 0 then pause,end

long='s=0; for i=1:100000000, s=s+i; end';
a=thread_eval(long);
b=thread_eval(long,detach=%t);
c=thread_eval('s=1;');
// wait for the end of the short thread
n=0; while ~thread_done(c) & n < 100000, n=n+1; end
[ids,state,det]=thread_list();
if size(ids,'*') <> 3 then pause,end
ka=pos(ids,a);kb=pos(ids,b);kc=pos(ids,c);
if ka*kb*kc == 0 then pause,end
if state(ka) <> 'running' | state(kb) <> 'running' | state(kc) <> 'done' then pause,end
if det(ka) | ~det(kb) | det(kc) then pause,end
// the identifiers are in increasing order
if or(ids(2:$) <= ids(1:$-1)) then pause,end
// cancelled threads
thread_cancel([a,b]);
[ids,state,det]=thread_list();
ka=pos(ids,a);
if ka == 0 then pause,end
if ~or(state(ka)==['cancelling','done']) then pause,end
// join: the threads leave the list
[H,ok]=thread_join(a);
[H,ok]=thread_join(c);
n=0;
while size(thread_list(),'*') > 0 & n < 5000, [H,ok]=thread_join(thread_eval('s=1;')); n=n+1; end
ids=thread_list();
if size(ids,'*') <> 0 then pause,end
// the outputs are optional
thread_list();
