// -*- Mode: nsp -*-
// Copyright (C) 2026 J.P Chancelier Cermics/Enpc
//
// This program is free software; you can redistribute it and/or modify
// it under the terms of the GNU General Public License as published by
// the Free Software Foundation; either version 2 of the License, or
// (at your option) any later version.

// thread_eval(..., detach=%t): the thread releases its resources when it
// ends, it cannot be joined.

function ok=known(id)
  ok = execstr('thread_done(id);',errcatch=%t);
  if ~ok then lasterror(); end
endfunction

// a thread which is not detached is still joined as before
[H,ok]=thread_join(thread_eval('x=3;'));
if ~ok | H.x <> 3 then pause,end

// a detached thread cannot be joined, even when it is still running
id=thread_eval('s=0; for i=1:100000000, s=s+i; end',detach=%t);
if execstr('thread_join(id);',errcatch=%t) then pause,end
msg=lasterror();
if isempty(strindex(catenate(msg),'detached')) then pause,end
if execstr('thread_wait_any(id);',errcatch=%t) then pause,end
lasterror();
// it can be cancelled, then it disappears by itself
thread_cancel(id);
n=0;
while known(id) & n < 5000, [H,ok]=thread_join(thread_eval('s=1;')); n=n+1; end
if known(id) then pause,end
// once finished, the identifier is unknown
if execstr('thread_cancel(id);',errcatch=%t) then pause,end
lasterror();

// many detached threads which finish by themselves
ids=[];
for k=1:50, ids(k)=thread_eval('s=1;',detach=%t); end
n=0;
while or(known(ids(1))) & n < 5000, [H,ok]=thread_join(thread_eval('s=1;')); n=n+1; end
// the other ones are finished too, or finish soon
for k=1:50
  n=0;
  while known(ids(k)) & n < 5000, [H,ok]=thread_join(thread_eval('s=1;')); n=n+1; end
  if known(ids(k)) then pause,end
end
