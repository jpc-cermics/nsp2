// -*- Mode: nsp -*-
// Copyright (C) 2026 J.P Chancelier Cermics/Enpc
//
// This program is free software; you can redistribute it and/or modify
// it under the terms of the GNU General Public License as published by
// the Free Software Foundation; either version 2 of the License, or
// (at your option) any later version.

// sprintf of more than 4096 characters in threads: the buffer of sprintf
// is local to the thread and is freed when the thread ends.

code='s=catenate(string(1:3000),sep='',''); r=sprintf(''a%sb'',s); n=length(r); n2=length(s);';
for k=1:8
  [H,ok,err,out]=thread_join(thread_eval(code));
  if ~ok then pause,end
end
// the result is right in a thread
[H,ok,err,out]=thread_join(thread_eval('s=catenate(string(1:3000),sep='','');r=sprintf(''a%sb'',s);if length(r)<>length(s)+2 then error(''bad length'');end'));
if ~ok then pause,end
// and in the main interpreter after the threads
s=catenate(string(1:3000),sep=',');
if length(sprintf('a%sb',s)) <> length(s)+2 then pause,end
