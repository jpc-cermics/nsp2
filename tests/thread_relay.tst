// -*- Mode: nsp -*-
// Copyright (C) 2026 J.P Chancelier Cermics/Enpc
//
// This program is free software; you can redistribute it and/or modify
// it under the terms of the GNU General Public License as published by
// the Free Software Foundation; either version 2 of the License, or
// (at your option) any later version.

// test of the execution of an interface in the main thread on behalf
// of an interpreter running in a thread (thread_eval): the call is
// executed in the main thread but errors and output must go to the
// calling interpreter.

// create and link a shared library with test interfaces
rep=system('../bin/nsplibtool OBJS=thread_relay.o LIBRARY=libthread_relay > /dev/null');
if rep<> 0 then pause;end
ilib=addinter('./libthread_relay'+%shext,'libthread_relay');

// direct call in the main thread
if interp_id() <> 0 then pause;end
[m,id] = relay_test(1);
if ~m || id <> 0 then pause;end

// call relayed from a thread
code = ['me=interp_id();';'[m,id]=relay_test(1);';'relay_test(-1);'];
[H,ok,err,out] = thread_join(thread_eval(code));
if ok then pause;end                         // relay_test(-1) failed
if H.me == 0 then pause;end                  // thread has its own interpreter
if ~H.m then pause;end                       // executed in the main thread
if H.id <> H.me then pause;end               // with the interpreter of the thread
// output of the relayed calls is in the output of the thread
if size(out,'*') <> 2 then pause;end
if out(1) <> sprintf('relay: in_main=1 interp=%d',H.me) then pause;end
// error of the relayed call is in the error of the thread
if isempty(strindex(catenate(err),'relay error requested')) then pause;end
// the main interpreter is not affected
if interp_id() <> 0 then pause;end
if ~isempty(lasterror()) then pause;end

// several threads relaying calls at the same time
ids=[];
for k=1:4
  ids(k)=thread_eval('s=0; for i=1:20, [m,id]=relay_test(1); s=s+m; if id<>interp_id() then error(""bad id"");end; end');
end
for k=1:4
  [H,ok,err] = thread_join(ids(k));
  if ~ok || H.s <> 20 then pause;end
end

// the main loop keeps running (gtk/glib events are processed) while
// the main interpreter waits in thread_join for a thread which is
// busy in C code: a timeout of the main thread is called during the wait

global timeout_count;
timeout_count = 0;
function y=count_timeout()
  global timeout_count;
  timeout_count = timeout_count + 1;
  y=%t;
endfunction
tid = g_timeout_add(20,count_timeout);
tic();
[H,ok,err] = thread_join(thread_eval('c_sleep(1000);'));
dt = toc();
g_source_remove(tid);
if ~ok then pause;end
if dt < 0.9 then pause;end                    // thread_join waited for the C call
if timeout_count < 10 then pause;end          // about 50 calls expected during the wait

// unlink and clean files
ulink(ilib)
rep=system('../bin/nsplibtool OBJS=thread_relay.o LIBRARY=libthread_relay distclean > /dev/null');
