// -*- Mode: nsp -*-
// tests of thread_eval/thread_join: evaluation of nsp code in a
// thread with its own interpreter (stack and frames).

function y=somme(n)
  y=0; for i=1:n, y=y+i; end
endfunction

// two evaluations in parallel with an environment and a macro

code = ['s=0;';'for i=1:n, s = s + i; end';'r = somme(n);';'printf(""n=%d\n"",n);'];
t1 = thread_eval(code, env=hash(n=20000, somme=somme));
t2 = thread_eval(code, env=hash(n=10000, somme=somme));
[H1,ok1,e1,o1] = thread_join(t1);
[H2,ok2,e2,o2] = thread_join(t2);
if ~ok1 || ~ok2 then pause;end
if H1.s <> 20000*20001/2 || H1.r <> H1.s then pause;end
if H2.s <> 10000*10001/2 || H2.r <> H2.s then pause;end
if o1 <> "n=20000" || o2 <> "n=10000" then pause;end
if ~isempty(e1) then pause;end

// the variables of the calling interpreter are not modified

s = 7;
[H,ok] = thread_join(thread_eval('s=8;'));
if s <> 7 || H.s <> 8 then pause;end

// errors are caught in the thread

[H,ok,err] = thread_join(thread_eval(['a=1;';'b=undefined_var+1;']));
if ok then pause;end
if H.a <> 1 then pause;end
if isempty(err) then pause;end

// library macros loaded concurrently

ids=[]; for k=1:6, ids(k) = thread_eval('y=strsubst(""abc"",""b"",""z"");'); end
for k=1:6, [H,ok] = thread_join(ids(k)); if ~ok || H.y <> "azc" then pause;end; end

// deep recursion uses the C stack of the thread

function y=f(n); if n==0 then y=0; else y=1+f(n-1); end; endfunction
[H,ok] = thread_join(thread_eval('z=f(2000);', env=hash(f=f), stack_size=256));
if ~ok || H.z <> 2000 then pause;end

// unknown identifier

if execstr('thread_join(-1)', errcatch=%t) then pause;end

// thread_done, thread_wait_any and thread_cancel

id1 = thread_eval('while %t, end');
id2 = thread_eval('x=1;');
[id,H,ok] = thread_wait_any([id1,id2]);
if id <> id2 || ~ok || H.x <> 1 then pause;end
if thread_done(id1) then pause;end
if execstr('thread_done(id2)', errcatch=%t) then pause;end
thread_cancel(id1);
[H,ok,err] = thread_join(id1);
if ok then pause;end
if strindex(catenate(err),'thread_cancel') == [] then pause;end

// cancel cannot be caught by try/catch or execstr in the thread

id = thread_eval(['k=0;';
		  'try; while %t, k=k+1; end; catch; z=1; end;';
		  'ok2=execstr(''while %t, end'', errcatch=%t);';
		  'z=2;']);
while ~thread_done(id), thread_cancel(id); end
[H,ok] = thread_join(id);
if ok || H.iskey['z'] then pause;end

// a for loop is cancelled, also before the thread is started

id = thread_eval('for i=1:%inf, end');
thread_cancel(id);
[H,ok] = thread_join(id);
if ok then pause;end

// thread_done on several threads, thread_wait_any on all of them

ids0 = []; for k=1:4, ids0(k) = thread_eval(sprintf('y=%d;',k)); end
ids = ids0; got = [];
for k=1:4
  [id,H,ok] = thread_wait_any(ids);
  if ~ok || H.y <> find(ids0==id) then pause;end
  got(k) = id; ids(ids==id) = [];
end
if or(sort(got,'g','i') <> ids0) then pause;end

// errors

if execstr('thread_wait_any([])', errcatch=%t) then pause;end
if execstr('thread_cancel(-1)', errcatch=%t) then pause;end

// thread_join and thread_wait_any used as instructions

thread_join(thread_eval('x=1;'));
thread_wait_any(thread_eval('x=1;'));

// nsp_ncpus and parallel_map

if nsp_ncpus() < 1 then pause;end
function y=sq(x); y=x^2; endfunction
L = parallel_map(sq, list(1,2,3,4,5,6,7,8,9,10), nthreads=3);
for i=1:10, if L(i) <> i^2 then pause;end; end
L = parallel_map(sq, 1:5);
if length(L) <> 5 || L(5) <> 25 then pause;end
if length(parallel_map(sq, list())) <> 0 then pause;end
function y=g(x); y=h(x)+1; endfunction
function y=h(x); y=10*x; endfunction
L = parallel_map(g, list(1,2), env=hash(h=h));
if L(1) <> 11 || L(2) <> 21 then pause;end

// an error stops parallel_map and cancels the other evaluations

function y=bad(x); if x==3 then error('boom'); end; y=x; while x==5, end; endfunction
if execstr('L=parallel_map(bad, 1:6)', errcatch=%t) then pause;end
if strindex(catenate(lasterror()),'evaluation 3 failed') == [] then pause;end
