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
