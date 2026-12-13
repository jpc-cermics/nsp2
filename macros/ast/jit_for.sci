function ok=jit_for(key,lv,rng,body)
// Prototype of an automatic JIT for a for loop, called by EvalFor (when
// enabled with jit_enable) as
//   ok=jit_for(key,loopvar,range,body_text)
// key is the address of the loop node (as a string), body the text of
// the whole for statement (string column). The variables of the calling frame used by the loop
// are read with acquire; if the loop is in the supported subset of
// ast_ccode and all these variables are real matrices, it is compiled
// (cache on key + sizes), run, and the modified variables are written
// back in the calling frame with resume. Then ok=%t and the interpreter
// must not run the loop. Any other case returns ok=%f (the loop is
// then interpreted as usual).
//  Limits: a variable assigned in the
// loop must exist before it (no temporaries leaking out of the loop).
  ok=%f;
  global jit_cache jit_verbose
  if type(jit_cache,'short')<>'h' then jit_cache=hash(10);end
  n=size(rng,'*');
  if n < 1 then return;end
  ka='a'+key;
  if ~jit_cache.iskey[ka] then
    jit_cache(ka)=jit_analyse(key,lv,body);
  end
  A=jit_cache(ka);
  global jit_verbose;if ~isempty(jit_verbose) then printf('jit body:\n%s\n',catenate(body,sep='\n'));end
  if ~A.ok then return;end
  // values of the variables of the calling frame
  nin=size(A.ins,'*');
  sig=key;
  for k=1:nin do
    nm=A.ins(k);
    if ~exists(nm,'callers') then return;end
    x=acquire(nm);
    if type(x,'short')<>'m' then return;end
    if ~isreal(x) then return;end
    execstr(sprintf('v%d=x;',k));
    sig=sig+sprintf('_%s%dx%d',nm,size(x,1),size(x,2));
  end
  if ~jit_cache.iskey[sig] then
    jit_cache(sig)=jit_compile(key,lv,A,sig,size(jit_cache.__keys,'*'));
  end
  fn=jit_cache(sig);
  if fn == '' then return;end
  // run the compiled loop
  nout=size(A.outs,'*');
  args='';
  for k=1:nin do args=args+sprintf('v%d,',k);end
  args=part(args,1:length(args)-1);
  lhs='['+strcat('o'+string(1:nout),',')+']';
  ok=execstr(lhs+'='+fn+'_c('+args+');',errcatch=%t);
  if ~ok then lasterror();return;end
  for j=1:nout do
    ok=execstr(sprintf('resume(%s=o%d);',A.outs(j),j),errcatch=%t);
  end
  resume(lv=rng($));
  ok=%t;
endfunction

function A=jit_analyse(key,lv,body)
// variables read/written by the loop body
  A=hash(ok=%f);
  // body is the whole for statement
  text=['function jlp'+key+'()';body;'endfunction'];
  ok=execstr(text,errcatch=%t);
  if ~ok then lasterror();return;end
  execstr('f=jlp'+key);
  [ok1,H]=ast_function_vars(pl2ast(f));
  all=H.all.__keys;
  lhs=H.lhs.__keys;
  lhs=setdiff(lhs,lv);
  all=setdiff(all,lv);
  // names which are variables of the caller (the others are functions)
  ins=m2s([]);
  for k=1:size(all,'*') do
    if exists(all(k),'callers') then
      x=acquire(all(k));
      if type(x,'short')=='m' then ins=[ins;all(k)];
      elseif type(x,'short')<>'pl' then return;
      end
    elseif ~isempty(find(lhs==all(k))) then
      // assigned but not defined before the loop
      return;
    end
  end
  A=hash(ok=%t,ins=ins,outs=lhs(:),body=body);
endfunction

function fn=jit_compile(key,lv,A,sig,num)
// compile the loop for the sizes of the variables of the calling frame
  fn='';
  shapes=hash(10);
  ins=A.ins;
  for k=1:size(ins,'*') do
    x=acquire(ins(k));
    if ~(size(x,1)==1 & size(x,2)==1) then shapes(ins(k))=[size(x,1),size(x,2)];end
  end
  fn='jl'+key+'_'+string(num);
  outs=A.outs;
  text=['function ['+strcat(outs,',')+']='+fn+'('+strcat(ins,',')+')';
	A.body;'endfunction'];
  ok=execstr(text,errcatch=%t);
  if ~ok then lasterror();fn='';return;end
  execstr('f='+fn);
  dir=file('join',[getenv('TMPDIR','/tmp'),'nsp_jit']);
  ok=execstr('ast_cbuild(f,dir,shapes);',errcatch=%t);
  if ~ok then
    msg=lasterror();
    global jit_verbose
    if ~isempty(jit_verbose) then printf('jit: %s\n',catenate(msg,sep=' '));end
    fn='';
  end
endfunction
