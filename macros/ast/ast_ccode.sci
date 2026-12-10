function [code,ins,outs,shin,shout]=ast_ccode(f,shapes,bounds=%t)
// prototype: generate a C kernel from a nsp function f restricted to
// real scalars and real matrices/vectors of fixed size.
//   [code,ins,outs,shin,shout]=ast_ccode(f,shapes)
// shapes is a hash giving the size [m,n] of the matrix inputs
// (an input which is not in shapes is a scalar). The sizes of the
// other variables are inferred and must not change.
// Supported: = , for a:b, if/else, + - * / .* ./ ' unary -, comparisons
// on scalars, a(i), a(i,j) (read and write), zeros(m,n), ones(m,n), and
// sin cos sqrt abs exp log (elementwise). Anything else raises an
// error with the line number.
// Matrices are stored by columns, like in nsp.
// bounds=%t (default): the C code checks at run time that the indices
// are in range and returns an error message through err__ (the check is
// omitted when the index is a constant or a loop variable whose range
// is known; a constant index out of range is rejected when compiling).
// The kernel returns 0 when everything is fine and 1 on an index error.

  if nargin < 2 then shapes=hash(1);end
  global cc_env cc_pre cc_decl cc_n cc_ro cc_bounds cc_range cc_loopv
  cc_env=hash(10);cc_pre=m2s([]);cc_decl=m2s([]);cc_n=0;cc_ro=m2s([]);
  cc_bounds=bounds;cc_range=hash(10);cc_loopv=m2s([]);

  OPS=hash(10);
  OPS('+')='+';OPS('-')='-';OPS('*')='*';OPS('/')='/';
  OPS('.*')='*';OPS('./')='/';
  OPS('>')='>';OPS('<')='<';OPS('>=')='>=';OPS('<=')='<=';
  OPS('==')='==';OPS('<>')='!=';OPS('&')='&&';OPS('|')='||';
  FUNS=hash(10);
  FUNS('sin')='sin';FUNS('cos')='cos';FUNS('sqrt')='sqrt';FUNS('abs')='fabs';
  FUNS('exp')='exp';FUNS('log')='log';

  function reject(ast,msg)
    error(sprintf('ast_ccode: line %d: %s',ast.get_line[],msg));
  endfunction

  function r=isscal(sh)
    r= (sh(1)==1 & sh(2)==1);
  endfunction

  function name=newtmp(sh)
  // declare a new temporary matrix
    global cc_decl cc_n
    cc_n=cc_n+1;
    name=sprintf('t%d__',cc_n);
    cc_decl=[cc_decl;sprintf('double %s[%d] = {0};',name,sh(1)*sh(2))];
  endfunction

  function addpre(lines)
    global cc_pre
    cc_pre=[cc_pre;lines];
  endfunction

  function checkidx(ast,node,name,sk,lim)
  // add a run time check that index sk (C expression, ast node node)
  // is in [1,lim] when it cannot be verified at compile time.
    global cc_bounds cc_range
    if node.is['NUMBER'] then
      v=evstr(node.get_str[]);
      if v < 1 | v > lim | v<>int(v) then
	reject(ast,sprintf('index %s out of range [1,%d] for %s',node.get_str[],lim,name));
      end
      return;
    end
    if ~cc_bounds then return;end
    if node.is['NAME'] then
      if cc_range.iskey[sk] then
	r=cc_range(sk);
	if ~isempty(r) then
	  if r(1)>=1 & r(2)<=lim then return;end
	end
      end
    end
    addpre('if ( (int)('+sk+') < 1 || (int)('+sk+') > '+string(lim)+' ) { snprintf(err__,128,""'+name+': index %d out of range [1,'+string(lim)+'] (line '+string(ast.get_line[])+')"",(int)('+sk+')); return 1; }');
  endfunction

  function s=elt(a,sh)
  // access to the k__-th element of a (scalars are broadcast)
    if isscal(sh) then s=a; else s=a+'[k__]';end
  endfunction

  function [sh,s]=ew(ast,op,a,sa,b,sb)
  // elementwise operation with broadcast of scalars
    if isscal(sa) then sh=sb; elseif isscal(sb) then sh=sa;
    elseif and(sa==sb) then sh=sa;
    else reject(ast,sprintf('incompatible sizes (%d,%d) and (%d,%d)',sa(1),sa(2),sb(1),sb(2)));end
    t=newtmp(sh);
    addpre(sprintf('for ( k__ = 0 ; k__ < %d ; k__++ ) %s[k__] = %s %s %s;',sh(1)*sh(2),t,elt(a,sa),op,elt(b,sb)));
    s=t;
  endfunction

  function [sh,s]=ce(ast)
  // returns the size sh and the C expression (scalar) or array name (matrix)
    global cc_env cc_pre cc_decl cc_n
    op=ast.get_opname[];
    L=ast.get_args[];
    if ast.get_op[]==%ast.QUOTE_OP then op='QUOTE_OP';end
    select op
     case 'NUMBER' then
      sh=[1,1];s=ast.get_str[];
     case 'NAME' then
      name=ast.get_str[];
      if ~cc_env.iskey[name] then reject(ast,'variable '+name+' used before being defined');end
      sh=cc_env(name);s=name;
     case 'PARENTH' then
      [sh,s]=ce(L(1));
      if isscal(sh) then s='('+s+')';end
     case 'QUOTE_OP' then
      [sh,a]=ce(L(1));
      if ~isscal(sh) then
	t=newtmp(sh);
	addpre(sprintf('for ( j__ = 0 ; j__ < %d ; j__++ ) for ( i__ = 0 ; i__ < %d ; i__++ ) %s[j__+i__*%d] = %s[i__+j__*%d];',...
		       sh(2),sh(1),t,sh(2),a,sh(1)));
	s=t;sh=[sh(2),sh(1)];
      else s=a;end
     case 'CALLEVAL' then
      name=L(1).get_str[];
      args=L(2).get_args[];
      if cc_env.iskey[name] then
	// indexing a(i) or a(i,j) gives a scalar
	sa=cc_env(name);
	idx=m2s([]);
	for k=1:length(args) do
	  [shk,sk]=ce(args(k));
	  if ~isscal(shk) then reject(ast,'index must be a scalar');end
	  lim=sa(1)*sa(2);if length(args)==2 then lim=sa(k);end
	  checkidx(ast,args(k),name,sk,lim);
	  idx=[idx;'((int)('+sk+')-1)'];
	end
	select size(idx,'*')
	 case 1 then s=name+'['+idx(1)+']';
	 case 2 then s=name+'['+idx(1)+'+'+idx(2)+'*'+string(sa(1))+']';
	else reject(ast,'a(i) or a(i,j) expected');end
	sh=[1,1];
      elseif or(name==['zeros','ones']) then
	if length(args)<>2 | ~args(1).is['NUMBER'] | ~args(2).is['NUMBER'] then
	  reject(ast,name+' needs two numeric constants');
	end
	sh=[evstr(args(1).get_str[]),evstr(args(2).get_str[])];
	v='0';if name=='ones' then v='1';end
	if isscal(sh) then s=v;
	else
	  t=newtmp(sh);
	  addpre(sprintf('for ( k__ = 0 ; k__ < %d ; k__++ ) %s[k__] = %s;',sh(1)*sh(2),t,v));
	  s=t;
	end
      elseif FUNS.iskey[name] then
	if length(args)<>1 then reject(ast,name+' needs one argument');end
	[sh,a]=ce(args(1));
	if isscal(sh) then s=FUNS(name)+'('+a+')';
	else
	  t=newtmp(sh);
	  addpre(sprintf('for ( k__ = 0 ; k__ < %d ; k__++ ) %s[k__] = %s(%s[k__]);',sh(1)*sh(2),t,FUNS(name),a));
	  s=t;
	end
      else
	reject(ast,'function '+name+' not supported');
      end
     case 'ARGS' then
      reject(ast,'unexpected arguments list');
     else
      if length(L)==1 & op=='-' then
	[sh,a]=ce(L(1));
	if isscal(sh) then s='(-'+a+')';
	else [sh,s]=ew(ast,'-','0',[1,1],a,sh);end
      elseif OPS.iskey[op] & length(L)==2 then
	[sa,a]=ce(L(1));[sb,b]=ce(L(2));
	if or(op==['>','<','>=','<=','==','<>','&','|']) then
	  if ~isscal(sa) | ~isscal(sb) then reject(ast,'comparison of matrices not supported');end
	  sh=[1,1];s='('+a+' '+OPS(op)+' '+b+')';
	elseif isscal(sa) & isscal(sb) then
	  sh=[1,1];s='('+a+' '+OPS(op)+' '+b+')';
	elseif op=='*' & ~isscal(sa) & ~isscal(sb) then
	  // matrix product
	  if sa(2)<>sb(1) then reject(ast,sprintf('product of (%d,%d) by (%d,%d)',sa(1),sa(2),sb(1),sb(2)));end
	  sh=[sa(1),sb(2)];t=newtmp(sh);
	  addpre(sprintf('for ( j__ = 0 ; j__ < %d ; j__++ ) for ( i__ = 0 ; i__ < %d ; i__++ ) { double s__ = 0; for ( l__ = 0 ; l__ < %d ; l__++ ) s__ += %s[i__+l__*%d] * %s[l__+j__*%d]; %s[i__+j__*%d] = s__; }',...
			 sh(2),sh(1),sa(2),a,sa(1),b,sb(1),t,sh(1)));
	  if isscal(sh) then s=t+'[0]'; else s=t;end
	elseif op=='/' & ~isscal(sb) then
	  reject(ast,'division by a matrix not supported');
	else
	  [sh,s]=ew(ast,OPS(op),a,sa,b,sb);
	end
      else
	reject(ast,'operator '+op+' not supported');
      end
    end
  endfunction

  function C=stmts(ast,ind)
    C=m2s([]);
    L=ast.get_args[];
    for k=1:length(L) do
      C=[C;stmt(L(k),ind)];
    end
  endfunction

  function C=flush(ind,last)
  // pre lines followed by the statement
    global cc_pre
    C=[];
    for k=1:size(cc_pre,'*') do C=[C;ind+cc_pre(k)];end
    cc_pre=m2s([]);
    C=[C;ind+last];
  endfunction

  function declare(name,sh)
    global cc_env cc_decl
    cc_env(name)=sh;
    if isscal(sh) then
      cc_decl=[cc_decl;'double '+name+' = 0;'];
    else
      cc_decl=[cc_decl;sprintf('double %s[%d] = {0};',name,sh(1)*sh(2))];
    end
  endfunction

  function C=stmt(ast,ind)
    global cc_env cc_pre cc_ro cc_range cc_loopv
    op=ast.get_opname[];
    L=ast.get_args[];
    if or(ast.get_op[]==[%ast.SEMICOLON_OP,%ast.COMMA_OP,%ast.RETURN_OP,%ast.SEMICOLON_RET_OP,%ast.COMMA_RET_OP]) then
      C=stmt(L(1),ind);return;
    end
    cc_pre=m2s([]);
    select op
     case '=' then
      mlhs=L(1).get_args[];
      if length(mlhs)<>1 then reject(ast,'only one left hand side supported');end
      lhs=mlhs(1);
      [sh,s]=ce(L(2));
      if lhs.get_opname[]=='NAME' then
	name=lhs.get_str[];
	if or(name==cc_loopv) then reject(ast,'loop variable '+name+' cannot be modified');end
	if cc_env.iskey[name] then
	  if or(cc_env(name)<>sh) then
	    reject(ast,sprintf('size of %s cannot change: (%d,%d) -> (%d,%d)',name,cc_env(name)(1),cc_env(name)(2),sh(1),sh(2)));
	  end
	  if ~isscal(sh) & or(name==cc_ro) then reject(ast,'matrix input '+name+' is read only');end
	else
	  declare(name,sh);
	end
	if isscal(sh) then C=flush(ind,name+' = '+s+';');
	else C=flush(ind,sprintf('for ( k__ = 0 ; k__ < %d ; k__++ ) %s[k__] = %s[k__];',sh(1)*sh(2),name,s));end
      elseif lhs.get_opname[]=='CALLEVAL' then
	name=lhs.get_args[](1).get_str[];
	if ~cc_env.iskey[name] then reject(ast,'variable '+name+' used before being defined');end
	if or(name==cc_ro) then reject(ast,'matrix input '+name+' is read only');end
	if ~isscal(sh) then reject(ast,'a(i)=expr: expr must be a scalar');end
	args=lhs.get_args[](2).get_args[];
	sa=cc_env(name);
	idx=m2s([]);
	for k=1:length(args) do
	  [shk,sk]=ce(args(k));
	  if ~isscal(shk) then reject(ast,'index must be a scalar');end
	  lim=sa(1)*sa(2);if length(args)==2 then lim=sa(k);end
	  checkidx(ast,args(k),name,sk,lim);
	  idx=[idx;'((int)('+sk+')-1)'];
	end
	select size(idx,'*')
	 case 1 then C=flush(ind,name+'['+idx(1)+'] = '+s+';');
	 case 2 then C=flush(ind,name+'['+idx(1)+'+'+idx(2)+'*'+string(sa(1))+'] = '+s+';');
	else reject(ast,'a(i) or a(i,j) expected');end
      else
	reject(ast,'unsupported left hand side');
      end
     case 'for' then
      r=L(2).get_args[];
      if L(2).get_opname[]<>':' | length(r)<>2 then reject(ast,'for range must be a:b');end
      v=L(1).get_str[];
      [s1,a]=ce(r(1));[s2,b]=ce(r(2));
      if ~isscal(s1) | ~isscal(s2) then reject(ast,'for bounds must be scalars');end
      if ~cc_env.iskey[v] then declare(v,[1,1]);end
      if or(v==cc_loopv) then reject(ast,'loop variable '+v+' already used by an enclosing loop');end
      cc_range(v)=[];
      if r(1).is['NUMBER'] & r(2).is['NUMBER'] then cc_range(v)=[evstr(a),evstr(b)];end
      cc_loopv=[cc_loopv;v];
      head=flush(ind,sprintf('for ( %s = %s ; %s <= %s ; %s++ ) {',v,a,v,b,v));
      C=[head;stmts(L(3),ind+'  ');ind+'}'];
      cc_loopv=setdiff(cc_loopv,v);cc_range(v)=[];
     case 'if' then
      [sc,c]=ce(L(1));
      if ~isscal(sc) then reject(ast,'condition must be a scalar');end
      C=flush(ind,'if ( '+c+' ) {');
      C=[C;stmts(L(2),ind+'  ')];
      if length(L)>=3 then
	C=[C;ind+'} else {';stmts(L(3),ind+'  ')];
      end
      C=[C;ind+'}'];
     case 'COMMENT' then
      C=m2s([]);
     else
      reject(ast,'statement '+op+' not supported');
    end
  endfunction

  ast=pl2ast(f);
  L=ast.get_args[];
  // L(1): [outs] = name(ins) ; L(2): statements
  head=L(1).get_args[];
  outs=m2s([]);ins=m2s([]);
  mo=head(1).get_args[];
  for k=1:length(mo) do outs=[outs;mo(k).get_str[]];end
  fe=head(2).get_args[];
  name=fe(1).get_str[];
  for k=2:length(fe) do ins=[ins;fe(k).get_str[]];end
  // inputs
  args=m2s([]);shin=[];
  for k=1:size(ins,'*') do
    sh=[1,1];
    if shapes.iskey[ins(k)] then sh=shapes(ins(k));end
    shin=[shin;sh(:)'];
    cc_env(ins(k))=sh;
    if isscal(sh) then args=[args;'double '+ins(k)];
    else args=[args;'const double *'+ins(k)];cc_ro=[cc_ro;ins(k)];end
  end
  body=stmts(L(2),'  ');
  // outputs
  shout=[];tail=m2s([]);
  for k=1:size(outs,'*') do
    if ~cc_env.iskey[outs(k)] then error(sprintf('ast_ccode: output %s is not defined',outs(k)));end
    sh=cc_env(outs(k));shout=[shout;sh(:)'];
    args=[args;'double *'+outs(k)+'_'];
    if isscal(sh) then tail=[tail;'  *'+outs(k)+'_ = '+outs(k)+';'];
    else tail=[tail;sprintf('  for ( k__ = 0 ; k__ < %d ; k__++ ) %s_[k__] = %s[k__];',sh(1)*sh(2),outs(k),outs(k))];end
  end
  decl=m2s([]);
  for k=1:size(cc_decl,'*') do decl=[decl;'  '+cc_decl(k)];end
  args=[args;'char *err__'];
  // declare only the loop indices which are used (no unused variable warnings)
  txt=catenate([decl;body;tail],sep=' ');
  used=m2s([]);
  for v=['i__','j__','k__','l__'] do
    if ~isempty(strindex(txt,v)) then used=[used;v];end
  end
  idecl=m2s([]);
  if ~isempty(used) then idecl='  int '+catenate(used,sep=', ')+';';end
  code=['static int '+name+'_kernel('+catenate(args,sep=', ')+')';'{';
	idecl;decl;body;tail;'  return 0;';'}'];
endfunction

function [name]=ast_cbuild(f,dir,shapes,bounds=%t)
// prototype: compile a nsp function f (real scalars/matrices of fixed size)
// to C, build an interface with ilib_build in directory dir and load it.
// The new function is available under the name  <f>_c.
// shapes is a hash giving the sizes [m,n] of the matrix inputs,
// e.g. hash(A=[3,3],x=[3,1]).
// bounds=%t (default) generates run time checks of the indices.
  if nargin < 2 then dir=file('join',[getenv('TMPDIR','/tmp'),'ast_cbuild']);end
  if nargin < 3 then shapes=hash(1);end
  [code,ins,outs,shin,shout]=ast_ccode(f,shapes,bounds=bounds);
  ast=pl2ast(f);
  name=ast.get_args[](1).get_args[](2).get_args[](1).get_str[];
  nin=size(ins,'*');nout=size(outs,'*');
  W=['#include <math.h>';'#include <stdio.h>';'#include <nsp/nsp.h>';'#include <nsp/objects.h>';'#include <nsp/interf.h>';'';
     code;'';
     'int int_'+name+'_c(Stack stack, int rhs, int opt, int lhs)';'{'];
  call=m2s([]);
  for k=1:nin do
    if shin(k,1)==1 & shin(k,2)==1 then
      W=[W;sprintf('  double x%d;',k);
	 sprintf('  if ( GetScalarDouble(stack,%d,&x%d) == FAIL ) return RET_BUG;',k,k)];
      call=[call;sprintf('x%d',k)];
    else
      W=[W;sprintf('  NspMatrix *X%d;',k);
	 sprintf('  if ( (X%d = GetRealMat(stack,%d)) == NULLMAT ) return RET_BUG;',k,k);
	 sprintf('  if ( X%d->m != %d || X%d->n != %d ) { Scierror(""Error: argument %d must be %dx%d\\n""); return RET_BUG; }',k,shin(k,1),k,shin(k,2),k,shin(k,1),shin(k,2))];
      call=[call;sprintf('X%d->R',k)];
    end
  end
  for k=1:nout do
    if shout(k,1)==1 & shout(k,2)==1 then
      W=[W;sprintf('  double y%d;',k)];
      call=[call;sprintf('&y%d',k)];
    else
      W=[W;sprintf('  NspMatrix *Y%d;',k);
	 sprintf('  if ( (Y%d = nsp_matrix_create(NVOID,''r'',%d,%d)) == NULLMAT ) return RET_BUG;',k,shout(k,1),shout(k,2))];
      call=[call;sprintf('Y%d->R',k)];
    end
  end
  W=[W;sprintf('  CheckRhs(%d,%d);CheckLhs(%d,%d);',nin,nin,nout,nout)];
  W=[W;'  char err[128];';
     '  if ( '+name+'_kernel('+catenate([call;'err'],sep=', ')+') ) { Scierror(""Error: %s\\n"",err); return RET_BUG; }'];
  for k=1:nout do
    if shout(k,1)==1 & shout(k,2)==1 then
      W=[W;sprintf('  if ( nsp_move_double(stack,%d,y%d) == FAIL ) return RET_BUG;',k,k)];
    else
      W=[W;sprintf('  MoveObj(stack,%d,NSP_OBJECT(Y%d));',k,k)];
    end
  end
  W=[W;sprintf('  return %d;',nout);'}'];
  if ~file('exists',dir) then file('mkdir',dir);end
  fd=fopen(file('join',[dir,name+'_c.c']),mode='w');
  fd.put_smatrix[W];fd.close[];
  cwd=getcwd();chdir(dir);
  ilib_build('lib'+name+'_c',[name+'_c','int_'+name+'_c'],[name+'_c.o'],[]);
  exec('loader.sce');
  chdir(cwd);
endfunction
