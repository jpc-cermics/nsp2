function [code,ins,outs,shin,shout,wsize]=ast_ccode(f,shapes,bounds=%t,wlimit=256,blimit=8000)
// generate the C code of nsp function f (see ast_ccode_gen for the
// supported subset). The functions called by f are compiled too: their
// C code is put before the code of f, in the returned string column.
// A call to a function g not yet compiled (for these sizes of arguments)
// calls ast_ccode_gen again, see ccall in ast_ccode_gen.
// The arrays (variables and temporaries) with more than wlimit elements
// are not allocated on the C stack (which is small and would overflow for
// big matrices): they are taken in a work array w__ given to the kernel
// by its caller, wsize is the number of doubles of this work array (0: the
// kernel has no w__ argument). The interface allocates it.
// A product of matrices with m*n*k >= blimit multiplications is done by the
// BLAS (dgemm, or dgemv for a matrix by a vector) instead of loops: the C
// file must then include <nsp/blas.h> (and <nsp/lapack-c.h> for inv) (ast_cbuild does). blimit=0 uses the
// BLAS for all the products of two non scalar matrices.
  if nargin < 2 then shapes=hash(1);end
  global cc_funs cc_cache cc_stack cc_nk
  cc_funs=m2s([]);cc_cache=hash(10);cc_nk=0;
  ast0=pl2ast(f);
  tname=ast0.get_args[](1).get_args[](2).get_args[](1).get_str[];
  // cc_stack: the functions being compiled (a recursive call is rejected)
  cc_stack=tname;
  [code,ins,outs,shin,shout,wsize]=ast_ccode_gen(f,shapes,bounds,'',wlimit,blimit);
  code=[cc_funs;code];
  // small C helpers, only when they are used
  all=catenate(code,sep=' ');
  H=m2s([]);
  if ~isempty(strindex(all,'ast_sign__(')) then
    H=[H;'static double ast_sign__(double x) { return (x > 0) ? 1.0 : ((x < 0) ? -1.0 : 0.0); }'];
  end
  if ~isempty(strindex(all,'ast_mod__(')) then
    H=[H;'static double ast_mod__(double x, double y) { return (y != 0.0) ? x - y*floor(x/y) : x; }'];
  end
  if ~isempty(strindex(all,'ast_min__(')) then
    H=[H;'static double ast_min__(double x, double y) { return (y < x) ? y : x; }'];
  end
  if ~isempty(strindex(all,'ast_max__(')) then
    H=[H;'static double ast_max__(double x, double y) { return (y > x) ? y : x; }'];
  end
  if ~isempty(H) then code=[H;code];end
endfunction

function [code,ins,outs,shin,shout,wsize]=ast_ccode_gen(f,shapes,bounds,kname,wlimit,blimit)
// prototype: generate a C kernel from a nsp function f restricted to
// real scalars and real matrices/vectors of fixed size.
//   [code,ins,outs,shin,shout]=ast_ccode(f,shapes)
// shapes is a hash giving the size [m,n] of the matrix inputs
// (an input which is not in shapes is a scalar). The sizes of the
// other variables are inferred and must not change.
// Supported: = , for a:b and a:step:b (constant step), while, break,
// continue, if/else, + - * / .* ./ ' unary -, comparisons
// on scalars, zeros(m,n), ones(m,n), eye(m,n), eye(n), linspace(a,b,n) (n constant), diag(v), diag(A),
// size(A,1), size(A,2), size(A),
// length(A), and sin cos tan atan asin acos sinh cosh tanh sqrt abs exp log
// sign floor ceil round (elementwise), sum prod mean min max norm (see
// the manual in tests/ast_ccode.tst), mod(x,y) (elementwise, scalar or
// same sizes, as in nsp). Indexing, for
// reading and writing: a(i), a(i,j), a(:), a(:,j), a(i,:), a(:,:) and
// ranges with constant bounds a(2:3,1) (size(A,k) is a constant).
// Matrix literals [1,2;3,4], [a,b], [x;y], [A,B] (blocks) are supported.
// A call y=g(x) or [a,b]=g(x) to another nsp function g (found by its
// name when compiling) compiles g for the sizes of the arguments; a
// recursive call is rejected. 
// Anything else raises an error with the line number.
// Matrices are stored by columns, like in nsp.
// bounds=%t (default): the C code checks at run time that the indices
// are in range and returns an error message through err__ (the check is
// omitted when the index is a constant or a loop variable whose range
// is known; a constant index out of range is rejected when compiling).
// The kernel returns 0 when everything is fine and 1 on an index error.

  if nargin < 2 then shapes=hash(1);end
  global cc_env cc_pre cc_decl cc_n cc_ro cc_bounds cc_range cc_loopv cc_nloop
  global cc_wsize cc_wlimit cc_init cc_blimit
  if nargin < 5 then wlimit=256;end
  if nargin < 6 then blimit=8000;end
  cc_wsize=0;cc_wlimit=wlimit;cc_init=m2s([]);cc_blimit=blimit;
  cc_env=hash(10);cc_pre=m2s([]);cc_decl=m2s([]);cc_n=0;cc_ro=m2s([]);
  cc_bounds=bounds;cc_range=hash(10);cc_loopv=m2s([]);cc_nloop=0;

  OPS=hash(10);
  OPS('+')='+';OPS('-')='-';OPS('*')='*';OPS('/')='/';
  OPS('.*')='*';OPS('./')='/';
  OPS('>')='>';OPS('<')='<';OPS('>=')='>=';OPS('<=')='<=';
  OPS('==')='==';OPS('<>')='!=';OPS('&')='&&';OPS('|')='||';
  FUNS=hash(10);
  FUNS('sin')='sin';FUNS('cos')='cos';FUNS('sqrt')='sqrt';FUNS('abs')='fabs';
  FUNS('exp')='exp';FUNS('log')='log';
  FUNS('tan')='tan';FUNS('atan')='atan';FUNS('asin')='asin';FUNS('acos')='acos';
  FUNS('sinh')='sinh';FUNS('cosh')='cosh';FUNS('tanh')='tanh';
  FUNS('floor')='floor';FUNS('ceil')='ceil';FUNS('round')='round';
  FUNS('sign')='ast_sign__';

  function reject(ast,msg)
    error(sprintf('ast_ccode: line %d: %s',ast.get_line[],msg));
  endfunction

  function r=isscal(sh)
    r= (sh(1)==1 & sh(2)==1);
  endfunction

  function name=newtmp(sh)
  // declare a new temporary matrix
    global cc_decl cc_n cc_wsize cc_wlimit
    cc_n=cc_n+1;
    name=sprintf('t%d__',cc_n);
    nel=sh(1)*sh(2);
    if nel > cc_wlimit then
      // big: taken in the work array (no need to initialize a temporary)
      cc_decl.concatd[sprintf('double *%s = w__ + %d;',name,cc_wsize)];
      cc_wsize=cc_wsize+nel;
    else
      cc_decl.concatd[sprintf('double %s[%d] = {0};',name,nel)];
    end
  endfunction

  function addpre(lines)
    global cc_pre
    cc_pre=[cc_pre;lines];
  endfunction

  function v=cval(ast)
  // value of a compile time constant: a number or size(A,k); [] otherwise
    global cc_env
    v=[];
    if ast.is['NUMBER'] then v=evstr(ast.get_str[]);return;end
    if ast.get_opname[]=='PARENTH' then v=cval(ast.get_args[](1));return;end
    if ast.get_opname[]=='-' & length(ast.get_args[])==1 then v=-cval(ast.get_args[](1));return;end
    if ast.get_opname[]=='CALLEVAL' then
      L=ast.get_args[];
      if L(1).get_opname[]=='NAME' then
	if L(1).get_str[]=='size' then
	  a=L(2).get_args[];
	  if length(a)==2 then
	    if a(1).is['NAME'] & a(2).is['NUMBER'] then
	      if cc_env.iskey[a(1).get_str[]] then
		k=evstr(a(2).get_str[]);
		if k==1 | k==2 then sh=cc_env(a(1).get_str[]);v=sh(k);end
	      end
	    end
	  end
	end
      end
    end
  endfunction

  function [kind,cnt,start]=idxspec(ast,name,node,lim)
  // one index of a(..): a scalar expression, ':' or a range lo:hi with
  // constant bounds. cnt is the number of selected elements and start the
  // C expression of the first one (counted from 0).
    if node.get_opname[]==':' then
      r=node.get_args[];
      if length(r)==0 then
	kind='all';cnt=lim;start='0';return;
      end
      if length(r)<>2 then reject(ast,'a:b:c is not supported in an index');end
      lo=cval(r(1));hi=cval(r(2));
      if isempty(lo) | isempty(hi) then reject(ast,'bounds of a range used as an index must be constants');end
      if lo < 1 | hi > lim | hi < lo then
	reject(ast,sprintf('range %d:%d out of range [1,%d] for %s',lo,hi,lim,name));
      end
      kind='range';cnt=hi-lo+1;start=string(lo-1);return;
    end
    [shk,sk]=ce(node);
    if ~isscal(shk) then reject(ast,'index must be a scalar');end
    checkidx(ast,node,name,sk,lim);
    kind='scalar';cnt=1;start='((int)('+sk+')-1)';
  endfunction

  function [sh,s]=cindex(ast,name,args)
  // a(i), a(:), a(r), a(i,j), a(:,j), a(i,:), ... : read access
    global cc_env
    sa=cc_env(name);
    n=length(args);
    if n < 1 | n > 2 then reject(ast,'a(i) or a(i,j) expected');end
    if n==1 then
      [k1,c1,s1]=idxspec(ast,name,args(1),sa(1)*sa(2));
      if k1=='scalar' then sh=[1,1];s=name+'['+s1+']';return;end
      if k1=='all' then sh=[c1,1];
      elseif sa(2)==1 then sh=[c1,1]; else sh=[1,c1];end
      t=newtmp(sh);
      addpre(sprintf('for ( k__ = 0 ; k__ < %d ; k__++ ) %s[k__] = %s[%s+k__];',c1,t,name,s1));
      s=t;
    else
      [k1,c1,s1]=idxspec(ast,name,args(1),sa(1));
      [k2,c2,s2]=idxspec(ast,name,args(2),sa(2));
      if k1=='scalar' & k2=='scalar' then
	sh=[1,1];s=name+'['+s1+'+'+s2+'*'+string(sa(1))+']';return;
      end
      sh=[c1,c2];t=newtmp(sh);
      addpre(sprintf('for ( j__ = 0 ; j__ < %d ; j__++ ) for ( i__ = 0 ; i__ < %d ; i__++ ) %s[i__+j__*%d] = %s[(%s+i__)+(%s+j__)*%d];',...
		     c2,c1,t,c1,name,s1,s2,sa(1)));
      if isscal(sh) then s=t+'[0]';else s=t;end
    end
  endfunction

  function checkidx(ast,node,name,sk,lim)
  // add a run time check that index sk (C expression, ast node node)
  // is in [1,lim] when it cannot be verified at compile time.
    global cc_bounds cc_range
    v=cval(node);
    if ~isempty(v) then
      if v < 1 | v > lim | v<>int(v) then
	reject(ast,sprintf('index %g out of range [1,%d] for %s',v,lim,name));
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

  function [sh,s]=ewf(ast,fname,a,sa,b,sb)
  // elementwise C function of two arguments with broadcast of scalars
    if isscal(sa) then sh=sb; elseif isscal(sb) then sh=sa;
    elseif and(sa==sb) then sh=sa;
    else reject(ast,sprintf('incompatible sizes (%d,%d) and (%d,%d)',sa(1),sa(2),sb(1),sb(2)));end
    if isscal(sh) then s=fname+'('+a+', '+b+')';return;end
    t=newtmp(sh);
    addpre(sprintf('for ( k__ = 0 ; k__ < %d ; k__++ ) %s[k__] = %s(%s, %s);',sh(1)*sh(2),t,fname,elt(a,sa),elt(b,sb)));
    s=t;
  endfunction

  function [sh,s]=reduction(ast,name,args)
  // sum prod mean min max of a matrix: of all the elements (default or
  // '*'), by columns ('r' or 1: row result) or by rows ('c' or 2: column
  // result), as in nsp. The result of min and max has no index.
    if length(args)<1 | length(args)>2 then reject(ast,name+' needs one or two arguments');end
    [sa,a]=ce(args(1));
    dim='*';
    if length(args)==2 then
      d=args(2);
      if d.is['STRING'] then
	dim=d.get_str[];
      else
	v=cval(d);
	if isempty(v) then reject(ast,name+': the dimension must be a constant');end
	if v==1 then dim='r';elseif v==2 then dim='c';else dim='?';end
      end
      if ~or(dim==['*','r','c']) then reject(ast,name+': the dimension must be 1, 2, ''r'', ''c'' or ''*''');end
    end
    if isscal(sa) then sh=[1,1];s=a;return;end
    m=sa(1);nn=sa(2);n=m*nn;
    if dim=='*' then
      sh=[1,1];idx='0';nt=1;cnt=n;first='0';
    elseif dim=='r' then
      sh=[1,nn];idx=sprintf('k__/%d',m);nt=nn;cnt=m;first=sprintf('k__*%d',m);
    else
      sh=[m,1];idx=sprintf('k__%%%d',m);nt=m;cnt=nn;first='k__';
    end
    t=newtmp(sh);
    if name=='min' | name=='max' then
      init=a+'['+first+']';
    elseif name=='prod' then
      init='1';
    else
      init='0';
    end
    tk=sprintf('%s[%s]',t,idx);
    xk=a+'[k__]';
    if name=='prod' then upd=sprintf('%s *= %s;',tk,xk);
    elseif name=='min' then upd=sprintf('if ( %s < %s ) %s = %s;',xk,tk,tk,xk);
    elseif name=='max' then upd=sprintf('if ( %s > %s ) %s = %s;',xk,tk,tk,xk);
    else upd=sprintf('%s += %s;',tk,xk);end
    addpre(sprintf('for ( k__ = 0 ; k__ < %d ; k__++ ) %s[k__] = %s;',nt,t,init));
    addpre(sprintf('for ( k__ = 0 ; k__ < %d ; k__++ ) %s',n,upd));
    if name=='mean' then
      addpre(sprintf('for ( k__ = 0 ; k__ < %d ; k__++ ) %s[k__] /= %d;',nt,t,cnt));
    end
    if isscal(sh) then s=t+'[0]'; else s=t;end
  endfunction

  function [sh,s]=cnorm(ast,args)
  // norm(x) of a vector, norm(x,1), norm(x,2), norm(x,'inf'), norm(x,'fro')
  // and norm(A,1), norm(A,'inf'), norm(A,'fro') of a matrix; the 2-norm
  // of a matrix (singular values) is not supported
    if length(args)<1 | length(args)>2 then reject(ast,'norm needs one or two arguments');end
    [sa,a]=ce(args(1));
    p='2';
    if length(args)==2 then
      d=args(2);
      if d.is['STRING'] then
	p=tolower(d.get_str[]);
      else
	v=cval(d);
	if isempty(v) then reject(ast,'norm: the second argument must be 1, 2, ''inf'' or ''fro''');end
	p=string(v);
      end
      if ~or(p==['1','2','inf','fro']) then reject(ast,'norm: the second argument must be 1, 2, ''inf'' or ''fro''');end
    end
    sh=[1,1];
    if isscal(sa) then s='fabs('+a+')';return;end
    m=sa(1);nn=sa(2);n=m*nn;
    isvec = min(sa)==1;
    t=newtmp([1,1]);
    if p=='fro' | (p=='2' & isvec) then
      addpre(sprintf('%s[0] = 0;',t));
      addpre(sprintf('for ( k__ = 0 ; k__ < %d ; k__++ ) %s[0] += %s[k__]*%s[k__];',n,t,a,a));
      addpre(sprintf('%s[0] = sqrt(%s[0]);',t,t));
    elseif p=='2' then
      reject(ast,'norm(A) of a matrix (2-norm) is not supported, use norm(A,1), norm(A,''inf'') or norm(A,''fro'')');
    elseif isvec then
      addpre(sprintf('%s[0] = 0;',t));
      if p=='1' then
	addpre(sprintf('for ( k__ = 0 ; k__ < %d ; k__++ ) %s[0] += fabs(%s[k__]);',n,t,a));
      else
	addpre(sprintf('for ( k__ = 0 ; k__ < %d ; k__++ ) if ( fabs(%s[k__]) > %s[0] ) %s[0] = fabs(%s[k__]);',n,a,t,t,a));
      end
    else
      // 1-norm: largest sum of the columns, inf-norm: largest sum of the rows
      if p=='1' then nt=nn;idx=sprintf('k__/%d',m);else nt=m;idx=sprintf('k__%%%d',m);end
      tc=newtmp([nt,1]);
      addpre(sprintf('for ( k__ = 0 ; k__ < %d ; k__++ ) %s[k__] = 0;',nt,tc));
      addpre(sprintf('for ( k__ = 0 ; k__ < %d ; k__++ ) %s[%s] += fabs(%s[k__]);',n,tc,idx,a));
      addpre(sprintf('%s[0] = %s[0];',t,tc));
      addpre(sprintf('for ( k__ = 1 ; k__ < %d ; k__++ ) if ( %s[k__] > %s[0] ) %s[0] = %s[k__];',nt,tc,t,t,tc));
    end
    s=t+'[0]';
  endfunction

  function [sh,s]=cmatrix(ast,top)
  // matrix literal: rows separated by ';' made of elements (scalars or
  // blocks) separated by ','
    if top.get_opname[]==';' then rows=top.get_args[]; else rows=list(top);end
    nr=length(rows);
    SH=[];ST=m2s([]);RI=[];hs=zeros(1,nr);W=-1;
    for r=1:nr do
      row=rows(r);
      if row.get_opname[]==',' then els=row.get_args[]; else els=list(row);end
      h=-1;w=0;
      for k=1:length(els) do
	[shk,sk]=ce(els(k));
	if h==-1 then h=shk(1); elseif h<>shk(1) then
	  reject(ast,'horizontal concatenation of matrices with different numbers of rows');
	end
	w=w+shk(2);
	SH=[SH;shk(:)'];ST=[ST;sk];RI=[RI;r];
      end
      if W==-1 then W=w; elseif W<>w then
	reject(ast,'vertical concatenation of matrices with different numbers of columns');
      end
      hs(r)=h;
    end
    H=sum(hs);sh=[H,W];
    if H==1 & W==1 then s=ST(1);return;end
    t=newtmp(sh);
    rstart=[0,cumsum(hs)];
    cur=0;co=0;
    for e=1:size(RI,1) do
      if RI(e)<>cur then cur=RI(e);co=0;end
      ro=rstart(cur);
      if SH(e,1)==1 & SH(e,2)==1 then
	addpre(sprintf('%s[%d] = %s;',t,ro+co*H,ST(e)));
      else
	addpre(sprintf('for ( j__ = 0 ; j__ < %d ; j__++ ) for ( i__ = 0 ; i__ < %d ; i__++ ) %s[%d+i__+(%d+j__)*%d] = %s[i__+j__*%d];',...
		       SH(e,2),SH(e,1),t,ro,co,H,ST(e),SH(e,1)));
      end
      co=co+SH(e,2);
    end
    s=t;
  endfunction

  function [shs,ss]=ccall(ast,name,args,nout)
  // call of a nsp function: it is compiled for the sizes of the arguments
  // and called with the outputs in temporaries.
    global cc_env cc_pre cc_decl cc_n cc_ro cc_range cc_loopv cc_bounds cc_nloop
    global cc_funs cc_cache cc_stack cc_nk cc_wsize cc_wlimit cc_init cc_blimit
    ok=execstr('gobj='+name+';',errcatch=%t);
    if ~ok then reject(ast,'function '+name+' not supported');end
    if type(gobj,'short')<>'pl' then reject(ast,'function '+name+' not supported');end
    if or(name==cc_stack) then reject(ast,'recursive call of '+name+' is not supported');end
    gast=pl2ast(gobj);
    gh=gast.get_args[](1).get_args[](2).get_args[];
    gins=m2s([]);
    for k=2:length(gh) do gins=[gins;gh(k).get_str[]];end
    if length(args) <> size(gins,'*') then reject(ast,'wrong number of arguments in the call of '+name);end
    as=m2s([]);gshapes=hash(10);key=name;
    for k=1:length(args) do
      [shk,sk]=ce(args(k));
      as=[as;sk];
      if ~isscal(shk) then gshapes(gins(k))=shk;end
      key=key+sprintf(':%dx%d',shk(1),shk(2));
    end
    if cc_cache.iskey[key] then
      info=cc_cache(key);
    else
      // not yet compiled: ast_ccode_gen calls itself. The state of the
      // compilation of the caller (pending lines, declarations ...) is
      // saved and restored; the functions already compiled (cc_funs,
      // cc_cache, cc_nk) are shared.
      cc_nk=cc_nk+1;kname=sprintf('%s_k%d',name,cc_nk);
      saved=hash(env=cc_env,pre=cc_pre,decl=cc_decl,n=cc_n,ro=cc_ro,bounds=cc_bounds,range=cc_range,loopv=cc_loopv,nloop=cc_nloop,wsize=cc_wsize,init=cc_init);
      cc_stack=[cc_stack;name];
      [gcode,gi,go,gsin,gshout0,gws]=ast_ccode_gen(gobj,gshapes,cc_bounds,kname,cc_wlimit,cc_blimit);
      cc_stack=cc_stack(1:size(cc_stack,'*')-1);
      cc_env=saved('env');cc_pre=saved('pre');cc_decl=saved('decl');cc_n=saved('n');
      cc_ro=saved('ro');cc_bounds=saved('bounds');cc_range=saved('range');
      cc_loopv=saved('loopv');cc_nloop=saved('nloop');cc_wsize=saved('wsize');cc_init=saved('init');
      cc_cache(key)=hash(kname=kname,shout=gshout0,wsize=gws);
      cc_funs=[cc_funs;gcode;''];
      info=cc_cache(key);
    end
    gshout=info('shout');
    if nout > size(gshout,1) then reject(ast,name+' has fewer than '+string(nout)+' outputs');end
    call=as;shs=[];ss=m2s([]);
    for k=1:size(gshout,1) do
      sh=gshout(k,:);t=newtmp(sh);
      call=[call;t];
      shs=[shs;sh];
      if isscal(sh) then ss=[ss;t+'[0]'];else ss=[ss;t];end
    end
    if info('wsize') > 0 then
      // the called kernel works in a part of the work array of the caller
      call=[call;sprintf('w__ + %d',cc_wsize)];
      cc_wsize=cc_wsize+info('wsize');
    end
    addpre('if ( '+info('kname')+'('+catenate([call;'err__'],sep=', ')+') ) return 1;');
  endfunction

  function C=assign_name(ast,ind,name,sh,s)
  // name = s where s has size sh
    global cc_env cc_ro cc_loopv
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
  endfunction

  function [sh,s]=ce(ast)
  // returns the size sh and the C expression (scalar) or array name (matrix)
    global cc_env cc_pre cc_decl cc_n cc_blimit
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
	[sh,s]=cindex(ast,name,args);
      elseif name=='size' | name=='length' then
	if length(args)<1 | length(args)>2 then reject(ast,name+' needs one or two arguments');end
	[sa,a]=ce(args(1));
	if name=='length' then
	  sh=[1,1];s=string(sa(1)*sa(2));
	elseif length(args)==2 then
	  if args(2).is['STRING'] then
	    if args(2).get_str[]<>'*' then reject(ast,'size(A,s): s must be 1, 2 or ''*''');end
	    sh=[1,1];s=string(sa(1)*sa(2));
	  else
	    v=cval(ast);
	    if isempty(v) then reject(ast,'size(A,k): k must be 1, 2 or ''*''');end
	    sh=[1,1];s=string(v);
	  end
	else
	  sh=[1,2];t=newtmp(sh);
	  addpre(sprintf('%s[0] = %d; %s[1] = %d;',t,sa(1),t,sa(2)));
	  s=t;
	end
      elseif or(name==['zeros','ones']) then
	if length(args)<1 || length(args)>2 || ~args(1).is['NUMBER'] || (length(args)==2 && ~args(2).is['NUMBER']) then
	  reject(ast,name+' needs one or two numeric constants');
	end
	sh=[evstr(args(1).get_str[]),evstr(args(length(args)).get_str[])];
	v='0';if name=='ones' then v='1';end
	if isscal(sh) then s=v;
	else
	  t=newtmp(sh);
	  addpre(sprintf('for ( k__ = 0 ; k__ < %d ; k__++ ) %s[k__] = %s;',sh(1)*sh(2),t,v));
	  s=t;
	end
      elseif name=="linspace" then
	if length(args)<2 | length(args)>3 then reject(ast,"linspace needs two scalars and an optional constant n");end
	[sa,a]=ce(args(1));[sb,b]=ce(args(2));
	if ~isscal(sa) | ~isscal(sb) then reject(ast,"linspace: the bounds must be scalars");end
	n=100;
	if length(args)==3 then n=cval(args(3));end
	if isempty(n) then reject(ast,"linspace: n must be a numeric constant");end
	if n<1 | n<>round(n) then reject(ast,"linspace: n must be a positive integer");end
	if n==1 then
	  sh=[1,1];s=b;
	else
	  sh=[1,n];t=newtmp(sh);
	  // the last point is b exactly
	  addpre(sprintf("for ( k__ = 0 ; k__ < %d ; k__++ ) %s[k__] = %s + k__*(((double)(%s))-(%s))/%d.0;",n-1,t,a,b,a,n-1));
	  addpre(sprintf("%s[%d] = %s;",t,n-1,b));
	  s=t;
	end
      elseif name=='double' then
	// the reals are already doubles: double(x) is x
	if length(args)<>1 then reject(ast,'double needs one argument');end
	[sh,s]=ce(args(1));
      elseif name=='eye' then
	if length(args)<1 | length(args)>2 then reject(ast,'eye needs one or two constant sizes');end
	m=cval(args(1));n=m;
	if length(args)==2 then n=cval(args(2));end
	if isempty(m) | isempty(n) then reject(ast,'eye needs one or two constant sizes');end
	if m<1 | n<1 | m<>round(m) | n<>round(n) then reject(ast,'eye: sizes must be positive integers');end
	sh=[m,n];
	if isscal(sh) then s='1';
	else
	  t=newtmp(sh);
	  addpre(sprintf('for ( k__ = 0 ; k__ < %d ; k__++ ) %s[k__] = 0;',m*n,t));
	  addpre(sprintf('for ( k__ = 0 ; k__ < %d ; k__++ ) %s[k__+k__*%d] = 1;',min(m,n),t,m));
	  s=t;
	end
      elseif name=='diag' then
	if length(args)<>1 then reject(ast,'diag needs one argument (diag(A,k) is not supported)');end
	[sa,a]=ce(args(1));
	if isscal(sa) then sh=[1,1];s=a;
	elseif min(sa)==1 then
	  // vector -> square matrix
	  n=sa(1)*sa(2);sh=[n,n];t=newtmp(sh);
	  addpre(sprintf('for ( k__ = 0 ; k__ < %d ; k__++ ) %s[k__] = 0;',n*n,t));
	  addpre(sprintf('for ( k__ = 0 ; k__ < %d ; k__++ ) %s[k__+k__*%d] = %s[k__];',n,t,n,a));
	  s=t;
	else
	  // matrix -> column vector of its diagonal
	  n=min(sa);sh=[n,1];t=newtmp(sh);
	  addpre(sprintf('for ( k__ = 0 ; k__ < %d ; k__++ ) %s[k__] = %s[k__+k__*%d];',n,t,a,sa(1)));
	  s=t;
	end
      elseif or(name==['sum','prod','mean']) | ((name=='min' | name=='max') & ~(length(args)==2 & ~args(length(args)).is['STRING'])) then
	[sh,s]=reduction(ast,name,args);
      elseif name=='min' | name=='max' then
	if length(args)<>2 then reject(ast,name+' needs one or two arguments');end
	[sa,a]=ce(args(1));[sb,b]=ce(args(2));
	[sh,s]=ewf(ast,'ast_'+name+'__',a,sa,b,sb);
      elseif name=='norm' then
	[sh,s]=cnorm(ast,args);
      elseif name=="atan" & length(args)==2 then
	[sa,a]=ce(args(1));[sb,b]=ce(args(2));
	[sh,s]=ewf(ast,"atan2",a,sa,b,sb);
      elseif name=="inv" then
	if length(args)<>1 then reject(ast,"inv needs one argument");end
	[sa,a]=ce(args(1));
	if sa(1)<>sa(2) then reject(ast,sprintf("inv of a non square matrix (%d,%d)",sa(1),sa(2)));end
	if isscal(sa) then
	  sh=[1,1];s="(1.0/"+a+")";
	else
	  // LAPACK: LU factorization (dgetrf) then inverse (dgetri) of a copy
	  n=sa(1);sh=sa;t=newtmp(sh);
	  addpre(sprintf("for ( k__ = 0 ; k__ < %d ; k__++ ) %s[k__] = %s[k__];",n*n,t,a));
	  addpre(sprintf("{ int ln__ = %d, lw__ = %d, ip__[%d], li__; double wk__[%d]; C2F(dgetrf)(&ln__,&ln__,%s,&ln__,ip__,&li__); if ( li__ == 0 ) C2F(dgetri)(&ln__,%s,&ln__,ip__,wk__,&lw__,&li__); if ( li__ != 0 ) { snprintf(err__,128,"+"""inv: singular matrix (line %d)"""+"); return 1; } }",n,n,n,n,t,t,ast.get_line[]));
	  s=t;
	end
      elseif name=='mod' then
	if length(args)<>2 then reject(ast,'mod needs two arguments');end
	[sa,a]=ce(args(1));[sb,b]=ce(args(2));
	[sh,s]=ewf(ast,'ast_mod__',a,sa,b,sb);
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
	[shs,ss]=ccall(ast,name,args,1);
	sh=shs(1,:);s=ss(1);
      end
     case 'MATRIX' then
      [sh,s]=cmatrix(ast,L(1));
     case 'ARGS' then
      reject(ast,'unexpected arguments list');
     else
      if length(L)==1 & op=='-' then
	[sh,a]=ce(L(1));
	if isscal(sh) then s='(-'+a+')';
	else [sh,s]=ew(ast,'-','0',[1,1],a,sh);end
      elseif or(op==["^",".^"]) & length(L)==2 then
	[sa,a]=ce(L(1));[sb,b]=ce(L(2));
	if op=="^" & ~(isscal(sa) & isscal(sb)) then
	  reject(ast,"matrix power not supported (use .^ for elementwise)");
	end
	[sh,s]=ewf(ast,"pow",a,sa,b,sb);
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
	  if sa(1)*sa(2)*sb(2) >= cc_blimit then
	    // BLAS: the temporary t is distinct from the operands
	    pre0='{ char tn__ = ''N''; int bm__ = %d, bn__ = %d, bp__ = %d, la__ = %d, lb__ = %d, ic__ = 1; double ba__ = 1, bz__ = 0; ';
	    if sb(2)==1 then
	      // matrix by vector
	      addpre(sprintf(pre0+'C2F(dgemv)(&tn__,&bm__,&bp__,&ba__,(double *) %s,&la__,(double *) %s,&ic__,&bz__,%s,&ic__,1); }',sa(1),sb(2),sa(2),sa(1),sb(1),a,b,t));
	    elseif sa(1)==1 then
	      // row vector by matrix: t = b'*a
	      addpre(sprintf(pre0+'tn__ = ''T''; C2F(dgemv)(&tn__,&bp__,&bn__,&ba__,(double *) %s,&lb__,(double *) %s,&ic__,&bz__,%s,&ic__,1); }',sa(1),sb(2),sa(2),sa(1),sb(1),b,a,t));
	    else
	      addpre(sprintf(pre0+'C2F(dgemm)(&tn__,&tn__,&bm__,&bn__,&bp__,&ba__,(double *) %s,&la__,(double *) %s,&lb__,&bz__,%s,&bm__,1,1); }',sa(1),sb(2),sa(2),sa(1),sb(1),a,b,t));
	    end
	  else
	  addpre(sprintf('for ( j__ = 0 ; j__ < %d ; j__++ ) for ( i__ = 0 ; i__ < %d ; i__++ ) { double s__ = 0; for ( l__ = 0 ; l__ < %d ; l__++ ) s__ += %s[i__+l__*%d] * %s[l__+j__*%d]; %s[i__+j__*%d] = s__; }',...
			 sh(2),sh(1),sa(2),a,sa(1),b,sb(1),t,sh(1)));
	  end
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
  // C.concatd[piece] appends in place; C=[C;piece] would build a new matrix
  // and copy all the strings at each statement (quadratic cost).
    C=m2s([]);
    L=ast.get_args[];
    for k=1:length(L) do
      piece=stmt(L(k),ind);
      // concatd refuses an empty 0x0 piece (a comment): skip it
      if ~isempty(piece) then C.concatd[piece];end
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
    global cc_env cc_decl cc_wsize cc_wlimit cc_init
    cc_env(name)=sh;
    nel=sh(1)*sh(2);
    if isscal(sh) then
      cc_decl=[cc_decl;'double '+name+' = 0;'];
    elseif nel > cc_wlimit then
      // big variable: in the work array, set to zero at the beginning
      cc_decl=[cc_decl;sprintf('double *%s = w__ + %d;',name,cc_wsize)];
      cc_init=[cc_init;sprintf('for ( k__ = 0 ; k__ < %d ; k__++ ) %s[k__] = 0;',nel,name)];
      cc_wsize=cc_wsize+nel;
    else
      cc_decl=[cc_decl;sprintf('double %s[%d] = {0};',name,nel)];
    end
  endfunction

  function C=stmt(ast,ind)
    global cc_env cc_pre cc_ro cc_range cc_loopv cc_nloop
    op=ast.get_opname[];
    L=ast.get_args[];
    if or(ast.get_op[]==[%ast.SEMICOLON_OP,%ast.COMMA_OP,%ast.RETURN_OP,%ast.SEMICOLON_RET_OP,%ast.COMMA_RET_OP]) then
      C=stmt(L(1),ind);return;
    end
    cc_pre=m2s([]);
    select op
     case '=' then
      mlhs=L(1).get_args[];
      if length(mlhs)>1 then
	// [a,b]=g(x): g must be a nsp function
	rhs=L(2);
	if rhs.get_opname[]<>'CALLEVAL' then reject(ast,'several left hand sides need a function call');end
	fname=rhs.get_args[](1).get_str[];
	if fname=='size' & length(rhs.get_args[](2).get_args[])==1 & length(mlhs)==2 then
	  // [m,n]=size(A): two constants
	  [sa,a]=ce(rhs.get_args[](2).get_args[](1));
	  C=m2s([]);
	  for k=1:2 do
	    if mlhs(k).get_opname[]<>'NAME' then reject(ast,'indexed left hand side not supported with several outputs');end
	    C=[C;assign_name(ast,ind,mlhs(k).get_str[],[1,1],string(sa(k)))];
	  end
	  return;
	end
	if cc_env.iskey[fname] | or(fname==['size','length','zeros','ones','eye','linspace','diag','mod','sum','prod','mean','min','max','norm']) | FUNS.iskey[fname] then
	  reject(ast,'several left hand sides need a call to a nsp function');
	end
	[shs,ss]=ccall(ast,fname,rhs.get_args[](2).get_args[],length(mlhs));
	C=m2s([]);
	for k=1:length(mlhs) do
	  if mlhs(k).get_opname[]<>'NAME' then reject(ast,'indexed left hand side not supported with several outputs');end
	  C=[C;assign_name(ast,ind,mlhs(k).get_str[],shs(k,:),ss(k))];
	end
	return;
      end
      lhs=mlhs(1);
      [sh,s]=ce(L(2));
      if lhs.get_opname[]=='NAME' then
	C=assign_name(ast,ind,lhs.get_str[],sh,s);
      elseif lhs.get_opname[]=='CALLEVAL' then
	name=lhs.get_args[](1).get_str[];
	if ~cc_env.iskey[name] then reject(ast,'variable '+name+' used before being defined');end
	if or(name==cc_ro) then reject(ast,'matrix input '+name+' is read only');end
	args=lhs.get_args[](2).get_args[];
	sa=cc_env(name);
	n=length(args);
	if n < 1 | n > 2 then reject(ast,'a(i) or a(i,j) expected');end
	if n==1 then
	  [k1,c1,s1]=idxspec(ast,name,args(1),sa(1)*sa(2));
	  c2=1;c=c1;
	  ok = isscal(sh) | (sh(1)*sh(2)==c1);
	  tgt=sprintf('%s[%s+k__]',name,s1);
	  if k1=='scalar' then tgt=name+'['+s1+']';end
	else
	  [k1,c1,s1]=idxspec(ast,name,args(1),sa(1));
	  [k2,c2,s2]=idxspec(ast,name,args(2),sa(2));
	  c=c1*c2;
	  ok = isscal(sh) | and(sh==[c1,c2]) | (sh(1)*sh(2)==c & min(sh)==1 & min([c1,c2])==1);
	  tgt=sprintf('%s[(%s+i__)+(%s+j__)*%d]',name,s1,s2,sa(1));
	  if k1=='scalar' & k2=='scalar' then tgt=name+'['+s1+'+'+s2+'*'+string(sa(1))+']';end
	end
	if ~ok then
	  reject(ast,sprintf('cannot assign a (%d,%d) matrix to %d element(s) of %s',sh(1),sh(2),c,name));
	end
	if c==1 then
	  if isscal(sh) then C=flush(ind,tgt+' = '+s+';');
	  else C=flush(ind,tgt+' = '+s+'[0];');end
	else
	  rhs=s;if ~isscal(sh) then rhs=s+'[k__]';end
	  if n==1 then
	    C=flush(ind,sprintf('for ( k__ = 0 ; k__ < %d ; k__++ ) %s = %s;',c,tgt,rhs));
	  else
	    if ~isscal(sh) then rhs=s+'[i__+j__*'+string(c1)+']';end
	    C=flush(ind,sprintf('for ( j__ = 0 ; j__ < %d ; j__++ ) for ( i__ = 0 ; i__ < %d ; i__++ ) %s = %s;',c2,c1,tgt,rhs));
	  end
	end
      else
	reject(ast,'unsupported left hand side');
      end
     case 'for' then
      r=L(2).get_args[];
      if L(2).get_opname[]<>':' | length(r)<2 | length(r)>3 then reject(ast,'for range must be a:b or a:step:b');end
      v=L(1).get_str[];
      // r = (first,last) or (first,step,last)
      step=1;rlast=r(2);
      if length(r)==3 then
	rlast=r(3);step=cval(r(2));
	if isempty(step) then reject(ast,'the step of a for range must be a constant');end
	if step==0 then reject(ast,'the step of a for range cannot be zero');end
      end
      [s1,a]=ce(r(1));[s2,b]=ce(rlast);
      if ~isscal(s1) | ~isscal(s2) then reject(ast,'for bounds must be scalars');end
      if ~cc_env.iskey[v] then declare(v,[1,1]);end
      if or(v==cc_loopv) then reject(ast,'loop variable '+v+' already used by an enclosing loop');end
      cc_range(v)=[];
      ra=cval(r(1));rb=cval(rlast);
      if ~isempty(ra) & ~isempty(rb) then cc_range(v)=[min(ra,rb),max(ra,rb)];end
      cc_loopv=[cc_loopv;v];
      cmp='<=';inc=v+'++';
      if step<0 then cmp='>=';end
      if step<>1 & step<>-1 then inc=sprintf('%s += %.17g',v,step);
      elseif step==-1 then inc=v+'--';end
      head=flush(ind,sprintf('for ( %s = %s ; %s %s %s ; %s ) {',v,a,v,cmp,b,inc));
      cc_nloop=cc_nloop+1;
      C=[head;stmts(L(3),ind+'  ');ind+'}'];
      cc_nloop=cc_nloop-1;
      cc_loopv=setdiff(cc_loopv,v);cc_range(v)=[];
     case 'while' then
      [sc,c]=ce(L(1));
      if ~isscal(sc) then reject(ast,'condition must be a scalar');end
      pre=cc_pre;cc_pre=m2s([]);
      cc_nloop=cc_nloop+1;
      body=stmts(L(2),ind+'  ');
      cc_nloop=cc_nloop-1;
      if isempty(pre) then
	C=[ind+'while ( '+c+' ) {';body;ind+'}'];
      else
	// the temporaries of the condition are recomputed at each turn
	C=[ind+'while ( 1 ) {'];
	for k=1:size(pre,'*') do C=[C;ind+'  '+pre(k)];end
	C=[C;ind+'  if ( !('+c+') ) break;';body;ind+'}'];
      end
     case 'break' then
      if cc_nloop==0 then reject(ast,'break outside of a loop');end
      C=ind+'break;';
     case 'continue' then
      if cc_nloop==0 then reject(ast,'continue outside of a loop');end
      C=ind+'continue;';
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
  assigned=ast_collect_mlhs_names(L(2));
  for k=1:size(ins,'*') do
    sh=[1,1];
    if shapes.iskey[ins(k)] then
      sh=shapes(ins(k));
      if type(sh,'short') <> 'm' || size(sh,'*') <> 2 then
        error(sprintf(['ast_ccode: shapes(%s) must be a size [m,n], not a ' + ...
                       'matrix of data (got %s)'],ins(k),catenate(string(size(sh)),sep='x')));
      end
    end
    shin=[shin;sh(:)'];
    cc_env(ins(k))=sh;
    if isscal(sh) then args=[args;"double "+ins(k)];
    elseif assigned.iskey[ins(k)] then
      // matrix input modified by the function: work on a local copy
      args=[args;"const double *"+ins(k)+"_in__"];
      declare(ins(k),sh);
      cc_init=[cc_init;sprintf("for ( k__ = 0 ; k__ < %d ; k__++ ) %s[k__] = %s_in__[k__];",sh(1)*sh(2),ins(k),ins(k))];
    else args=[args;"const double *"+ins(k)];cc_ro=[cc_ro;ins(k)];end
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
  if ~isempty(cc_decl) then decl='  '+cc_decl;end
  wsize=cc_wsize;
  if wsize > 0 then args=[args;'double *w__'];end
  args=[args;'char *err__'];
  init=m2s([]);
  if ~isempty(cc_init) then init='  '+cc_init;end
  // declare only the loop indices which are used (no unused variable warnings)
  txt=catenate([decl;init;body;tail],sep=' ');
  used=m2s([]);
  for v=['i__','j__','k__','l__'] do
    if ~isempty(strindex(txt,v)) then used=[used;v];end
  end
  idecl=m2s([]);
  if ~isempty(used) then idecl='  int '+catenate(used,sep=', ')+';';end
  if kname=='' then kname=name+'_kernel';end
  code=['static int '+kname+'('+catenate(args,sep=', ')+')';'{';
	idecl;decl;init;body;tail;'  return 0;';'}'];
endfunction

function [name,cfile]=ast_cbuild(f,dir,shapes,bounds=%t,wlimit=256,blimit=8000)
// prototype: compile a nsp function f (real scalars/matrices of fixed size)
// to C, build an interface with ilib_build in directory dir and load it.
// The new function is available under the name  <f>_c.
// The C file <dir>/<f>_c.c is kept and its name is returned in cfile.
// shapes is a hash giving the sizes [m,n] of the matrix inputs,
// e.g. hash(A=[3,3],x=[3,1]).
// bounds=%t (default) generates run time checks of the indices.
  if nargin < 2 then dir=file('join',[getenv('TMPDIR','/tmp'),'ast_cbuild']);end
  if nargin < 3 then shapes=hash(1);end
  [code,ins,outs,shin,shout,wsize]=ast_ccode(f,shapes,bounds=bounds,wlimit=wlimit,blimit=blimit);
  ast=pl2ast(f);
  name=ast.get_args[](1).get_args[](2).get_args[](1).get_str[];
  nin=size(ins,'*');nout=size(outs,'*');
  W=['#include <math.h>';'#include <stdio.h>';'#include <nsp/nsp.h>';'#include <nsp/objects.h>';'#include <nsp/interf.h>';'#include <nsp/blas.h>';'#include <nsp/lapack-c.h>';'';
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
  // what must be destroyed when the kernel fails
  clean='';
  for k=1:nout do
    if ~(shout(k,1)==1 & shout(k,2)==1) then clean=clean+sprintf(' nsp_matrix_destroy(Y%d);',k);end
  end
  if wsize > 0 then
    // work array of the kernel (the big arrays are not on the C stack)
    W=[W;'  NspMatrix *Wk;';
       sprintf('  if ( (Wk = nsp_matrix_create(NVOID,''r'',%d,1)) == NULLMAT ) return RET_BUG;',wsize)];
    call=[call;'Wk->R'];
    clean=clean+' nsp_matrix_destroy(Wk);';
  end
  W=[W;'  char err[128];';
     '  if ( '+name+'_kernel('+catenate([call;'err'],sep=', ')+') ) { Scierror(""Error: %s\\n"",err);'+clean+' return RET_BUG; }'];
  if wsize > 0 then W=[W;'  nsp_matrix_destroy(Wk);'];end
  for k=1:nout do
    if shout(k,1)==1 & shout(k,2)==1 then
      W=[W;sprintf('  if ( nsp_move_double(stack,%d,y%d) == FAIL ) return RET_BUG;',k,k)];
    else
      W=[W;sprintf('  MoveObj(stack,%d,NSP_OBJECT(Y%d));',k,k)];
    end
  end
  W=[W;sprintf('  return %d;',nout);'}'];
  if ~file('exists',dir) then file('mkdir',dir);end
  cfile=file('join',[dir,name+'_c.c']);
  fd=fopen(cfile,mode='w');
  fd.put_smatrix[W];fd.close[];
  cwd=getcwd();chdir(dir);
  ilib_build('lib'+name+'_c',[name+'_c','int_'+name+'_c'],[name+'_c.o'],[]);
  exec('loader.sce');
  chdir(cwd);
endfunction
