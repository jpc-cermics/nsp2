function [code,ins,outs]=ast_ccode(f)
// prototype: generate a C kernel from a nsp function f restricted to
// real scalars, for loops with constant bounds, if/else and arithmetic.
//   [code,ins,outs]=ast_ccode(f)
// code is a string column (C source of  static void f_kernel(...) ).
// Anything outside the subset raises an error with the line number.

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

  function s=expr(ast)
    op=ast.get_opname[];
    L=ast.get_args[];
    select op
     case 'NUMBER' then
      s=ast.get_str[];
     case 'NAME' then
      s=ast.get_str[];
     case 'PARENTH' then
      s='('+expr(L(1))+')';
     case 'CALLEVAL' then
      // f(args): only a few math functions are accepted
      name=L(1).get_str[];
      if ~FUNS.iskey[name] then reject(ast,'function '+name+' not supported');end
      s=FUNS(name)+'('+expr(L(2))+')';
     case 'ARGS' then
      if length(L) <> 1 then reject(ast,'only one argument supported');end
      s=expr(L(1));
     else
      if OPS.iskey[op] & length(L)==2 then
	s='('+expr(L(1))+' '+OPS(op)+' '+expr(L(2))+')';
      elseif op=='-' & length(L)==1 then
	s='(-'+expr(L(1))+')';
      else
	reject(ast,'operator '+op+' not supported');
      end
    end
  endfunction

  function C=stmts(ast,ind)
    C=m2s([]);
    L=ast.get_args[];
    for k=1:length(L) do
      C.concatd[stmt(L(k),ind)];
    end
  endfunction

  function C=stmt(ast,ind)
    op=ast.get_opname[];
    L=ast.get_args[];
    if or(ast.get_op[]==[%ast.SEMICOLON_OP,%ast.COMMA_OP,%ast.RETURN_OP,%ast.SEMICOLON_RET_OP,%ast.COMMA_RET_OP]) then
      C=stmt(L(1),ind);return;
    end
    select op
     case '=' then
      mlhs=L(1).get_args[];
      if length(mlhs)<>1 then reject(ast,'only one left hand side supported');end
      if mlhs(1).get_opname[]<>'NAME' then reject(ast,'indexed assignment not supported');end
      C=ind+mlhs(1).get_str[]+' = '+expr(L(2))+';';
     case 'for' then
      r=L(2).get_args[];
      if L(2).get_opname[]<>':' | length(r)<>2 then reject(ast,'for range must be a:b');end
      v=L(1).get_str[];
      C=[ind+sprintf('for ( %s = %s ; %s <= %s ; %s++ )',v,expr(r(1)),v,expr(r(2)),v)+' {';
	 stmts(L(3),ind+'  ');
	 ind+'}'];
     case 'if' then
      C=[ind+'if ( '+expr(L(1))+' ) {';stmts(L(2),ind+'  ');ind+'}'];
      if length(L)>=3 then
	C($)=ind+'} else {';
	C.concatd[stmts(L(3),ind+'  ')];
	C.concatd[ind+'}'];
      end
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
  body=stmts(L(2),'  ');
  // every variable is a double except for loop indices which are doubles too
  // (kept simple in the prototype)
  H=ast_collect_vars(ast);
  vars=setdiff(H.__keys,[ins;name;FUNS.__keys]);   // outputs are declared as locals
  args=[ 'double '+ins ; 'double *'+outs+'_' ];
  code=['static void '+name+'_kernel('+catenate(args,sep=', ')+')';'{'];
  if ~isempty(vars) then code.concatd['  double '+catenate(vars,sep=', ')+';'];end
  code.concatd[body];
  for k=1:size(outs,'*') do code.concatd['  *'+outs(k)+'_ = '+outs(k)+';'];end
  code.concatd['}'];
endfunction

function [name]=ast_cbuild(f,dir)
// prototype: compile a scalar nsp function f to C, build an interface
// with ilib_build in directory dir and load it. The new function is
// available under the name  <f>_c.
  if nargin < 2 then dir=file('join',[getenv('TMPDIR','/tmp'),'ast_cbuild']);end
  [code,ins,outs]=ast_ccode(f);
  ast=pl2ast(f);
  name=ast.get_args[](1).get_args[](2).get_args[](1).get_str[];
  nin=size(ins,'*');nout=size(outs,'*');
  W=['#include <math.h>';'#include <nsp/nsp.h>';'#include <nsp/objects.h>';'#include <nsp/interf.h>';'';
     code;'';
     'int int_'+name+'_c(Stack stack, int rhs, int opt, int lhs)';'{'];
  W.concatd[sprintf('  double x[%d], y[%d];  int i;',nin,nout)];
  W.concatd[sprintf('  CheckRhs(%d,%d);CheckLhs(%d,%d);',nin,nin,nout,nout)];
  W.concatd[sprintf('  for ( i = 0 ; i < %d ; i++ ) if ( GetScalarDouble(stack,i+1,&x[i]) == FAIL ) return RET_BUG;',nin)];
  call=[];
  for k=1:nin do call=[call;sprintf('x[%d]',k-1)];end
  for k=1:nout do call=[call;sprintf('&y[%d]',k-1)];end
  W.concatd['  '+name+'_kernel('+catenate(call,sep=', ')+');'];
  for k=1:nout do W.concatd[sprintf('  if ( nsp_move_double(stack,%d,y[%d]) == FAIL ) return RET_BUG;',k,k-1)];end
  W.concatd[sprintf('  return %d;',nout)];W.concatd['}'];
  if ~file('exists',dir) then file('mkdir',dir);end
  fd=fopen(file('join',[dir,name+'_c.c']),mode='w');
  fd.put_smatrix[W];fd.close[];
  cwd=getcwd();chdir(dir);
  ilib_build('lib'+name+'_c',[name+'_c','int_'+name+'_c'],[name+'_c.o'],[]);
  exec('loader.sce');
  chdir(cwd);
endfunction
