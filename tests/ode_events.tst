// ode with event detection (lsodar) and dae (ddaskr)

// bouncing ball
function yd=f(t,y) yd=[y(2);-9.81]; endfunction
function z=g(t,y) z=[y(1);y(2)+100]; endfunction
[x,rd,ier]=ode([10;0],0,0:0.5:3,f,type="roots",g=g,ng=2);
assert(abs(rd(1)-sqrt(20/9.81)) < 1.e-6 && rd(2)==1 && ier==0);
assert(size(x,2)==4 && abs(x(1,$)) < 1.e-6);
[x,tt,rd]=ode([10;0],0,3,f,type="lsodar",g=g,ng=2,task=2);
assert(tt($)==rd(1) && size(x,2)==size(tt,2));
[x,rd]=ode([10;0],0,[0.5,1],f,type="roots",g=g,ng=2);
assert(isempty(rd) && size(x,2)==2);

// args and jacobian
function yd=fa(t,y,a) yd=-a*y; endfunction
function J=ja(t,y,a) J=-a; endfunction
function z=ga(t,y,a) z=y-0.5; endfunction
[x,rd]=ode(1,0,5,fa,type="roots",g=ga,ng=1,args=2,jac=ja);
assert(abs(rd(1)-log(2)/2) < 1.e-6);

// dae: x1' = -x1, x2 = x1^2
function r=res(t,y,yp) r=[yp(1)+y(1); y(2)-y(1)^2]; endfunction
function J=jres(t,y,yp,cj) J=[1+cj,0;-2*y(1),1]; endfunction
y0=[[1;1],[-1;-2]];
x=ode(y0,0,0:0.5:2,res,type="daskr");
assert(max(abs(x(1,:)-exp(-(0:0.5:2)))) < 1.e-6);
[x,tt]=ode(y0,0,2,res,type="daskr",jac=jres,task=2);
assert(tt($)==2 && abs(x(1,$)-exp(-2)) < 1.e-6);
function z=gd(t,y) z=y(1)-0.5; endfunction
[x,rd]=ode(y0,0,[1,2],res,type="daskr",g=gd,ng=1);
assert(abs(rd(1)-log(2)) < 1.e-6);

// banded jacobian
function r=rb(t,y,yp) r=yp+[1;2;3].*y; endfunction
function J=jb(t,y,yp,cj) J=[0,0,0;cj+1,cj+2,cj+3;0,0,0]; endfunction
x=ode([ones(3,1),-[1;2;3]],0,[0,1],rb,type="daskr",jac=jb,odeoptions=hash(ml=1,mu=1));
assert(max(abs(x(1:3,$)-exp(-[1;2;3]))) < 1.e-6);

// errors are reported
function z=bad(t,y) z=[1;2]; endfunction
ok=execstr('ode(1,0,1,fa,type=""roots"",args=1,g=bad,ng=1)',errcatch=%t);
assert(~ok); lasterror();
ok=execstr('ode(1,0,1,bad,type=""daskr"")',errcatch=%t);
assert(~ok); lasterror();
