// max-plus divisions: a/b is the greatest x such that x+b <= a, -Inf being
// absorbing. The values for infinite arguments are those of ScicosLab.

function check(x,y)
  if type(x,'string')=='SpMaxpColMat' then x=full(x);end
  if ~mp2m(x).equal[y] then pause;end
endfunction

v=[-%inf,2,%inf];
a=v.*.[1,1,1]; b=[1,1,1].*.v;
q=[%inf,-%inf,-%inf, %inf,0,-%inf, %inf,%inf,%inf];
check(maxplus(a)./maxplus(b),q);
check(maxplus(b).\maxplus(a),q);
for k=1:size(a,'*')
  check(maxplus(a(k))/maxplus(b(k)),q(k));
  check(maxplus(b(k))\maxplus(a(k)),q(k));
  check([maxplus(a(k)),maxplus(a(k))]/maxplus(b(k)),[q(k),q(k)]);
  check(sparse(maxplus(a(k)))./sparse(maxplus(b(k))),q(k));
end

A=maxplus([6 10;0 -%inf]); B=maxplus([2 3;5 -%inf]); s=maxplus(2);
check(A./B,[4,7;-5,%inf]);
check(A./s,[4,8;-2,-%inf]);
check(s./A,[-4,-8;2,%inf]);
check(A/s,[4,8;-2,-%inf]);
check(s\A,[4,8;-2,-%inf]);
check(sparse(A)./sparse(B),[4,7;-5,%inf]);
check(sparse(A)./sparse(s),[4,8;-2,-%inf]);
check(A/B,[4,1;-%inf,-5]);
check(B\A,[-5,-%inf;3,7]);

// random matrices: the result is compared with its definition
function M=mp_random(m,n)
  M=round(10*rand(m,n))-5;
  M(rand(m,n)<0.3)=-%inf;
endfunction

for k=1:20
  a=mp_random(3,4); b=mp_random(2,4);
  X=zeros(3,2);
  for i=1:3
    for j=1:2
      X(i,j)=min(mp2m(maxplus(a(i,:))./maxplus(b(j,:))));
    end
  end
  check(maxplus(a)/maxplus(b),X);
  // A\B is the transposed of B'/A'
  check(maxplus(b')\maxplus(a'),X');
  // X is a subsolution
  C=mp2m(maxplus(X)*maxplus(b));
  if ~and(C<=a) then pause;end
end
