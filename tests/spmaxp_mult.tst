// max-plus products with sparse matrices compared with the full ones. The
// elements which are not stored are -Inf, zero is an ordinary value.

function check(x,y)
  if type(x,'string')=='SpMaxpColMat' then x=full(x);end
  if ~mp2m(x).equal[mp2m(y)] then pause;end
endfunction

function M=mp_random(m,n)
  M=round(20*rand(m,n))-10;
  M(rand(m,n)<0.6)=-%inf;
endfunction

for k=1:20
  A=maxplus(mp_random(7,5)); B=maxplus(mp_random(5,6)); 
  C=maxplus(mp_random(7,6)); s=maxplus(round(5*rand(1,1))-3);
  SA=sparse(A); SB=sparse(B); SC=sparse(C);
  check(SA*SB,A*B);
  check(SA*B,A*B);
  check(A*SB,A*B);
  check(SA'*C,A'*C);
  check(SA'*SC,A'*C);
  check(s*SA,s*A);
  check(SA*s,A*s);
  check(sparse(s)*SA,s*A);
  check(SA*sparse(s),A*s);
end

// -Inf is absorbing and a scalar equal to -Inf gives an empty matrix
A=maxplus([1,%inf;-%inf,0]); x=maxplus([-%inf;2]);
check(sparse(A)*x,A*x);
check(sparse(A)*sparse(x),A*x);
check(maxplus(-%inf)*sparse(A),maxplus(-%inf*ones(2,2)));
