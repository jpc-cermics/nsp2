// elementwise operations and reductions on sparse max-plus matrices compared
// with the full ones. The elements which are not stored are -Inf.

function check(x,y)
  if type(x,'string')=='SpMaxpColMat' then x=full(x);end
  if type(y,'string')=='SpMaxpColMat' then y=full(y);end
  if type(x,'string')=='MaxpMat' then x=mp2m(x);end
  if type(y,'string')=='MaxpMat' then y=mp2m(y);end
  if ~x.equal[y] then pause;end
endfunction

function M=mp_random(m,n)
  M=round(10*rand(m,n))-5;
  M(rand(m,n)<0.5)=-%inf;
endfunction

for k=1:30
  a=mp_random(5,4); b=mp_random(5,4);
  A=maxplus(a); B=maxplus(b); SA=sparse(A); SB=sparse(B);
  s=maxplus(round(6*rand(1,1))-3); z=maxplus(-%inf);
  // sum and elementwise product
  check(SA+SB,A+B);
  check(SA+B,A+B);
  check(A+SB,A+B);
  check(SA+s,A+s);
  check(s+SA,s+A);
  check(SA+z,A+z);
  check(SA+sparse(s),A+s);
  check(sparse(s)+A,s+A);
  check(SA.*SB,A.*B);
  // max and min of two matrices
  check(max(SA,SB),max(A,B));
  check(min(SA,SB),min(A,B));
  // indices: 1 if the value comes from A, 2 from B, not stored if both are -Inf
  I=find(a>-%inf | b>-%inf);
  [x,i]=max(SA,SB); i=mp2m(full(i)); [y,j]=max(a,b);
  if ~i(I).equal[j(I)] then pause;end
  [x,i]=min(SA,SB); i=mp2m(full(i)); [y,j]=min(a,b);
  if ~i(I).equal[j(I)] then pause;end
  // reductions, the indices are compared with those of the double matrices
  for dim=list('full','r','c') do
    if dim=='full' then
      [x,i]=max(SA); [y,j]=max(a); check(x,y); check(i,j);
      [x,i]=min(SA); [y,j]=min(a); check(x,y); check(i,j);
    else
      [x,i]=max(SA,dim); [y,j]=max(a,dim); check(x,y); check(i,j);
      [x,i]=min(SA,dim); [y,j]=min(a,dim); check(x,y); check(i,j);
    end
  end
  // zero is a value and must be kept
  check(int(SA),a); check(round(SA),a); check(floor(SA),a); check(ceil(SA),a);
end

// max-plus units
e=-%inf*ones(3,3); e(1:4:9)=0;
check(spmp_eye(3,3),e);
check(spmp_ones(sparse(maxplus([1,-%inf;2,0]))),[0,-%inf;0,0]);

// +Inf, -Inf being absorbing for the product
A=maxplus([%inf,%inf,1;-%inf,2,-%inf]); B=maxplus([-%inf,3,%inf;4,-%inf,-%inf]);
SA=sparse(A); SB=sparse(B);
check(SA+SB,A+B);
check(SA.*SB,A.*B);
check(max(SA,SB),max(A,B));
check(min(SA,SB),min(A,B));
