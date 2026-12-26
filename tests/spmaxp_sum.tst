// max-plus sum of sparse matrices: maximum of the elements, the absent
// elements being -Inf. Zero is an ordinary value.

N=[-%inf,10,20,-%inf; -%inf,-%inf,-%inf,-%inf; -%inf,-%inf,-%inf,0; -7,-3,-%inf,-%inf];
A=maxplus(N);
S=sparse(A);

if ~mp2m(full(sum(S,'c'))).equal[mp2m(sum(A,'c'))] then pause;end
if ~mp2m(full(sum(S,'r'))).equal[mp2m(sum(A,'r'))] then pause;end
if ~mp2m(full(sum(S))).equal[mp2m(sum(A))] then pause;end

// all elements negative or -Inf
B=sparse(maxplus([-5,-%inf;-2,-%inf]));
if ~mp2m(full(sum(B))).equal[-2] then pause;end
if ~mp2m(full(sum(B,'r'))).equal[[-2,-%inf]] then pause;end
E=sparse(maxplus(-%inf*ones(2,3)));
if ~mp2m(full(sum(E))).equal[-%inf] then pause;end
