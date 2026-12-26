// Operations on sparse matrices which remove the elements becoming zero
// must not change the indices of the other elements.

M=[0 10 20 0;0 0 0 0;0 0 0 5;7 0 0 0];
if ~full(sum(sparse(M),'c')).equal[sum(M,'c')] then pause;end
if ~full(sum(sparse(M),'r')).equal[sum(M,'r')] then pause;end

C=[1 -1;0 0;2 3];
if ~full(sum(sparse(C),'c')).equal[sum(C,'c')] then pause;end

Z=[%i;0;-%i;2];
if ~full(sum(sparse(Z),'c')).equal[sum(Z,'c')] then pause;end

// unary functions on column and row sparse matrices
x=[0.2;0;5;0;0.1;7];
if ~full(round(sparse(x))).equal[round(x)] then pause;end
if ~full(int(sparse(x))).equal[int(x)] then pause;end
if ~full(floor(sparse(x'))).equal[floor(x')] then pause;end

y=[0.1*%i;0;3+%i];
if ~full(round(sparse(y))).equal[round(y)] then pause;end
