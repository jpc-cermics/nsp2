//%% md
// # A short tour of nsp
//
// This window is a small notebook. Read the text, then press `Run`
// below a cell to execute it. The code can be edited before being
// executed.
//
// The variables are shared between the cells: run them from top to
// bottom, or use `Run all`. `Reset` forgets all the variables.

//%% md
// ## Vectors
//
// `a:b` builds a range of numbers. A trailing `;` hides the result.

//%%
x = 1:5
y = x.^2;
printf("the sum of the squares is %d\n", sum(y));

//%% md
// ## Matrices
//
// The variable `y` of the previous cell is still known here.
//
// - `'` transposes a matrix,
// - `*` is the matrix product,
// - `\` solves a linear system.

//%%
A = [4,1;1,3]
b = [1;2];
z = A\b
s = x*y'

//%% md
// ## Functions
//
// A function defined in a cell can be used in the following ones.

//%%
function r=fact(n)
  if n <= 1 then r=1; else r=n*fact(n-1); end
endfunction

//%%
f = fact(6)

//%% md
// ## Graphics
//
// Figures are opened in their own window.

//%%
t = linspace(0,2*%pi,100);
plot2d(t',[sin(t)',cos(t)']);
