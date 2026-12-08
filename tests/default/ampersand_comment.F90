! Regression test for B03: "&" followed by "!" must not truncate or drop the line
#define X 1
print *, "Tom & Jerry!", X
s = 'a!b' // "c&d" // 'X'
y = X ! it's & fine
call f(a, & ! dropped comment
  &X)
call g(X, &
  &BB) ! dropped comment
