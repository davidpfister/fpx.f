! Regression test for B12 and B14: identifiers are delimited by any
! character that cannot be part of a name, in code and in #if expressions
#define N 10
#define F(a,n) a(1:n)
#define V 3
#define A 1
b(1:N), c(N:2*N), d(N%2), e(N|N)
x = F(arr,N)
#if V>=3
v_ge_3 = 1
#else
BAD_v_ge_3
#endif
#if (A+1)==2&&defined V
no_spaces = 1
#else
BAD_no_spaces
#endif
#if (1+2)*3==9
arithmetic = 1
#endif
#if defined V&&!defined W
defined_no_parens = 1
#else
BAD_defined_no_parens
#endif
#if definedness
BAD_definedness
#else
definedness_is_a_name = 1
#endif
