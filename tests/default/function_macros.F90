! Regression test for B19, B23-B27 and B49: function-like macro calls
! #undef next to two macros that refer to each other (B19)
#define A B
#define B A
#define D 1
#undef D
cyclic = A
! Function-like macro without parameters (B23)
#define F() 42
x = F()
#if F() == 42
f_in_if = 1
#endif
! An argument is not substituted again by a later parameter (B24)
#define G(a,b) a+b
y = G(b,1)
! Commas and parentheses inside string arguments (B25)
#define H(a,b) a
z = H("p,q", 2) // H('r,(s', 3)
! Text after __VA_ARGS__) is kept (B26)
#define P(...) f(__VA_ARGS__) + g()
w = P(1,2)
! __VA_OPT__ without __VA_ARGS__, and with nested parentheses (B27)
#define V(a,...) f(a __VA_OPT__(,) 0)
v1 = V(1)
v2 = V(1,2)
#define O(...) h(__VA_OPT__((__VA_ARGS__)))
o1 = O()
o2 = O(3)
! Macros after string literals (B49)
#define S(x) #x
#define T(x) a #x b
s = S(x) // T(x x)
q = H("q", 2) // H(3, 4)
