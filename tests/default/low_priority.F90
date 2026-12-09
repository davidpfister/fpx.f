! Regression test for B34 and B50
#if (-7 % 2) == -1 && (7 % -2) == 1
c_remainder = 1
#endif
#define CAT3(a,b,c) a ## b ## c
r = CAT3(p,q,r)
#define G(a) call f(a ## _t, 2)
G(int)
