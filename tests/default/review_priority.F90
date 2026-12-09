! Regression test for B37, B39 and B41
#define B(x) x
#define A(x) B(x)+B(x)+B(x)+B(x)+B(x)+B(x)+B(x)+B(x)+B(x)+B(x)+B(x)+B(x)
#define C(x) A(x)+A(x)
b37 = C(1)
#if 2147483647 + 1 > 0
b39_64bit = 1
#endif
#if 0x7FFFFFFFFFFFFFFF > 4294967296
b39_big = 1
#endif
#if 1L == 1 && 10u == 10 && 10ULL == 10 && 0x10ul == 16
b39_suffix = 1
#endif
#if (0x10) + 1 == 17
b39_hex_paren = 1
#endif
#define M(a,b,c,d,e,f,g,h,i,j,k,l) l k a
b39_args = M(1,2,3,4,5,6,7,8,9,10,11,12)
#define X 1
#ifdef X ! comment
b41_ifdef = 1
#endif
#ifndef X // comment
b41_ifndef = 0
#else
b41_ifndef = 1
#endif
#undef X ! comment
#ifndef X
b41_undef = 1
#endif
