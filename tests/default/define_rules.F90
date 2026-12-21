! Constraints on macros and conditionals (J3 do04, do26, df34, if15, pm12,
! ud02, vm03): they are reported (see test_strict_rules), and this is the output
#define F(a , b) a-b
#define T	7
#define G( a ,	b	, ... ) a:b:__VA_ARGS__
x = F(1,2) + T + G(1,2,3,4)
#define A 1
#define A 2
a = A
#define A+3
b = A
#define SAME(p,  q) p  +	q "a  b"
#define SAME(p,q) p + q "a  b"
#define SAME(p,q) p + q "a b"
c = SAME(1,2)
#define NOTVAR(p) __VA_ARGS__ p
d = NOTVAR(1)
#define STR(p) "__VA_ARGS__"
#undef __LINE__
#define defined 1
#undef defined
#define 1X 2
#define
#if 0
#else
e = 1
#elif 1
e = 2
#else
e = 3
#endif
end
