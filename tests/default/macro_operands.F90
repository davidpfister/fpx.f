! Regression test for B54: the operands of '#' and '##' are not expanded,
! the other arguments are, whatever the order of the definitions
#define V 5
#define S(x) #x
#define T(x) S(x)
#define C(a,b) a ## b
#define XC(a,b) C(a,b)
#define V1 found
#define MIX(x) #x + x + x ## _t
#define VP(p,...) p ## __VA_ARGS__
#define VS(...) #__VA_ARGS__
#define VT(p,...) #p // # __VA_ARGS__ // f(__VA_ARGS__) __VA_OPT__(+ k(#__VA_ARGS__))
#define VE(...) h(__VA_ARGS__)
#define ID(x) x
#define g(y) y+1
#define SEL(x) g
#define r(x) r(x+V)
s1 = S(V)
s2 = T(V)
s3 = S(__LINE__) // T(__LINE__)
s4 = S(ID(V)) // ID(S(V)) // T(ID(V))
c1 = C(V,1) + C(V,2)
c2 = XC(V,1)
m1 = MIX(V)
v1 = VP(V,V) + VE(V, VE(V))
v2 = VS(V, 2) // VS() // VS(f(V,1), (V))
v3 = VT(V, V, ID(V))
v4 = VT(V)
i1 = ID(ID(1)) + ID(ID(V))
g1 = SEL(1)(2)
r1 = r(1) + r(2)
! An empty operand of '##' is accepted (D9: ag15, tp02)
#define EMPTY
#define C3(a,b,c) a ## b ## c
#define X3(a,b,c) C3(a,b,c)
e1 = [C(,y), C(z,), C(,)]
e2 = [XC(EMPTY,123), XC(123,EMPTY), XC(EMPTY,EMPTY)]
e3 = [C3(,b,c), C3(a,,c), C3(a,b,), C3(,,c), C3(,,)]
e4 = [X3(EMPTY,b,EMPTY), MIX(), VP(,V), VP(p,), VP(,)]
! Quotes are doubled, and blanks between tokens reduced to one space,
! by '#' (D8: st02, st03)
q1 = S(  The "quick"   brown	fox  )
q2 = S("V") // S("two  blanks"   'and  "more"') // S( )
q3 = VS( "a" ,   b   c,"d")
q5 = S(a ## b) // S("a##b") // ID("c##d") // VS()
q4 = T("V") // T(S("V"))
! The variables of nested loops are replaced before the other macros
#for A in [real]
#for K in [4, 8]
C(A,_x) = C(x_,K) // S(A) // S(K) // S(V)
#endfor
#endfor
