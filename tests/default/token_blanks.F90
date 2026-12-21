! Regression test: the blanks that separate two tokens are kept when an
! argument is empty or a replacement ends
#define D(a) integer a
D()x
#define V(a, ...) a __VA_OPT__(b) c __VA_ARGS__
v1 = [V(q)]
v2 = [V(q, 1)]
#define W(a, ...) q __VA_OPT__(a)
w1 = W(1, 2)
w2 = W(1);
! The end of a replacement is the end of a token
#define ID(a) a
i1 = ID(q +)ID(r)
i2 = ID(1)ID(+2)
! Blanks inside strings made by '#'
#define T(a) q + a
#define STR(a) #a
#define XSTR(a) STR(a)
s1 = XSTR((T()z))
s2 = XSTR([T()])
s3 = XSTR((T(1)))
! No blank is added at the end of a line, nor doubled
t1 = T()
t2 = T() z
! Tokens are joined by '##' only
#define N q
#define E
#define NEG -1
#define STAR *
#define SUB(a, b) a-b
j1 = ID(q)z // ID(q)_t // ID(q)7 // N%x // N(1)
j2 = -NEG // x*STAR // SUB(1, NEG) // +E+ // 1E+ID(1)0
j3 = ID(/)= // ID(1).5 // ID(1).eq.2 // 'a'ID('b')
s4 = XSTR(ID(q)z) // XSTR(-NEG)
#define CAT(a, b) a ## b
c1 = CAT(q, z) // CAT(CAT(q, z), 4) // CAT(CAT(CAT(a, b), c), d)
#define VC(a, ...) a ## __VA_ARGS__ // -__VA_ARGS__
c2 = VC(N, -1)
#if ID(1) == 1 && ID(2)+ID(3) == 5 && -ID(-1) == 1
if = ok
#endif
