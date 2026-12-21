! Commas inside [ ] and { } do not separate arguments (D5: ag03, me10)
#define V 5
#define S2(a,b) #a + #b
#define ASSIGN(a,b) a = b
#define ID(x) x
#define VS(p,...) p; #__VA_ARGS__
ASSIGN( A(1,2)[3,4], 10 )
ID(foo{T1, T2})
b1 = S2([1, 2, (3, 4)], {V, [b, c]})
b2 = S2("[", ']') // S2((/ 1, 2 /), V)
b3 = VS([V,2], {3, 4}, 5)
b4 = ID([ID(V), ID([V, V])])
