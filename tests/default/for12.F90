! Names built by nested calls in a loop: CAT expands its arguments before
! CAT_ pastes them
#define CAT_(a, b) a##b
#define CAT(a, b) CAT_(a, b)
#define ID(a) a
#for T in [integer, real]
#for K in [4, 8]
CAT(CAT(CAT(v_, T), K), _x) = CAT(T, K) + ID(T)K + f(1)K
#endfor
#endfor
