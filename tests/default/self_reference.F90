! Regression test for B06-B08: macros that refer to themselves are left
! unexpanded inside their own expansion (C "painted blue" rule)
#define CYC_A CYC_B
#define CYC_B CYC_C
#define CYC_C CYC_A
x = CYC_A; y = CYC_B
#define foo (foo+1)
z = foo + foo
#define real real(8)
real :: r
#define FLM(x) [x]
#define CALL FLM
w = CALL(1)
#define ID(x) x
#if ID(1)
fn_macro_in_if = 1
#endif
#if ID
BAD_bare_function_name
#endif
#define SELF SELF
#if SELF
BAD_self
#else
self_in_if_is_0 = 1
#endif
#define INC ( INC + 1 )
#if INC == 1
self_in_expression_is_0 = 1
#endif
