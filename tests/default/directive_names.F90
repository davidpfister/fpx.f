! The name of a directive is the whole word after '#' (J3 di00)
#define X 1
#definex 5
#undefine X
#errors are fine
#lines 7
#includes "missing.inc"
#format
#
#	define TAB 2
a = X + TAB
#if X == 1
b = 1
#elseif X == 2
c = 2
#else_part
d = 3
#endifs
#else
e = 4
#endif
#if(X)
f = 5
#endif
