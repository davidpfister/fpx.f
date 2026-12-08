! Regression test for B09-B10: an argument containing the parameter name is
! substituted once, and '##' at either end of a body does not hang
#define ID(x) x
#define SQR(x) (x)*(x)
#define STR(x) a #x b
#define PASTE_FIRST(x) ##x
#define PASTE_LAST(x) x##
y1 = ID(1 + x)
y2 = SQR(x+1)
y3 = STR(x x)
y4 = PASTE_FIRST(1)
y5 = PASTE_LAST(2)
