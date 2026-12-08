! Regression test for B21, B28, B32, B33 and B40 (src/parser.f90)
a = 1
\
b = 2
#define X a\
   b
x = X
z = e\
f
file = __FILE__
#include "parser_lines.inc"
line = __LINE__
#if 0
#for i in [1,2]
skipped_${i}
#endfor
#endif
after_loop = 1
