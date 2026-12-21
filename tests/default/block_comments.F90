! Regression test for B15: text around C block comments is kept, and a
! comment opener inside a string is not a comment
#define X 1
a = X /* c */ + 2
b = X/**/+3
print *, "/* x"
print *, 'it''s /* not a comment */'
c = 1 /* one */ + /* two */ 2
d = 4 /* starts here
still in the comment
ends here */ + 5
/* whole line */
e = 6 ! don't /* x */ stop
#if X /* comment in directive */ == 1
directive_ok = 1
#endif /* */ /* two comments */
#/* between */define/**/Y /* a */ 7 /* b */ + "/* c */"
y = Y
! see src/*.f90
z = X
