! Regression test for B51: a #endfor without #for is reported and ignored,
! and later loops still work
a = 1
#endfor
b = 2
#for i in [1,2]
c_${i}
#endfor
d = 3
