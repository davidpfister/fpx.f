! Macro calls over several lines (D10: lb03, lb05, lb07; D11: ag17)
#define V 5
#define S(x) #x
#define S2(a,b) #a + #b
#define ID(x) x
#define VS(...) #__VA_ARGS__
! The blanks before a leading '&' are dropped, other leading blanks separate
j1 = S2(l, m&
      n&
      &o)
j2 = S2(m&
n, KW&
&M)
j3 = S2( &
  V  , &

  [V, &
   V] &
  )
j4 = S2('it ! is &
      &one', "a,&
      &b")
! Arguments are gathered before they are expanded; comments are dropped
g1 = S2(V, &
      V) + ID(V) + ID(ID(V) + &
      V)
g2 = S2(a, & ! comment ) here
      ! comment line )
      b) + V + &
      V
g3 = VS(V, &
   1,  2) // S(ID(a, &
   b))
! A line that starts with '#' is text of the argument
#define X 0
d1 = S2(a, &
#define X 2 &
      + b) + X
#undef X
! Outside of a macro call, two names are not glued either
integer&
   x
KW&
M
end
! A continued line is expanded once
#define real real(8)
#define r(x) r(x+V)
real :: a, &
   b
y = r(1) + &
  r(2) + ID(r(3) + &
  r(4))
