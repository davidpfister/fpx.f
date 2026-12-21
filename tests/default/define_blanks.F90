! Blanks between the tokens of a replacement list count as one (J3 ws05)
#define A   1    +  	 2
#define L "a    b"   //   'c  d'
#define F(x,  y)  x   +		y   "x   y"
#define P(a,b)  a   ##   b	##	c
#define T(a)   #   a
#define C  1   \
     +    2
#define Q  it's    here
x = A   ;   y = A
l = L
f = F(1   +   1, 2)
p = P(u,v)
t = T(a   b)
c = C
q = Q
end
