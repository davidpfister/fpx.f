! An INCLUDE line given by a macro call over several lines is honored (J3
! ic07); a line within the arguments of a call is not one (ag19)
#define MKINC(f) include #f
#define ID(x) x
MKINC( &
  include_continued.inc)
x = ID( &
include 'include_continued.inc' &
  )
y = 1 + &
  z
end
