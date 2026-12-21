! #include with a macro (J3 in18), guarded self-inclusion (in28),
! Fortran INCLUDE lines (ic01-ic11, rs07, ag19)
#define FILE "include_text.inc"
#define STR(x) #x
#define SYS <include_text.inc>
#define V 5
#include FILE
#include STR(include_text.inc)
#include SYS ! comment
#include "include_self.inc"
include 'include_text.inc'
  INCLUDE"include_text.inc" ! comment
#define MKINC(f) include #f
MKINC(include_text.inc)
include FILE
! include 'include_text.inc'
include = 3
include 'include_text.inc'; x = 1
include 'not_there.inc'
print *, "include 'include_text.inc'"
#if 0
include 'include_text.inc'
#endif
#for i in [1, 2]
include 'include_text.inc'
#include "include_text.inc"
#if ${i} == 1
first = ${i}
#else
other = ${i}
#endif
#endfor
end
