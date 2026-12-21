#ifndef LEVEL_1
#define LEVEL_1
level = 1
include 'include_self.inc'
back = 1
#elif !defined(LEVEL_2)
#define LEVEL_2
level = 2
#include "include_self.inc"
back = 2
#else
level = 3
#endif
