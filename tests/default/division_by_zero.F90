! Regression test for B11: division by zero in #if does not crash, and
! expressions that cannot matter are not evaluated (as in C)
#if 0
#if 1/0
BAD_inactive
#endif
#endif
#if 1
first_branch = 1
#elif 1/0
BAD_elif
#endif
#if 0 && 1/0
BAD_and
#endif
#if 1 || 1/0
or_short_circuit = 1
#endif
#if 0 ? 1/0 : 3
ternary_unselected = 1
#endif
#if 1/0
BAD_division_by_zero
#else
division_by_zero_is_false = 1
#endif
#if 5 % 0
BAD_modulo_by_zero
#endif
#if 7 / 2 == 3 && 7 % 2 == 1
division_ok = 1
#endif
