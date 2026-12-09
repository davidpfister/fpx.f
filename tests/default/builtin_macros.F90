! Regression test: the predefined macros are entries of the macro table
#if __LINE__ == 2
line_in_if = 1
#endif
#if defined(__FILE__) && defined(__LINE__) && defined(__DATE__) && defined(__TIME__)
defined_builtins = 1
#endif
#ifdef __FILENAME__
defined_filename = 1
#endif
#define HERE __LINE__
here = HERE
quoted = '__LINE__ __FILE__'
my__LINE__name = 1
#undef __LINE__
back = __LINE__
