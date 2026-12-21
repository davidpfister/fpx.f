!> @file
!! @defgroup group_constants Constants
!! Compile-time constants used throughout the fpx preprocessor.
!!
!! This module centralizes all numerical limits and fixed configuration
!! values required by the implementation. These parameters define the
!! maximum sizes of internal buffers and the allowed nesting depth of
!! various preprocessing constructs.
!!
!! The chosen values aim to balance flexibility and robustness:
!!
!! - large enough to accommodate realistic scientific Fortran code,
!! - small enough to avoid excessive memory consumption,
!! - fixed at compile time to simplify implementation and improve performance.
!!
!! The constants are used across multiple modules, including macro
!! expansion, conditional compilation, tokenization, and the extended
!! #for directive implementation.
!!
!! @section constants_examples Examples
!!
!! -# Limiting nested conditional directives:
!!      @code{.f90}
!!      #if A
!!      #if B
!!      #if C
!!      !some code
!!      #endif
!!      #endif
!!      #endif
!!      ...
!!      @endcode
!!
!!      Nesting is permitted up to @link fpx_constants::max_cond_depth MAX_COND_DEPTH @endlink levels.
!!
!! -# Nested #for loops:
!!      @code{.f90}
!!      #for T in [integer, real]
!!      #for K in [32, 64]
!!      !some code
!!      #endfor
!!      #endfor
!!      ...
!!      @endcode
!!
!!      Loop nesting is limited by @link fpx_constants::max_for_depth MAX_FOR_DEPTH @endlink.
!!
!! -# Long macro expansions:
!!      @code{.f90}
!!      #define MESSAGE "very long text ..."
!!      ...
!!      @endcode
!!
!!      Intermediate buffers are sized according to @link fpx_constants::max_line_len MAX_LINE_LEN @endlink.
module fpx_constants
    implicit none; private

    !> Typical length of a source line.
    !!
    !! It is not a limit: input lines are read whole, whatever their
    !! length, and macro expansion grows its buffers as needed.
    !! 
    !! @ingroup group_constants
    integer, parameter, public :: MAX_LINE_LEN = 4096

    !> Maximum nesting depth of generic parser structures. 
    !! 
    !! Used internally whenever recursive parser constructs require 
    !! bounded stack-like storage. 
    !! 
    !! @ingroup group_constants
    integer, parameter, public :: MAX_DEPTH = 50

    !> Maximum nesting depth of included files (`#include` and `INCLUDE` lines).
    !!
    !! A file may include itself, for instance behind an include guard: the
    !! limit stops the inclusions that would never end. Each level takes about
    !! 3 KB of stack, and programs built with ifx on Windows only have 1 MB.
    !!
    !! @ingroup group_constants
    integer, parameter, public :: MAX_INCLUDE_DEPTH = 100

    !> Maximum nesting depth of conditional compilation directives. 
    !! 
    !! Applies to constructs such as: 
    !! - `#if` 
    !! - `#ifdef` 
    !! - `#ifndef` 
    !! - `#elif` 
    !! - `#else` 
    !! 
    !! Excessive nesting beyond this limit results in diagnostics. 
    !! 
    !! @ingroup group_constants
    integer, parameter, public :: MAX_COND_DEPTH = 50

    !> Maximum nesting depth of `#for` loops. 
    !! 
    !! Applies to the fpx extension: 
    !! @code 
    !! #for ...
    !! !some code
    !! #endfor
    !! ...
    !! @endcode 
    !! 
    !! Nested loops exceeding this limit generate an error. 
    !! 
    !! @ingroup group_constants
    integer, parameter, public :: MAX_FOR_DEPTH = 50

    !> Initial capacity of the token buffer used to tokenize `#if`
    !! expressions. The buffer grows as needed, so this is not a limit.
    !! 
    !! @ingroup group_constants
    integer, parameter, public :: MAX_TOKENS = 100

    !> Maximum number of parameters accepted by a macro definition. 
    !! 
    !! Applies to function-like macros: 
    !! @code 
    !! #define F(a,b,c) ...
    !! ...
    !! @endcode 
    !! 
    !! It is the initial capacity of the argument list of a macro call,
    !! not a limit: the list grows as needed. Variadic arguments count
    !! as arguments.
    !!
    !! @ingroup group_constants
    integer, parameter, public :: MAX_PARAMS = 10

    !> Default chunk size used for internal buffering operations. 
    !! 
    !! This value is primarily used when processing data incrementally 
    !! to avoid frequent reallocations. 
    !! 
    !! @ingroup group_constants
    integer, parameter, public :: CHKSIZE = 72
end module
