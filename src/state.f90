!> @file
!! @defgroup group_state State
!! State of one preprocessing run.
!!
!! Everything that changes while a source is preprocessed (the line being
!! joined, the open conditional blocks, the collected `#for` bodies, the
!! include chain and the diagnostic counts) is held in a
!! @ref fpx_state::run_state object, created by each top-level call of
!! @link fpx_parser::preprocess preprocess @endlink and passed down to the
!! routines that need it. There is no module variable and no saved
!! variable, so that several sources can be preprocessed at the same time
!! (for instance in an OpenMP parallel loop), each with its own state.
!!
!! @note The run-time options in @link fpx_global::global global @endlink
!! are only read during a run: set them before starting parallel runs.
!!
!! @note gfortran (up to 15.2 at least) puts some variables in static
!! memory, which threads share. To keep parallel runs safe, the library
!! does not use:
!! - a call of a function with a `character(:), allocatable` result (GCC
!!   PR 113797): the length of the result is kept in a static variable of
!!   the caller. The subroutine forms (`*_to`) are called instead, or the
!!   function has a result length given by a specification expression;
!! - a defined output (`write(formatted)`) binding on a derived type: with
!!   it, every local variable of the type and of its extensions is static,
!!   even in a recursive procedure. The binding of @ref fpx_string::string
!!   is left out with gfortran.
!!
!! `tools/check-thread-safety.sh` lists the static variables that gfortran
!! creates in the procedures of the library.
module fpx_state
    use fpx_constants
    use fpx_string
    use fpx_logging, only: diagnostic_counts
    use fpx_macro, only: macro

    implicit none; private

    public :: cond_state, &
            conditional_state, &
            loop_body, &
            loop_state, &
            run_state, &
            read_unit, &
            preprocess_line

    !> State of one level of conditional compilation
    !! @ingroup group_state
    type :: cond_state
        logical :: active = .true.    !< The lines of the current branch are kept
        logical :: has_met = .false.  !< A branch of the group has already been selected
        logical :: has_else = .false. !< The `#else` of the group has been read
    end type

    !> Stack of the open conditional blocks
    !! @ingroup group_state
    type :: conditional_state
        !> Entry `k + 1` holds nesting level `k`; entry 1 is the top level.
        type(cond_state) :: stack(MAX_COND_DEPTH + 1)
        !> Current nesting depth (0 = outside any `#if`)
        integer :: depth = 0
        !> Number of levels opened beyond `MAX_COND_DEPTH`. They are not on
        !! the stack: their content is inactive, their `#elif` and `#else`
        !! are ignored, and their `#endif` only closes them.
        integer :: overflow = 0
    end type

    !> Lines collected for one `#for` block, until its `#endfor`
    !! @ingroup group_state
    type :: loop_body
        integer :: nlines = 0                  !< Number of lines used in `lines`
        type(string), allocatable :: lines(:)  !< Collected lines
    end type

    !> State of the open `#for` blocks
    !! @ingroup group_state
    type :: loop_state
        integer :: depth = 0                          !< Number of open `#for` blocks
        type(loop_body) :: bodies(MAX_FOR_DEPTH)      !< Body of each open block
        type(macro), allocatable :: fmacros(:)        !< Loop variables
    end type

    !> State of one preprocessing run
    !! @ingroup group_state
    type :: run_state
        character(256) :: name = ''                     !< Current source file name
        integer :: iline = 0                            !< Current line number
        logical :: c_continue = .false.                 !< The line ends with `\`
        logical :: f_continue = .false.                 !< The line ends with `&`
        logical :: in_comment = .false.                 !< The line is a Fortran comment
        logical :: reprocess = .false.                  !< Lines are being joined
        logical :: stitch = .false.                     !< A macro call continues on the next line
        logical :: in_call = .false.                    !< Gathering the arguments of a macro call left open
        logical :: in_block_comment = .false.           !< Inside a C block comment (`global%block_comments`)
        logical :: in_loop_directive = .false.          !< Inside a `#for` block
        logical :: at_end_of_file = .false.             !< Processing the lines still pending at end of file
        integer :: icontinuation = 1                    !< Position where the next `\` continuation goes
        character(:), allocatable :: res                !< Joined output line
        character(:), allocatable :: tmp                !< Last processed line
        character(:), allocatable :: line               !< Raw input line
        character(:), allocatable :: continued_line     !< Input line joined with its `\` continuations
        type(conditional_state) :: cond                 !< Open conditional blocks
        type(loop_state) :: loop                        !< Open `#for` blocks
        integer :: include_depth = 0                    !< Number of included files being read
        logical :: include_overflow = .false.           !< The nesting limit was met: inclusions stop until the main file
        logical :: included = .false.                   !< The last line processed was an `INCLUDE` line
        type(diagnostic_counts) :: counts               !< Errors and warnings reported so far
    end type

    !> Abstract interface to the top-level preprocessing routine.
    !!
    !! This callback allows modules such as the include handler to invoke
    !! recursive preprocessing of additional source units without creating
    !! circular module dependencies.
    !!
    !! @ingroup group_state
    interface
        recursive subroutine read_unit(iunit, ounit, macros, from_include, st)
            import macro, run_state; implicit none
            integer, intent(in)                     :: iunit
            integer, intent(in)                     :: ounit
            type(macro), allocatable, intent(inout) :: macros(:)
            logical, intent(in)                     :: from_include
            type(run_state), intent(inout), target  :: st
        end subroutine
    end interface

    !> Abstract interface for line preprocessing callbacks.
    !!
    !! The callback is used by nested constructs such as `#for` expansion,
    !! allowing generated lines to re-enter the main preprocessing pipeline.
    !! The processed line is returned in `rst`: a function with a
    !! deferred-length result is not thread-safe with gfortran (GCC PR 113797).
    !!
    !! @ingroup group_state
    interface
        recursive subroutine preprocess_line(rst, current_line, ounit, filepath, linenum, macros, stch, st)
            import macro, run_state; implicit none
            character(:), allocatable, intent(out)  :: rst
            character(*), intent(in)                :: current_line
            integer, intent(in)                     :: ounit
            character(*), intent(inout)             :: filepath
            integer, intent(inout)                  :: linenum
            type(macro), allocatable, intent(inout) :: macros(:)
            logical, intent(out)                    :: stch
            type(run_state), intent(inout), target  :: st
        end subroutine
    end interface
end module
