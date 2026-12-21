!> @file
!! @defgroup group_conditional Conditional
!! Conditional support for the fpx preprocessor.
!!
!! This module implements the complete conditional compilation machinery used
!! by fpx. It provides functionality equivalent to the traditional C
!! preprocessor directives while also introducing a few convenience extensions.
!!
!! Supported directives include:
!!
!! - `#if` / `#elif`
!!   Evaluate arbitrary constant expressions using
!!   `evaluate_expression()`.
!!
!! - `#ifdef` / `#ifndef`
!!   Test whether a macro has been defined.
!!
!! - `#elifdef` / `#elifndef`
!!   fpx extensions combining `#elif` semantics with macro existence tests.
!!
!! - `#else`
!!   Select the fallback branch when no previous branch in the same
!!   conditional group has been activated.
!!
!! - `#endif`
!!   Terminate the current conditional block.
!!
!! Nested conditional blocks are supported up to
!! `MAX_COND_DEPTH` levels.
!!
!! The implementation follows the standard "first-match" semantics:
!! once a branch of a conditional group evaluates to true,
!! all remaining `#elif`, `#elifdef`, `#elifndef`, and `#else`
!! directives belonging to the same group are ignored.
!!
!! The stack of conditional states and the current nesting depth are held
!! in a @link fpx_state::conditional_state conditional_state @endlink
!! object that belongs to the preprocessing run and is passed to every
!! handler. The helper function `is_active()` determines
!! whether the current source line belongs to an active branch and
!! therefore should be processed by the remainder of the preprocessor.
!!
!! @section conditional_design Design
!!
!! Each active conditional nesting level stores two pieces of state:
!!
!! - `active`
!!   Indicates whether the current branch should emit code.
!!
!! - `has_met`
!!   Indicates whether a previous branch within the same
!!   `#if`/`#elif`/`#else` group has already been selected.
!!
!! This design allows efficient evaluation of deeply nested
!! conditionals while preserving correct first-match semantics.
!!
!! @section conditional_examples Examples
!!
!! -# Include guard pattern:
!!
!!      @code{.f90}
!!      #ifndef MY_HEADER_H
!!      #define MY_HEADER_H
!!
!!          ! Header contents
!!
!!      #endif
!!      ...
!!      @endcode
!!
!! -# Feature selection using expression evaluation:
!!
!!      @code{.f90}
!!      #if DEBUG >= 2
!!          print *, 'Verbose debugging'
!!      #elif DEBUG == 1
!!          print *, 'Standard debugging'
!!      #else
!!          ! Silent mode
!!      #endif
!!      ...
!!      @endcode
!!
!! -# Platform-dependent compilation:
!!
!!      @code{.f90}
!!      #ifdef _OPENMP
!!          use omp_lib
!!      #else
!!          integer, parameter :: omp_get_thread_num = 0
!!      #endif
!!      ...
!!      @endcode
!!
!! -# Conditional compilation using macro existence:
!!
!!      @code{.f90}
!!      #if defined(USE_MPI) && (MPI_VERSION >= 3)
!!          use mpi_f08
!!      #endif
!!      ...
!!      @endcode
!!
!! -# Using the fpx extension `#elifdef`:
!!
!!      @code{.f90}
!!      #ifdef USE_CUDA
!!          call gpu_backend()
!!      #elifdef USE_OPENMP
!!          call omp_backend()
!!      #else
!!          call serial_backend()
!!      #endif
!!      ...
!!      @endcode
!!
!! -# Nested conditionals:
!!
!!      @code{.f90}
!!      #ifdef DEBUG
!!          #if DEBUG > 1
!!          print *, 'Extra diagnostics'
!!          #endif
!!      #endif
!!      ...
!!      @endcode
module fpx_conditional
    use fpx_constants
    use fpx_logging
    use fpx_string
    use fpx_macro, only: macro, is_defined, directive_name_to
    use fpx_operators, only: evaluate_expression
    use fpx_context
    use fpx_state, only: conditional_state

    implicit none; private

    public :: handle_if, &
            handle_ifdef, &
            handle_ifndef, &
            handle_elif, &
            handle_else, &
            handle_endif, &
            handle_elifdef, &
            handle_elifndef, &
            is_active

contains

    !> Determine whether the current source position is active.
    !!
    !! Traverses all enclosing conditional levels and returns `.true.`
    !! only if every surrounding conditional branch is active.
    !!
    !! This routine is used throughout the preprocessing pipeline to
    !! decide whether directives should be executed and whether
    !! ordinary source lines should be emitted.
    !!
    !! @return
    !! `.true.` if the current line belongs to an active branch;
    !! `.false.` otherwise.
    !! @param[in] cs Conditional state of the run
    !!
    !! @ingroup group_conditional
    logical function is_active(cs) result(res)
        type(conditional_state), intent(in) :: cs
        integer :: i
        res = cs%overflow == 0
        if (.not. res) return
        do i = 1, cs%depth + 1
            if (.not. cs%stack(i)%active) then
                res = .false.
                exit
            end if
        end do
    end function

    !> Process a #if directive with constant expression evaluation
    !! Evaluates the expression after #if using `evaluate_expression()` and pushes
    !! a new state onto the conditional stack.
    !! @param[in] ctx       Context source line containing the directive
    !! @param[inout] macros    Current macro table
    !! @param[in] token     Usually 'if'
    !! @param[inout] cs     Conditional state of the run
    !!
    !! @ingroup group_conditional
    subroutine handle_if(ctx, macros, token, cs)
        type(context), intent(in)               :: ctx
        type(macro), allocatable, intent(inout) :: macros(:)
        character(*), intent(in)                :: token
        type(conditional_state), intent(inout)  :: cs
        !private
        character(:), allocatable :: expr
        logical :: result, parent_active
        integer :: pos

        if (too_deep(ctx, cs)) return

        ! Inside a skipped block the expression is not evaluated (as in C),
        ! so it can neither fail nor matter.
        parent_active = is_active(cs)
        result = .false.
        if (parent_active) then
            pos = index(lowercase(ctx%content), token) + len(token)
            expr = trim(adjustl(ctx%content(pos:)))
            result = evaluate_expression(expr, macros, ctx)
        end if
        cs%depth = cs%depth + 1
        cs%stack(cs%depth + 1)%has_else = .false.
        cs%stack(cs%depth + 1)%active = result .and. parent_active
        cs%stack(cs%depth + 1)%has_met = result
    end subroutine

    !> Process #ifdef - test if a macro is defined
    !! @param[in] ctx       Context source line containing the directive
    !! @param[in] macros    Current macro table
    !! @param[in] token     Usually 'ifdef'
    !! @param[inout] cs     Conditional state of the run
    !!
    !! @ingroup group_conditional
    subroutine handle_ifdef(ctx, macros, token, cs)
        type(context), intent(in)       :: ctx
        type(macro), intent(in)         :: macros(:)
        character(*), intent(in)        :: token
        type(conditional_state), intent(inout)  :: cs
        !private
        character(:), allocatable :: name
        logical :: defined, parent_active

        if (too_deep(ctx, cs)) return

        call directive_name_to(name, ctx, token)
        defined = is_defined(name, macros)
        parent_active = is_active(cs)
        cs%depth = cs%depth + 1
        cs%stack(cs%depth + 1)%has_else = .false.
        cs%stack(cs%depth + 1)%active = defined .and. parent_active
        cs%stack(cs%depth + 1)%has_met = defined
    end subroutine

    !> Process #ifndef - test if a macro is NOT defined
    !! @param[in] ctx       Context source line containing the directive
    !! @param[in] macros    Current macro table
    !! @param[in] token     Usually 'ifndef'
    !! @param[inout] cs     Conditional state of the run
    !!
    !! @ingroup group_conditional
    subroutine handle_ifndef(ctx, macros, token, cs)
        type(context), intent(in)       :: ctx
        type(macro), intent(in)         :: macros(:)
        character(*), intent(in)        :: token
        type(conditional_state), intent(inout)  :: cs
        !private
        character(:), allocatable :: name
        logical :: defined, parent_active

        if (too_deep(ctx, cs)) return

        call directive_name_to(name, ctx, token)
        defined = is_defined(name, macros)
        parent_active = is_active(cs)
        cs%depth = cs%depth + 1
        cs%stack(cs%depth + 1)%has_else = .false.
        cs%stack(cs%depth + 1)%active = (.not. defined) .and. parent_active
        cs%stack(cs%depth + 1)%has_met = .not. defined
    end subroutine

    !> Process #elif - alternative branch after #if/#elif
    !! Only activates if no previous branch in the group was taken.
    !! @param[in] ctx       Context source line containing the directive
    !! @param[inout] macros    Current macro table
    !! @param[in] token     Usually 'elif'
    !! @param[inout] cs     Conditional state of the run
    !!
    !! @ingroup group_conditional
    subroutine handle_elif(ctx, macros, token, cs)
        type(context), intent(in)               :: ctx
        type(macro), allocatable, intent(inout) :: macros(:)
        character(*), intent(in)                :: token
        type(conditional_state), intent(inout)  :: cs
        !private
        character(:), allocatable :: expr
        logical :: result, parent_active
        integer :: pos

        if (cs%overflow > 0) return
        if (cs%depth == 0) then
            call report(diagnostic_report(LEVEL_ERROR, &
                    message='Syntax error', &
                    label=label_type('#elif without matching #if', 1, len_trim(ctx%content)), &
                    source=trim(ctx%path)), &
                    ctx%content, ctx%line, counts=ctx%counts)
            return
        end if
        call check_else(ctx, 'elif', cs)

        parent_active = cs%depth == 0 .or. cs%stack(cs%depth)%active
        ! Only evaluated when it can select this branch (as in C): the
        ! enclosing block is active and no earlier branch was taken.
        result = .false.
        if (parent_active .and. .not. cs%stack(cs%depth + 1)%has_met) then
            pos = index(lowercase(ctx%content), token) + len(token)
            expr = trim(adjustl(ctx%content(pos:)))
            result = evaluate_expression(expr, macros, ctx)
        end if
        if (.not. cs%stack(cs%depth + 1)%has_met) then
            cs%stack(cs%depth + 1)%active = result .and. parent_active
            if (result) cs%stack(cs%depth + 1)%has_met = .true.
        else
            cs%stack(cs%depth + 1)%active = .false.
        end if
    end subroutine

    !> Process #elifdef - test if a macro is defined
    !! @param[in] ctx       Context source line containing the directive
    !! @param[in] macros    Current macro table
    !! @param[in] token     Usually 'elifdef'
    !! @param[inout] cs     Conditional state of the run
    !!
    !! @ingroup group_conditional
    subroutine handle_elifdef(ctx, macros, token, cs)
        type(context), intent(in)       :: ctx
        type(macro), intent(in)         :: macros(:)
        character(*), intent(in)        :: token
        type(conditional_state), intent(inout)  :: cs
        !private
        character(:), allocatable :: name
        logical :: defined, parent_active

        if (cs%overflow > 0) return
        if (cs%depth == 0) then
            call report(diagnostic_report(LEVEL_ERROR, &
                    message='Syntax error', &
                    label=label_type('#elifdef without matching #if', 1, len_trim(ctx%content)), &
                    source=trim(ctx%path)), &
                    ctx%content, ctx%line, counts=ctx%counts)
            return
        end if
        call check_else(ctx, 'elifdef', cs)

        call directive_name_to(name, ctx, token)
        defined = is_defined(name, macros)
        parent_active = cs%depth == 0 .or. cs%stack(cs%depth)%active
        if (.not. cs%stack(cs%depth + 1)%has_met) then
            cs%stack(cs%depth + 1)%active = defined .and. parent_active
            if (defined) cs%stack(cs%depth + 1)%has_met = .true.
        else
            cs%stack(cs%depth + 1)%active = .false.
        end if
    end subroutine

    !> Process #elifndef - test if a macro is not defined
    !! @param[in] ctx       Context source line containing the directive
    !! @param[in] macros    Current macro table
    !! @param[in] token     Usually 'elifndef'
    !! @param[inout] cs     Conditional state of the run
    !!
    !! @ingroup group_conditional
    subroutine handle_elifndef(ctx, macros, token, cs)
        type(context), intent(in)       :: ctx
        type(macro), intent(in)         :: macros(:)
        character(*), intent(in)        :: token
        type(conditional_state), intent(inout)  :: cs
        !private
        character(:), allocatable :: name
        logical :: defined, parent_active

        if (cs%overflow > 0) return
        if (cs%depth == 0) then
            call report(diagnostic_report(LEVEL_ERROR, &
                    message='Syntax error', &
                    label=label_type('#elifndef without matching #if', 1, len_trim(ctx%content)), &
                    source=trim(ctx%path)), &
                    ctx%content, ctx%line, counts=ctx%counts)
            return
        end if
        call check_else(ctx, 'elifndef', cs)

        call directive_name_to(name, ctx, token)
        defined = is_defined(name, macros)
        parent_active = cs%depth == 0 .or. cs%stack(cs%depth)%active
        if (.not. cs%stack(cs%depth + 1)%has_met) then
            cs%stack(cs%depth + 1)%active = (.not. defined) .and. parent_active
            if (.not. defined) cs%stack(cs%depth + 1)%has_met = .true.
        else
            cs%stack(cs%depth + 1)%active = .false.
        end if
    end subroutine

    !> Process #else - final fallback branch
    !! Activates only if no previous #if/#elif branch was true.
    !! @param[in] ctx  Context (for error messages)
    !! @param[inout] cs Conditional state of the run
    !!
    !! @ingroup group_conditional
    subroutine handle_else(ctx, cs)
        type(context), intent(in)               :: ctx
        type(conditional_state), intent(inout)  :: cs
        !private
        logical :: parent_active

        if (cs%overflow > 0) return
        if (cs%depth == 0) then
            call report(diagnostic_report(LEVEL_ERROR, &
                    message='Syntax error', &
                    label=label_type('#else without matching #if', 1, len_trim(ctx%content)), &
                    source=trim(ctx%path)), &
                    ctx%content, ctx%line, counts=ctx%counts)
            return
        end if
        call check_else(ctx, 'else', cs)

        parent_active = cs%depth == 0 .or. cs%stack(cs%depth)%active
        if (.not. cs%stack(cs%depth + 1)%has_met) then
            cs%stack(cs%depth + 1)%active = parent_active
            cs%stack(cs%depth + 1)%has_met = .true.
        else
            cs%stack(cs%depth + 1)%active = .false.
        end if
    end subroutine

    !> Report a branch that follows the `#else` of its conditional block.
    !!
    !! Such a branch is never taken: `#else` is the last one (J3 if15).
    !!
    !! @param[in] ctx   Context of the directive
    !! @param[in] token Directive name
    !! @param[inout] cs Conditional state of the run
    !!
    !! @private
    subroutine check_else(ctx, token, cs)
        type(context), intent(in)               :: ctx
        character(*), intent(in)                :: token
        type(conditional_state), intent(inout)  :: cs

        if (cs%stack(cs%depth + 1)%has_else) then
            call report(diagnostic_report(LEVEL_ERROR, &
                    message='Syntax error', &
                    label=label_type('#' // token // ' after #else', 1, len_trim(ctx%content)), &
                    source=trim(ctx%path)), &
                    ctx%content, ctx%line, counts=ctx%counts)
        end if
        if (token == 'else') cs%stack(cs%depth + 1)%has_else = .true.
    end subroutine

    !> Process #endif - end of conditional block
    !! Pops the top state from the stack. Reports error on unmatched #endif.
    !! @param[in] ctx  Context (for error messages)
    !! @param[inout] cs Conditional state of the run
    !!
    !! @ingroup group_conditional
    subroutine handle_endif(ctx, cs)
        type(context), intent(in)               :: ctx
        type(conditional_state), intent(inout)  :: cs

        if (cs%overflow > 0) then
            cs%overflow = cs%overflow - 1
            return
        end if
        if (cs%depth == 0) then
            call report(diagnostic_report(LEVEL_ERROR, &
                    message='Syntax error', &
                    label=label_type('#endif without matching #if', 1, len_trim(ctx%content)), &
                    source=trim(ctx%path)), &
                    ctx%content, ctx%line, counts=ctx%counts)
            return
        end if
        cs%depth = cs%depth - 1
    end subroutine

    !> Check whether a new conditional level would exceed `MAX_COND_DEPTH`.
    !!
    !! If so, the level is counted in `cs%overflow` instead of being
    !! pushed, and the error is reported for the first such level only.
    !!
    !! @param[in] ctx Context of the opening directive
    !! @param[inout] cs Conditional state of the run
    !! @return        `.true.` if the level is not pushed on the stack
    !!
    !! @ingroup group_conditional
    logical function too_deep(ctx, cs) result(res)
        type(context), intent(in)               :: ctx
        type(conditional_state), intent(inout)  :: cs

        res = cs%overflow > 0 .or. cs%depth >= MAX_COND_DEPTH
        if (.not. res) return
        if (cs%overflow == 0) then
            call report(diagnostic_report(LEVEL_ERROR, &
                    message='Conditional nesting too deep', &
                    label=label_type('More than the maximum nesting depth', 1, len_trim(ctx%content)), &
                    source=trim(ctx%path)), &
                    ctx%content, ctx%line, counts=ctx%counts)
        end if
        cs%overflow = cs%overflow + 1
    end function

end module
