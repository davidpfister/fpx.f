!> @file
!! @defgroup group_operators Operators
!! Module implementing a full C-preprocessor-style constant expression evaluator using a top-down recursive descent parser.
!! The module provides the ability to evaluate integer constant expressions of the kind used in
!! classical preprocessor.
!!
!! This includes support for:
!! - All C-style arithmetic, bitwise, logical, relational, and conditional operators
!! - Operator precedence and associativity
!! - Macro identifier substitution and the special `defined(identifier)` operator
!! - Integer literals in decimal, octal (`0...`), hexadecimal (`0x...`), and binary (`0b...`) bases
!! - Parenthesized sub-expressions and proper handling of unary operators
!!
!! The implementation consists of two major phases:
!!
!! 1. Tokenization
!!    The input string is scanned and converted into a sequence of @link fpx_token::token token @endlink objects.
!!    The tokenizer recognizes multi-character operators ('&&', '||', '==', '!=', '<=', '>=', '<<', '>>', '**'),
!!    the `defined` operator (with or without parentheses), numbers in all supported bases,
!!    identifiers, and parentheses. Whitespace is ignored except as a token separator.
!!
!! 2. Parsing and evaluation via top-down recursive descent
!!    A classic predictive (LL(1)) recursive descent parser is used, where each non-terminal
!!    in the grammar is implemented as a separate parsing function with the exact precedence level.
!!    The grammar is directly derived from the C standard operator precedence table:
!!
!!    parse_expression        ? parse_conditional
!!    parse_conditional       ? parse_or (parse_or '?' parse_expression ':' parse_conditional)
!!    parse_or                ? parse_and ( '||' parse_and )*
!!    parse_and               ? parse_bitwise_or ( '&&' parse_bitwise_or )*
!!    parse_bitwise_or        ? parse_bitwise_xor ( '|' parse_bitwise_xor )*
!!    parse_bitwise_xor       ? parse_bitwise_and ( '^' parse_bitwise_and )*
!!    parse_bitwise_and       ? parse_equality ( '&' parse_equality )*
!!    parse_equality          ? parse_relational ( ('==' | '!=') parse_relational )*
!!    parse_relational        ? parse_shifting ( ('<' | '>' | '<=' | '>=') parse_shifting )*
!!    parse_shifting          ? parse_additive ( ('<<' | '>>') parse_additive )*
!!    parse_additive          ? parse_multiplicative ( ('+' | '-') parse_multiplicative )*
!!    parse_multiplicative    ? parse_power ( ('*' | '/' | '%') parse_unary )*
!!    parse_unary             ? ('!' | '-' | '+' | '~') parse_unary
!!                             | parse_power
!!    parse_power             ? parse_unary ( '**' parse_unary )*          (right-associative)
!!    parse_atom              ? number
!!                             | identifier                              (macro expansion)
!!                             | 'defined' ( identifier ) | 'defined' identifier
!!                             | '(' parse_expression ')'
!!
!!    Each parsing function consumes tokens from the global position `pos` and returns the
!!    integer value of the sub-expression it recognizes. Because the grammar is factored by
!!    precedence, left-associativity is achieved naturally via left-recursive loops,
!!    while right-associativity for the power operator (`**`) is handled by calling
!!    `parse_unary` on the right-hand side first.
!!
!!    Macro expansion occurs lazily inside `parse_atom` when an identifier token is encountered:
!!    - If the identifier is defined, its replacement text is recursively evaluated.
!!    - The special `defined` operator yields 1 or 0 depending on whether the identifier exists.
!!
!!    The parser is fully re-entrant and has no global state.
!!
!! Public entry points:
!! - @link fpx_operators::evaluate_expression evaluate_expression @endlink:
!!   tokenize and evaluate an expression in one call.
!! - @link fpx_operators::parse_expression parse_expression @endlink:
!!   evaluate an already-tokenized expression.
!!
!!    This design guarantees correct operator precedence without the need for an explicit
!!    abstract syntax tree or stack-based shunting-yard algorithm, while remaining easy to
!!    read, maintain, and extend.
!!
!! @section operator_examples Examples
!!
!! 1. Evaluate a simple expression:
!! @code{.f90}
!!    logical :: ok
!!    integer :: value
!!
!!    ok = evaluate_expression('1 + 2 * 3', macros, value)
!!
!!    ! value = 7
!! ...
!! @endcode
!!
!! 2. Use the `defined` operator:
!! @code{.f90}
!!    call add(macros, 'DEBUG')
!!
!!    if (evaluate_expression('defined(DEBUG)', macros)) then
!!       ...
!!    end if
!! ...
!! @endcode
!!
!! 3. Evaluate expressions involving macros:
!! @code{.f90}
!!    call add(macros, 'LEVEL', '2')
!!
!!    if (evaluate_expression('LEVEL >= 2', macros)) then
!!       ...
!!    end if
!! ...
!! @endcode
!!
!! 4. Conditional operator:
!! @code{.f90}
!!    call evaluate_expression('1 ? 10 : 20', macros, value)
!!    ! value = 10
!! ...
!! @endcode
module fpx_operators
    use, intrinsic :: iso_fortran_env, only: int64
    use fpx_global
    use fpx_string
    use fpx_constants
    use fpx_macro
    use fpx_logging
    use fpx_token
    use fpx_context

    implicit none; private

    !> State of one evaluation, passed down the parser (no module state, so
    !! that expressions can be evaluated in parallel).
    type :: eval_state
        !> Greater than zero while parsing an operand whose value is not used:
        !! the right side of `0 && x` or `1 || x`, or the branch of `c ? x : y`
        !! that is not selected. As in C, such operands are parsed but raise no
        !! evaluation error (e.g. division by zero).
        integer :: unevaluated = 0
        !> Depth of the macros expanded inside the expression.
        integer :: depth = 0
    end type

    public :: evaluate_expression

    !> Evaluates a preprocessor-style expression with macro substitution.
    !! Tokenizes the input expression, expands macros where appropriate,
    !! parses it according to operator precedence, and computes the integer result.
    !! Returns .true. if evaluation succeeded and the result is non-zero.
    !!
    !! @section evaluate_expression_examples Examples
    !!
    !! @code{.f90}
    !!    integer :: value
    !!
    !!    call add(macros, 'SIZE', '64')
    !!
    !!    if (evaluate_expression('SIZE >= 32', macros, value)) then
    !!       print *, value      ! 1
    !!    end if
    !! ...
    !! @endcode
    !!
    !! @section evaluate_expression_constructors Constructors
    !!
    !! @b Constructor
    !! @code{.f90} 
    !! logical function evaluate(expr, macros, val) 
    !! @endcode
    !!
    !! @param[in] expr   
    !!   Expression string to evaluate
    !! @param[inout] macros 
    !!   Array of defined macros for substitution and `defined()` checks
    !! @param[out] val
    !!   (optional) integer result of the evaluation
    !! @return .true. if the expression evaluated successfully to non-zero, .false. otherwise
    !!
    !! @b Constructor
    !! @code{.f90} 
    !! logical function evaluate(expr, macros, ctx, val) 
    !! @endcode
    !!
    !! @param[in] expr   
    !!   Expression string to evaluate
    !! @param[inout] macros 
    !!   Array of defined macros for substitution and `defined()` checks
    !! @param[in] ctx 
    !!   Current context
    !! @param[out] val   
    !!   (optional) integer result of the evaluation
    !! @return .true. if the expression evaluated successfully to non-zero, .false. otherwise
    !!
    !! @ingroup group_operators
    interface evaluate_expression
        module procedure :: evaluate_expression_default
        module procedure :: evaluate_expression_with_context
    end interface

contains

    !> Evaluates a preprocessor-style expression with macro substitution.
    !! Tokenizes the input expression, expands macros where appropriate,
    !! parses it according to operator precedence, and computes the integer result.
    !! Returns .true. if evaluation succeeded and the result is non-zero.
    !!
    !! @param[in] expr   Expression string to evaluate
    !! @param[inout] macros Array of defined macros for substitution and `defined()` checks
    !! @param[out] val   (optional) integer result of the evaluation
    !! @return .true. if the expression evaluated successfully to non-zero, .false. otherwise
    !!
    !! @ingroup group_operators
    recursive logical function evaluate_expression_default(expr, macros, val) result(res)
        character(*), intent(in)                :: expr
        type(macro), allocatable, intent(inout) :: macros(:)
        integer, intent(out), optional          :: val
        !private
        type(context) :: ctx

        ctx = context(expr, 1, '')
        res = evaluate_expression(expr, macros, ctx, val)
    end function

    !> Evaluates a preprocessor-style expression with macro substitution.
    !! Tokenizes the input expression, expands macros where appropriate,
    !! parses it according to operator precedence, and computes the integer result.
    !! Returns .true. if evaluation succeeded and the result is non-zero.
    !!
    !! @param[in] expr   Expression string to evaluate
    !! @param[inout] macros Array of defined macros for substitution and `defined()` checks
    !! @param[in] ctx Context
    !! @param[out] val   (optional) integer result of the evaluation
    !! @return .true. if the expression evaluated successfully to non-zero, .false. otherwise
    !!
    !! @ingroup group_operators
    recursive logical function evaluate_expression_with_context(expr, macros, ctx, val) result(res)
        character(*), intent(in)                :: expr
        type(macro), allocatable, intent(inout) :: macros(:)
        type(context), intent(in)               :: ctx
        integer, intent(out), optional          :: val
        !private
        integer(int64) :: result
        type(eval_state) :: es

        res = evaluate(expr, macros, ctx, result, es)
        ! The expression is evaluated with 64-bit integers, as C does with
        ! intmax_t; the value returned here is clamped to the default kind.
        if (present(val)) val = int(max(min(result, int(huge(val), int64)), -int(huge(val), int64) - 1))
    end function

    !> Evaluate an expression with 64-bit integers (worker of
    !! @ref evaluate_expression).
    !!
    !! @param[in]    expr   Expression string to evaluate
    !! @param[inout] macros Array of defined macros
    !! @param[in]    ctx    Context
    !! @param[out]   val    Value of the expression (0 if it is invalid)
    !! @param[inout] es     State of the evaluation
    !! @return .true. if the expression evaluated successfully to non-zero
    !!
    !! @private
    !! @ingroup group_operators
    recursive logical function evaluate(expr, macros, ctx, val, es) result(res)
        character(*), intent(in)                :: expr
        type(macro), allocatable, intent(inout) :: macros(:)
        type(context), intent(in)               :: ctx
        type(eval_state), intent(inout)         :: es
        integer(int64), intent(out)             :: val
        !private
        type(token), allocatable :: tokens(:)
        integer :: ntokens, pos

        val = 0

        call tokenize(expr, tokens, ntokens)
        if (ntokens == 0) then
            call report(diagnostic_report(LEVEL_ERROR, &
                    message='Tokenization failed', &
                    label=label_type('No tokens found', 1, len_trim(expr)), &
                    source=trim(ctx%path)), &
                    expr, ctx%line, counts=ctx%counts)
            res = .false.
            return
        end if

        pos = 1
        val = parse_expression(expr, tokens, ntokens, pos, macros, ctx, es)
        if (pos <= ntokens) then
            call report(diagnostic_report(LEVEL_ERROR, &
                    message='Tokenization failed', &
                    label=label_type('Extra tokens found', tokens(pos)%start, len_trim(tokens(pos)%value)), &
                    source=trim(ctx%path)), &
                    expr, ctx%line, counts=ctx%counts)
            val = 0
            res = .false.
            return
        end if
        res = (val /= 0)
    end function

    !! @name Expression parsing hierarchy
    !! @{
    !> Parse and evaluate an already-tokenized expression.
    !!
    !! This routine implements the top-level non-terminal of the recursive
    !! descent parser. It is primarily intended for internal use by
    !! `evaluate_expression`, but remains public to allow external users to
    !! reuse the parser on custom token streams.
    !!
    !! @param[in] expr Expression to be processed
    !! @param[in] tokens    Array of tokens to parse
    !! @param[in] ntokens   Number of valid tokens in the array
    !! @param[inout] pos    Current parsing position (updated as tokens are consumed)
    !! @param[inout] macros    Defined macros for expansion and `defined()` checks
    !! @param[in] ctx Context
    !! @return Integer value of the parsed expression
    !!
    !! @ingroup group_operators
    recursive integer(int64) function parse_expression(expr, tokens, ntokens, pos, macros, ctx, es) result(val)
        character(*), intent(in)                :: expr
        type(token), intent(in)                 :: tokens(:)
        integer, intent(in)                     :: ntokens
        integer, intent(inout)                  :: pos
        type(macro), allocatable, intent(inout) :: macros(:)
        type(context), intent(in)               :: ctx
        type(eval_state), intent(inout)         :: es

        val = parse_conditional(expr, tokens, ntokens, pos, macros, ctx, es)
    end function

    !> Parses conditional expressions (?:). Right-associative.
    !! @param[in] expr Expression to be processed
    !! @param[in] tokens    Array of tokens to parse
    !! @param[in] ntokens   Number of valid tokens in the array
    !! @param[inout] pos    Current parsing position (updated as tokens are consumed)
    !! @param[inout] macros    Defined macros for expansion and `defined()` checks
    !! @param[in] ctx Context
    !! @return Integer value of the parsed expression
    !!
    !! @ingroup group_operators
    recursive integer(int64) function parse_conditional(expr, tokens, ntokens, pos, macros, ctx, es) result(val)
        character(*), intent(in)                :: expr
        type(token), intent(in)                 :: tokens(:)
        integer, intent(in)                     :: ntokens
        integer, intent(inout)                  :: pos
        type(macro), allocatable, intent(inout) :: macros(:)
        type(context), intent(in)               :: ctx
        type(eval_state), intent(inout)         :: es
        !private
        integer(int64) :: condition, true_val, false_val

        ! First parse condition at higher precedence
        condition = parse_or(expr, tokens, ntokens, pos, macros, ctx, es)
        if (pos > ntokens) then
            val = condition
            return
        end if
        ! Check for '?'
        if (pos <= ntokens .and. tokens(pos)%value == '?') then
            pos = pos + 1
            ! Parse true expression (full expression allowed)
            if (condition == 0) es%unevaluated = es%unevaluated + 1
            true_val = parse_expression(expr, tokens, ntokens, pos, macros, ctx, es)
            if (condition == 0) es%unevaluated = es%unevaluated - 1

            ! Expect ':'
            if (pos > ntokens .or. tokens(pos)%value /= ':') then
                call report(diagnostic_report(LEVEL_ERROR, &
                        message='Syntax error', &
                        label=label_type('Expected ":" in conditional expression', 1, len(expr)), &
                        source=trim(ctx%path)), &
                        expr, ctx%line, counts=ctx%counts)
                val = 0
                return
            end if

            pos = pos + 1

            ! Parse false expression (right-associative)
            if (condition /= 0) es%unevaluated = es%unevaluated + 1
            false_val = parse_conditional(expr, tokens, ntokens, pos, macros, ctx, es)
            if (condition /= 0) es%unevaluated = es%unevaluated - 1

            ! Evaluate condition
            val = merge(true_val, false_val, condition /= 0)
        else
            val = condition
        end if

    end function

    !> Parses logical OR expressions (`||`).
    !! @param[in] expr Expression to be processed
    !! @param[in] tokens    Array of tokens to parse
    !! @param[in] ntokens   Number of valid tokens in the array
    !! @param[inout] pos    Current parsing position (updated as tokens are consumed)
    !! @param[inout] macros    Defined macros for expansion and `defined()` checks
    !! @param[in] ctx Context
    !! @return Integer value of the parsed expression
    !!
    !! @ingroup group_operators
    recursive integer(int64) function parse_or(expr, tokens, ntokens, pos, macros, ctx, es) result(val)
        character(*), intent(in)                :: expr
        type(token), intent(in)                 :: tokens(:)
        integer, intent(in)                     :: ntokens
        integer, intent(inout)                  :: pos
        type(macro), allocatable, intent(inout) :: macros(:)
        type(context), intent(in)               :: ctx
        type(eval_state), intent(inout)         :: es
        !private
        integer(int64) :: left, right

        left = parse_and(expr, tokens, ntokens, pos, macros, ctx, es)
        if (pos > ntokens) then
            val = left
            return
        end if
        do while (pos <= ntokens .and. tokens(pos)%value == '||')
            pos = pos + 1
            ! The right operand is always parsed (to consume its tokens), in its
            ! own statement: Fortran may skip a function call inside .or.
            if (left /= 0) es%unevaluated = es%unevaluated + 1
            right = parse_and(expr, tokens, ntokens, pos, macros, ctx, es)
            if (left /= 0) es%unevaluated = es%unevaluated - 1
            val = merge(1_int64, 0_int64, left /= 0 .or. right /= 0)
            left = val
        end do
        val = left
    end function

    !> Parses logical AND expressions (`&&`).
    !! @param[in] expr Expression to be processed
    !! @param[in] tokens    Array of tokens to parse
    !! @param[in] ntokens   Number of valid tokens in the array
    !! @param[inout] pos    Current parsing position (updated as tokens are consumed)
    !! @param[inout] macros    Defined macros for expansion and `defined()` checks
    !! @param[in] ctx Context
    !! @return Integer value of the parsed expression
    !!
    !! @ingroup group_operators
    recursive integer(int64) function parse_and(expr, tokens, ntokens, pos, macros, ctx, es) result(val)
        character(*), intent(in)                :: expr
        type(token), intent(in)                 :: tokens(:)
        integer, intent(in)                     :: ntokens
        integer, intent(inout)                  :: pos
        type(macro), allocatable, intent(inout) :: macros(:)
        type(context), intent(in)               :: ctx
        type(eval_state), intent(inout)         :: es
        !private
        integer(int64) :: left, right

        left = parse_bitwise_or(expr, tokens, ntokens, pos, macros, ctx, es)
        if (pos > ntokens) then
            val = left
            return
        end if
        do while (pos <= ntokens .and. tokens(pos)%value == '&&')
            pos = pos + 1
            ! The right operand is always parsed (to consume its tokens), in its
            ! own statement: Fortran may skip a function call inside .and.
            if (left == 0) es%unevaluated = es%unevaluated + 1
            right = parse_bitwise_or(expr, tokens, ntokens, pos, macros, ctx, es)
            if (left == 0) es%unevaluated = es%unevaluated - 1
            val = merge(1_int64, 0_int64, left /= 0 .and. right /= 0)
            left = val
        end do
        val = left
    end function

    !> Parses bitwise OR expressions (`|`).
    !! @param[in] expr Expression to be processed
    !! @param[in] tokens    Array of tokens to parse
    !! @param[in] ntokens   Number of valid tokens in the array
    !! @param[inout] pos    Current parsing position (updated as tokens are consumed)
    !! @param[inout] macros    Defined macros for expansion and `defined()` checks
    !! @param[in] ctx Context
    !! @return Integer value of the parsed expression
    !!
    !! @ingroup group_operators
    recursive integer(int64) function parse_bitwise_or(expr, tokens, ntokens, pos, macros, ctx, es) result(val)
        character(*), intent(in)                :: expr
        type(token), intent(in)                 :: tokens(:)
        integer, intent(in)                     :: ntokens
        integer, intent(inout)                  :: pos
        type(macro), allocatable, intent(inout) :: macros(:)
        type(context), intent(in)               :: ctx
        type(eval_state), intent(inout)         :: es
        !private
        integer(int64) :: left

        left = parse_bitwise_xor(expr, tokens, ntokens, pos, macros, ctx, es)
        if (pos > ntokens) then
            val = left
            return
        end if
        do while (pos <= ntokens .and. tokens(pos)%value == '|')
            pos = pos + 1
            val = parse_bitwise_xor(expr, tokens, ntokens, pos, macros, ctx, es)
            left = ior(left, val)
        end do
        val = left
    end function

    !> Parses bitwise XOR expressions (`^`).
    !! @param[in] expr Expression to be processed
    !! @param[in] tokens    Array of tokens to parse
    !! @param[in] ntokens   Number of valid tokens in the array
    !! @param[inout] pos    Current parsing position (updated as tokens are consumed)
    !! @param[inout] macros    Defined macros for expansion and `defined()` checks
    !! @param[in] ctx Context
    !! @return Integer value of the parsed expression
    !!
    !! @ingroup group_operators
    recursive integer(int64) function parse_bitwise_xor(expr, tokens, ntokens, pos, macros, ctx, es) result(val)
        character(*), intent(in)                :: expr
        type(token), intent(in)                 :: tokens(:)
        integer, intent(in)                     :: ntokens
        integer, intent(inout)                  :: pos
        type(macro), allocatable, intent(inout) :: macros(:)
        type(context), intent(in)               :: ctx
        type(eval_state), intent(inout)         :: es
        !private
        integer(int64) :: left

        left = parse_bitwise_and(expr, tokens, ntokens, pos, macros, ctx, es)
        if (pos > ntokens) then
            val = left
            return
        end if
        do while (pos <= ntokens .and. tokens(pos)%value == '^')
            pos = pos + 1
            val = parse_bitwise_and(expr, tokens, ntokens, pos, macros, ctx, es)
            left = ieor(left, val)
        end do
        val = left
    end function

    !> Parses bitwise AND expressions (`&`).
    !! @param[in] expr Expression to be processed
    !! @param[in] tokens    Array of tokens to parse
    !! @param[in] ntokens   Number of valid tokens in the array
    !! @param[inout] pos    Current parsing position (updated as tokens are consumed)
    !! @param[inout] macros    Defined macros for expansion and `defined()` checks
    !! @param[in] ctx Context
    !! @return Integer value of the parsed expression
    !!
    !! @ingroup group_operators
    recursive integer(int64) function parse_bitwise_and(expr, tokens, ntokens, pos, macros, ctx, es) result(val)
        character(*), intent(in)                :: expr
        type(token), intent(in)                 :: tokens(:)
        integer, intent(in)                     :: ntokens
        integer, intent(inout)                  :: pos
        type(macro), allocatable, intent(inout) :: macros(:)
        type(context), intent(in)               :: ctx
        type(eval_state), intent(inout)         :: es
        !private
        integer(int64) :: left

        left = parse_equality(expr, tokens, ntokens, pos, macros, ctx, es)
        if (pos > ntokens) then
            val = left
            return
        end if
        do while (pos <= ntokens .and. tokens(pos)%value == '&')
            pos = pos + 1
            val = parse_equality(expr, tokens, ntokens, pos, macros, ctx, es)
            left = iand(left, val)
        end do
        val = left
    end function

    !> Parses equality/inequality expressions (`==`, `!=`).
    !! @param[in] expr Expression to be processed
    !! @param[in] tokens    Array of tokens to parse
    !! @param[in] ntokens   Number of valid tokens in the array
    !! @param[inout] pos    Current parsing position (updated as tokens are consumed)
    !! @param[inout] macros    Defined macros for expansion and `defined()` checks
    !! @param[in] ctx Context
    !! @return Integer value of the parsed expression
    !!
    !! @ingroup group_operators
    recursive integer(int64) function parse_equality(expr, tokens, ntokens, pos, macros, ctx, es) result(val)
        character(*), intent(in)                :: expr
        type(token), intent(in)                 :: tokens(:)
        integer, intent(in)                     :: ntokens
        integer, intent(inout)                  :: pos
        type(macro), allocatable, intent(inout) :: macros(:)
        type(context), intent(in)               :: ctx
        type(eval_state), intent(inout)         :: es
        !private
        integer(int64) :: left, right

        left = parse_relational(expr, tokens, ntokens, pos, macros, ctx, es)
        if (pos > ntokens) then
            val = left
            return
        end if
        do while (pos <= ntokens .and. (tokens(pos)%value == '==' .or. tokens(pos)%value == '!='))
            if (tokens(pos)%value == '==') then
                pos = pos + 1
                right = parse_relational(expr, tokens, ntokens, pos, macros, ctx, es)
                val = merge(1_int64, 0_int64, left == right)
            else
                pos = pos + 1
                right = parse_relational(expr, tokens, ntokens, pos, macros, ctx, es)
                val = merge(1_int64, 0_int64, left /= right)
            end if
            left = val
        end do
        val = left
    end function

    !> Parses relational expressions (`<`, `>`, `<=`, `>=`).
    !! @param[in] expr Expression to be processed
    !! @param[in] tokens    Array of tokens to parse
    !! @param[in] ntokens   Number of valid tokens in the array
    !! @param[inout] pos    Current parsing position (updated as tokens are consumed)
    !! @param[inout] macros    Defined macros for expansion and `defined()` checks
    !! @param[in] ctx Context
    !! @return Integer value of the parsed expression
    !!
    !! @ingroup group_operators
    recursive integer(int64) function parse_relational(expr, tokens, ntokens, pos, macros, ctx, es) result(val)
        character(*), intent(in)                :: expr
        type(token), intent(in)                 :: tokens(:)
        integer, intent(in)                     :: ntokens
        integer, intent(inout)                  :: pos
        type(macro), allocatable, intent(inout) :: macros(:)
        type(context), intent(in)               :: ctx
        type(eval_state), intent(inout)         :: es
        !private
        integer(int64) :: left, right

        left = parse_shifting(expr, tokens, ntokens, pos, macros, ctx, es)
        if (pos > ntokens) then
            val = left
            return
        end if
        do while (pos <= ntokens .and. (tokens(pos)%value == '<' .or. tokens(pos)%value == '>' .or. &
                tokens(pos)%value == '<=' .or. tokens(pos)%value == '>='))
            if (tokens(pos)%value == '<') then
                pos = pos + 1
                right = parse_shifting(expr, tokens, ntokens, pos, macros, ctx, es)
                val = merge(1_int64, 0_int64, left < right)
            else if (tokens(pos)%value == '>') then
                pos = pos + 1
                right = parse_shifting(expr, tokens, ntokens, pos, macros, ctx, es)
                val = merge(1_int64, 0_int64, left > right)
            else if (tokens(pos)%value == '<=') then
                pos = pos + 1
                right = parse_shifting(expr, tokens, ntokens, pos, macros, ctx, es)
                val = merge(1_int64, 0_int64, left <= right)
            else
                pos = pos + 1
                right = parse_shifting(expr, tokens, ntokens, pos, macros, ctx, es)
                val = merge(1_int64, 0_int64, left >= right)
            end if
            left = val
        end do
        val = left
    end function

    !> Parses shift expressions (`<<`, `>>`).
    !! @param[in] expr Expression to be processed
    !! @param[in] tokens    Array of tokens to parse
    !! @param[in] ntokens   Number of valid tokens in the array
    !! @param[inout] pos    Current parsing position (updated as tokens are consumed)
    !! @param[inout] macros    Defined macros for expansion and `defined()` checks
    !! @param[in] ctx Context
    !! @return Integer value of the parsed expression
    !!
    !! @ingroup group_operators
    recursive integer(int64) function parse_shifting(expr, tokens, ntokens, pos, macros, ctx, es) result(val)
        character(*), intent(in)                :: expr
        type(token), intent(in)                 :: tokens(:)
        integer, intent(in)                     :: ntokens
        integer, intent(inout)                  :: pos
        type(macro), allocatable, intent(inout) :: macros(:)
        type(context), intent(in)               :: ctx
        type(eval_state), intent(inout)         :: es
        !private
        integer(int64) :: left, right

        left = parse_additive(expr, tokens, ntokens, pos, macros, ctx, es)
        if (pos > ntokens) then
            val = left
            return
        end if
        do while (pos <= ntokens .and. (tokens(pos)%value == '<<' .or. tokens(pos)%value == '>>'))
            if (tokens(pos)%value == '<<') then
                pos = pos + 1
                right = parse_additive(expr, tokens, ntokens, pos, macros, ctx, es)
                val = lshift(left, int(right))
            else
                pos = pos + 1
                right = parse_additive(expr, tokens, ntokens, pos, macros, ctx, es)
                val = rshift(left, int(right))
            end if
            left = val
        end do
        val = left
    end function

    !> Parses additive expressions (`+`, `-`).
    !! @param[in] expr Expression to be processed
    !! @param[in] tokens    Array of tokens to parse
    !! @param[in] ntokens   Number of valid tokens in the array
    !! @param[inout] pos    Current parsing position (updated as tokens are consumed)
    !! @param[inout] macros    Defined macros for expansion and `defined()` checks
    !! @param[in] ctx Context
    !! @return Integer value of the parsed expression
    !!
    !! @ingroup group_operators
    recursive integer(int64) function parse_additive(expr, tokens, ntokens, pos, macros, ctx, es) result(val)
        character(*), intent(in)                :: expr
        type(token), intent(in)                 :: tokens(:)
        integer, intent(in)                     :: ntokens
        integer, intent(inout)                  :: pos
        type(macro), allocatable, intent(inout) :: macros(:)
        type(context), intent(in)               :: ctx
        type(eval_state), intent(inout)         :: es
        !private
        integer(int64) :: left, right

        left = parse_multiplicative(expr, tokens, ntokens, pos, macros, ctx, es)
        if (pos > ntokens) then
            val = left
            return
        end if
        do while (pos <= ntokens .and. (tokens(pos)%value == '+' .or. tokens(pos)%value == '-'))
            if (tokens(pos)%value == '+') then
                pos = pos + 1
                right = parse_multiplicative(expr, tokens, ntokens, pos, macros, ctx, es)
                val = left + right
            else
                pos = pos + 1
                right = parse_multiplicative(expr, tokens, ntokens, pos, macros, ctx, es)
                val = left - right
            end if
            left = val
        end do
        val = left
    end function

    !> Parses multiplicative expressions (`*`, `/`, `%`).
    !! @param[in] expr Expression to be processed
    !! @param[in] tokens    Array of tokens to parse
    !! @param[in] ntokens   Number of valid tokens in the array
    !! @param[inout] pos    Current parsing position (updated as tokens are consumed)
    !! @param[inout] macros    Defined macros for expansion and `defined()` checks
    !! @param[in] ctx    Context
    !! @return Integer value of the parsed expression
    !!
    !! @ingroup group_operators
    recursive integer(int64) function parse_multiplicative(expr, tokens, ntokens, pos, macros, ctx, es) result(val)
        character(*), intent(in)                :: expr
        type(token), intent(in)                 :: tokens(:)
        integer, intent(in)                     :: ntokens
        integer, intent(inout)                  :: pos
        type(macro), allocatable, intent(inout) :: macros(:)
        type(context), intent(in)               :: ctx
        type(eval_state), intent(inout)         :: es
        !private
        integer(int64) :: left, right
        integer :: k

        left = parse_unary(expr, tokens, ntokens, pos, macros, ctx, es)
        if (pos > ntokens) then
            val = left
            return
        end if
        do while (pos <= ntokens .and. (tokens(pos)%value == '*' .or. tokens(pos)%value == '/' .or. tokens(pos)%value == '%'))
            if (tokens(pos)%value == '*') then
                pos = pos + 1
                right = parse_unary(expr, tokens, ntokens, pos, macros, ctx, es)
                val = left * right
            else
                k = pos
                pos = pos + 1
                right = parse_unary(expr, tokens, ntokens, pos, macros, ctx, es)
                if (right == 0) then
                    if (es%unevaluated == 0) then
                        call report(diagnostic_report(LEVEL_ERROR, &
                                message='Invalid expression', &
                                label=label_type('Division by zero', tokens(k)%start, 1), &
                                source=trim(ctx%path)), &
                                expr, ctx%line, counts=ctx%counts)
                    end if
                    val = 0
                else if (tokens(k)%value == '/') then
                    val = left / right
                else
                    ! C remainder: the sign follows the dividend, as Fortran mod
                    ! (modulo would follow the divisor).
                    val = mod(left, right)
                end if
            end if
            left = val
        end do
        val = left
    end function

    !> Parses exponentiation (`**`). Right-associative.
    !! @param[in] expr Expression to be processed
    !! @param[in] tokens    Array of tokens to parse
    !! @param[in] ntokens   Number of valid tokens in the array
    !! @param[inout] pos    Current parsing position (updated as tokens are consumed)
    !! @param[inout] macros    Defined macros for expansion and `defined()` checks
    !! @param[in] ctx    Context
    !! @return Integer value of the parsed expression
    !!
    !! @ingroup group_operators
    recursive integer(int64) function parse_power(expr, tokens, ntokens, pos, macros, ctx, es) result(val)
        character(*), intent(in)                :: expr
        type(token), intent(in)                 :: tokens(:)
        integer, intent(in)                     :: ntokens
        integer, intent(inout)                  :: pos
        type(macro), allocatable, intent(inout) :: macros(:)
        type(context), intent(in)               :: ctx
        type(eval_state), intent(inout)         :: es
        !private
        integer(int64) :: left, right

        left = parse_atom(expr, tokens, ntokens, pos, macros, ctx, es)
        if (pos > ntokens) then
            val = left
            return
        end if
        if (pos <= ntokens .and. tokens(pos)%value == '**') then
            pos = pos + 1
            ! recurse at same precedence level
            right = parse_power(expr, tokens, ntokens, pos, macros, ctx, es)
            val = left**right
        else
            val = left
        end if
    end function

    !> Parses unary operators (`!`, `-`, `+`, `~`).
    !! @param[in] expr Expression to be processed
    !! @param[in] tokens    Array of tokens to parse
    !! @param[in] ntokens   Number of valid tokens in the array
    !! @param[inout] pos    Current parsing position (updated as tokens are consumed)
    !! @param[inout] macros    Defined macros for expansion and `defined()` checks
    !! @param[in] ctx    Context
    !! @return Integer value of the parsed expression
    !!
    !! @ingroup group_operators
    recursive integer(int64) function parse_unary(expr, tokens, ntokens, pos, macros, ctx, es) result(val)
        character(*), intent(in)                :: expr
        type(token), intent(in)                 :: tokens(:)
        integer, intent(in)                     :: ntokens
        integer, intent(inout)                  :: pos
        type(macro), allocatable, intent(inout) :: macros(:)
        type(context), intent(in)               :: ctx
        type(eval_state), intent(inout)         :: es

        if (pos <= ntokens .and. tokens(pos)%value == '!') then
            pos = pos + 1
            val = merge(0_int64, 1_int64, parse_unary(expr, tokens, ntokens, pos, macros, ctx, es) /= 0)
        else if (pos <= ntokens .and. tokens(pos)%value == '-') then
            pos = pos + 1
            val = -parse_unary(expr, tokens, ntokens, pos, macros, ctx, es)
        else if (pos <= ntokens .and. tokens(pos)%value == '+') then
            pos = pos + 1
            val = parse_unary(expr, tokens, ntokens, pos, macros, ctx, es)
        else if (pos <= ntokens .and. tokens(pos)%value == '~') then
            pos = pos + 1
            val = not(parse_unary(expr, tokens, ntokens, pos, macros, ctx, es))
        else
            val = parse_power(expr, tokens, ntokens, pos, macros, ctx, es)
        end if
    end function

    !> Parses primary expressions: numbers, identifiers, `defined(...)`, parentheses.
    !! @param[in] expr      Input expression
    !! @param[in] tokens    Array of tokens to parse
    !! @param[in] ntokens   Number of valid tokens in the array
    !! @param[inout] pos    Current parsing position (updated as tokens are consumed)
    !! @param[inout] macros    Defined macros for expansion and `defined()` checks
    !! @param[in] ctx    Context
    !! @return Integer value of the parsed expression
    !!
    !! @ingroup group_operators
    recursive integer(int64) function parse_atom(expr, tokens, ntokens, pos, macros, ctx, es) result(val)
        character(*), intent(in)                :: expr
        type(token), intent(in)                 :: tokens(:)
        integer, intent(in)                     :: ntokens
        integer, intent(inout)                  :: pos
        type(macro), allocatable, intent(inout) :: macros(:)
        type(context), intent(in)               :: ctx
        type(eval_state), intent(inout)         :: es
        !private
        integer :: i, k, q, level
        character(:), allocatable :: expanded, text
        logical :: stitch, function_like

        if (pos > ntokens) then
            call report(diagnostic_report(LEVEL_ERROR, &
                    message='Syntax error', &
                    label=label_type('Unexpected end of expression', pos, 1), &
                    source=trim(ctx%path)), &
                    expr, ctx%line, counts=ctx%counts)
            val = 0
            return
        end if

        if (tokens(pos)%type == 0) then
            val = strtol(tokens(pos)%value)
            pos = pos + 1
        else if (tokens(pos)%type == 2) then
            val = 0
            if (.not. is_defined(tokens(pos)%value, macros, k)) then
                pos = pos + 1   ! undefined identifier: 0, as in C
                return
            end if

            function_like = macros(k)%is_function
            text = tokens(pos)%value
            if (function_like) then
                ! A function-like macro is only invoked when followed by '(':
                ! expand it together with its argument list.
                q = 0
                if (pos < ntokens) then
                    if (tokens(pos + 1)%value == '(') then
                        level = 0
                        do i = pos + 1, ntokens
                            if (tokens(i)%value == '(') level = level + 1
                            if (tokens(i)%value == ')') level = level - 1
                            if (level == 0) then
                                q = i
                                exit
                            end if
                        end do
                    end if
                end if
                if (q == 0) then
                    pos = pos + 1   ! name without arguments: plain identifier, 0
                    return
                end if
                text = text // '('
                do i = pos + 2, q
                    text = text // ' ' // tokens(i)%value
                end do
                pos = q + 1
            else
                pos = pos + 1
            end if

            if (es%depth >= MAX_DEPTH) then
                call report(diagnostic_report(LEVEL_ERROR, &
                        message='Invalid expression', &
                        label=label_type('Macro expansion too deep', 1, len_trim(expr)), &
                        source=trim(ctx%path)), &
                        expr, ctx%line, counts=ctx%counts)
                return
            end if
            ! Names left unexpanded because they refer to themselves keep their
            ! marker, so they are undefined in the rescan below and count as 0.
            call expand_macros_to(expanded, text, macros, stitch, global%implicit_continuation, &
                    global%support_dollar_insert, ctx, keep_marks=.true.)
            es%depth = es%depth + 1
            if (.not. evaluate(expanded, macros, ctx, val, es)) val = 0
            es%depth = es%depth - 1
        else if (tokens(pos)%value == '(') then
            pos = pos + 1
            val = parse_expression(expr, tokens, ntokens, pos, macros, ctx, es)
            if (pos > ntokens .or. tokens(pos)%value /= ')') then
                call report(diagnostic_report(LEVEL_ERROR, &
                        message='Syntax error', &
                        label=label_type('Missing closing parenthesis in expression', len(expr), 1), &
                        source=trim(ctx%path)), &
                        expr, ctx%line, counts=ctx%counts)
                val = 0
            else
                pos = pos + 1
            end if
        else if (tokens(pos)%type == 4) then
            expanded = trim(tokens(pos)%value)
            val = merge(1_int64, 0_int64, is_defined(expanded, macros))
            pos = pos + 1
        else
            call report(diagnostic_report(LEVEL_ERROR, &
                    message='Invalid expression', &
                    label=label_type('Unknown token', 1, len_trim(tokens(pos)%value)), &
                    source=trim(ctx%path)), &
                    expr, ctx%line, counts=ctx%counts)
            val = 0
            pos = pos + 1
        end if
    end function
    !! @}
end module
