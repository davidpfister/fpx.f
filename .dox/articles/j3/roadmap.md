# Roadmap to J3 compliance {#roadmap}
<h1 class="heading">
    <span class="tagline">
    fpx against 25-114r2, 25-142r2 and 25-176r3
    </span>
</h1>

## 1 Scope

This page compares fpx with the three J3 papers that specify the Fortran
preprocessor (FPP) of Fortran 202Y:

- @ref requirements "25-114r2", the requirements,
- @ref specifications "25-142r2", the formal specifications,
- @ref macro "25-176r3", macro identification and expansion.

The rule codes (`li15`, `ag03`, ...) are those of the papers.

Each rule was checked by running a short input through the command-line
program with `--std`, the mode in which fpx turns off its extensions
(`#for`, `${...}`, `__FILENAME__`, `__TIMESTAMP__`, `__FUNC__`). Compliance
is assessed in that mode. Version checked: fpx 1.2.2 with the uncommitted
changes of December 2026.

Fixed source form is out of scope. At J3 meeting #237 the committee chose
to leave the preprocessing of fixed-form source processor-dependent
(25-176r3, straw poll 1, option C). fpx treats every source as free form,
which is allowed.

## 2 Summary

fpx already follows most of the specifications: conditional compilation
and `#if` expressions, the predefined macros, the comment rules of
directive lines, variadic macros, Fortran-style continuation and comments
inside macro arguments, and recursion prevention all follow the papers.

The gaps fall into five groups, each a phase of the roadmap (section 4):

|Phase|Topic|Rules|Effort|
|:----|:----|:----|:-----|
|1|Directive recognition and C comments on source lines|di00, cs01, cm07, co05|Small|
|2|Macro arguments and expansion|ag03, me10, rs03, me01, st01-st03, tp02, tp03, ag15, lb07, ag17|Large|
|3|`#include` and Fortran `INCLUDE` lines|in18, in28, ic01-ic12, rs07|Medium|
|4|Diagnostics for the constraints (`shall not` rules)|do04, do26, df06, df34, ud02, pm12, vm03, tp07, pr02, pr10, if15|Medium|
|5|Whitespace of replacement lists|ws05, do28|Small|

Phases 1 and 2 change the output of programs that conform to the papers,
so they come first. Phase 4 only adds error messages for programs that do
not conform.

## 3 Current status

### 3.1 Rules that fpx follows

|Area|Rules|Remarks|
|:---|:----|:------|
|Directive lines|li11, ws01, ws02, li15, li17, li19, li21|Blanks around `#`; `\` continuation; no length limit; a file ending with `\` is reported.|
|Comments on directive lines|co01, co07, co08, co09|`/* */` becomes a space; `//` and `!` are kept (`!` is the C *not* in `#if`).|
|Case and token boundaries|cs03, cs05, ws03, ws07|Macro names are case-sensitive and matched on whole identifiers.|
|Macros in Fortran comments|dfc40, ge01|Macros are expanded in comments and in `!$omp`, `!$acc` lines.|
|Character literals|25-114r2 4.5|No expansion inside `'...'` and `"..."`.|
|Object-like and function-like macros|do02, do06, do20, do24, df02, df04, df10, df12, df16, df30, ud20, ud22|A function-like macro needs `(` right after its name.|
|Conditional directives|if05-if25, ix05-ix65|`#ifdef`, `#ifndef`, `#elifdef`, `#elifndef`; skipped groups are not processed (a `#error` or a missing `#include` in a skipped group is ignored).|
|Unbalanced conditionals|if30|An unclosed `#if` and a stray `#endif` or `#else` are reported.|
|`#if` expressions|ex05, ex10, ex12, ex15, ex17, ex20, ex25|`defined X` and `defined(X)`; remaining identifiers are 0, keywords included; 64-bit arithmetic; division by zero is an error.|
|Operators|op01-op14|All the operators of the table, with their precedence and associativity; `&&`, <code>&#124;&#124;</code> and `?:` short-circuit.|
|Forbidden C extensions in `#if`|dfc80, dfc82, dfc84|The comma operator and character constants are rejected; `true` is an identifier (0). Fortran operators (`.and.`, `/=`) are rejected.|
|`#error`, `#warning`|ew02, ew04, ew06|The text is not expanded; `#error` makes the run fail (exit status 1).|
|`#line`|li02, li04, li20, li24|0 and values above 2147483647 are reported.|
|`#pragma`, null and other directives|pr20, pr22, pr24, nu02, nu10, nd20|Pragmas are passed to the output; unknown directives are ignored.|
|Predefined macros|pm01-pm03, pm10, pm15, pm20, pm30, pm40-pm42, pm50-pm52, pm61|`__LINE__`, `__FILE__`, `__DATE__` (`"Dec  9 2026"`), `__TIME__`, `__STDF__` = 1; no `__STDC__` nor `__cplusplus`; the other predefined names (`__FPX__`, `_WIN32`, ...) are in the reserved name space.|
|Argument gathering|ag01, ag05, ag07, ag11, ag13, lb01, lb03, lb05, cm03, cm05, cm09, cm11|Commas in `( )` and `(/ /)`; comments and comment lines inside the arguments are removed; a wrong number of arguments is reported.|
|Continued invocations|lb07 (option R)|`&` continuation inside the arguments. An invocation continued without `&` is reported, which option R allows.|
|Variadic macros|vm01, vm05, vo01-vo09|`__VA_ARGS__` and `__VA_OPT__`.|
|Recursion prevention|rs01, rs05, rse01, rse02, rse05|A macro met again in its own expansion is left as it is; an expansion that looks like a directive is not one.|
|Missing include file|in20, in22, in24|Quoted and angled forms; a missing file is an error.|

### 3.2 Deviations

*Changes output* means that a program that conforms to the papers gives a
different result. *Missing diagnostic* means that a non-conforming
program is accepted without a message.

|Id|Rules|Input|fpx|Papers|Kind|
|:-|:----|:----|:--|:-----|:---|
|D1|di00|`#errors are fine`<br>`#definex 1`<br>`#elseif 1`|Directive names are matched as prefixes: `#error` with the text `s are fine`; `#define x 1`; `#else`.|Only an exact directive name is a directive; the others are processor-dependent directives (nd02).|Changes output|
|D2|cs01|`#DEFINE A 1`|Defines `A`.|Directive names are case-sensitive and lower case: `#DEFINE` is a processor-dependent directive.|Changes output|
|D3|cm07|`x = 1 /* c */ + 2`|`x = 1 + 2`|`/* */` is not a comment on Fortran source lines; the line is unchanged.|Changes output|
|D4|co05|`#define A 1 /* two`<br>`  lines */ 2`|The comment goes on to the next line.|A comment on a directive line ends with the line unless the line ends with `\`.|Missing diagnostic|
|D5|ag03, me10|`ASSIGN( A(1,2)[3,4], 10 )`<br>`F(foo{T1, T2})`|Commas inside `[ ]` and `{ }` separate arguments: wrong argument count.|Commas inside `[ ]` and `{ }` do not separate arguments.|Changes output|
|D6|rs03, me01|`#define ID(x) x`<br>`ID(ID(1))`|`ID(1)`|`1`: the argument is fully expanded before the outer macro is disabled.|Changes output|
|D7|st01, tp03, me01|`#define V 5`, `S(V)` with `#define S(x) #x`; `C(V,1)` with `#define C(a,b) a ## b`|`"5"`, `51`|`"V"`, `V1`: arguments of `#` and `##` are not expanded (known bug B54).|Changes output|
|D8|st02, st03|`STR( The "quick"   brown fox )`|`"The "quick"   brown rabbit"`|`"The ""quick"" brown fox"`: blanks become one space and `"` is doubled. With D7 fixed, `fox` stays.|Changes output|
|D9|ag15, tp02|`C(,y)`, `C(z,)`, `C(,)` with `#define C(a,b) a ## b`|Syntax errors.|`y`, `z` and nothing: an empty argument is a placemarker.|Changes output|
|D10|lb07|`MAC(l, m&` / `      n&` / `      &o, p)`|Argument `mno`.|Argument `m no`: only the `&`, the new-line and the blanks of a leading `&` are removed; the blank before `n` separates two tokens.|Changes output|
|D11|ag17|A `#define` line between the continued arguments of an invocation|The directive is processed.|Directives are not recognized inside the arguments.|Changes output (rare)|
|D12|in18|`#define HDR "b.inc"`<br>`#include HDR`|"Malformed #include directive"|The macro is expanded, then the directive is one of the first two forms.|Changes output|
|D13|in26, in28|A file that includes itself behind an include guard|"Recursive include detected" at the first level.|Allowed up to a processor-defined nesting limit.|Changes output|
|D14|ic01-ic12, rs07, ag19|`include 'b.inc'` (Fortran `INCLUDE` line), also one produced by a macro|Passed to the output unchanged.|Replaced by the preprocessed text of the file, as `#include`; an `INCLUDE` produced by macro expansion is honored.|Changes output|
|D15|do04|`#define A+1`|Silently defines a macro named `A+1`.|The name must be followed by a blank or the end of the line.|Missing diagnostic|
|D16|do26, df34|`#define A 1` then `#define A 2`|The second definition replaces the first.|A redefinition with a different replacement list (or different parameters) is not allowed.|Missing diagnostic|
|D17|df06|`#define F(a,a) a`|Accepted.|A parameter name appears only once.|Missing diagnostic|
|D18|ud02, pm12|`#undef __LINE__`, `#define defined 1`|Accepted (`__LINE__` comes back at the next line).|Predefined macros and `defined` cannot be defined or undefined.|Missing diagnostic|
|D19|vm03|`__VA_ARGS__` in a macro that is not variadic|Left in the output.|Only allowed in a variadic macro.|Missing diagnostic|
|D20|tp07|`#define A ## x`|Accepted.|`##` cannot start or end a replacement list.|Missing diagnostic|
|D21|pr02, pr10|`#pragma` alone, `#pragma STDF foo`|Passed to the output.|The token list cannot be empty nor start with `STDF`.|Missing diagnostic|
|D22|if15|`#elif` after `#else`|Accepted (the `#elif` is ignored).|`#else` ends the list of `#elif`.|Missing diagnostic|
|D23|ws05, do28|`#define A 1    +    2`|`1    +    2`|`1 + 2`: runs of blanks in a directive line count as one space (also when two definitions are compared, see D16).|Changes output (spacing only)|

## 4 Roadmap

Each step comes with regression tests in `tests/`, named after the rule
codes, and removes its row from section 3.2. Once a phase is done, its
rows move to section 3.1.

### Phase 1: directive recognition and C comments (D1-D4)

Small changes in the parser, with a large effect: today a typo or a
directive of another tool can be read as a different directive.

1. **Exact directive names (D1, D2).** In `process_line`
   (`src/parser.f90`), read the directive name as a whole identifier
   after `#` and compare it, case-sensitively, with the lower-case names
   of 25-142r2 section 3. Any other name is a processor-dependent
   directive (nd20): ignore it, with a warning outside skipped groups.
   Upper-case directives (`#IFDEF`) are found in older code: accept them
   outside `--std` with a warning, and treat them as unknown directives
   with `--std`.
2. **C comments only on directive lines (D3).** Apply
   `strip_block_comments` to directive lines only. A comment opened on a
   source line no longer runs over the next lines, which also removes the
   "Unterminated comment at end of file" error for source lines.
3. **Comments that end with the line (D4).** On a directive line, a
   `/*` without `*/` before the end of the logical line (after `\`
   joining) is an error; the comment is closed at the end of the line.

### Phase 2: macro arguments and expansion (D5-D11)

These steps rework the expansion engine of `src/macro.f90`
(`expand_macros_internal`), which works on text, not on tokens. D6, D7,
D8 and D9 all need the argument of each parameter to be kept in two
forms, *raw* and *fully expanded*, which C 2023 6.10.5.1 describes and
the current text substitution cannot express. The suggested order:

1. **Brackets in arguments (D5).** In argument separation, count `[ ]`
   and `{ }` like `( )`, outside character literals. Independent of the
   other steps.
2. **Two forms of each argument (D6, D7).** Expand each argument on its
   own, as if it were the rest of the file (me01), before the macro is
   marked as being expanded. Substitute the expanded form, except next to
   `#` and `##`, where the raw form is used. This also closes bug B54 of
   `BUGS.md`.
3. **Placemarkers (D9).** Represent an empty argument by a placemarker
   character (like the `NOEXPAND` marker), apply the `##` rules of tp02,
   and remove the remaining placemarkers before the rescan (rs01).
4. **Stringizing (D8).** Build the literal from the raw argument: trim
   it, reduce inner runs of blanks to one space, double each `"`, and
   enclose it in `"`.
5. **Blanks at continuations (D10).** When joining the lines of an
   invocation, remove the trailing `&` and the new-line, and the blanks
   up to a leading `&` only when there is one; otherwise keep the blank
   that separates the tokens.
6. **Directives inside arguments (D11).** While an invocation is being
   gathered, take a `#` line as text of the argument instead of running
   it. Rare in practice; it can come last.

### Phase 3: `#include` and Fortran `INCLUDE` lines (D12-D14)

1. **Macro form of `#include` (D12).** When the text after `#include`
   is neither `"..."` nor `<...>`, expand its macros (in18) and parse the
   result again; report an error if it still has neither form.
2. **Nesting limit instead of recursion check (D13).** Replace the
   check on the include chain (`include_stack` in `src/include.f90`) by a
   nesting limit, say 200 levels (in26), which still stops an unguarded
   self-inclusion.
3. **Fortran `INCLUDE` lines (D14).** After macro expansion of a source
   line, recognize `INCLUDE char-literal-constant` (any case, alone on
   the line, 25-007 6.4) and handle it as `#include "file"`, with the same
   search path and nesting limit. Lines produced by macro expansion are
   recognized too (ic07, rs07); the text of macro arguments is not (ag19).
   As compilers can process `INCLUDE` themselves, a command-line option
   to turn this off outside `--std` may help during the transition.

### Phase 4: diagnostics for the constraints (D15-D22)

These rules only say what a conforming program cannot contain. fpx gives
the right output for conforming programs; the step is to report the
others, as errors with `--std` (warnings outside it where existing code
relies on the current behavior, e.g. D16):

|Rule|Check|Where|
|:---|:----|:----|
|do04 (D15)|Name of an object-like macro followed by a character other than a blank|`handle_define`, `src/define.f90`|
|do26, df34 (D16)|Redefinition with a different replacement list (compared with blanks normalized, see D23) or different parameters|`handle_define`|
|df06 (D17)|Duplicate parameter name|`handle_define`|
|ud02, pm12 (D18)|`#undef` of a predefined macro; `#define` or `#undef` of `defined`|`handle_define`, `handle_undef`|
|vm03 (D19)|`__VA_ARGS__` or `__VA_OPT__` in a macro that is not variadic|`handle_define`|
|tp07 (D20)|`##` at the start or end of a replacement list|`handle_define`|
|pr02, pr10 (D21)|Empty `#pragma`, or one that starts with `STDF` (before or after expansion)|`process_line`, `src/parser.f90`|
|if15 (D22)|`#elif`, `#elifdef`, `#elifndef` or `#else` after `#else`|`src/conditional.f90` (one more flag in `cond_state`)|

### Phase 5: whitespace of replacement lists (D23)

Reduce the runs of blanks of a directive line to one space outside
character literals (ws05) when the line is read, so that replacement
lists, the comparison of definitions (do28) and `#error` messages see
one space. It changes the spacing of expanded lines only.

## 5 Open items in the papers

These parts of the papers are not final and are followed up as J3
publishes them:

- **Translation limits** (25-142r2 section 9). The minimum values are
  left to a future paper. fpx has no fixed limit on the length of lines,
  macro names, the number of macros, parameters or arguments, nor on the
  number of tokens of an expression (its buffers grow). The limits it
  has are 50 nested `#if` levels (`MAX_COND_DEPTH`), 50 levels of
  expansion in an `#if` expression (`MAX_DEPTH`) and, after phase 3, the
  include nesting limit. These should be documented, and raised if
  needed, once J3 gives the minimums.
- **Detailed syntax** (25-142r2 sections 2.5 and 3). The token lexicon
  is "deferred to the upcoming preprocessor syntax paper". In
  particular, the papers only show decimal whole numbers in `#if`; C
  also has hexadecimal and octal constants and suffixes. fpx should follow
  the syntax paper on this point.
- **Fixed source form.** Processor-dependent (straw poll 1). If fpx
  takes fixed form up later, the recommendations of 25-176r3 2.1.3 and
  25-114r2 4.5 (no expansion of a `C` in column 1 nor in column 6,
  columns beyond 72, `#` in column 6 is not a directive) are the
  reference.

## 6 Extensions outside `--std`

Without `--std`, fpx adds features that the papers do not have. They use
names the papers leave to the processor (processor-dependent directives,
names in the reserved name space), so they are allowed, with one point to
watch:

- `#for` / `#endfor`: processor-dependent directives (nd20). With D1
  fixed, `#format` or `#foreach` will no longer be read as `#for`.
- `__FILENAME__`, `__TIMESTAMP__`, `__FUNC__`, `__COMPILER__`, `__FPX__`:
  reserved names (pm00, pm01).
- `${NAME}` substitution: it can change the text of a conforming
  program, as macros are also expanded in comments (`! costs ${x}`). It
  stays off with `--std`.
- Implicit continuation of macro calls (`--implicit-conti`): it accepts
  invocations that 25-176r3 leaves processor-dependent (option R). It is
  off by default.
