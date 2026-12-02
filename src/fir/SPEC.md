# Fir — the Fas intermediate representation

Fir is the IR that front ends emit and backends consume. Fas lowers to it directly (`src/fas/lower_emit.ml`). A C front end, or any other language, can write it directly as text and compile it with `fas-fir`.

**Version: Fir 0.4** (2026-11-25: the `nocf_check` attribute and `patchable(N, M)`; 0.3: `memory(...)` and `willreturn` on declarations, `switch` weights; 0.2: the `fenv` attribute). The version numbers the contract in this file, not the tools. An addition (a new instruction, flag or attribute, or a rule that makes more programs valid) raises the minor number. A change to what existing Fir means raises the major number, and every front end and backend is updated with it. The contract is frozen at Fir 1.0. Syntax marked *designed* is fixed here but not yet accepted by the parser; §15 lists it.

This file defines the IR and its text format. It is checked against the real printer (`fir_print.ml`), parser (`fir_parse.ml`) and verifier (`fir_verify.ml`). §12 says what the native x86-64 backend compiles today. The programs in `test/fas_fir/` are working examples, run by `test/fas_fir.sh`.

Contents:

1. Model
2. Types
3. Values and constants
4. Modules, globals, functions
5. Signatures and the ABI
6. Instructions
7. Terminators
8. Undefined behaviour and poison
9. Text format reference
10. Program startup and syscalls
11. Writing a front end (Braun SSA or stack slots)
12. Native backend support status
13. The `fas-fir` tool
14. In-memory representation (for the OCaml side)
15. Designed syntax (not implemented yet)

---

## 1. Model

- **SSA:** every value has exactly one definition, and that definition dominates every use.
- **Block parameters instead of phis.** A block lists typed parameters, and each edge into the block passes arguments for them. The entry block's parameters are the function's parameters.
- **No aggregate values.** Structs and arrays exist only in memory: `alloca`, globals, `ptradd`, `load`, `store`. The front end computes layouts (sizes, alignments and field offsets). Calls are the one place aggregates appear, as ABI descriptions (§5).
- **Integers have no signedness.** Each operation decides how to read the bits: `sdiv`/`udiv`, `slt`/`ult`, and so on.
- **Little-endian x86 targets.** `x86_64-unknown-linux-gnu` uses 8-byte pointers. For native relocatable output, `i386-unknown-linux-gnu` and `i386-unknown-linux-code16` use 4-byte pointers. Front ends choose the triple and lay out objects for their target. On a target whose division does not trap, a backend adds the check and the `trap` itself (§6).
- **One function at a time.** No backend step needs another function's body to compile a function correctly; summaries of other functions (which registers a call clobbers, say) may be used when they are available. The output never depends on the order in which functions are compiled or on thread scheduling.
- **No unwinding, ever.** Fir has no exceptions, `invoke` or landing pads. A call either returns, or never comes back to its frame (`noreturn`, `exit`, `longjmp`). Errors are ordinary values.
- **Any control flow graph.** Critical edges and irreducible loops are legal, and there is no loop metadata.

## 2. Types

```
ty ::= iN              integer, 1 <= N <= 8388608     (i1 i8 i16 i32 i64 i128 ...)
     | f16 | f32 | f64 | f80
     | ptr | ptr(K)    opaque pointer, address space K (0 if omitted)
     | <N x T>         vector of N >= 1 lanes; T is an integer, float or pointer type
```

- There is no `void` type. A function with no results has the result list `()`.
- `i1` is the boolean. It is stored in memory as one byte holding 0 or 1.
- Sizes in memory:
  - i1 and i8 take 1 byte, i16 takes 2, i32 takes 4, i64 takes 8, i128 takes 16;
  - wider integers round up to 8-byte limbs;
  - f80 takes 16 bytes;
  - ptr takes 8 bytes;
  - `<N x i1>` packs to ceil(N/8) bytes, and other vectors take N × the element size.
- **Odd widths in memory** (any `iN` whose size above is more than N bits, such as `i7`, `i33` or `i100`): a `store` writes the value zero-extended to the full size, and a `load` ignores the bits above N. A front end must not rely on what a load sees in those bits when something other than a store of the same type wrote them.

## 3. Values and constants

A value is one of:

- an instruction result;
- a block parameter;
- a constant.

In text, named values are written `%name`. A name is bare `[A-Za-z0-9_.$]+` or quoted (`%"x y"`).

**Constants are written inline, always with their type:**

| Text | Meaning |
|---|---|
| `i64 7`, `i32 -1`, `i8 0x7f` | Integer. Decimal (may be negative) or `0x` hex; any width. Bits above the width must be zero once sign-adjusted. |
| `f64 0x3ff0000000000000`, `f32 0x40490fdb` | Float, given as its exact IEEE bit pattern in hex. There are no decimal float literals. |
| `ptr null` | The null pointer. |
| `i32 poison` | Poison (§8). There is no `undef`. |
| `i64 zero`, `<4 x i32> zero` | All-zero value of any type. |
| `<2 x i64> [i64 1, i64 2]` | Vector constant. Each lane is a constant. |
| `ptr @sym`, `ptr @sym+16`, `ptr @sym-8` | Address of a global or function, plus a byte addend. |
| `ptr blockaddr(@f, 3)` | Address of block 3 of `@f`, for computed goto. Blocks are numbered in order of appearance, the entry being 0. `@f` must be defined in this module, and the block must not be the entry or take parameters (verified). |

**A global's address is a typed constant.** Write `load i64 ptr @counter, align 8`, not `load i64 @counter`. A bare `@counter` gives the error "expected a type".

Value ids are local to a function. Integer constants are interned by type and bits: the same constant written twice, in any spelling (`i8 -1` and `i8 0xff`), is the same value, and `--check` prints one canonical spelling.

## 4. Modules, globals, functions

A module is, in order:

```
triple "x86_64-unknown-linux-gnu"          required, first
strict_aliasing false                      optional (default: true)
discardable @SYMBOL                       optional permission to omit an unreferenced local definition
module_asm "TEXT"                          optional top-level asm (GNU asm("...") outside functions), any number
loc 1 "file.c" 12 5 [!scope S]             optional location table: id, file, line, column, lexical scope
scope 1 parent 0                           optional lexical scopes (debug info): id, enclosing scope (0 = the function)
dtype 1 base "int" signed 4                optional debug types: id, description (see "Debug information")
alias_tag 1 "int" 0                        optional TBAA tags: id, name, parent id (0 = root)
global ...                                 globals
alias ...                                  symbol aliases
ifunc ...                                  GNU indirect functions (STT_GNU_IFUNC)
func ... / declare ...                     functions
```

`discardable` allows native C lowering to omit a local function or global
when no live definition refers to it. It never changes a public definition's
linkage. Front ends omit this marker for definitions with explicit retention
attributes. Native lowering accounts for names present in assembly templates.

`module_asm` entries are assembled together, in order, as one GNU assembler source (AT&T syntax, starting in `.text`). The text may define functions and data in any section and refer to any symbol of the module; Fir reaches what it defines through `declare` and `extern` globals. A symbol only asm text refers to must not be `local` (LLVM deletes it). Section groups (COMDAT) are rejected.

`;` starts a comment that runs to the end of the line. Order inside a module doesn't matter for references: globals, functions and blocks may be named before they're defined.

### Globals

```
global @name size N align A LINKAGE [VISIBILITY] [section "s"] [readonly] [thread_local] = INIT

LINKAGE    ::= local | global | weak
VISIBILITY ::= hidden | protected             (default visibility is not written)
INIT       ::= zero                            N zero bytes (.bss)
             | common                          ELF common storage (global, no section/readonly/TLS)
             | extern                          defined elsewhere; size/align describe it
             | { PIECE, PIECE, ... }           the pieces must add up to exactly N bytes
PIECE      ::= bytes "..."                     raw bytes; escapes \"  \\  \xx (two hex digits)
             | zeros K                         K zero bytes
             | reloc @sym[+-addend] w8         8-byte absolute address of sym+addend
             | reloc @sym[+-addend] pcrel w4   4-byte sym+addend minus the address of these bytes
             | blockaddr(@f, N)                8 bytes: the constant ptr blockaddr(@f, N) (§3)
             | blockdiff(@f, A, B, W)          W bytes: blockaddr(@f, A) minus blockaddr(@f, B)
```

Examples:

```
global @msg     size 6  align 1 local readonly = {bytes "hello\0a"}
global @counter size 8  align 8 local = zero
global @table   size 24 align 8 global readonly = {reloc @msg w8, reloc @msg+2 w8, zeros 8}
global @errno   size 4  align 4 global thread_local = zero
global @environ size 8  align 8 global = extern
```

- `local` symbols are file-private, like C `static`. `global` symbols are exported. `weak` symbols can be overridden at link time: a strong definition in another object wins, and every reference, including calls and loads in this module, reaches the winner. So a weak function is never inlined. A weak `extern` global or weak `declare` that nothing defines has address 0 (`ptrtoint` of it is 0), as with C's `__attribute__((weak))` declarations.
- Visibility is the ELF `st_other` value: `hidden` symbols are not exported from the shared object or executable they end up in, `protected` ones are exported but not preemptible.
- `readonly` places the global in .rodata. Writing to a `readonly` global is undefined behaviour (natively it faults). Loads from it may be repeated or moved freely, since nothing changes it.
- `section "s"` places it in section `s` instead of .data/.rodata/.bss. Such a global is always emitted, even when nothing in the module refers to it: it may be found through the section alone (a registry between `__start_s` and `__stop_s`).
- `thread_local` places it in .tdata/.tbss, or with `section "s"` in `s` as part of the TLS template. A section holds thread-local globals or other globals, never both (verifier). The linker defines no `__start_s`/`__stop_s` for a thread-local section. Its address (`ptr @errno`) is per-thread, so it is not a link-time constant: it cannot appear in an initializer (`reloc`), directly or through an alias; the verifier rejects that.
- `reloc @sym pcrel w4` is the 32-bit offset from these bytes to sym+addend, as relative jump tables and relative vtables use. The linker resolves it, so it needs no load-time relocation. Target and table must end up within ±2 GiB of each other, and the target may not be a symbol another module can preempt when building a shared library (the linker reports both). A 4-byte *absolute* address is not supported: an image placed at a random address cannot hold one.
- **Verifier rules:**
  - the alignment is a power of two;
  - the initializer's byte count equals `size`;
  - no symbol is defined twice.

### Aliases

```
alias @name LINKAGE [VISIBILITY] = @target [+ N]
```

A second name for a function or global defined in this module, as C's `__attribute__((alias("target")))`. With `+ N` (globals only, `0 <= N <= size`) it names the address N bytes into the global. Linkage and visibility are the alias's own: `alias @api global = @impl` exports a `local` function under another name, and the target keeps its local symbol. A reference to `@name` (`ptr @name`, `call ... @name(...)`, `reloc @name w8`) is a reference to that symbol, so a `weak` alias another object overrides is overridden for this module's calls too. An alias of a function is called with the target's signature.

```
alias @memcpy_alias global = @my_memcpy
alias @second       local  = @pair + 8
alias @hook         weak hidden = @default_hook
```

- **Verifier rules:** the target is a function or global *defined* in this module, not an alias (so there are no cycles); a function alias has no addend; an addend stays inside the global; the alias name is defined nowhere else.

### Indirect functions (IFUNC)

```
ifunc @name LINKAGE [VISIBILITY] = @resolver
```

A GNU indirect function (`STT_GNU_IFUNC`), as C's `__attribute__((ifunc("resolver")))`. The dynamic loader (or CRT startup for static links) runs `@resolver` once and binds calls and address references to `@name` to the function pointer `@resolver` returns. Linkage and visibility belong to `@name` (defaulting to `global` and `default`); `@resolver` keeps its own symbol.

```
ifunc @magic global = @resolver
ifunc @magic_local local = @resolver
ifunc @magic_hidden global hidden = @resolver
```

- **Verifier rules:** `@name` is defined nowhere else in the module; `@resolver` is a function *defined* in this module; `@resolver` is non-variadic, returns a single `ptr`, and takes `()`, `(i64)`, or `(i64, ptr)`.

### Functions

```
func @name (ABI, ...) -> (ABI, ...) LINKAGE [VISIBILITY] [ATTRS] [section "name"] [patchable(N, M)] [display "src name"] {
  var "x" T [scope S] [arg K] [!loc L] [at %slot]      optional source variables (debug info), before the blocks
^entry(%a: T, ...):
  ...instructions...
  TERMINATOR
^other(%p: T, ...):
  ...
}

declare @name (ABI, ...) -> (ABI, ...) LINKAGE [ATTRS] [PROMISES]   a function defined elsewhere

ATTRS ::= any of: inline noinline cold noreturn fenv secret nocf_check
PROMISES ::= [memory(none) | memory(read) | memory(argmem)] [willreturn]   (declarations only)
```

- **The first block is the entry block.** Its parameters must match the signature's parameter types, where an `agg` parameter is a `ptr` (§5). Nothing may branch to the entry block, so if you need a loop header at the top, add a second block.
- **Each block is a label, then zero or more instructions, then exactly one terminator.**
- **Labels** are written `^name`. A block with no parameters is written `^name:`, and one with parameters `^name(%x: i64, %y: ptr):`.
- **Any instruction or terminator may end with `!loc N`**, where N is an id from the `loc` table.
- **Every block is reachable from the entry block** along terminator edges (`indirect_br` lists and `asm_goto` labels count). The verifier refuses a block that no path reaches, so a front end drops the code after a `return` and the join block of an `if` or `match` whose arms all return. A label whose address is taken (`blockaddr`) must also be reached, through an `indirect_br` that lists it.
- **Dominance:** a value can be used only where its definition dominates the use. A block argument is a use at the end of the predecessor block.
- **`local` functions may be reshaped.** When a `local` function's address is never taken (it is only the callee of direct calls), a backend may change its signature, clone it or fold it into its callers. Its symbol is then not promised to exist with the written signature. `global` and `weak` functions keep theirs.
- **`fenv`** marks a function that sees the dynamic float environment (§6, C's `FENV_ACCESS`). It is never inlined into a function with a different marking, nor the reverse.
- **`section "name"`** places the definition in the named executable section. The default ELF section is `.text`.
- **`nocf_check`** (C `__attribute__((nocf_check))`, the kernel's `__noendbr`): under indirect-branch tracking (`fas-fir -fcf-protection=branch`) the function gets no `endbr64` at its entry, so an indirect call to it faults. Without that option it changes nothing.
- **`patchable(N, M)`** (C `patchable_function_entry(N, M)`, 0 ≤ M ≤ N ≤ 65535, definitions only) puts N single-byte nops at the function's entry: M of them before the entry symbol, the other N − M after it (after the `endbr64`, if there is one). The address of the first nop is recorded in the `__patchable_function_entries` section, for code that patches entries at run time. `patchable(0, 0)` gives none, overriding `fas-fir -fpatchable-function-entry=N,M` for this function. The LLVM path passes it on as `"patchable-function-entry"` and `"patchable-function-prefix"`.
- **Promises on a declaration** let a call to a function defined elsewhere be less than a full barrier. `memory(none)`: the call reads and writes no memory the caller can see. `memory(read)`: it may read any memory and writes none. `memory(argmem)`: it reads and writes only memory addressed through its pointer arguments, at any offset from them. At most one `memory(...)`. `willreturn`: every call returns to its caller. Breaking a promise is undefined behaviour (§8). They are refused on a `func`, whose body says what it does. A backend may ignore them (the native backend does today); the LLVM path passes them on as `memory(none)`, `memory(read)`, `memory(argmem: readwrite)` and `willreturn`.
- **`blockaddr` and `blockdiff` pin blocks.** A function whose blocks appear in either keeps its blocks as written: no pass merges, splits, renumbers or deletes them. A backend may simply skip such functions in its optimizations. A `blockdiff` data piece stores the signed byte difference, truncated to 1, 2, 4 or 8 bytes, with no load-time relocation.

### Debug information

Source variables and their types are module metadata that only `-g` reads. Nothing in them is an instruction, so they never change the code; a front end may emit them always and let `-g` decide.

- **`dtype N DESC`** describes a source type. Ids are consecutive from 1; id 0 is `void`. A `DESC` refers to other types by id, in any order (a struct may point to itself):

  | `DESC` | Meaning |
  |---|---|
  | `base "NAME" ENC SIZE` | A scalar of `SIZE` bytes. `ENC` is `signed`, `unsigned`, `boolean`, `float`, `signed_char` or `unsigned_char`. |
  | `pointer T` | A pointer to type `T` (`pointer 0` is `void *`). |
  | `struct "NAME" size N {"F" T OFF, ...}` | A struct of `N` bytes; each member has a name, a type and a byte offset. A bitfield uses a bit offset followed by `bits WIDTH`. `union` instead of `struct` for a union. |
  | `struct "NAME" declared` | A struct (or `union`) whose layout is not known here. |
  | `array T count N` | `N` elements of `T`; `-1` denotes an unspecified bound. |
  | `vector T count N` | A SIMD vector of `N` elements of `T`. |
  | `typedef "NAME" T` | Another name for `T`. |
  | `subroutine R {T, ...} [variadic]` | Function returning type `R` with the listed parameter types. |
  | `enum "NAME" BASE {"A" 0, ...}` | An enumeration with underlying type `BASE`. |

- **`scope N parent P`** declares a lexical block. Ids are consecutive from 1 and `P` is smaller than `N` (0 is the function itself). A `loc` names its innermost scope with `!scope S`; the code at that location belongs to that block. All the locations and variables that name a scope, or a scope inside it, must belong to one function. A scope with no code is dropped and its variables move to the enclosing one.
- **`var "x" T`**, at the top of a function body, declares a source variable of type `T`. `scope S` puts it in a lexical block (default: the function), `arg K` marks it as the K-th parameter (1-based), `!loc L` is where it is declared. `at %slot` says where it lives: `%slot` is a `ptr` (normally an `alloca`) to its storage for the whole function, so a debugger finds the variable through it wherever the backend keeps the slot (in memory or, when promoted, in a register). An optional `stack` after `at %slot` keeps that home in memory for inspection even after its last machine use. A variable without `at` is tracked by `dbg_value N, V` instead (N is its 1-based position among the function's `var` lines); a variable that has neither shows as optimized out. A `dbg_value` holds from that point along every path until the next `dbg_value` of the same variable. Where paths with different values meet, the variable is unknown (shown as optimized out) unless a `dbg_value` names the joining block's parameter. Passes that rewrite functions keep each variable and its home.
- **No name in the debug information may contain a NUL byte** (`\00`): not a `loc` file name, a `dtype` name, member or enumerator, a `var` name, or a function's `display` name. DWARF ends these strings with a NUL, so the verifier refuses them.

Use `at %slot stack indirect` when a frame slot holds the object's address, as for a variable-length array. A static local uses `at @symbol [tls]` in its `var` line. A file-scope object uses `dglobal "x" T L @symbol [tls]` at module scope, where `L` is the declaration location id. The optional `tls` marker makes the debugger resolve the address in the selected thread.

## 5. Signatures and the ABI

```
SIG ::= [ms_abi [xmm_result]] (ABI, ABI, ... [, ...]) -> (ABI, ...)
                                                    a trailing "..." makes it variadic
ABI ::= T                        scalar or vector, passed as C passes it
      | zext T | sext T          a narrow integer that the ABI widens (C char/short/_Bool)
      | agg(SIZE, ALIGN, [FIELD, FIELD, ...])
                                 aggregate by value, with its scalar layout
      | complex T                a bare C _Complex T (T = f16, f32, f64, f80): passed as
                                 agg(2S, S, [0: complex T]) is (S = size(T)), but a
                                 `complex f80` result comes back in st0/st1
FIELD ::= OFF: T                 a scalar or vector at byte OFF
        | OFF: complex T         C _Complex T (T = f16, f32, f64, f80): the real part at OFF,
                                 the imaginary part size(T) bytes later (16 for f80)
        | OFF: agg(SIZE, ALIGN, [FIELD, ...])
                                 a nested aggregate at byte OFF (offsets inside are its own)
```

The verifier checks that SIZE is at least 0, that ALIGN is a power of two, and that every field and nested aggregate lies inside the SIZE bytes (and recursively for the nested ones).

`complex T` is an aggregate in everything below: a `ptr` to the real part, the imaginary part S bytes later. It differs from the one-field `agg` only where the psABI tells a bare `_Complex long double` (COMPLEX_X87) from a struct holding one: the bare one is returned in `st0`/`st1`, the struct (32 bytes) in memory. For f16, f32 and f64 the two classify the same, so either may be written.

Inside the function, **an aggregate is always a `ptr`:**

- **`agg` parameter:** the entry-block parameter is a `ptr` to the argument bytes. The callee may read them, but it must not write them or let the pointer escape. Copy the bytes first if you need to.
- **`agg` argument:** you pass a `ptr` to the value's bytes. The call reads them at the moment of the call.
- **`agg` result:** the call yields a `ptr` to a temporary that lasts until the caller returns. In the callee, `ret %p` copies the bytes out of `%p`.
- **The backend does the classification** (SysV eightbytes, registers or stack). A front end never applies target ABI rules itself.

How the native backend classifies an `agg` (x86-64 SysV, the same as clang for the same C struct):

- **Fields** are taken from the `[OFF: T, ...]` list, so the list must name every scalar the C struct holds; arrays of scalars are flattened (`int a[5]` is five `i32` fields), and padding is simply not listed. A nested struct or union (or each element of an array of them) may be written flattened or as a nested `agg`; the two classify the same except where gcc's per-aggregate cleanup applies: a nested `agg` is classified on its own first, and is MEMORY, making the whole MEMORY, when an `f80`'s upper half (X87UP) in it is merged with another class (an SSEUP not after an SSE becomes SSE). So `union { int a; __int128 b; union { long double c; long d; } u; }` is `agg(16, 16, [0: i32, 0: i128, 0: agg(16, 16, [0: f80, 0: i64])])`, MEMORY as gcc and clang pass it, while the same members flattened into one union are two INTEGER eightbytes. A front end that passes C unions holding `long double` writes nested aggs for nested unions.
- **Up to 16 bytes:** each 8-byte half ("eightbyte") is classified by the fields in it (psABI 3.2.3): SSE when it holds only float and vector fields of SSE class, NO_CLASS when it holds no field at all (padding, an empty member), otherwise INTEGER. The value goes in one or two registers: INTEGER halves in the next GPRs, SSE halves in the next XMM registers, an SSE + SSEUP pair (a 16-byte vector field) in one XMM register, a NO_CLASS half in none. If not all of its halves fit in the registers that are left, the whole value goes on the stack, and later scalar arguments still use the remaining registers. Results come back in `rax`/`rdx` and `xmm0`/`xmm1` the same way.
- **Field classes:** a `complex T` field is its two parts, except `complex f80` (the psABI's COMPLEX_X87), which makes the agg MEMORY (as an argument and as a result: only the bare `complex f80` ABI comes back in `st0`/`st1`, below); an integer up to 64 bits or a `ptr` is INTEGER; an `i65`..`i128` field is two INTEGER halves (it needs only 8-byte alignment, as both `__int128` and `_BitInt(128)` members satisfy); `f16`, `f32`, `f64` are SSE; a vector field is classified as gcc and the psABI classify a GNU vector of its C size (§5 vectors below).
- **Over 16 bytes, a field that is not naturally aligned, or a size above 0 with no fields listed:** MEMORY class. Alignment is checked at the field's offset in the whole agg, as clang does: in an array of a packed C struct, a member that the struct's size leaves misaligned in a later element (`struct { _Float16 a; char b; } __attribute__((packed)) s[3]` puts `s[1].a` at byte 3) makes the agg MEMORY. gcc checks only inside the packed struct and passes such a union or struct in registers; C built by gcc must not pass these by value to or from Fir. An agg of size 0 with no fields (an empty C struct) is passed as nothing. An argument is copied onto the stack. A result is written to memory that the caller provides (a hidden first argument in `rdi`, returned again in `rax`).
- **`f16` (C `_Float16`):** SSE class, like `f32`: an argument or result is the low 16 bits of an XMM register (or an 8-byte stack slot), and `f16` fields of an `agg` share SSE eightbytes with other float fields.
- **`f80` (C `long double`):** a scalar `f80` argument goes on the stack (16 bytes, 16-aligned) and a result comes back in x87 `st0`. An `agg` holding an `f80` field is MEMORY class as an argument; as a result, `agg(16, 16, [0: f80])` comes back in `st0`, any other in memory (sret). A bare C `_Complex long double` is the `complex f80` ABI: memory as an argument, `st0` (real) and `st1` (imaginary) as a result. `agg(32, 16, [0: complex f80])` is a struct holding one, and `agg(32, 16, [0: f80, 16: f80])` a struct of two `long double`s: both are MEMORY both ways like any agg over 16 bytes (gcc and clang agree).
- **`ALIGN` above 16** (C `_Alignas(32)`, a 32-byte vector): such an agg is over 16 bytes and so MEMORY; on the stack it is placed at a multiple of its alignment, and the caller aligns `rsp` to it for the call.
- **Vectors** in a signature or through `...` are passed as C passes a GNU vector (`vector_size`) of the same size, i.e. as an `agg` holding just that vector. The C size is the vector's bytes (bool vectors: bit packed) rounded up to a power of 2 (C's 3 x float is 16 bytes), and it is also the alignment. Up to 4 bytes: INTEGER, in a GPR. 8 bytes: SSE, in an XMM register (except `<1 x f64>`, which gcc and clang pass in memory). 16 bytes: SSE + SSEUP, all of one XMM register. Wider: MEMORY (the psABI without AVX). This matches gcc; clang agrees except that, without AVX, it returns `<1 x f64>` in `xmm0` and vectors of 32 or 64 bytes in `xmm0`..`xmm3`, where gcc and Fir use memory (sret). C code that returns such vectors to Fir must come from gcc or be compiled with AVX. `va_arg` of a vector type reads it the same way.
- **Microsoft x64 on Linux:** `ms_abi` selects that convention on a definition, declaration or call, including indirect calls. It uses four argument positions and 32 bytes of caller-allocated home slots. Records of 1, 2, 4 or 8 bytes pass in integer locations. Other records pass via copies through pointers, consuming the first argument position for a hidden result pointer when returning a large record. Vectors wider than 16 bytes use that same indirect convention, matching GCC for bare GNU vectors. Only one result is allowed. `va_start` in an MS function writes an eight-byte cursor to the first unnamed argument slot. Frontends can advance it and fetch the value using loads and stores. `xmm_result` is the native legalizer's spelling for a 16-byte aggregate result carried in XMM0, such as a lowered `i128` or vector.
- **A struct through `...`:** a variadic argument has no ABI in the signature, so the call names it: `call (i32, ...) -> (i64) @f(i32 1, agg(16, 8, [0: i64, 8: f64]) %p)`; a bare complex number is written `complex T %p`. The operand is a `ptr` to the bytes, as for any `agg` argument, and it is classified by the rules here. Without the `agg(...)` prefix a `ptr` is passed as a pointer. The prefix is only allowed on variadic arguments (not the fixed ones, whose ABI the signature gives) and only on a `ptr` operand. The callee reads it with `va_arg agg(...)` (§6).

**Integers that are not 1, 8, 16, 32 or 64 bits wide** in a signature (the native backend, x86-64 SysV):

- **Up to 64 bits** (`i7`, `i33`, ...): passed in the next wider of i8/i16/i32/i64, with the bits above N zero. For N up to 32, `sext iN` instead sign-extends from bit N−1 (clang passes signed `_BitInt(N)` that way and the callee relies on it); for N from 33 to 63, `sext` changes nothing, since there the psABI leaves the bits above N unspecified. `zext iN` is the same as plain `iN`. On receipt the bits above N are always ignored. This matches clang's `_BitInt(N)` for N up to 64: unsigned as plain `iN`, signed as `sext iN`.
- **65 to 128 bits:** as `__int128`, i.e. as `agg(16, 16, [0: i64, 8: i64])`: two GPRs, or 16-byte aligned on the stack; the bits above N are zero. clang's `_BitInt(65..128)` is passed differently (8-byte aligned on the stack); a front end that needs that ABI writes `agg(16, 8, [0: i64, 8: i64])` and passes the value in memory.
- **Above 128 bits:** MEMORY class, like an `agg` of ceil(N/64) `i64` fields (on the stack as an argument, through sret as a result), the bits above N zero when sent and ignored when received (the psABI leaves them unspecified). This matches clang's `_BitInt(N)` for N > 128.
- `va_arg` of such an integer reads it as the call passed it (§6).

`zext i8` and `sext i16` change only what the other side may assume about the upper bits. The value itself is still an `i8` or `i16`. For C:

- `_Bool` → `zext i1`
- `char` / `signed char` → `sext i8`
- `unsigned char` → `zext i8`
- `short` → `sext i16`
- `unsigned short` → `zext i16`
- `int` → `i32`

**Several results** (`-> (A, B, ...)`) are Fir's own convention; C has no such function. One result keeps the C rules above. With two or more, in order:

- **Registers:** an integer of up to 64 bits (plain, `zext` or `sext`) or a `ptr` takes the next of `rax`, `rdx`; an `f32` or `f64` takes the next of `xmm0`, `xmm1`. A `zext`/`sext` result is extended to 64 bits; a plain one leaves the bits above its width unspecified, and the receiver ignores them.
- **The block:** every other result (`f16`, `f80`, an `agg`, a vector, an integer over 64 bits) and any result once its registers are used up goes in a block the caller provides. Its address is a hidden first argument in `rdi`, so the parameters start at `rsi`, as with sret, but the callee does not return it. The results sit in the block in order, each at the next offset aligned to its own alignment, as in a C struct of just those results: an integer, `ptr`, `f16`, `f32` or `f64` at its natural size and alignment, an `f80` in 16 bytes, an `agg` or vector as its C layout above (a wide integer as its limbs, the bits above N zero). The block itself is aligned to its largest member. An `agg` result in the block yields a `ptr` into it, valid until the caller returns.
- **No block** when every result fits in the registers. Then `rdi` is an ordinary parameter.

`test/fir_multi.sh` builds the callee and caller with different backends and checks all four pairings.

**Every call site states the signature it calls with.** For example, `call (ptr, ...) -> (i32) @printf(%fmt, i64 1)`. The call must pass at least the fixed parameters, with matching types, and it defines exactly as many values as the signature returns.

## 6. Instructions

Text form: `%r = OPCODE [FLAGS] RESULT_TYPE operands...`. An instruction with no result has no `%r =` part, and one with two results is written `%a, %b = ...`. In this section, "ty" means the result type, which is printed right after the opcode and its flags.

### Integer arithmetic (scalar or vector of integers)

| Text | Meaning | Flags |
|---|---|---|
| `add sub mul ty a, b` | Wrapping arithmetic. | `nsw nuw`: overflow makes the result poison |
| `udiv sdiv urem srem ty a, b` | Division, truncating toward zero; a remainder has the sign of the dividend. Dividing by 0 is UB, and so is `sdiv/srem MIN, -1`, unless the instruction has the `trap` flag, which makes both trap. | `exact` (udiv/sdiv): a nonzero remainder makes the result poison. `trap` (all four): the cases above trap exactly where the instruction stands (below the table) |
| `shl lshr ashr ty a, b` | Shifts. A shift amount ≥ the width gives poison. | `nsw nuw` (shl), `exact` (lshr, ashr) |
| `and or xor ty a, b` | Bitwise operations. | `disjoint` (or): the operands share no set bits |
| `smin smax umin umax ty a, b` | Minimum and maximum. | |
| `smulh umulh ty a, b` | The high half of the double-width product. | |
| `clmul clmul_hi ty a, b` | The low and the high half of the double-width carry-less product (the XOR of `a << i` over the set bits `i` of `b`). Scalars only. | |
| `sadd_sat uadd_sat ssub_sat usub_sat ty a, b` | Saturating arithmetic. | |
| `ctz clz popcnt ty a` | Count trailing zeros, leading zeros, or set bits. | `zero_poison` (ctz, clz): an input of 0 gives poison |
| `bswap ty a` | Byte swap. The width must be a multiple of 16. | |
| `bitrev ty a` | Bit reversal. | |
| `abs ty a` | Absolute value. | `poison_min`: abs(MIN) gives poison instead of MIN |
| `fshl fshr ty a, b, amt` | Funnel shifts. A rotate is `fshl x, x, n`. | |
| `%v, %o = sadd_ovf (ty, i1) a, b` | Arithmetic with overflow check: the wrapped value plus an `i1` overflow flag. Also `uadd_ovf ssub_ovf usub_ovf smul_ovf umul_ovf`. | |

Flags are written right after the opcode: `add nsw i32 %a, %b`. The verifier rejects flags that don't apply to an instruction.

**Trapping division.** `sdiv trap i32 %a, %b` traps on a zero divisor, and for `sdiv`/`srem` on MIN / -1 (any lane, for a vector), exactly where it stands (§8). Rules for passes:

- It is never deleted when its result is unused.
- It is never hoisted or speculated onto a path that did not run it. Merging two equal ones is fine.
- A pass that proves the divisor safe may drop the flag.
- Folding a division by a constant 0 leaves a `trap` in its place.

How the trap happens is the backend's business, but every backend makes it a division fault (#DE, `SIGFPE`), so a checked division and one the hardware checks end the same way. Where the machine division does not trap by itself, the backend adds a compare, a branch and a faulting division (`Fir_trapdiv`). The native x86-64 and i386 backends leave divisions of 64-bit operands, and unsigned ones up to 64 bits, to `div`/`idiv`'s #DE and check the rest. LLVM checks every one. Fas and fcc emit every division with the flag.

### Float arithmetic (scalar or vector of floats)

| Text | Meaning |
|---|---|
| `fadd fsub fmul fdiv frem ty a, b` | IEEE arithmetic. `frem` is C `fmod`. |
| `fmin fmax ty a, b` | IEEE minimumNumber / maximumNumber. |
| `copysign ty a, b` | The magnitude of a with the sign of b. |
| `fneg fabs sqrt floor ceil ftrunc roundeven ty a` | Unary operations. `fneg` only flips the sign bit. |
| `fma ty a, b, c` | a·b+c with a single rounding. |

All of these allow the flags `contract` (may be fused into an FMA) and `fast`.

**The floating-point environment.** By default a function runs in the default environment: every operation rounds to nearest, ties to even, with one rounding per operation, and the IEEE exception flags are not observable. A backend may therefore fold, merge, move or delete float operations, as long as each result is the one that environment gives. It may not:
- contract `a*b+c` into one rounding, unless the instructions carry `contract` or `fast` (Fas never emits either);
- flush subnormal inputs or results to zero;
- ignore the sign of zero: `x + 0.0` is not `x` (for `x = -0.0`), while `x + -0.0` is.

Changing the rounding mode underneath such a function is not undefined behaviour: each operation then rounds in the current mode or to nearest, and which one is unspecified. Floating-point traps (unmasked exceptions) are not supported.

A function marked `fenv` (§15; C's `#pragma STDC FENV_ACCESS ON`) sees the dynamic environment instead. Every float operation and every conversion between floats and integers, of any width, rounds in the current dynamic rounding mode (C `fesetround`) and raises the IEEE exception flags the operation itself raises, as C with Annex F expects: inexact, overflow, underflow (for an inexact tiny result, tininess detected after rounding, as x86 does), invalid (also for a signaling NaN operand) and divide-by-zero. `floor ceil ftrunc roundeven` ignore the mode and raise no inexact (as C's functions; invalid only for a signaling NaN). An out-of-range `fptosi`/`fptoui` raises invalid (its result is still poison, §8). An operation whose result is unused may still be removed, so a front end that needs the flags of a computation keeps its result alive (a `volatile` store, for example). A function is never inlined into another with a different `fenv` marking, in either direction.

**NaNs.** A NaN computed by an operation has an unspecified payload and sign. `fneg`, `fabs` and `copysign` are exact bit operations, as are loads, stores, `select`, `bitcast` and block arguments: they keep a NaN's bits. **Non-canonical `f80` encodings** (a pseudo-denormal: exponent 0 with the integer bit set; an unnormal, pseudo-NaN or pseudo-infinity: a nonzero exponent with it clear) can only come from memory or a `bitcast`. A pseudo-denormal is the denormal-range number its bits spell, held in an unspecified encoding: copies may keep its bits (x87 `fld`/`fstp` and the native backend do) or encode it canonically with exponent 1 (LLVM's constant folding does). Arithmetic that computes a new value yields the canonical form, but an operation whose result equals an operand may be folded to that operand and keep its bits (LLVM folds `fmul x, 1.0` to `x`), so a program that needs the canonical bits tests them as integers. The other three are NaN operands to arithmetic (x87 raises invalid), with unspecified bits after a copy.

**What the backends do today.** The native backend gives every function the `fenv` behaviour, which the default allows. That includes the software paths: `f16` arithmetic and conversions, `fma` at every width, and the `Fir_wide` integer conversions. The LLVM path (`--llvm`) emits ordinary operations in a default function and, in an `fenv` one, a `strictfp` function whose float operations, conversions and comparisons are LLVM's constrained intrinsics (dynamic rounding, strict exceptions; comparisons quiet, as native `ucomis`), with its own Annex F expansion for conversions to integers wider than 64 bits; it refuses (unsupported) the saturating conversions, conversions to integers over 128 bits and the ordered `fadd` reduction in an `fenv` function.

### Comparison, selection, conversion

| Text | Meaning |
|---|---|
| `icmp PRED i1 a, b` | Integer or pointer compare, with `PRED ∈ eq ne slt sle sgt sge ult ule ugt uge`. The result type is `i1`, or `<N x i1>` for vectors. **The type printed is the result type, `i1`, not the operand type.** |
| `fcmp PRED i1 a, b` | Float compare, with `PRED ∈ oeq ogt oge olt ole one ord ueq ugt uge ult ule une uno true false`. In an `o*` predicate a NaN makes the result false, and in a `u*` predicate it makes the result true. Flag `fast` is allowed. |
| `select ty c, a, b` | `c ? a : b`. `c` is `i1`, or for vectors `<N x i1>` per lane. |
| `freeze ty a` | `a` if it isn't poison, otherwise some fixed arbitrary value. |
| `secret ty a` | `a` unchanged (poison stays poison), marked secret: a taint source for the constant-time rules (§8). `declassify ty a` is `a` unchanged and public again. Any type but `agg`. |
| `trunc zext sext ty a` | Integer width changes: trunc must narrow, zext and sext must widen. |
| `fptrunc fpext ty a` | Float width changes. |
| `fptosi fptoui ty a` | Float to integer, truncating toward zero. An out-of-range input or NaN gives poison. This matches C casts. |
| `fptosi_sat fptoui_sat ty a` | The saturating version: NaN gives 0 and out-of-range values clamp. Fas `as` uses this form. |
| `sitofp uitofp ty a` | Integer to float. |
| `ptrtoint inttoptr ty a` | Pointer ↔ integer. |
| `bitcast ty a` | Same total bit count, no pointers, and the lane count may change, e.g. `<8 x i1>` ↔ `i8`. |

For every conversion the type written is the **result** type: `%w = sext i64 %b` widens `%b` to i64.

### Memory

| Text | Meaning |
|---|---|
| `%p = alloca ptr SIZE, align A` | Stack memory of `SIZE` bytes, where SIZE is an integer value such as `i64 16`, or a variable (`%n`, any integer type, read as unsigned). A constant-size alloca must be in the entry block (verified); only a variable-size one may appear elsewhere. Memory from an alloca lives until the function returns, or until a `stackrestore` to a point before it. Its bytes start out fixed but arbitrary (§8). |
| `%s = stacksave` | The current stack position, as a `ptr` for `stackrestore`. Its value is only good for that. |
| `stackrestore S` | Frees every alloca made since the `stacksave` that produced S. Use the pair around a scope that holds variable-size allocas (C VLAs), above all inside loops, where otherwise each iteration grows the stack. |
| `lifetime_start N, %p` / `lifetime_end N, %p` | The N bytes of the alloca `%p` start or stop being live: a hint for address sanitizers (no Fas front end emits them today; the LLVM path turns them into `llvm.lifetime.*`). Never changes what the program does; the native backend ignores them. |
| `%x = load ty P, MEM` | Load a `ty` from pointer P. |
| `store V, P, MEM` | Store V at P. No type is written, because V carries it. |
| `%q = ptradd [inbounds] ptr P, IDX, SCALE, DISP` | Address arithmetic: P + IDX·SCALE + DISP, wrapping at 2^64. IDX is an integer value (read as signed; use i64), and SCALE and DISP are literal integers. For a constant offset write `ptradd ptr %p, i64 0, 1, 24`. `inbounds` promises only that P + IDX·SCALE + DISP, computed exactly, stays inside 0..2^64−1 (no wrap); if it does not, the result is poison. It says nothing about which object the result points into. |
| `memcpy [volatile] D, S, N` | Copy N bytes; the regions must not overlap. N is an integer value. |
| `memmove [volatile] D, S, N` | Copy N bytes; the regions may overlap. |
| `memset [volatile] D, BYTE, N` | Fill N bytes. BYTE is an `i8`. |
| `%old = atomic_rmw OP ty P, V, MEM` | Atomic read-modify-write, with `OP ∈ xchg add sub and or xor min max umin umax fadd fsub`. MEM must include an ordering. On a vector the operation is lane-wise, and the whole vector is one atomic object. |
| `%old, %ok = cmpxchg [weak] (ty, i1) P, EXPECTED, DESIRED, MEM, fail ORD` | Compare and swap: yields the old value and a success flag. The comparison is bit for bit, over every lane of a vector (so `-0.0` and `0.0` differ, a NaN equals itself). |
| `%lo, %hi, %ok = cmpxchg2 P, ELO, EHI, DLO, DHI, MEM` | The native backend's legalized 16-byte compare-and-swap (`lock cmpxchg16b`), which `Fir_wide` makes of a `cmpxchg i128`: the i64 halves of the expected and desired values, the old value's halves and the success flag. MEM must have an ordering and `align` ≥ 16. It is always strong. It is not for front ends (write `cmpxchg i128`), and the LLVM path refuses it. |
| `fence ORD` | ORD is acquire or stronger. |

`MEM` is written as `align A [volatile] [ORDERING] [!alias N] [!noalias [N, ...]]`:

- `ORDERING` is one of `relaxed acquire release acq_rel seq_cst`, with C11's meaning. There is no `consume` (use `acquire`) and no `unordered` (a plain access already never tears, §8). When it is omitted, the access is plain and not atomic.
- A load can't have `release` or `acq_rel`, and a store can't have `acquire` or `acq_rel`.
- `!alias N` refers to an `alias_tag` (type-based aliasing). `!noalias` lists scopes; C `restrict` maps here. Both are optional hints, and you can leave them out.

Alignment is a power of two. It is a promise about the address: an access whose address is not a multiple of its `align` is undefined behaviour, so writing `align 1` is always safe. An atomic access with a small enough `align` may still land on an address that is not a multiple of its size. It is then performed, but it is atomic only if the hardware makes it so (on x86-64 a split lock may be very slow, or fault when the kernel enables split-lock detection); it is not undefined behaviour.

### Vectors

| Text | Meaning |
|---|---|
| `extract ty V, IDX` | Read lane IDX. The result type is the element type. |
| `insert <N x T> V, X, IDX` | Write X into lane IDX. |
| `shuffle <M x T> A, B, [k0, k1, ...]` | Lanes picked from the concatenation A‖B. A mask entry of `-1` gives a poison lane. |
| `splat <N x T> X` | Broadcast X to every lane. |
| `reduce OP T V` | Horizontal reduction, with `OP ∈ add mul and or xor smin smax umin umax fmin fmax fadd_ordered`. |
| `masked_load ty P, MASK, PASSTHRU, align A` | Load only the lanes whose mask bit is set. For a bool vector (bit packed, §2) this reads just the bytes holding a selected lane. |
| `masked_store V, P, MASK, align A` | Store only the lanes whose mask bit is set. For a bool vector this is a read-modify-write of each byte holding a selected lane: the other bits are written back as read, so it is not atomic with respect to another thread storing to those bits (as for C bit-fields); bytes with no selected lane are not accessed. |
| `compress ty V, MASK` | Pack the selected lanes into the low lanes and zero the rest. `expand ty V, MASK` is the inverse. |
| `permute ty V, IDX` | A variable-index lane gather: lane k of the result is `V[IDX[k]]`, or zero when `IDX[k]`, taken as unsigned, is not below the lane count of V; a poison index gives a poison lane. IDX is an integer vector of any lane count K and width, and the result `ty` is `<K x elem V>`. |

### Calls and system

| Text | Meaning |
|---|---|
| `%r = call [ATTRS] SIG @f(args)` | Direct call. When there are no results, drop `%r =`, and when there are several, write `%a, %b = call ...`. |
| `%r = call [ATTRS] SIG %fp(args)` | Indirect call through a `ptr`. |
| `%r = syscall i64 NR, a1, ..., a6` | Linux syscall. **Every operand is an i64**, including NR, so pointers go through `ptrtoint` first. The result is the raw kernel return value; −4095..−1 means −errno. |
| `va_start P` | Only in a variadic function. Fills the `va_list` at `P` so that it reads this function's unnamed arguments, starting after the fixed ones. |
| `%x = va_arg T P` | Reads the next unnamed argument through the `va_list` at `P` and advances it. `T` is an integer, `ptr`, `f16` (an SSE slot, like `f32`), `f32`, `f64`, `f80` (C `long double`, from the overflow area, 16-aligned) or a vector (read as the `agg` that holds it, §5). Up to 64 bits it reads one 8-byte argument word and keeps its low `T` bits; a wider integer is read as the call passed it (§5: `i65`..`i128` as `__int128`, wider as MEMORY class). |
| `%p = va_arg agg(SIZE, ALIGN, [FIELDS]) P`, `%p = va_arg complex T P` | Reads the next unnamed argument as a struct (or a bare complex number) by value (SysV va_arg for aggregates: from the register save area when all its eightbytes still fit there, otherwise whole from the overflow area; MEMORY class always from the overflow area). `%p` is a `ptr` to a copy owned by this instruction: it stays valid until the function returns or the same instruction runs again (a loop overwrites it), so copy it out if you need it longer. The fields follow the §5 `agg` rules. |
| `%a, %b = asm [volatile] [intel] "TMPL" out(OUTS) in(INS) [clobber("C", ...)]` | GNU extended inline asm, as C's `asm`. Each operand is `[[NAME]] "CONSTRAINT" TYPE [VALUE]`. Outputs are numbered first, then inputs, as in GCC. An output takes a value when it is memory (`=m`: the value is its address, a `ptr`) or read-write (`+r`: the old value). Every output that is not memory-only is a result, in order: write `%r =` for one, `%a, %b =` for several, nothing for none. Inputs always take a value. A bare constant has the operand's type (`ptr` for a memory operand). Constraints are GCC's x86-64 ones: `r q Q R a b c d S D A x v Y… t u m o V g X p i n s e Z I J K L M N O`, `{reg}`, `0`..`9` and `[NAME]` ties, `=&` early clobber, `=@ccCOND` flag outputs (an integer, 0 or 1), and `,`-separated alternatives (the first one that fits is used). `t` (`st(0)`) and `u` (`st(1)`) place `f80`/`f64`/`f32` operands on the x87 stack following GCC's x87 rules (including `"st"`/`"st(N)"` clobbers for popped inputs). MMX and AVX-512 mask register operands are rejected. Clobbers are register names, `"st"`/`"st(N)"`, `"memory"` and `"cc"`. `TMPL` uses `%N`, `%[NAME]`, the modifiers `b h w k q c n p P z V x t g H a`, `%=` (a number unique to the statement), `%%`, and `{att\|intel}` dialect groups. `intel` marks a template in Intel syntax. `volatile` keeps a statement whose results are unused; a statement without outputs is always kept. Empty `out()`/`in()` may be left out. The verifier checks the constraints, the template's operand references, and the operand and result types. A function or global that only asm text refers to must not be `local` (LLVM deletes it, as C needs `used`). |
| `trap` | Abort (ud2). Usually followed by `unreachable`. |
| `dbg_value VAR, V` | Debug info: the function's VAR-th `var` (1-based, one without `at`) holds V from here on (§4, "Debug information"). It has no effect on semantics. |

In native x86-64 code, a fixed `{rsp}` operand names the current stack
pointer. Its input value is ignored. An output reads the stack pointer
after the asm. The template must leave the stack pointer unchanged
when it returns to compiler-generated code.

Call ATTRS are any of `noreturn returns_twice nounwind tail`.

`returns_twice` marks a call to a function that can return more than once, such as `setjmp` (call glibc's `_setjmp`, which does not save the signal mask, or `__sigsetjmp`) or `vfork`. When it returns again, every value the function computed before the call still holds what it held at the call, whatever ran in between. Memory gets no such guarantee: as in C, a function-local object written between the call and the `longjmp` must be accessed with `volatile` loads and stores, or what it holds afterwards is unspecified: the value at the call or a later one (the backends may keep a local that does not escape in a register).

**The `va_list`** is the x86-64 SysV one, 24 bytes with align 8, and the front end allocates it:
- **Layout:** `{ u32 gp_offset; u32 fp_offset; ptr overflow_arg_area; ptr reg_save_area }`. It is the same as C's `va_list`, so a C function can hand its `va_list` to a Fir function (which takes it as a `ptr`) and the reverse.
- **`va_end`** emits nothing.
- **`va_copy(d, s)`** is `memcpy D, S, i64 24`.
- **C's default promotions still apply.** Callers pass `float` as `f64`, and integers narrower than `int` as `i32`, so read them with `va_arg f64` and `va_arg i32`.
- **Aggregates by value** are passed with an `agg(...)` prefix on the call argument (§5) and read with `va_arg agg(...)`. C's `va_arg(ap, struct S)` is `va_arg agg(...) %ap` with the same `agg` the struct would have as a parameter.

## 7. Terminators

Every block ends with exactly one terminator.

| Text | Meaning |
|---|---|
| `jump ^b(ARGS)` | Unconditional jump. Write just `^b` when the block takes no arguments. |
| `br C, ^t(ARGS), ^f(ARGS)[, weight W]` | Conditional branch on an `i1`. W is the probability of the true edge, out of 1000. |
| `switch V, ^default(ARGS), [K: ^b(ARGS), ...][, weights [Wd, W1, ...]]` | Multi-way branch on an integer value. Keys are written without a type and must be distinct. The optional weights give one non-negative integer per edge, default first, then the cases in order, read relative to their sum. With `br ..., weight W` and the `cold` attribute, this is all the profile information Fir carries; like them, the weights are hints that change no behaviour (a pass that rewrites the switch may drop them). |
| `indirect_br P, [^b1, ^b2, ...]` | Computed goto. The list holds every possible target, and those blocks take no parameters. `P` must be a `blockaddr` of this function for one of the listed blocks, possibly after arithmetic that lands back on one (`&&a + (&&b - &&a)`); anything else is undefined, and the current backends trap. |
| `[%r0, ... = ] asm_goto [volatile] [intel] "TMPL" [out(OUTS)] [in(INS)] [clobber("C", ...)] ^fall [^l1, ^l2, ...]` | GNU `asm goto` (with optional C23/GCC 11+ outputs): an `asm` (§6) that may jump to one of the listed blocks or else continues at `^fall`. Outputs follow the same `out(...)` rules as `asm` and are defined on both `^fall` and every indirect label edge `^l1, ...` (C23 / Clang 16+ semantics). The template names the list's labels after all operands, as in GCC: label K (from 0) is `%lN` with N = number of outputs + number of inputs + K, always with the `l` modifier; `%lN` of an operand is an error. `^fall` and the labels take no parameters, and a block may appear more than once. |
| `ret` / `ret V` / `ret V1, V2` | Return. The values must match the result list. |
| `unreachable` | Control never gets here. |

Block arguments must match the target's parameters in number and type. No branch may target the entry block.

## 8. Undefined behaviour, poison and memory

Unflagged Fir is fully defined apart from the memory errors and the division cases listed at the end. The rules for passes in this section are part of the contract: a backend or optimizer that breaks one is wrong, even when the program can't tell in most runs.

### Poison

- **Poison** is the only undefined value. There is no `undef`. Any operation with a poison operand produces poison, with two exceptions:
  - `select` on its unchosen arm;
  - `freeze`.
- **These produce poison:**
  - violating a flag (`nsw`, `nuw`, `exact`, `disjoint`, `zero_poison`, `poison_min`, `inbounds`);
  - a shift amount at or above the width;
  - converting an out-of-range float with plain `fptosi`/`fptoui`;
  - a `-1` entry in a `shuffle` mask (that lane);
  - violating any future value hint (a range, non-null or dereferenceable mark): hints give poison, never undefined behaviour.
- **Poison in memory is per byte.** Storing poison makes exactly the bytes stored poison. A load that reads any poison byte gives poison. Only an explicit store of a poison value puts poison in memory.
- **Turning poison into UB:** the following are undefined behaviour:
  - branching on poison (`br`, `switch`, `indirect_br`);
  - using poison as an address or a call target;
  - dividing by poison.

### Memory

- **Fresh memory holds fixed bytes.** The bytes of a new alloca, of struct padding, and of memory that comes from outside Fir (`mmap`, a C allocator) are arbitrary but fixed: every read of such a byte returns the same value until the next store to it. They are never poison and reading them is never undefined behaviour. So two loads of it may be merged, and an optimizer may pick any value for it, zero included, as long as it picks one.
- **A pointer is an address.** `ptrtoint` and `inttoptr` are free and lossless, pointer bytes in memory are integers, and two pointers that compare equal can be used for each other. Memory has no types: reading bytes as another type than the one stored reinterprets the bits (§2). Without `!alias` tags no access is assumed apart from another because of its type.
- **The one aliasing rule: non-escaped objects.** An alloca, or a `local` global, *escapes* when its address, or a `ptradd` of it, is stored to memory, passed to a call (`syscall` and `asm` included), returned, converted by `ptrtoint`, or used in a block argument, `select` or comparison whose result escapes. Accessing an object that has not escaped through a pointer that does not derive from its address is undefined behaviour. So a backend may keep such an object in registers, and assume that calls and stores through unrelated pointers leave it alone.
- **Data races are defined.** Two accesses race when they touch the same byte from different threads, at least one writes, at least one is not atomic, and no atomic ordering puts one before the other. A race is not undefined behaviour:
  - a racing plain load returns, for each byte, a value that some store wrote there (or the fresh byte); never poison;
  - an aligned plain load or store of a scalar of 8 bytes or less (an integer, float or `ptr`) never tears: it sees or writes the whole value at once. Wider scalars, vectors, `memcpy` and misaligned accesses may mix bytes from different stores;
  - plain accesses give no ordering: only atomics and `fence` order memory between threads (C11's model).
- **Misaligned access:** an access whose address breaks its `align` promise is undefined behaviour (§6). A misaligned atomic is the exception described in §6.
- **Writing a `readonly` global** is undefined behaviour.

**Rules for passes.** Each follows from the race rule above and holds for every pass, all of Fir, C front ends included:

- Never invent a store: no store on a path that had none, no speculated store, no store widened over neighbouring bytes (write back only the bytes the program writes).
- Each load in the program reads memory at most once. Two loads of the same location may be merged, and a load may be hoisted out of a loop that is sure to run it. A load is never *rematerialised*: once its value is in a register, it is not loaded again from mutable memory to save a register. A load from a `readonly` global is exempt.
- Never speculate a load: do not move a load onto a path that did not execute it, unless it reads a non-escaped object or a `readonly` global.
- Never split an aligned plain access of a scalar of 8 bytes or less into smaller ones.
- A loop that busy-waits on memory another thread writes must use an atomic load; a plain load in it may be hoisted out of the loop.

Store-to-load forwarding, merging equal loads, removing dead stores to non-escaped objects, and keeping a location in a register across a loop that already stores to it on every iteration are all allowed.

### Control and the stack

- **Infinite loops are defined.** There is no forward-progress assumption: a loop without side effects may be deleted only once its trip count is proven finite.
- **No unwinding** (§1). Nothing in Fir unwinds a frame, so no instruction has an exceptional edge.
- **Running out of stack is an implementation limit, not undefined behaviour.** The program faults on the guard page. How much stack a function uses is not part of the contract: a backend may inline and so grow frames.
- **`trap` and trapping division** end the program with a hardware exception: `trap` is `ud2` (`SIGILL`), a trapping division a division fault (`SIGFPE`).

### Constant time (secret values)

- **Marks.** `secret` makes its result *tainted*; `declassify` makes its result untainted. Neither changes the value. Taint flows into the result of every other instruction with a tainted operand and into a block parameter from a tainted argument. It does not flow through memory or calls: a `load`'s result and a call's results are untainted, so a front end marks each value it reads from a secret place (`secret` after the `load`) and each secret call result. Storing a tainted value is allowed; its address must not be tainted.
- **Rules for tainted values**, which every transform and backend must keep and never introduce:
  - no branch on one: `br`, `switch`, `indirect_br`, and no `select` turned into a branch;
  - no address computed from one: no load, store, table lookup or jump table indexed by it;
  - no `udiv`, `sdiv`, `urem` or `srem` with one as either operand, and no strength reduction that adds a branch or a lookup;
  - no call target taken from one;
  - no float operation or conversion to or from a float, no `ctz`, `clz`, `popcnt` or `bitrev`, no lane index, no reduction, `compress`, `expand`, `permute` or masked form, no `syscall`, atomic or inline-assembly operand: none has a constant-time lowering yet.

  Allowed: integer arithmetic, logic, shifts and funnel shifts, the overflow forms (`adc`/`sbb` chains), `icmp`, `select` (also on a tainted condition), `trunc zext sext bitcast`, `bswap`, `abs`, `splat`, `shuffle`, stores of the value, and arguments of direct calls.
- **Check.** The native backend checks these rules on every module after legalization, just before instruction selection (Fir_ct), and refuses a module that breaks them (`fas-fir` exits 1: the marks are input). The Fas front end checks the source rules first (LANGUAGE.md "Secrets"), so for Fas a violation here is a compiler bug. The marks are copies in code generation, and the native backend selects every `select` as a `cmov`, f80 and float ones included. The LLVM path makes no constant-time promise.
- **Zeroization.** A function *handles secrets* when it has the `secret` attribute or contains a `secret` mark; the Fas front end sets the attribute on every function that touches a secret. When such a function returns, no byte of its stack frame or of the 128 bytes below the stack pointer, and no register other than its results, holds a value it computed: the native backend keeps no value in a callee-saved register (a callee would save one below this frame, out of reach; a callee-saved scratch register, used only where every caller-saved one is taken, is cleared right after its instruction), and its epilogue stores zero over the red zone and the frame up to the saved registers and clears every caller-saved general and vector register that is not a result. The loop's length is the frame's size. A callee zeroes its own frame. Not covered: memory outside the frame (a front end uses a volatile `memset`, as Fas `wipe` does), dynamic `alloca` regions, and the LLVM path. A transform that inlines a `secret` function into another gives that function the attribute.

### Undefined behaviour, the complete list

- dividing by zero, or `sdiv`/`srem` of MIN by -1, without the `trap` flag;
- branching on, dividing by, or using as an address or call target, a poison value;
- loading or storing through an address that holds no live object, or that breaks the access's `align` promise;
- accessing a non-escaped object through a pointer not derived from it;
- writing a `readonly` global, or the bytes of an `agg` parameter (§5);
- calling a function with a signature other than the one it is defined with (beyond the variadic part);
- reaching `unreachable`;
- breaking a promise in a function or `declare` attribute (`noreturn`, `memory(...)`, `willreturn`, §4).

**Mapping C's UB:** C's signed overflow becomes `add nsw`, which is allowed but not required. Unsigned arithmetic uses plain `add`. If you don't want to rely on UB, never set the flags.

## 9. Text format reference

Lexical rules:

- `;` starts a comment that runs to the end of the line.
- Whitespace and newlines are free-form, except inside strings.
- Names `@g`, `%v` and `^b` are bare `[A-Za-z0-9_.$]+` or quoted `"..."`. Strings use the escapes `\"`, `\\` and `\xx` (hex).
- Integer literals are decimal, which may be negative, or `0x...` hex.

You may reference values and blocks before they are defined. The parser creates placeholders, so you can print blocks in any order as long as the entry block comes first.

`fas-fir --check file.fir` parses, verifies and prints the module back in canonical form. That makes it the quickest way to see whether you produced valid Fir. Error messages look like:

```
fas-fir: x.fir:28: expected a type, got @table                      (parse error, with line)
fas-fir: x.fir: verifier:
@putnum: ^2 inst 11: syscall argument 2 is ptr, expected i64       (verifier: function, block, inst)
```

The verifier's `^2` and `inst 11` are internal numbers: block 2 is the third block, and instruction 11 is the twelfth instruction created in the function.

## 10. Program startup and syscalls

- **There is no libc.** `fas-fir` links a static, freestanding x86-64 Linux executable.
- **`_start` calls `@main` and exits with its result.** The call is `exit_group(main(argc, argv))`. `@main` must be defined, and it is declared as either of:

  ```
  func @main () -> (i32) global { ... }
  func @main (i32, ptr) -> (i32) global { ^e(%argc: i32, %argv: ptr): ... }
  ```

- **Everything else is a syscall.** The numbers you need most on x86-64 Linux:

  | Syscall | Number |
  |---|---|
  | read | 0 |
  | write | 1 |
  | open | 2 |
  | close | 3 |
  | lseek | 8 |
  | mmap | 9 |
  | munmap | 11 |
  | exit_group | 231 |
  | openat | 257 |

  A minimal write:

  ```
  %pi = ptrtoint i64 ptr @msg
  %n  = syscall i64 i64 1, i64 1, %pi, i64 6     ; write(1, msg, 6)
  ```

- **Linking other objects:** extra objects on the `fas-fir` command line are linked in. `test/fas_fir.sh` links `putnum.fir` into every test this way. Objects can come from:
  - another `fas-fir -c`;
  - `fas-native -c` on a Fas file. Only functions inside `extern "C" { ... }` are visible; everything else in Fas is private. For example, `extern "C" { fn hello(x u64) void { ... } }` is called from Fir as `call (i64) -> () @hello(i64 42)`, with `declare @hello (i64) -> () global` at the top.
- **Shared libraries:** `fas-fir -c -fPIC` builds an object for one. It is the same as `-c`, except that thread-local variables are reached through `__tls_get_addr` (general-dynamic TLS), which a library loaded by `dlopen` needs. Link it with `-shared` (the system linker or Fas's). Plain `-c` objects use initial-exec TLS, which static executables need, since they have no `__tls_get_addr`.

## 11. Writing a front end (Braun SSA or stack slots)

There are two valid ways to produce Fir. You can start with the first and change later without touching the backend.

### A. Stack slots (simplest)

- Give every local variable an `alloca` in the entry block, and use `load`/`store` for every read and write.
- Blocks need no parameters, apart from the entry block's.
- The native backend keeps a slot that is only loaded and stored whole, by one scalar type, in a register. This is what Fas does today: run `FAS_FIR=check FAS_FIR_DUMP=out.fir fas-native x.fas` and read `out.fir`.

### B. Direct SSA (Braun et al. 2013, "Simple and Efficient Construction of SSA Form")

Block parameters are the phis. The algorithm works per function:

- **Variable map:** keep `current_def[var][block]`.
- **`write(var, block, value)`** sets `current_def[var][block] = value`.
- **`read(var, block)`:**
  - if the block has a local definition, return it;
  - if the block is not sealed (predecessors may still be added), add a new block parameter, record it as an incomplete phi, and return it;
  - if the block has exactly one predecessor, recurse into that predecessor;
  - otherwise, add a block parameter, write it first (this breaks cycles), then pass `read(var, pred)` from each predecessor as the edge argument, and remove the parameter if it turns out trivial.
- **Seal a block** once all its predecessors are known: after the loop's back edge for a loop header, and right away for straight-line code. Sealing completes its incomplete phis.
- **Trivial parameter:** every incoming argument is the parameter itself or one value X. Replace all uses with X and drop the parameter.

In Fir this means:

- **Edge arguments live on the predecessor's terminator.** A phi operand for predecessor P is an argument on P's `jump`/`br`/`switch` to this block. Adding a parameter to block B means adding one argument to every terminator that targets B.
- **A block that is reached twice from the same predecessor** (`br c, ^b, ^b`) needs a forwarding block on one of the edges, since each edge carries its own arguments.
- **Keep the function in memory until it's finished, then print it.** The text format needs the final parameter list of each block. Because forward references are allowed, print order doesn't matter beyond entry-first.
- **Replacing all uses:**
  - Easiest: give each value one level of indirection, a `value_id → value_id` forwarding table like Fir's own `Alias`, and resolve it when printing.
  - The alternative is to keep use lists.
- **Variables whose address is taken** (`&x` in C) must stay in memory, so give them an `alloca` and treat them as in approach A. A per-function pre-scan that marks names appearing after `&` is enough. Arrays and structs always live in memory anyway.
- **What C constructs need from Fir:**

  | C construct | How to build it in Fir |
  |---|---|
  | `&&` / `\|\|` | Branches plus a merge block that takes an `i1` parameter. |
  | `?:` | Either `select` when both arms are side-effect free, or branches plus a merge parameter. |
  | `switch` | `switch`. |
  | `goto` and labels | Ordinary blocks. Seal a label's block only when the function ends, or once all gotos to it are known. |
  | `&&label`, `goto *p` (GNU) | `ptr blockaddr(@f, N)` and `indirect_br %p, [...]` listing every label whose address is taken in the function. A `static void *t[] = {&&a, ...}` is a global initialized with `blockaddr(@f, N)` pieces (§4). Such labels' blocks take no parameters, so keep the variables live across them in `alloca`s. |
  | VLA `T a[n]` | At the start of the VLA's block, `%s = stacksave`; then `%a = alloca ptr %bytes, align A` with `%bytes = n·sizeof(T)`; on every exit from the block (including `break`, `continue`, `goto` out of it), `stackrestore %s`. `alloca(n)` is the same alloca without the pair. `sizeof a` is the `%bytes` value. |
  | `setjmp(b)`, `longjmp` | `call returns_twice (ptr) -> (i32) @_setjmp(%b)` (glibc's `setjmp` is a macro for it); `jmp_buf` is a 200-byte, 8-aligned object. Make every local the program changes between `setjmp` and `longjmp` and reads afterwards an `alloca` accessed `volatile` — C requires `volatile` there too. `longjmp` is an ordinary `noreturn` call. |
  | `...`, `va_list`, `va_arg` | A variadic signature (`(i32, ...)`). `va_list ap` is a 24-byte `alloca`, `va_start(ap, last)` is `va_start %ap`, and `va_arg(ap, T)` is `va_arg T %ap`, and for a struct `T`, `va_arg agg(...) %ap` (a `ptr` to a copy). A struct passed to a variadic function is written `agg(...) %p` in the call's argument list. A `va_list` parameter is a `ptr`, since C arrays decay to pointers. See §6. |

### Struct, array and pointer access

- **Field `s.f`:** `ptradd ptr %s, i64 0, 1, OFFSET_OF_F`.
- **Array element `a[i]`:** `ptradd ptr %a, %i64, SIZEOF_ELEM, 0`, after a `sext i64` of a narrower int index.
- **Pointer difference `p - q`:** `ptrtoint` both pointers, `sub`, then `sdiv exact` by the element size.
- **Struct copy `s = t`:** `memcpy %s, %t, i64 SIZE`.

### Trap-mode UB checks (sanitizers without a runtime)

The backends add no checks of their own beyond the division trap and the vector lane-index trap. A front end that wants C's undefined behavior caught (clang's `-fsanitize=undefined -fsanitize-trap=all`) emits each check as ordinary Fir: a condition, a `br` to a block holding `trap` + `unreachable`, and the operation on the other edge. No runtime library is needed and both backends compile the checks like any other code. One shared trap block per function is fine. `test/fas_fir/c/ubtrap.fir` runs every row below.

| Check (clang name) | C | Fir |
|---|---|---|
| signed-integer-overflow | `a + b`, `a - b`, `a * b` on signed T | `%v, %o = sadd_ovf / ssub_ovf / smul_ovf (T, i1) %a, %b`, then `br %o, ^trap, ^ok`. Any width, `__int128` and `_BitInt(N)` included. |
| unsigned-integer-overflow (opt-in in clang; not UB) | `a + b`, `a - b`, `a * b` on unsigned T | `uadd_ovf / usub_ovf / umul_ovf` the same way. |
| signed-integer-overflow (negation) | `-a` | `ssub_ovf` of `0` and `a`. |
| integer-divide-by-zero, and `INT_MIN / -1` | `a / b`, `a % b` | `icmp eq %b, 0` traps; for signed T also `(a == MIN) & (b == -1)` traps. Then `sdiv` / `srem` / `udiv` / `urem`. |
| shift-exponent | `a << b`, `a >> b` on N-bit T | `icmp uge %b, N` traps (an unsigned compare also catches negative `b`). |
| shift-base | `a << b` on signed T | `a < 0` traps, and `lshr %a, (N - 1 - b)` must be 0 (no set bit reaches the sign bit; C23 rule). |
| bounds | `t[i]` with `T t[K]` | `icmp uge %i, K` (index as `i64`) traps. |
| null | `*p`, `p->f` | `ptrtoint i64 %p`, `icmp eq 0` traps. |
| alignment | `*p` for a T aligned to A | `and %pi, A - 1`, `icmp ne 0` traps. |
| pointer-overflow | `p + n` | `uadd_ovf` on the `ptrtoint` of `p` and the byte offset (signed offsets: check the direction of the wrap). |
| float-cast-overflow | `(intN)x` | Trap unless `x > MIN - 1` and `x < MAX + 1` as ordered `fcmp`s, which are false for NaN. Use the exactly representable bounds of the source float type. |
| bool / enum | load of a `_Bool` or of an enum with a fixed range | `icmp ugt %b, 1` (or outside the enum's range) traps. |
| vla-bound | `T a[n]` | `icmp sle %n, 0` traps, before the `alloca`. |
| unreachable, return | `__builtin_unreachable()`, falling off a non-void function | `trap` + `unreachable` in place of a bare `unreachable`. |
| builtin | `__builtin_clz(0)`, `__builtin_ctz(0)` | `icmp eq %x, 0` traps before `clz` / `ctz`. |

`trap` is `ud2`, so a checked program dies by `SIGILL`, as clang's do.

### C23 features

Each C23 feature that needs code generation maps to Fir as follows. The test that runs the mapping is named in the last column (`test/fas_fir/c/`).

| C23 | Fir | Test |
|---|---|---|
| `_BitInt(N)`, `unsigned _BitInt(N)` | `iN`, any N up to 2^23 - 1, all integer ops (`Fir_wide` splits the wide ones). ABI as §5: up to 128 bits like `__int128`, wider in memory. | `wide`, `huge` |
| `ckd_add`, `ckd_sub`, `ckd_mul` (`<stdckdint.h>`), mixed operand and result types | Extend both operands to an integer one bit wider than the widest of the three types' ranges needs (`i129` covers every standard type), do the op, `trunc` to the result type, extend back and `icmp eq` with the wide value; the overflow flag is the negation. Same-type signed cases may use `sadd_ovf` & co. instead. | `c23` |
| `<stdbit.h>` (`stdc_leading_zeros`, `_ones`, `trailing_*`, `first_*`, `count_*`, `has_single_bit`, `bit_width`, `bit_floor`, `bit_ceil`) | `clz`, `ctz`, `popcnt` (without `zero_poison`, so 0 gives the width), `xor` with all ones for the `_ones` forms, `shl` for `bit_floor`/`bit_ceil`. | `c23` |
| `#pragma STDC FENV_ACCESS ON`, `<fenv.h>` | Mark every function compiled under the pragma `fenv` (§6; the native backend gives every function this behaviour anyway). Call glibc's `fesetround`, `fetestexcept` & co. | `fenv` |
| `#pragma STDC FENV_ROUND dir` | In an `fenv` function: save the mode with `fegetround`, `fesetround(dir)` at the start of the block, restore on every exit from it (as the VLA `stacksave`/`stackrestore` pair). | `fenv` (the ops in each mode) |
| `_Float16` | `f16` (software arithmetic, SSE ABI). | `f16` |
| `long double` | `f80` (x87). | `f80` |
| `_Complex` | Pairs of scalars in memory; a bare `_Complex T` in a signature is the `complex T` ABI, a struct member a `complex T` field (§5). | `aggabi` |
| `[[unsequenced]]`, `[[reproducible]]`, `[[noreturn]]`, `unreachable()` | Attributes need nothing; `unreachable()` is `unreachable` (or `trap` first, see above). | `ubtrap` |
| VLAs (mandatory again for VM types) | `alloca` of a variable size between `stacksave`/`stackrestore`. | `vla` |
| `thread_local` | `global ... thread_local`. | `tls`, `tlsgd` |
| `<stdatomic.h>`, `_Atomic` | Atomic `load`/`store` orderings, `atomic_rmw`, `cmpxchg`, `fence`, at any size (`Fir_atomic`: odd widths as a `cmpxchg` loop, 16-aligned 16-byte objects inline with `cmpxchg16b`, the rest over 64 bits and `f80` through libatomic, as C), and on vectors (one of 1, 2, 4 or 8 bytes on the integer of its bytes, any other through libatomic on its bytes). | `atomwide`, `atomvec` |
| `memset_explicit` | `memset volatile`. | |
| `alignas`, `alignof` | The `align` of `alloca`, `global`, `load`/`store`; layouts are the front end's. | `aggabi`, `vecabi` |
| `constexpr`, `typeof`, `auto`, `nullptr`, `#embed`, `static_assert` | Front-end only. `#embed` becomes `bytes` in a global initializer. | |

Not supported: `_Float128`, `_Float32x`/`_Float64x` beyond `f80`, and the decimal floats (`_Decimal32/64/128`). They are optional in C23, and Fir has no `f128` or decimal type yet.

## 12. Native backend support status

The i386 backend emits ELF32 relocatable objects for integer and pointer code. It supports the i386 SysV stack calling convention and `regparm` for up to three words in EAX, EDX, and ECX. Variadic functions use the stack convention with a pointer to the next argument as `va_list`. The `code16` target uses the real-mode encoding of the same calling convention, including 32-bit return addresses. Global data relocations use 4-byte absolute fields. Floating-point operations and floating-point, vector, or aggregate parameters and results currently require x86-64.

### x86-64

The generated code uses only baseline x86-64 instructions (SSE2 and x87; no SSE3, SSSE3, SSE4, POPCNT, LZCNT, BMI, FMA or AVX), so it runs on any x86-64 CPU.

**Everything in §2–§7 parses and verifies, but the native backend compiles only a subset.** `fas-fir` reports the rest as `not supported by the native backend yet: ...` or `native backend: ...`. Each gap below has a workaround that needs only supported features.

| Area | Supported natively | Not yet | Workaround |
|---|---|---|---|
| Integer types | Every width. Integers other than i1 i8 i16 i32 i64 are split into i64 limbs before code generation (`Fir_wide`; `fas-fir --legalize` shows the result); division, wide conversions to and from float, and shifts use small helper functions that are added to the module. Atomics of every width (`Fir_atomic`, also on the LLVM path): odd widths up to 64 bits on their i8..i64 container, with add/sub/min/max as a `cmpxchg` loop; wider than 64 bits as `cmpxchg16b` or through libatomic (below) | — | — |
| Float types | f16 (C `_Float16`: computed as f32 and rounded once per operation, `fma` exact, every comparison and conversion; held as 16-bit integers by `Fir_wide`), f32 f64 f80 (x87 extended precision, C `long double`: every op, comparison and conversion, also wide integers to and from f80, and atomics through libatomic) | — | — |
| Vectors | Every vector operation: `Fir_scalarize` rewrites vectors into scalar lanes before code generation, so each lane-wise operation supported on scalars is supported on vectors, as are all reductions, `shuffle`, `extract`/`insert` at any index, `masked_load/store`, `compress`, `expand`, `permute` (one lane load from the vector's stack slot per result lane) and shape-changing `bitcast`. Vector parameters, results and variadic arguments follow the SysV ABI for C vectors (§5). Atomic accesses of vectors are rewritten first by `Fir_atomic`: a vector of 1, 2, 4 or 8 bytes (without pointer lanes) on the integer of its bytes, the lane-wise arithmetic as a `cmpxchg` loop; one of 16 bytes at `align` ≥ 16 on its 128-bit image with `cmpxchg16b` (as for i128, below); any other through libatomic on its bytes | — | — |
| Integer ops | Everything in §6, on scalars and vectors, including `bswap`, `bitrev`, `abs`, `smulh`/`umulh` and the `*_ovf` family | — | — |
| Float ops | Everything in §6, on scalars and vectors: fmin/fmax follow §6 (NaN loses, -0 < +0), `frem` is exact (as C `fmod`, through x87 `fprem`), `fma` is correctly rounded (software helpers: baseline x86-64 has no FMA instruction, and x87 none for f80), `floor ceil ftrunc roundeven` through integer helpers (no SSE4.1 `roundsd`); every op honors the rounding mode and raises the IEEE flags (§6) | — | — |
| fcmp | All 16 predicates, on scalars and vectors | — | — |
| Conversions | All, including plain and `_sat` fptosi/fptoui | — | — |
| Memory | alloca of any size (constant, or variable with any align), `stacksave`/`stackrestore`, load/store (plain, volatile, atomic), ptradd, memcpy/memmove/memset of any size (constant or variable) and any byte, overlap-safe memmove | — | — |
| Atomics | Every `atomic_rmw` operation (min/max/fadd/fsub as a `lock cmpxchg` loop), `cmpxchg`, `fence`, on integers of every width, `ptr`, `f16` (fadd/fsub as a compare-and-swap loop helper), `f32`, `f64` and `f80`. A 16-byte object at `align` ≥ 16 (i65..i128 on the i128 container, a 16-byte vector without pointer lanes on its image) is inline `lock cmpxchg16b` on both backends: every access is a 128-bit compare-and-swap. A load is `cmpxchg(0, 0)`, so it writes, and the memory must be writable. A store, exchange or arithmetic op is a loop whose first guess is 0. This needs a CPU with CMPXCHG16B (x86-64-v2; the LLVM path sets `+cx16`). libatomic does such objects with the same instruction on those CPUs, so the code stays atomic with C code using libatomic. Other integers wider than 64 bits and f80 call libatomic's generic `__atomic_load`/`__atomic_store`/`__atomic_exchange`/`__atomic_compare_exchange` (arithmetic as a compare-exchange loop), as clang does for `_Atomic __int128` and `_Atomic long double` without `-mcx16`, so Fir and C code sharing such an object stay atomic together; link those programs with `-latomic`. Vectors: see Vectors | — | — |
| Calls | Direct and indirect calls; scalar and vector parameters/results with `zext`/`sext`; `f16` and `f80` parameters and results (§5); any number of arguments (stack overflow area); calling variadic functions; `agg` parameters and results with the full SysV classification: fields of any type (integers up to 128 bits, `ptr`, `f16`/`f32`/`f64`/`f80`, vectors), SSEUP, NO_CLASS halves, MEMORY class with any alignment, sret (§5); several results of any types (§5); `returns_twice` (`setjmp`, `vfork`): values survive a second return; spill slots are never shared, and `longjmp` restores the callee-saved registers | — | — |
| Variadic functions | Definitions, local or exported; `va_start`, `va_arg` of integers of any width, `ptr`, `f16`, `f32`, `f64` and `f80` from registers and the stack; structs by value through `...` both ways (`agg(...)` call arguments, `va_arg agg(...)`), including MEMORY class, any field types and alignment, and structs that no longer fit the registers left; vectors through `...` both ways; reading a `va_list` that C passed in, and the reverse | — | — |
| Control flow | jump br switch ret unreachable trap; `asm_goto` (see Inline asm); `indirect_br` and `blockaddr` (also in global initializers): a block address is the block's real code address | — | — |
| Globals | Every linkage and visibility, `readonly`, `extern` (also weak: address 0 when undefined), `bytes`/`zeros`/`reloc ... w8`/`reloc ... pcrel w4` (R_X86_64_PC32, resolved at link time, so a `readonly` table of them stays read-only even in position-independent code); `section "s"` (globals in one section are laid out in order; the linker's `__start_s`/`__stop_s` bound it); `thread_local`, defined or `extern`, in .tdata/.tbss or a named section (a NOBITS one when it is called `.tbss.*` and holds only zeros), and aliases of one (initial-exec TLS in `-c` objects and hosted links, the same in native PIE executables, local-exec in `-no-pie` ones; general-dynamic, through `__tls_get_addr`, in objects for shared libraries, `fas-fir -c -fPIC`, which `dlopen` can load whatever their TLS size; a native executable's `_start` sets up the TLS block when there is a PT_TLS segment) | — | — |
| Symbols | `weak` and `hidden`/`protected` on functions and globals, defined or not; `alias` of functions and globals (with an addend) | — | — |
| Startup | `@main` () or (i32, ptr) → i32; static position-independent executable (the default: `_start` applies the R_X86_64_RELATIVE relocations itself, so there is no TEXTREL and no dynamic loader) or fixed-address static executable (`fas -Wl,-no-pie`, `fas-fir --no-pie`); `-c` objects; libc and its startup with `fas-fir --hosted` (static, `-static-pie` or `-static`, `test/fas_fir/hosted/`) | Shared libraries; libc without `--hosted` (an undefined symbol then says to use it) | Use syscalls, or `--hosted`. |
| Inline asm | `asm` (§6) with every constraint, modifier and clobber listed there. Operands are placed in registers, immediates, frame slots or RIP-relative globals. The templates of a module are rendered once allocation is done and assembled in one run of an external GNU assembler (`$FAS_AS`, else `as --64`, else `$FAS_CC -c -x assembler`), and the machine code is spliced into `.text` with its relocations (calls to and addresses of any symbol, local labels, `%=`). Additional PROGBITS and NOBITS sections and their relocations are kept in the output. AT&T and Intel syntax. `asm_goto` too: `%lN` is the label block's symbol, and the block is placed as a jump target (`test/fas_fir/c/asm.fir`, `test/fas_fir/asm_link.fir`, `test/fas_fir/asm_goto.fir`). `module_asm` (§4): assembled in one run of the same assembler; every allocated section of the result (code, data, .bss, TLS, notes, init/fini arrays, .eh_frame from CFI directives) becomes a section of the object with its symbols, bindings, visibilities and relocations (`test/fas_fir/module_asm.fir`) | `module_asm` with section groups (COMDAT), absolute or common symbols; a statement that defines a global symbol, uses section groups or unsupported section types or flags, or refers directly to a label in another statement | Separate `.s` file. |
| Unwind info | `.eh_frame` for every function and `_start`, so debuggers and the libgcc unwinder walk through Fir frames (`test/fas_fir/c/unwind.fir`) | — | — |
| Debug info | `-g` (`fas -g`, `fas-fir -g`): DWARF 5 line tables from the `loc` table and `!loc` (every file and line, with columns), and one subprogram per function with its source name, linkage name, declaration line and address range, so debuggers set breakpoints at file:line and backtraces show functions and lines; source variables (`var ... at %slot`) with their types and lexical blocks, in frame slots, registers (location lists) or behind a pointer, so debuggers print them (`test/native_debug.sh`, `test/fas_fir/vars.fir`). `-g` never changes the code | Variables tracked by `dbg_value` (shown as optimized out); inlined-call records | — |

Each gap that closes moves from the right column to the left, and `test/fas_fir/` gains a program for it.

**Size limits.** The native backend uses the x86-64 small code model, in which code reaches data and frame slots through 32-bit displacements. So it refuses, with a `native backend: ...` message, a global larger than 2 GiB - 1 or aligned to more than 2 MiB; a stack frame larger than 1.75 GiB (constant allocas each up to 256 MiB go in the frame, and larger or variable ones are allocated at run time); a struct passed or returned by value (`agg`) larger than 256 MiB or aligned to more than 4096; an alloca aligned to more than 4096; and a vector of more than 4096 lanes (`Fir_scalarize` gives every lane its own value). A zero-initialized global goes to `.bss` without its bytes being built, so large ones compile quickly. The linker reports any remaining relocation overflow, for instance a `.bss` larger than 2 GiB in total.

**Refusals, never crashes.** `fas-fir` gives every input one of three outcomes: success (exit 0), a refusal with a `fas-fir: ...` message (exit 1: a parse error with its line, the verifier's list, or a native backend limit), or a usage message (exit 2). An uncaught exception or a `native backend internal error` is a bug. `test/fir_refuse.sh` checks this: known cases, plus `test/fir_refuse.py`, which mutates every `.fir` file in the tests and runs the results through `fas-fir`.

## 13. The `fas-fir` tool

The command line is stable from v0.8: options keep their meaning, and new ones are only added. `fas-fir --help` prints this summary.

```
fas-fir INPUT.fir [-o OUT] [OBJECTS...]      build a static PIE executable (default a.out); .o and .a OBJECTS are linked in
        --no-pie                             a static executable at a fixed address instead (--pie: the default)
        --hosted                             on the C runtime: $FAS_CC's startup files and libc (from its -### link
                                             plan, linked by the Fas linker); libc's _start calls @main
fas-fir -c [-fPIC] INPUT.fir [-o OUT.o]      compile to an ELF object (default: INPUT with .o); -fPIC uses
                                             general-dynamic TLS, for an object that goes into a shared library
        -g                                   with either: DWARF from the loc table (lines, variables, unwind)
fas-fir --check INPUT.fir [-o OUT]           parse + verify, print the canonical text
fas-fir --legalize INPUT.fir [-o OUT]        also split wide/odd integers (Fir_wide), print the result
fas-fir --emit-llvm INPUT.fir [-o OUT]       print the module as LLVM IR
fas-fir --llvm ...                           build (executable or -c) through LLVM ($FAS_CC, default clang)
fas-fir --help | -h | --version
```

- **Output:** `--check`, `--legalize` and `--emit-llvm` print to standard output unless `-o` is given. The modes (`-c`, `--check`, `--legalize`, `--emit-llvm`) exclude each other, and `-o` may appear once.
- **Exit status:** 0 success; 1 the input was refused, with one or more lines starting `fas-fir: ` on standard error (a parse error names `FILE:LINE:`, a verifier error the function and block, a native backend limit the construct, §12); 2 a usage error (an unknown option, a missing argument, options that do not go together), also with a `fas-fir: ` message; 3 an internal error (`fas-fir: internal error: ...`), which is a bug in fas-fir to report. No input makes fas-fir end with an uncaught exception or a signal: `test/fir_refuse.sh` fuzzes for that and `test/fas_fir_cli.sh` checks every option.
- **Input:** `INPUT` may be `-` to read standard input. `--mir` is still accepted, for old scripts, and changes nothing (the native backend is the only non-LLVM path).
- **Installation:** `tools/fas_fir/install.sh` builds and installs `fas-fir` together with `fas-native`, an alias of the Fas compiler (the native backend is the default), into `~/.local/bin`. The binaries and `std/` are copied to `~/.local/share/fas-native`. Rerun the script after pulling changes.
- **Using `std/sys.fas` from Fas:** the syscall stdlib must be reached through a relative `use` path, since absolute paths are rejected. Link the installed copy into your project with `ln -s ~/.local/share/fas-native/std std`, then write `use "std/sys.fas"`.
- **Seeing what Fas emits:** `fas --emit-ir prog.fas -o out.fir` (or `FAS_FIR=check FAS_FIR_DUMP=out.fir fas-native prog.fas -o prog`) writes the Fir of a Fas program. That file compiles again with `fas-fir out.fir`.

## 14. In-memory representation (for the OCaml side)

Each function holds dense tables (`fir.ml`):

- values (definition + type);
- instructions (op + result values);
- blocks (parameters, instruction ids, terminator);
- interned constants.

Debug metadata sits next to the code: the module holds `dtypes`, `scopes` (each scope's parent) and `loc_scopes` (location → scope), and each function a `vars` list whose `home` is the slot value.

Replace-all-uses is O(1) through `Alias` definitions, which readers resolve and `compact` removes. Use lists, dominators (`fir_dom.ml`) and loops are computed on demand. Nothing is global, so functions can be compiled independently. Blocks are numbered densely; `Fir.remove_unreachable_blocks` renumbers them after a pass disconnects some (never in a function whose blocks a `blockaddr` pins).

This layout is the OCaml compiler's, not part of the contract. The self-hosted compiler keeps Fir in memory in its own form (dense 32-bit ids, interned constants, enum opcodes with flag bit sets, flat operand arrays, edges as objects that carry their arguments, a forwarding table for replace-all-uses, no use lists unless a pass builds them) and hands it from the front end to the backend without going through text. The text format is for tools, tests and other front ends; nothing in this file requires a compiler to print and parse it.

Both backends read Fir: the native backend (`src/backend/mir`) and the LLVM backend (`Fir_llvm`, which renders LLVM text). Both follow the C calling convention of §5 with one classifier (`Fir_abi`): the LLVM backend passes an agg in registers as one LLVM argument per eightbyte, an agg in memory as a `byval` pointer and an agg result in memory through `sret`, and it reads `va_arg` of an agg, a vector or an `i128` from the `va_list` itself. It also spells out what LLVM 22 cannot do or gets wrong: funnel shifts, saturating float conversions and integer-to-float conversions on integers wider than 128 bits, and the zero-extension of odd-width stores (§2). Before v0.6 Fas emitted an older LLVM-shaped `Ir` that `Fir_of_ir` converted; that IR and both converters are deleted. `fas --emit-ir` prints a Fas program's Fir text.

## 15. Designed syntax (not implemented yet)

These forms are fixed now so that front ends and passes can plan for them. Until the parser accepts one, using it is a parse error. The roadmap version that implements each is in brackets.

| Form | Meaning |
|---|---|
| `memcpy D, S, N, align A` (also `memmove`, `memset`) [later] | Both addresses are multiples of A, as the `align` of a load or store promises. Optional; the default is 1. |
| `scope N parent P inlined "NAME" [linkage "SYM"] decl L call C` [before the optimizer] | An inlined copy of a function, for the debugger (DWARF `DW_TAG_inlined_subroutine`). `NAME` and `SYM` are the callee's source and symbol names, `L` the `loc` of its declaration, and `C` the `loc` of the call that was inlined. Code whose `loc` names scope N, or a scope inside it, belongs to that copy; the callee's variables become `var` lines with `scope N` (and `arg K` for its parameters). Copies of one callee share `SYM`. A front end never writes these; the inliner does. |
