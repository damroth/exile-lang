# Exile by Example

Exile, one feature at a time. Each section shows a piece of the language
in a short program and names its full version in
[`examples/`](../examples/). Every example has its expected output
beside it in a `.expected` file: `make verify-host` builds each one,
runs it and compares. The sections run from setup and basic syntax
through the type system, enums, generics, traits and modules to calling
C, AmigaOS and the hardware itself.

> The document describes the language as the compiler in this tree
> builds it. `make docs-tutorial` compiles every program in it and runs
> each one that runs on the host against the output shown under it.
> Section 22 is checked another way than the rest: a store to
> `$DFF000` runs on no host, and the chipset is above what vamos
> emulates, so its programs live in [`tests/`](../tests/) and are
> checked by the C they emit. [`CHANGELOG.md`](../CHANGELOG.md) records
> what changed in each release.

---

## 1. What exile is

exile is an experimental programming language for the Amiga. It has two
aims: to make programming for that machine more comfortable than it is
in C, and to have the compiler catch many of the typical mistakes of C
programming. It also keeps the freedom of C where a program needs it:
a plain pointer is an address, and the compiler checks it no more than
a C compiler would.

All of the checking happens while the program is compiled. What the
compiler emits is plain C89 with nothing added for the checks:
`println("Hello, World!")` becomes six lines of C
([section 3](#3-hello-world)), and a module that claims a hardware
register compiles to the same C as one that does not
([section 22](#22-owning-the-hardware---rune-ward-sigil-seal)).

The compiler stops at the C. The binary is made by a C compiler that is
not part of exile: `m68k-amigaos-gcc` for an Amiga from the A500 with
Kickstart 1.3 up, the host's `cc` for the machine you develop on.
`./exilc` calls it for you, and one source builds for both.

The language in short:

- **Functions, `let` bindings and blocks in braces.** A binding is
  assigned once unless it is declared `let mut`. A condition takes no
  parentheses: `if x > 0 { ... }`.
- **Structs, tuples, fixed-size arrays, and enums whose variants carry
  data.** A `match` takes a value apart by its shape and has to cover
  every variant; the compiler names the one an incomplete `match`
  leaves out.
- **Generics and traits, bound at compile time.** `impl Trait for Type`
  gives a type its methods. A generic function is compiled once for each
  type it is used with, so a call through a trait costs what a function
  call costs.
- **Memory with a named owner.** Heap memory comes from an allocator the
  program passes in - `new(a) Point { x: 1, y: 2 }` - and the result is
  an `own *T`, a pointer that owns its allocation. The compiler follows
  the owner through moves and releases the memory where the owner's
  scope ends. `defer` runs a statement at the end of a scope.
- **Modules.** A module is a block or a file. A name it does not mark
  `pub` is private to it.
- **C and AmigaOS.** `extern fn` declares a C function, with C's own
  types where the C side needs them. AmigaOS's library functions are
  called the same way.
- **Hardware by claim.** A module declares the address range it owns and
  the width and direction of each register in it. The compiler refuses
  every other access to that range, and the claim adds nothing to the
  C.

Two limits to know before you start:

- Integer types are 8, 16 and 32 bits wide. There is no 64-bit
  integer.
- The compiler checks ownership: an `own *T` cannot be used after it
  was moved or freed. The address of a variable it follows: a function
  cannot return the address of its own local, nor read one after the
  turn of the loop or the `match` arm that declared the variable. Any
  other plain pointer `*T` gets no such check. It is an address, as in
  C, and the program has to keep what it points at alive
  ([section 10](#10-pointers-and-memory)).

---

## 2. Setup

```sh
git clone --recurse-submodules <repo-url>
cd exile-lang
make compiler     # about 45 s, 1 GB of memory - builds ./exilc
make toolchain    # optional, 30-60 min - the m68k cross-compiler
```

The compiler is written in exile, so building it takes a compiler that
already exists. The repository carries one as `seed/exilc.c`: the C the
compiler emitted for its own source, which the project calls the seed
(elsewhere the name is a bootstrap or stage-0 compiler).
`make compiler` builds the seed with `cc`, has it compile `src/*.exl`
to C, and builds that C into `./exilc`. It needs `make` and a C
compiler. Every `./exilc` below is that binary.

`make compiler` is all you need to write programs and run them on the
machine you develop on. `make toolchain` builds the cross-compiler for
Amiga binaries; until it is built, `--target amiga` stops with a line
that names it.

To check that the compiler reproduces itself:

```sh
make bootstrap-from-seed   # about 1.5 min, needs python3 as well
```

It compiles the compiler's source twice - with the compiler `make
compiler` builds, then with the compiler that came out of that run -
and fails, printing the difference, unless both runs emit the same C
byte for byte.

---

## 3. Hello, World!

<!-- exile run hello
Hello, World!
-->
```rust
fn main() {
    println("Hello, World!");
}
```

[examples/hello_world.exl](../examples/hello_world.exl)

Build it for the host and run it:

```sh
./exilc --target host examples/hello_world.exl -o hello
./hello
```

For the Amiga, once the toolchain is built:

```sh
./exilc --target amiga examples/hello_world.exl -o hello
vamos hello        # or run it on an Amiga, emulated or real
```

`--target c`, the default, stops at the C:

```sh
./exilc --target c examples/hello_world.exl
# writes examples/hello_world.c, next to the source

./exilc --target c --c-out /tmp/hello.c examples/hello_world.exl
# the same C, at a path you choose
```

This is the whole file:

<!-- exile emits hello -->
```c
#include <stdio.h>

int main(void) {
    printf("%s\n", "Hello, World!");
    return 0;
}
```

### The compiler's flags

| flag | what it does |
|---|---|
| `--target c\|host\|amiga` | C only, a host binary through `cc`, or an Amiga binary through `m68k-amigaos-gcc` |
| `-o <path>` | where the binary goes |
| `--c-out <path>` | where the C goes; with `host` or `amiga` the C is kept there beside the binary |
| `--link <file.c>` | a C file to link the binary with ([section 17](#17-calling-c)); may be given more than once |
| `--lib <name>=<dir>` | a library root: `use <name>::m` reads `<dir>/m.exl`, `<dir>` from the working directory, and links `<dir>/m.c` when there is one; may be given more than once |
| `--no-runtime` | links no runtime file: the `--link` files define the `sys_*` functions the program calls ([section 18](#18-allocators)) |
| `--profile core\|standard\|full` | the tier the program is held to ([section 20](#20-profiles-and-tiers)) |
| `--annotate` | a `/* file:line:col */` comment above each function and statement of the C |
| `--show-cc-warnings` | also prints the C compiler's warnings about names the program never uses |
| `--freestanding` | C that links without libc (below) |
| `--emit-tokens`, `--emit-ast`, `--emit-typed-ir` | prints one stage of the compiler and stops |

With `--emit-typed-ir`, `--user-only` leaves the prelude's functions out
and `--after-drop` prints the IR after the move, escape and drop passes,
so the releases the compiler inserted are in it. `./exilc --help` prints
the list.

### Without libc - `--freestanding`

```sh
./exilc --target c --freestanding --c-out out.fs.c examples/freestanding_print.exl

# the object's undefined symbols are the definition of the floor:
cc -ffreestanding -fno-stack-protector -fno-pic -I runtime -c out.fs.c -o out.o
nm -u out.o        # __ex_* helpers, and no libc symbol

# link it with the freestanding runtime and run it:
cc -I runtime out.fs.c runtime/freestanding.c runtime/sys_host.c -o out
./out
```

- The C includes no header. `print`, `println`, `cstr_len` and
  `mem_zero` become calls to `__ex_*` helpers in
  `runtime/freestanding.c`, and a freestanding program reaches the
  machine through five `sys_*` functions: `sys_write` under the
  printing helpers, `sys_alloc` and `sys_free` under the collections,
  `sys_seal_enter` and `sys_seal_exit` under a `seal`
  ([section 22](#22-owning-the-hardware---rune-ward-sigil-seal)).
- No helper prints a float: under the flag, printing one is refused, and
  so is printing a value of a `@debug` type with a float in it.
- The flag changes what the program stands on, not what it means: built
  without it, the same source prints the same bytes.
  `make verify-freestanding-<name>` checks both for an example - the
  object asks for `__ex_*` and `sys_*` symbols only, and the output is
  the `.expected` file's.
- The `sys_*` functions are written once for each floor:
  `runtime/sys_host.c` for the machine you develop on,
  `runtime/sys_amiga.c` for AmigaOS, and `runtime/sys_bare.c` for bare
  hardware, where output goes to the serial port and memory comes from a
  static arena.

[examples/freestanding_print.exl](../examples/freestanding_print.exl)

---

## 4. Syntax

These are the forms every exile function is written in.

<!-- exile run output=next -->
```rust
fn add(a: int, b: int) -> int {
    return a + b;
}

fn greet(name: str) {
    println(name);
}

fn main() {
    let sum = add(3, 4);
    println(sum);
    greet("hi");
}
```

```text
7
hi
```

[examples/functions.exl](../examples/functions.exl)

- A function names the type of each parameter and, after `->`, the type
  it returns. A function without `->` returns nothing, like a `void`
  function in C.
- `let` names a value. Its type is the value's unless it is written:
  `let sum: int = add(3, 4);`.
- A binding is assigned once. `let mut x = ...` lets the program assign
  to `x` again, and to its fields and elements. A parameter takes `mut`
  the same way: `fn f(mut n: int)`. An assignment runs its place before
  its value: in `a[i] = next(&i)` the element written is the one `i`
  named before `next` ran.
- A statement ends with `;`. The last expression of a block, written
  without `;`, is the block's value, and a function whose body ends in
  one returns it without `return`. `if` and `match` give a value the
  same way ([section 6](#6-if-and-else),
  [section 12](#12-enums-and-pattern-matching)).
- The body of `fn`, `if`, `while` and `for` is a block in braces. A
  condition needs no parentheses.
- `print(x)` writes `x`, and `println(x)` writes it and a newline. A
  line can be built from several `print` calls and ended with `println`.
- `//` starts a comment that runs to the end of the line; `/* ... */`
  is a comment that does not nest. `///` documents the item below it
  ([section 21](#21-attributes-)).
- Functions and variables are written `snake_case`, types `PascalCase`
  and constants `SCREAMING_CASE`. This is a convention; the compiler
  does not check it.

### The pipe `|>`

`x |> f(a, b)` is the call `f(x, a, b)`: the value on the left becomes
the first argument of the call on the right. A chain of pipes reads in
the order the value goes through the calls.

<!-- exile run output=next -->
```rust
fn dbl(x: int) -> int { x + x }
fn inc(x: int) -> int { x + 1 }

fn main() {
    println(5 |> dbl);
    let r = 3
        |> dbl()
        |> inc()
        |> dbl();
    println(r);
}
```

```text
10
14
```

- The right side is a function's name or a call, a call through a
  module included: `x |> math::clamp(0, 10)`. Any other expression is
  refused; in `5 |> 1 + 2` the compiler stops at `1`.
- `|>` binds tighter than the arithmetic operators: `2 + 3 |> dbl()` is
  `2 + dbl(3)`, which is 8.
- `3 |> f(4)` compiles to the same C as `f(3, 4)`.

[examples/pipe.exl](../examples/pipe.exl)

---

## 5. Primitive types

The types built into the language are numbers, `bool` and string
literals, each a C type.

| type        | what it is                           | in C |
|-------------|--------------------------------------|------|
| `i8`/`u8`   | 8-bit signed / unsigned integer      | `signed char` / `unsigned char` |
| `i16`/`u16` | 16-bit                               | `short` / `unsigned short` |
| `i32`/`u32` | 32-bit; `int` is another name for `i32` | `long` / `unsigned long` |
| `f32`/`f64` | IEEE 754 single / double precision   | `float` / `double` |
| `bool`      | `true` or `false`                    | `int`, 0 or 1 |
| `str`       | a string literal                     | `const char *` |

There is no 64-bit integer and no integer the size of a pointer. `i64`,
`u64`, `i128`, `u128`, `usize` and `isize` are reserved words, so a
program cannot use them as names; a program indexes and counts with
`i32` and `u32`. `shared` is reserved the same way, for the hardware
model of [section 22](#22-owning-the-hardware---rune-ward-sigil-seal).

C's own `int` is `c_int` in exile, for calling C functions that take
it ([section 17](#17-calling-c)).

A value changes its type only through `as`. A wider type is no
exception: with `a: i8`, `let w: i32 = a;` is refused and
`let w: i32 = a as i32;` is accepted. `as` is a C cast, so narrowing
keeps what C keeps: `1000 as i8` is -24.

<!-- exile run output=next -->
```rust
fn main() {
    let a: i8 = -42;
    let b: u16 = 50000;
    let wide: i32 = a as i32;
    let big: i32 = 1000;
    let narrow: i8 = big as i8;
    println(b);
    println(wide);
    println(narrow);
}
```

```text
50000
-42
-24
```

[examples/integers.exl](../examples/integers.exl)

The operators are C's: arithmetic `+ - * / %`, comparisons
`== != < > <= >=`, unary minus, the bitwise operators below, and `&&`
and `||` on `bool`, whose right operand runs only when the left one
does not decide. There is no `++` or `--` on a number; a counter is
written `i = i + 1;`. Dividing by a zero the source fixes, `x / 0` or
`x % Z` with `const Z: int = 0;`, is refused. `++` joins strings while the program compiles
(below).

### Hexadecimal literals

An integer can be written in hexadecimal: `0x` or `0X`, then digits in
either case. The C gets the value in decimal.

<!-- exile run output=next -->
```rust
fn main() {
    let nl: u8 = 0x0A;            // '\n'
    let upper_a: u8 = 0x41;       // 'A'
    let mask: u32 = 0xDEAD;
    let custom_base: u32 = 0xDFF000;
    println(nl as int);
    println(upper_a as int);
    println(mask as int);
    println(custom_base as int);
}
```

```text
10
65
57005
14675968
```

`0xDFF000` is where the Amiga's custom chips start; turning such an
address into a pointer is in
[section 10](#10-pointers-and-memory).

[examples/hex_literals.exl](../examples/hex_literals.exl)

### Floats - `f32` and `f64`

A literal with a decimal point and digits on both sides of it is an
`f64` (`3.14`, `6.022e23`); `1.5f32` is an `f32`. Its value is the number
of that type nearest to what is written, and a literal past the largest
one is an error. The operators on floats are C's, so a NaN is not equal
to itself. `println` prints a float as C's `%g` does, with six
significant digits.

<!-- exile run output=next -->
```rust
fn main() {
    let pi: f64 = 3.14159;
    let two: f64 = 2.0;
    println(pi / two);
    if pi > two { println(1); } else { println(0); }

    let a: f32 = 1.5f32;
    let b: f32 = 2.25f32;
    println(a + b);

    let i: int = 7;
    let f: f64 = i as f64;
    println(f as int);
}
```

```text
1.57079
1
3.75
7
```

- An `int` and an `f64` do not meet in one operator; one side takes
  `as`. `f64 as int` drops the fraction.
- `%`, the bitwise operators and the shifts take integers only.
- A float has no `Eq` and no `Hash`. A struct with a float field cannot
  derive them, and a float cannot be the key of a `HashMap`.

[examples/floats.exl](../examples/floats.exl)

### Joining strings - `++`

`++` joins two strings while the program compiles. Each side is a string
literal, a chain of them, or `type_name(x)`
([section 13](#13-generics)), and the C gets one literal. A string built
while the program runs needs memory; it comes from a `StringBuilder` and
an allocator ([section 19](#19-prelude-collections)).

<!-- exile run output=next -->
```rust
fn main() {
    let greeting: str = "Hello, " ++ "World!";
    let banner: str = "===" ++ " exile-lang " ++ "===";
    let version: str = "v" ++ "0" ++ "." ++ "4" ++ "." ++ "0";
    println(greeting);
    println(banner);
    println(version);
}
```

```text
Hello, World!
=== exile-lang ===
v0.4.0
```

[examples/string_concat.exl](../examples/string_concat.exl)

### Bitwise operators, shifts and `%`

| operator      | meaning                |
|---------------|------------------------|
| `&` `\|` `^`  | and, or, exclusive or  |
| `~`           | bitwise not (prefix)   |
| `<<` `>>`     | left / right shift     |
| `%`           | remainder              |

They bind tighter than the comparisons: `a & b == c` is
`(a & b) == c`, where C would read `a & (b == c)`. The C the compiler
writes is parenthesised, so it keeps exile's grouping.

<!-- exile run output=next -->
```rust
fn main() {
    let read = 1 << 0;
    let write = 1 << 1;
    let rw = read | write;
    let cleared = rw & ~write;
    println(rw);
    println(cleared);
    println(12 ^ 10);
    println(30 % 8);
}
```

```text
3
1
6
6
```

`|` also separates the variants of an enum and the arms of a `match`
([section 12](#12-enums-and-pattern-matching)); where it stands tells
which it is.

[examples/bitwise.exl](../examples/bitwise.exl)

### Compound assignment - `+=`, `|=` and the rest

Each of the ten binary operators `+ - * / % & | ^ << >>` has an
assignment form: `t op= e` is `t = t op e`, typed the same way. The
place `t` is run once and before `e`, so `v[next()] += 1` calls `next`
once, and the `t` it adds to is the value it had before `e` ran. It is a
statement, never a value: `let x = (a += 1);` is refused, and there is no
`++` or `--`.

<!-- exile run output=next -->
```rust
fn main() {
    let mut flags = 0;
    flags |= 1 << 3;
    flags += 2;
    flags <<= 1;
    let mut v: [int; 2] = [5, 7];
    v[1] *= 3;
    println(flags);
    println(v[1]);
}
```

```text
20
21
```

[examples/compound_assign.exl](../examples/compound_assign.exl)

### Logical not - `!`

`!` negates a `bool`; an integer is refused, and `~` is its bitwise
not. `!a.flag()` is `!(a.flag())`.

<!-- exile run output=next -->
```rust
fn main() {
    let t: bool = true;
    if !t { println(1); } else { println(0); }
    if !(1 == 2) { println(1); } else { println(0); }
}
```

```text
0
1
```

[examples/logical_not.exl](../examples/logical_not.exl)

### Constants - `const`

`const NAME: T = value;` names a value the compiler computes, and the C
gets it as a `#define`. The type is written. The value may use the
operators and the constants declared before it; constants that refer
to each other in a cycle, and a value that does not fit the type, are
refused.

<!-- exile run output=next -->
```rust
const WIDTH: int = 320;
const HEIGHT: int = 256;
const PIXELS: int = WIDTH * HEIGHT;

mod flags {
    pub const READ: int = 1 << 0;
    pub const WRITE: int = 1 << 1;
    pub const RW: int = READ | WRITE;
}

fn main() {
    println(PIXELS);
    println(flags::RW);
}
```

```text
81920
3
```

`size_of(T)` in a constant becomes C's `sizeof`, so a buffer can be
sized by the type it holds.

[examples/constants.exl](../examples/constants.exl)

---

## 6. `if` and `else`

`if` runs one of two blocks, as a statement or to give a value.

<!-- exile run output=next -->
```rust
fn classify(n: int) -> int {
    if n < 0 {
        return -1;
    } else if n == 0 {
        return 0;
    } else {
        return 1;
    }
}

fn main() {
    println(classify(-7));
    println(classify(0));
    println(classify(42));
}
```

```text
-1
0
1
```

A function that returns a value returns it on every path: a path that
ends without `return` is refused.

[examples/if_else.exl](../examples/if_else.exl)

### `if` as a value

Used as a value, `if` needs an `else`, and each branch is one expression
of the same type. A branch with statements in it is refused there; such
a choice is written as an `if` statement.

<!-- exile run output=next -->
```rust
fn label(n: int) -> str {
    if n > 0 {
        "positive"
    } else if n == 0 {
        "zero"
    } else {
        "negative"
    }
}

fn main() {
    let parity = if 7 % 2 == 0 { "even" } else { "odd" };
    println(parity);
    println(label(-3));
}
```

```text
odd
negative
```

`match` gives a value the same way
([section 12](#12-enums-and-pattern-matching)).

[examples/expressions.exl](../examples/expressions.exl)

---

## 7. Loops

A loop repeats a block until something stops it.

<!-- exile run output=next -->
```rust
fn countdown(n: int) {
    let mut i = n;
    while i > 0 {
        println(i);
        i = i - 1;
    }
}

fn main() {
    countdown(3);
}
```

```text
3
2
1
```

[examples/while_loop.exl](../examples/while_loop.exl)

### Ranges - `for i in a..b`

`for i in a..b` runs with `i` from `a` up to `b - 1`; `a..=b` includes
`b`. The end is computed once, before the first pass, and a range whose
end is below its start runs no pass.

<!-- exile run output=next -->
```rust
fn main() {
    let mut s = 0;
    for i in 0..5 {
        s = s + i;
    }
    println(s);

    let mut t = 0;
    for i in 1..=5 {
        t = t + i;
    }
    println(t);
}
```

```text
10
15
```

A range is a value, of type `Range<T>` or `RangeInclusive<T>`:
`let r = 0..5; for v in r { ... }`.

[examples/for_loop.exl](../examples/for_loop.exl)

### `loop`, `break` and `continue`

`loop` repeats its block until a `break` or a `return` leaves it.
`break` leaves the innermost loop and `continue` starts its next pass, in
all three kinds of loop; outside a loop both are refused. In a `for`,
`continue` moves on to the next value.

<!-- exile run output=next -->
```rust
fn main() {
    let mut i = 0;
    loop {
        if i >= 3 { break; }
        println(i);
        i = i + 1;
    }

    let mut sum = 0;
    for n in 0..6 {
        if n == 2 { continue; }
        sum = sum + n;
    }
    println(sum);
}
```

```text
0
1
2
13
```

[examples/loop_break_continue.exl](../examples/loop_break_continue.exl)

### Iterators - `for x in it`

`for x in it` takes values from `it` until its `next` returns
`Option::None`. `it` is any type with an `impl` of the prelude's
`Iterator`:
`trait Iterator { type Item; fn next(*self) -> Option<Self::Item>; }`.
`next` takes `*self` because it moves the iterator on.

<!-- exile run output=next -->
```rust
struct Countdown { n: int }

impl Iterator for Countdown {
    type Item = int;
    fn next(*self) -> Option<int> {
        if self.n <= 0 { return Option::None; }
        let v = self.n;
        self.n = self.n - 1;
        Option::Some(v)
    }
}

fn main() {
    let mut cd = Countdown { n: 4 };
    for x in cd { println(x); }
}
```

```text
4
3
2
1
```

`Vec` and `HashMap` give an iterator with `iter()`, and an iterator has
`map`, `filter`, `take`, `enumerate`, `fold` and `collect`
([section 19](#19-prelude-collections)).

[examples/for_iterator.exl](../examples/for_iterator.exl)

---

## 8. Tuples

A tuple groups a few values without declaring a type for them, most
often to return more than one value from a function.

<!-- exile run output=next -->
```rust
fn min_max(a: int, b: int) -> (int, int) {
    if a < b { return (a, b); }
    return (b, a);
}

fn main() {
    let (lo, hi) = min_max(7, 3);
    println(lo);
    println(hi);

    let (x, y) = (10, 20);
    println(x);
    println(y);
}
```

```text
3
7
10
20
```

A tuple's values are reached by taking it apart in a `let`. In C a
tuple is a struct with the fields `_0`, `_1` and so on.

[examples/tuples.exl](../examples/tuples.exl)

---

## 9. Structs and arrays

A struct holds values under field names, and a fixed-size array holds
`N` values of one type. Both are values: assigning one copies it.

<!-- exile run output=next -->
```rust
struct Point { x: int, y: int }

struct Rect {
    origin: Point,
    width: int,
    height: int,
}

fn main() {
    let p = Point { x: 3, y: 4 };
    println(p.x);

    // `q` is a copy, so changing it leaves `p` as it was.
    let mut q = p;
    q.x = 99;
    println(q.x);
    println(p.x);

    // `..r` fills the fields not named from `r`.
    let r = Rect { origin: p, width: 8, height: 5 };
    let taller = Rect { height: 99, ..r };
    println(taller.height);
    println(taller.width);
}
```

```text
3
99
3
99
8
```

[examples/structs.exl](../examples/structs.exl)

- In C a struct is a struct with its fields in the order they are
  written. It is passed to and returned from a function by value.
- A field is assigned only through a binding declared `let mut`.
- `println` prints integers, floats, `bool`s (as `1` or `0`) and
  strings. A struct gets a printed form from `@debug`
  ([section 21](#21-attributes-)).

### Fixed-size arrays - `[T; N]`

`[T; N]` holds `N` values of type `T`. `N` is part of the type, and it
is an integer literal or a `const`.

<!-- exile run output=next -->
```rust
const ROWS: int = 4;

fn sum(a: *[int; ROWS]) -> int {
    let mut total = 0;
    for i in 0..ROWS {
        total = total + (*a)[i];
    }
    total
}

fn main() {
    let mut data: [int; ROWS] = [10, 20, 30, 40];
    data[1] = 99;
    println(data[1]);
    println(len(data));
    println(sum(&data));

    let zeros: [int; 3] = [0; 3];
    println(zeros[2]);
}
```

```text
99
4
179
0
```

- In C an array is a struct around a C array, so it is copied when it
  is assigned, passed or returned. `sum` takes `&data`, a pointer, to
  read the array without copying it.
- An index the program computes while it runs is not checked against
  `N`, as in C. An index the source fixes - a literal, a constant,
  `len(a)` or arithmetic on them - is checked while the program
  compiles, and one past the array is refused (below). `len(a)` is `N`,
  and the C gets the number.
- `[a, b, c]` lists the elements. `[v; N]` computes `v` once and copies
  it into each of the `N` slots. A `v` that holds an owner
  ([section 10](#10-pointers-and-memory)) is refused
  there, except a variant with no payload: `[Option::None; N]` is a
  table of empty slots.
- An element is assigned only through a binding declared `let mut`.
- An array can be a field of a struct.

<!-- exile refuse output=next -->
```rust
const ROWS: int = 4;

fn main() {
    let data: [int; ROWS] = [10, 20, 30, 40];
    println(data[ROWS]);
}
```

```text
error: index 4 out of array size 4
```

[examples/arrays.exl](../examples/arrays.exl)

---

## 10. Pointers and memory

A pointer is an address, as in C. exile adds a pointer that owns the
memory it points at, so the compiler knows where to release it.

### Pointers - `*T`

`&x` is the address of `x`, of type `*T`, and `*p` is the value `p`
points at. A field is reached through a pointer with `.`, where C writes
`->`.

<!-- exile run output=next -->
```rust
struct Point { x: int, y: int }

fn shift(p: *Point, dx: int, dy: int) {
    p.x = p.x + dx;
    p.y = p.y + dy;
}

fn swap(a: *int, b: *int) {
    let tmp = *a;
    *a = *b;
    *b = tmp;
}

fn main() {
    let mut p = Point { x: 1, y: 2 };
    shift(&p, 10, 20);
    println(p.x);
    println(p.y);

    let mut x = 1;
    let mut y = 2;
    swap(&x, &y);
    println(x);
    println(y);
}
```

```text
11
22
2
1
```

The compiler refuses a function that returns the address of its own
local. It refuses as well to read the address of a variable a loop's
body declares once the turn that declared it is over: the next turn
writes over the variable.

<!-- exile refuse output=next -->
```rust
fn main() {
    let first = 1;
    let mut last: *const int = &first;
    for i in 2..5 {
        let square = i * i;
        last = &square;
    }
    println(*last);
}
```

```text
error: 'last' borrows 'square' past its turn - the loop's next turn writes over 'square' (declare it before the loop, or copy what it holds)
```

Declared before the loop, or read inside it, `square` is there and the
program is accepted, as it is when a `break` leaves the loop with the
address: no other turn follows. What a pattern bound is gone with its arm
([section 12](#12-enums-and-pattern-matching)) and its address is refused
after it the same way.

The compiler follows such an address into a struct, an array or a list,
and out again. Beyond that it does not check a `*T` - one made from a
number, say, or given by a C function: the program keeps alive what the
pointer points at, as a C program does.

[examples/pointers.exl](../examples/pointers.exl)

### Owned pointers - `own *T`

`new(a) T { ... }` allocates a `T` through the allocator `a`
([section 18](#18-allocators)) and gives an `own *T`,
a pointer that owns its allocation. `default_allocator()` is the
allocator over C's `malloc` and `free`, in `runtime/sys_host.c`, which
`./exilc --target host` links into a program that uses it
([section 18](#18-allocators)).

<!-- exile run output=next -->
```rust
struct Point { x: int, y: int }

fn make_point(a: Allocator, x: int, y: int) -> own *Point {
    return new(a) Point { x: x, y: y };
}

fn main() {
    let a = default_allocator();

    let p = new(a) Point { x: 1, y: 2 };
    p.x = 10;
    println(p.x);

    let q = make_point(a, 100, 200);
    defer free(a, q);
    println(q.x);
}
```

```text
10
100
```

- An owner that `new(a)` made in the function is released where its
  name goes out of scope. The program writes no `free` for `p`.
- An owner a call returned is released by the program, with
  `free(a, q)`, here in a `defer` ([section 11](#11-defer)). The
  compiler does not know which allocator made it, and a function that
  neither frees, moves nor returns such an owner is refused:
  `own value 'q' is never consumed`.
- An owner has one user at a time. Passing it to a parameter of type
  `own *T`, storing it in a field or returning it moves it, and the old
  name cannot be used after that: `use of 'p' after it was consumed`.
  Freeing it twice is refused: `double free`.
- Assigning a new owner to a `let mut` name releases the one the name
  held.
- An `own *T` is accepted where a `*T` or a `*const T` is expected, and
  stays the caller's. A `*T` is never accepted where an `own *T` is.

[examples/heap.exl](../examples/heap.exl)

A struct can hold an owner, next to a field `alloc: Allocator` that
says where to release it; a struct with an `own` field and no `alloc`
field is refused. The compiler writes the struct's release and runs it
where the struct's name goes out of scope. Assigning the struct to
another name moves it, as it moves an owner. `a.alloc()` allocates one
value of the type its annotation names.

<!-- exile part buffer -->
```rust
struct Buffer { p: own *int, alloc: Allocator }

fn alloc_buffer(a: Allocator, value: int) -> Buffer {
    let q: own *int = a.alloc();
    let buf = Buffer { p: q, alloc: a };
    *buf.p = value;
    buf
}

fn use_buffer() -> int {
    let a = default_allocator();
    let buf = alloc_buffer(a, 42);
    *buf.p                          // `buf` and its `p` are released after this
}
```

[examples/own_ptr.exl](../examples/own_ptr.exl)

### Writing by index - `p[i] = v`

A `*T` takes a write by index, `p[i] = v`, as in C, and the index is
not checked. A read by index is refused on a `*T`; it takes an array or
a `Slice<T>`, which carry their length.

<!-- exile part fill -->
```rust
fn fill(p: *int, n: int) {
    for i in 0..n {
        p[i] = i * i;
    }
}
```

### An address as a pointer - `int as *T`

`as` turns an integer into a pointer, the way C reaches a fixed address.
Here the address is the start of the Amiga's custom chips, and a struct
lays out the registers there:

<!-- exile run output=next -->
```rust
struct CustomChip {
    bltddat: u16,
    dmaconr: u16,
    vposr:   u16,
    vhposr:  u16,
}

fn main() {
    let cust: *CustomChip = 0xDFF000 as *CustomChip;
    if cust == null { println(1); } else { println(0); }
}
```

```text
0
```

- A pointer does not turn into an integer: `p as int` is refused.
- Such a pointer is a plain `*T`, not `volatile`, so the C compiler may
  merge or drop its reads and writes. A hardware register is declared
  as a `rune` instead
  ([section 22](#22-owning-the-hardware---rune-ward-sigil-seal)).

[examples/int_to_ptr_cast.exl](../examples/int_to_ptr_cast.exl)

### Read-only pointers - `*const T`

Through a `*const T` the program reads a `T` and does not write it; in
C it is `const T *`.

<!-- exile run output=next -->
```rust
struct Point { x: int, y: int }

fn dist_sq(p: *const Point) -> int {
    p.x * p.x + p.y * p.y
}

fn translate(p: *Point, dx: int, dy: int) {
    p.x = p.x + dx;
    p.y = p.y + dy;
}

fn main() {
    let mut q = Point { x: 3, y: 4 };
    let p: *Point = &q;
    println(dist_sq(p));
    translate(p, 1, 1);
    println(dist_sq(p));
}
```

```text
25
41
```

- A `*T` is accepted where a `*const T` is expected. The other way takes
  `as`, as C takes a cast to drop `const`.
- A write through a `*const T`, `*p = v` or `p.field = v`, is refused.
- `let mut p` lets the program point `p` somewhere else; it does not
  make `*const` writable.
- In `p.field = v`, `v` takes no type from the field: `Option::None` or
  a generic call such as `Vec::with_capacity(a, 8)` needs a typed `let`
  first.
- Through a `**T` the field is one `*` away: `(*pp).x` reads it and
  `(*pp).x = v` writes it.

[examples/const_pointers.exl](../examples/const_pointers.exl)

### Slices - `Slice<T>`

A `Slice<T>` is a pointer and a length in one value, a struct of the
prelude: `Slice<T> { ptr: *const T, len: u32 }`. It is passed by value,
as two words.

<!-- exile run output=next -->
```rust
fn sum(s: Slice<int>) -> int {
    let mut total = 0;
    for i in 0 as u32..s.len {
        total = total + s[i];
    }
    total
}

fn main() {
    let arr: [int; 5] = [3, 1, 4, 1, 5];
    let s: Slice<int> = Slice { ptr: &arr[0], len: 5 };
    println(sum(s));
    println(s.len as int);
}
```

```text
14
5
```

- `s[i]` reads `s.ptr[i]`, and `i` is not checked against `len`.
- `len` is a `u32`, so a range over it starts at `0 as u32`.
  `s.length()` gives the same value.
- A slice is written as a struct, `Slice { ptr: &arr[0], len: 5 }`, or
  cut from an array or another slice (below). Its pointer is a
  `*const T`, so nothing is written through a slice.

[examples/slice.exl](../examples/slice.exl)

### Cutting a slice - `a[lo..hi]`

An index that is a range gives a slice instead of an element:
`a[lo..hi]` is `Slice { ptr: &a[lo], len: hi - lo }`, and `a[lo..=hi]`
includes `hi`. It works on an array and on a slice and copies nothing.
A bound computed while the program runs is not checked; an end the
source fixes past an array's size is refused:
`slice end 4 out of array size 3`.

<!-- exile run output=next -->
```rust
fn main() {
    let arr: [int; 6] = [10, 20, 30, 40, 50, 60];

    let mid = arr[1..4];
    println(mid.len as int);

    let s1 = arr[0..6];
    let s2 = s1[2..5];
    println(s2.len as int);

    let r = 2..4;
    let tail = arr[r];
    println(tail.len as int);
}
```

```text
3
3
2
```

`src[start..end]` gives the bytes of a token without copying them.

[examples/sub_slicing.exl](../examples/sub_slicing.exl)

### In-place access - `with x in place { ... }`

`with x in place { ... }` gives a block a pointer to a variable, a field
or an element, and the pointer ends with the block.

<!-- exile run output=next -->
```rust
fn main() {
    let mut arr: [int; 5] = [10, 20, 30, 40, 50];

    with x in arr[2] { *x = 999; }
    println(arr[2]);

    with x in arr[0] {
        let old = *x;
        *x = old * 2;
        println(old);
    }
    println(arr[0]);
}
```

```text
999
10
20
```

- `x` is a `*T`. Reached through a slice it is a `*const T`, and a
  write through it is refused.
- The place is a variable, a field, an index or a `*p`. The value of a
  call is refused there: it has no place to point at.
- After the block `x` does not exist, so the pointer cannot outlive the
  block. `with` does not move what it points at.
- The body is a block of statements. An expression left at its end is
  not a value of the block; it is refused as a statement with no effect.

[examples/scoped_projection.exl](../examples/scoped_projection.exl)

---

## 11. `defer`

`defer` puts the cleanup of a resource next to the code that takes it.
The deferred statement runs when the block it is written in ends: at its
closing brace, or on a `return`, `break`, `continue` or `try` that
leaves the block. Several defers in one block run last first.

<!-- exile run output=next -->
```rust
fn lifo() {
    defer println("third");
    defer println("second");
    defer println("first");
    println("body");
}

fn early_exit(n: int) -> int {
    defer println("outer cleanup");
    if n > 0 {
        defer println("inner cleanup");
        return n * 2;
    }
    return 0;
}

fn main() {
    lifo();
    println("---");
    println(early_exit(5));
}
```

```text
body
first
second
third
---
inner cleanup
outer cleanup
10
```

A defer in a loop's body runs at the end of each pass, a pass that
`continue` cuts short included:

<!-- exile run output=next -->
```rust
fn main() {
    for i in 0..3 {
        defer println("end of pass");
        if i == 1 { continue; }
        println(i);
    }
}
```

```text
0
end of pass
end of pass
2
end of pass
```

[examples/defer.exl](../examples/defer.exl)

`return;` leaves a function that returns nothing, and the pending
defers run on the way out:

<!-- exile part process -->
```rust
fn process(skip: bool) {
    defer cleanup();
    if skip { return; }     // cleanup() still runs
    work();
}
```

In `main`, `return;` ends the program with exit code 0 and `return 3;`
with exit code 3.

A defer can run a block:

<!-- exile part deferblock -->
```rust
defer { println("a"); println("b"); println("c"); }
```

An owner that `new(a)` made in the function needs no `defer`
([section 10](#10-pointers-and-memory)). A `defer` releases an owner a
call returned, and a resource that is not memory:

<!-- exile part deferfree -->
```rust
let q = make_point(a, 100, 200);   // an owner the call returned
defer free(a, q);                  // runs on every way out of the block
```

The owners a block declared are released where it ends, before its defers
run. So a defer that reads what one of them holds, through a slice or a
`str` taken from it earlier, is refused:

<!-- exile refuse output=next -->
```rust
fn main() {
    let name = String::with_str(default_allocator(), "Amiga");
    let text = name.as_str();
    defer println(text);
    println("body");
}
```

```text
error: defer body reads 'text', a view of 'name', but 'name' is auto-dropped before deferred code runs - read it before the defer, or copy what it reads
```

---

## 12. Enums and pattern matching

An enum is a type whose value is one of a set of named variants, and
`match` takes such a value apart by its variant.

<!-- exile part direction -->
```rust
enum Direction {
    North
    | South
    | East
    | West
}
```

`|` separates the variants, and the first has none in front of it. The
arms of a `match` are separated the same way.

A variant can carry data, by position or by field name, and one enum can
mix the two. A `match` covers every variant and gives a value, so it can
stand after `return`:

<!-- exile run output=next -->
```rust
enum Shape {
    Square
    | Circle(int)
    | Rect(int, int)
    | Triangle { base: int, height: int }
}

fn area(s: Shape) -> int {
    return match s {
        Shape::Square => 1
        | Shape::Circle(r) => r * r * 3
        | Shape::Rect(w, h) => w * h
        | Shape::Triangle { base, height } => base * height / 2
    };
}

fn main() {
    println(area(Shape::Square));
    println(area(Shape::Circle(3)));
    println(area(Shape::Rect(4, 5)));
    println(area(Shape::Triangle { base: 6, height: 4 }));
}
```

```text
1
27
20
12
```

The patterns:

- by position: `Shape::Circle(r)` binds `r` to the `int`;
- by field name: `Shape::Triangle { base: b, height: h }`;
- by field name, short: `Shape::Triangle { base, height }` binds
  `base` and `height`;
- `_` matches anything and binds nothing.

A pattern can match a variant inside a variant, to any depth:

<!-- exile part shapes -->
```rust
enum Tree {
    Leaf(int)
    | Node(Shape)
}

fn kind(t: Tree) -> int {
    return match t {
        Tree::Leaf(n)                  => n
        | Tree::Node(Shape::Circle(r))   => r
        | Tree::Node(Shape::Square)      => 0
        | Tree::Node(Shape::Rect(w, h))  => w + h
        | Tree::Node(Shape::Triangle { base, height }) => base + height
    };
}
```

Coverage is checked through the nesting, so this `match` needs no `_`.
Without the `Shape::Square` arm the compiler names the case left out:
`non-exhaustive 'match': pattern 'Node(Square)' is not covered`. An arm
that earlier arms already cover is refused as unreachable.

### Or-patterns

Variants that share an arm are listed in its head, separated by `|`:

<!-- exile part token -->
```rust
enum Token { Plus | Minus | Star | LParen | RParen | Ident }

fn category(t: Token) -> int {
    match t {
        Token::Plus | Token::Minus | Token::Star => 1
        | Token::LParen | Token::RParen          => 2
        | Token::Ident                           => 3
    }
}
```

Before `=>`, `|` separates the alternatives; after an arm's value it
separates the arms.

- An alternative binds no name. A payload that is bound takes an arm of
  its own.
- An or-pattern stands at the top of an arm: `O::F(I::X | I::Y)` is
  refused.

[examples/or_patterns.exl](../examples/or_patterns.exl)

### Guards

`pattern if condition =>` takes the arm only when the condition holds,
and the pattern's names can be used in the condition:

<!-- exile part number -->
```rust
enum Number { Whole(int) | Zero }

fn describe(n: Number) -> int {
    match n {
        Number::Whole(v) if v > 0 => 1
        | Number::Whole(v) if v < 0 => 2
        | Number::Whole(_)          => 3
        | Number::Zero              => 0
    }
}
```

A guarded arm does not count toward coverage: the arms without a guard
cover every variant on their own, here `Number::Whole(_)`.

[examples/pattern_guards.exl](../examples/pattern_guards.exl)

### Blocks as arms

An arm's body can be a block of statements:

<!-- exile part shapes -->
```rust
fn area_v2(s: Shape) -> int {
    match s {
        Shape::Square => 1
        | Shape::Circle(r) => {
            let r2 = r * r;
            (r2 * 314) / 100
        }
        | Shape::Rect(w, h) => w * h
        | Shape::Triangle { base, height } => {
            let a = base * height;
            a / 2
        }
    }
}
```

- Where the `match` gives a value, the block ends with an expression
  without `;`, and that is the arm's value. Where the `match` is a
  statement, the block needs no such expression.
- A name declared in one arm can be declared again in another. Inside
  the block where a name is visible, a nested block included, it cannot
  be declared again.
- What a pattern binds is gone where its arm ends. Its address, kept in
  a variable from outside the arm or given as the arm's value, is refused
  after it: `'p' borrows 'n' past its arm`.

[examples/multi_stmt_match.exl](../examples/multi_stmt_match.exl),
[examples/enums.exl](../examples/enums.exl)

### Integers and characters as patterns

`match` takes an integer as well. A character literal is the value of
its byte, `'a'` is 97, in a pattern, a comparison or arithmetic. Such a
`match` compiles to a C `switch`.

<!-- exile part kind -->
```rust
enum Kind {
    Space
    | Newline
    | Other(u8)
}

fn classify(b: u8) -> Kind {
    match b {
        ' ' | '\t' => Kind::Space
        | '\n' | '\r' => Kind::Newline
        | _ => Kind::Other(b)
    }
}
```

- Alternatives become stacked `case` labels.
- The last arm is `_` or a name, since the integers cannot all be
  listed.
- A literal given twice, and a literal that does not fit the type
  (`300` against a `u8`), are refused.

[examples/literal_match.exl](../examples/literal_match.exl)

`true` and `false` are patterns too:

<!-- exile part parity -->
```rust
fn parity_word(n: int) -> str {
    return match n % 2 == 0 {
        true => "even"
        | false => "odd"
    };
}
```

The two cover a `bool`: a `_` after them is refused as unreachable, and
a `match` with only one of them is refused as not covering the other.

[examples/bool_match.exl](../examples/bool_match.exl)

### Views - `view`

A `view` is a function that sorts its argument into named cases, and a
`match` on the argument's type can use the cases as patterns:

<!-- exile part sign -->
```rust
view Sign(n: int) -> Negative | Zero | Positive {
    if n < 0 { return Sign::Negative; }
    if n == 0 { return Sign::Zero; }
    return Sign::Positive;
}

fn classify(n: int) {
    match n {
        Sign::Negative => { println(-1); }
        | Sign::Zero => { println(0); }
        | Sign::Positive => { println(1); }
    }
}
```

- The compiler makes an enum `Sign` of the cases and a function
  `Sign(n: int) -> Sign`, and a `match` with `Sign` arms calls it on
  its value. The arms cover the `match` when they name every case.
- A case can carry a payload, `Large(int)`, and the function can be
  called by itself: `let s = Sign(-4);`.
- A view takes one argument, and a `match` uses one view.

[examples/active_patterns.exl](../examples/active_patterns.exl)

### Recursive enums - `new(a) Expr::Lit(3)`

`new(a) Enum::Variant(args)` allocates an enum value and gives an
`own *Enum`, so a variant can hold a value of its own enum:

<!-- exile run output=next -->
```rust
enum Expr {
    Lit(int)
    | Add(own *Expr, own *Expr)
}

fn eval(e: *const Expr) -> int {
    match *e {
        Expr::Lit(n) => n
        | Expr::Add(a, b) => eval(a) + eval(b)
    }
}

fn main() {
    let a = default_allocator();
    let lhs = new(a) Expr::Lit(40);
    let rhs = new(a) Expr::Lit(2);
    let root = new(a) Expr::Add(lhs, rhs);
    println(eval(root));
}
```

```text
42
```

- `eval(root)` passes an `own *Expr` to a `*const Expr` parameter:
  `eval` reads the tree, and `root` stays the caller's.
- In `match *e`, `a` and `b` are views of the children the node still
  owns. `eval` passes them on to be read; moving one out, to a parameter
  of type `own *Expr`, is refused as a move of a view.
- The tree needs no release function: `lhs` and `rhs` move into the
  `Add` node, `root` owns the tree, and at the end of `main` each node
  is released once, its children before it.
- An enum whose variants own at most one value of the same enum, a
  list, is released by a loop, however long it is:
  [`owned_list.exl`](../examples/owned_list.exl) releases 50 001 nodes.
  A tree, with a variant that owns two, is released by recursion, so
  releasing a deep tree takes C stack in proportion to its depth. An
  `Arena` releases a whole tree with one `free`
  ([section 18](#18-allocators)).
- A variant with positional fields is allocated this way;
  `new(a) E::V { f: 1 }` for a variant with named fields is refused.

[examples/enum_heap_box.exl](../examples/enum_heap_box.exl)

---

## 13. Generics

A generic function or type is written once for any type, and the
compiler writes it out in C once for each type it is used with.

<!-- exile run output=next -->
```rust
struct Pair<A, B> {
    fst: A,
    snd: B,
}

fn id<T>(x: T) -> T {
    return x;
}

fn main() {
    let p = Pair { fst: 5, snd: "hi" };
    println(p.fst);

    println(id(42));
    if id(true) { println(1); }
}
```

```text
5
42
1
```

The C has two functions for `id`, `ex_id_i32` and `ex_id_bool`, one for
each type it is called with, and each call goes straight to its own.

The type arguments come from the call: from the arguments, or from the
type the result is given. They are not written at the call; `id::<int>(3)`
is refused.

<!-- exile run output=next -->
```rust
fn make_null<T>() -> *T {
    return null;
}

fn main() {
    let p: *int = make_null();
    if p == null { println(1); }
}
```

```text
1
```

[examples/generics.exl](../examples/generics.exl) | [examples/generic_methods.exl](../examples/generic_methods.exl)

- A generic struct can hold another, `struct Wrapper<T> { inner: Cell<T> }`,
  and point at itself, `struct Node<T> { next: *Node<T>, v: T }`.
- A function can take a generic struct and find `T` in the argument:
  `fn f<T>(p: Pair<T, int>) -> T`.
- `..base` ([section 9](#9-structs-and-arrays)) works on a generic struct
  too, and the base decides the instance.
- Methods of a generic struct are in [section 14](#14-methods).

A struct's fields cannot name a larger instance of the struct.
`struct G<T> { next: *G<G<T>> }` would need `G<G<int>>` for `G<int>`,
then `G<G<G<int>>>`, without end, and C needs one struct for each. It is
refused where it is declared, used or not:
`polymorphic recursion: 'G<T>' names 'G<G<T>>'`.

### Type aliases - `type`

`type Name = T;` gives a type a second name, and `type Name<T> = ...`
one with parameters. Both names are the same type, and the C has only
the first.

<!-- exile run output=next -->
```rust
type Word = u32;
type Id<T> = T;
type Twice<T> = Id<T>;

fn takes(w: Word) -> u32 { return w; }
fn pick(x: Twice<int>) -> int { return x; }

fn main() { println((takes(7 as u32) as int) + pick(35)); }
```

```text
42
```

- `Word` is `u32`: a value passes from one name to the other with no
  cast. A type kept apart from its representation is written as a
  struct.
- An alias given the wrong number of arguments is refused:
  `type alias 'Id' expects 1 generic argument(s), got 2`.
- An alias that leads back to itself, directly
  (`type A = B; type B = A;`) or through another type
  (`type A = Vec<A>;`), is refused where it is used.
- An alias may not take the name of a prelude type: `type Vec = int;`
  is refused.
- What stands after the `=` is read where the alias is written. After
  `type Bag = Item;` at the top level, a module that says `Bag` gets the
  top level's `Item`, also when it declares an `Item` of its own.
- An alias is known at the top level of the file that holds `main`. An
  alias written in a module is refused as an unknown type where it is
  used, in that module too:

<!-- exile refuse output=next -->
```rust
mod units {
    pub type Word = u32;
    pub fn widen(w: Word) -> int { w as int }
}

fn main() { println(units::widen(5 as u32)); }
```

```text
error: unknown type 'Word'
```

A `type` inside a trait or an impl is an associated type, a different
thing ([section 15](#15-traits)).

[examples/type_alias.exl](../examples/type_alias.exl)

### `Option`, `Result` and `try`

`Option<T>` and `Result<T, E>` are enums of the prelude, there in every
program. `?T` is another name for `Option<T>`.

<!-- exile run output=next -->
```rust
fn first_or(d: int, opt: ?int) -> int {
    return opt orelse d;
}

fn incr(o: ?int) -> ?int {
    let v = try o;
    return Option::Some(v + 1);
}

fn main() {
    let some: ?int = Option::Some(7);
    let none: ?int = Option::None;

    println(first_or(99, some));
    println(first_or(99, none));

    let bumped = incr(some);
    println(bumped orelse 0);
    let nothing = incr(none);
    println(nothing orelse 0);
}
```

```text
7
99
8
0
```

- `try e` gives the value inside `Option::Some` or `Result::Ok`. On
  `Option::None` or `Result::Err` it returns from the function at once,
  with that value, so the function returns the same kind: a `try` on an
  `Option` in a function that returns `int` is refused.
- `e orelse d` gives the value inside `e`, or `d`. It works on a
  `Result` too.

### Type names - `type_name(e)`

`type_name(e)` is the name of `e`'s type, a string literal the compiler
writes into the C. `e` is not run.

<!-- exile run output=next -->
```rust
fn dbg<T>(label: str, x: T) -> T {
    println(label);
    println(type_name(x));
    return x;
}

fn main() {
    let a: i8 = 5;
    println(type_name(a));
    println(type_name(42));

    let r: Result<int, str> = Result::Ok(7);
    println(type_name(r));

    let _v: int = dbg("v:", 42);
    let _s: str = dbg("v:", "text");
}
```

```text
i8
i32
Result<i32, str>
v:
i32
v:
str
```

- A literal without a type is an `i32`.
- In a generic function each copy has its own name: `dbg` prints `i32`
  for one call and `str` for the other.
- `null` has no type of its own and is refused. Every other expression
  has one: a struct, an enum, a pointer (`*i32`), a generic instance
  (`P<i32>`).
- The name is a string constant, so it joins others with `++`
  ([section 5](#5-primitive-types)): `type_name(x) ++ "!"`.

[examples/type_name.exl](../examples/type_name.exl)

---

## 14. Methods

Methods are the functions of a type, written in an `impl` block and
called with `.`. A method is private to its `impl` unless it is `pub`;
visibility in full is in [section 16](#16-modules).

<!-- exile run output=next -->
```rust
struct Point { x: int, y: int }

impl Point {
    pub fn origin() -> Point {
        return Point { x: 0, y: 0 };
    }

    pub fn area(self) -> int {
        return self.x * self.y;
    }

    pub fn shift(*self, dx: int, dy: int) {
        self.x = self.x + dx;
        self.y = self.y + dy;
    }
}

fn main() {
    let mut p = Point::origin();
    p.shift(3, 4);
    println(p.area());

    let q: *Point = &p;
    println(q.area());

    println(Point::area(p));
}
```

```text
12
12
12
```

[examples/methods.exl](../examples/methods.exl)

- A method without `self` is called on the type: `Point::origin()`.
- `self` takes a copy of the value. `*self` takes a pointer, through
  which the method changes the caller's struct, and `*const self` a
  pointer the method only reads through. Their type is the `impl`'s;
  written out, `self: *Point` means the same.
- `p.shift(3, 4)` passes `&p`, so `p` is declared `let mut`.
  `q.area()` on a pointer reads through it. The dot goes through one
  pointer: on a `**T` the call is `(*pp).area()`.
- `Point::area(p)` is the same call as `p.area()`.

### Methods of a generic struct

`impl<A, B> Pair<A, B>` gives every instance of `Pair` its methods. The
C gets a method only for the instances that call it.

<!-- exile run output=next -->
```rust
struct Pair<A, B> { fst: A, snd: B }

impl<A, B> Pair<A, B> {
    pub fn first(self) -> A { return self.fst; }
    pub fn second(self) -> B { return self.snd; }

    pub fn swap(self) -> Pair<B, A> {
        return Pair { fst: self.snd, snd: self.fst };
    }
}

fn main() {
    let p = Pair { fst: 42, snd: true };
    println(p.first());
    let q = p.swap();
    println(q.second());
}
```

```text
42
42
```

`swap` returns the instance with the parameters the other way round,
`Pair<bool, int>`. A generic `impl` takes `*self` the same way.

[examples/generic_impl.exl](../examples/generic_impl.exl)

---

## 15. Traits

A trait names methods that several types provide, so that a generic
function can call them on any of those types.

<!-- exile run output=next -->
```rust
trait Shape {
    fn area(self) -> int;
    fn perimeter(self) -> int;
}

struct Rect { w: int, h: int }
struct Square { side: int }

impl Shape for Rect {
    fn area(self) -> int { self.w * self.h }
    fn perimeter(self) -> int { (self.w + self.h) * 2 }
}

impl Shape for Square {
    fn area(self) -> int { self.side * self.side }
    fn perimeter(self) -> int { self.side * 4 }
}

fn main() {
    let r = Rect { w: 3, h: 5 };
    println(r.area());
    let sq = Square { side: 6 };
    println(sq.perimeter());
}
```

```text
15
24
```

- `impl Shape for Rect` gives the bodies. It has every method the trait
  names, with the trait's signature, and no other: a missing method, an
  extra one and another signature are refused.
- `r.area()` is a call of `Rect__area` in the C, as a method of
  [section 14](#14-methods) is.
- A trait of your own may have the name of a prelude trait and is still
  another trait. `==` asks for the prelude's `Eq`, `for` for its
  `Iterator` and `println` for its `Display`, whatever traits of those
  names the program declares.

### Bounds - `<T: Trait>`

`<T: Shape>` lets a generic function be called only with a type that
implements `Shape`. Another type is refused at the call, in a line that
names the bound: `type 'Dot' does not implement trait 'Shape' (required
by bound 'T: Shape' on 'total')`.

<!-- exile part total_area -->
```rust
fn total_area<T: Shape>(a: T, b: T) -> int {
    a.area() + b.area()
}

fn main() {
    let r  = Rect { w: 3, h: 5 };
    let r2 = Rect { w: 2, h: 2 };
    println(total_area(r, r2));         // 15 + 4 = 19
}
```

- The bound is what the caller has to give. The body is checked once for
  each type the function is called with, that type in place of `T`, so
  it can use what the type has beyond the bound: with `T` = `Rect`,
  `a.w` compiles.
- `T: Eq + Hash` asks for both traits.

### Default methods

A trait method written with a body is a default: an `impl` without the
method takes the default, and one with it replaces it. The default can
call the type's other methods of the trait.

<!-- exile part bbox -->
```rust
trait Shape {
    fn area(self) -> int;
    fn perimeter(self) -> int;
    fn bbox(self) -> int { self.area() + self.perimeter() }
}
```

With the two `impl`s above, neither of which defines `bbox`,
`r.bbox()` is `15 + 16`, 31.

### Supertraits

`trait Tagged: Named { ... }` asks every type that implements `Tagged`
to implement `Named` as well, in an `impl` before or after it. Without
one, the `impl Tagged` is refused:
`'Tagged' requires supertrait 'Named', but 'S' does not implement it`.

[examples/traits.exl](../examples/traits.exl)

### Associated types

A trait can name a type that each `impl` chooses: `type Item;` in the
trait, `type Item = int;` in the `impl`, and `Self::Item` in the
signatures. The C has only the chosen types.

<!-- exile part assoc -->
```rust
trait Iterator {
    type Item;
    fn next(*self) -> Option<Self::Item>;
}
```

In a generic function bound by the trait, `I::Item` is the type the
argument's `impl` chose: `fn first<I: Iterator>(it: *I) -> Option<I::Item>`
returns an `Option<int>` for an iterator of `int`.

The prelude has this very trait, and `for` asks for the prelude's. A
program that wants `for` over a type of its own writes the `impl` alone;
a `trait Iterator` declared again is another trait of that name.

[examples/associated_types.exl](../examples/associated_types.exl),
[examples/assoc_projection.exl](../examples/assoc_projection.exl)

### Lambdas and closures

A lambda is a function written where it is used, `|x: int| -> int x + 1`,
its body one expression.

<!-- exile run output=next -->
```rust
fn run_unary<F: |int|->int>(f: F, x: int) -> int { f(x) }

fn main() {
    let base = 10;
    let bump = |x: int| -> int x + base;
    println(run_unary(bump, 5));
}
```

```text
15
```

- A lambda that names variables around it is a closure. It holds a copy
  of each, taken when it is made, in a struct on the stack; nothing is
  allocated. `[&base] |x: int| -> int x + base` holds a `*const`
  pointer to `base` instead of a copy.
- `<F: |int|->int>` asks for a function from `int` to `int`. It is the
  prelude trait `Fn1` with `Arg = int` and `Output = int` (`Fn0` and
  `Fn2` take none and two), and a struct with an `impl Fn1`, whose
  method is `fn call(*const self, x: int) -> int`, is taken the same
  way. `f(x)` calls it.
- A lambda that names no variable around it is also a C function, and
  goes where a `fn(int) -> int` is expected.
- A lambda given straight to a method is a closure, so a method whose
  parameter is a `fn(int) -> int` refuses it (the program below); bound
  to a `let` first, it is taken. A method with an `F: |int|->int`
  parameter takes one straight: `v.iter().map(|x: int| -> int x + 1)`.
- A lambda cannot name a type parameter of the function, impl or method
  around it: `|y: T| -> int 1` inside `fn g<T>` is refused.
- A lambda written in a module sees what a function written there sees,
  the module's private items included, and a bare name means what it
  means in that function.

<!-- exile refuse output=next -->
```rust
struct Counter { n: int }

impl Counter {
    pub fn apply(self, f: fn(int) -> int) -> int { f(self.n) }
}

fn main() {
    let c = Counter { n: 3 };
    println(c.apply(|x: int| -> int x + 1));
}
```

```text
error: argument 1 of 'Counter::apply': expected fn(i32) -> i32, got __closure_0
```

[examples/lambdas.exl](../examples/lambdas.exl),
[examples/closures_a2.exl](../examples/closures_a2.exl),
[examples/closure_byref.exl](../examples/closure_byref.exl),
[examples/fn_trait.exl](../examples/fn_trait.exl)

### Writing values as text - `Display` and `Debug`

`Display` and `Debug` are prelude traits that write a value as text
into a `StringBuilder` ([section 19](#19-prelude-collections)) the
caller owns, so a value and the values inside it write into one buffer.

<!-- exile part display -->
```rust
struct Point { x: int, y: int }

impl Display for Point {
    fn fmt(*const self, out: *StringBuilder) {
        out.push_str("Point { x: ");
        out.push_int(self.x);
        out.push_str(", y: ");
        out.push_int(self.y);
        out.push_byte('}' as u8);
    }
}
```

- `Display` is written by hand, as `fmt(*const self, out: *StringBuilder)`.
  `@derive(Display)` is refused.
- `@derive(Debug)` ([section 21](#21-attributes-)) writes a method
  `fmt_debug` for a struct or an enum, which writes the fields:
  `P { x: 7, y: -42 }`.
- A field's own `fmt` writes into the same buffer: `self.lo.fmt(out)`.

[examples/display.exl](../examples/display.exl),
[examples/derive_debug.exl](../examples/derive_debug.exl)

---

## 16. Modules

A module gathers functions and types under one name, and decides which
of them the rest of the program sees.

In one file a module is a block:

<!-- exile run output=next -->
```rust
mod math {
    pub fn double(n: int) -> int { return n * 2; }
    fn bump(n: int) -> int { return n + 1; }
    pub fn double_then_bump(n: int) -> int {
        return bump(double(n));
    }
}

pub use math::double;

fn main() {
    println(math::double(21));
    println(double(15));
}
```

```text
42
30
```

[examples/modules.exl](../examples/modules.exl)

A module can also be a file of its own:

```text
my_project/
├── main.exl
└── lib.exl
```

<!-- exile run files output=next -->
```rust
// lib.exl
pub fn greet(name: str) { print(salute()); println(name); }
fn salute() -> str { "hello, " }

// main.exl
use lib::*;

fn main() { greet("world"); }
```

```text
hello, world
```

[examples/multi_file/](../examples/multi_file/)

- A name without `pub` is private to its module. From outside,
  `math::bump(1)` is refused: `function 'math::bump' is private to module
  'math'`. A struct and a module inside a module are private the same
  way, and `pub mod inner { ... }` makes the inner one visible.
- `use foo::bar;` loads the module in `foo/bar.exl`, beside the file
  that says it, and its items are called `bar::f()`. `use lib::*;`
  brings every public item of `lib.exl` in under its own name.
- `pub use math::double;` gives an item a short name, here and in the
  files that load this one. A file module is loaded first:
  `use foo::bar; pub use bar::f;`.
- `pub use lib::*;` passes every public item of a file module on, so one
  file can gather several into a prelude of its own
  ([examples/reexport.exl](../examples/reexport.exl)). An inline module's
  items are passed on one by one.
- A type's static method is called by the type's name inside the
  type's module, `Point::origin()`, and by the module's path elsewhere,
  `geo::Point::origin()`, where it needs `pub`.
- Inside a module the name of a type or a trait means the nearest one
  declared: the module's own, then that of the module around it, and so
  on out to the top level. A prelude type of the name comes last. It
  makes no difference that one of them is a struct and another an enum:

<!-- exile run output=next -->
```rust
struct Item { weight: int }

mod shop {
    pub enum Item { Apple | Pear(int) }
    pub fn price(i: Item) -> int {
        return match i { Item::Apple => 80 | Item::Pear(ripe) => 100 + ripe };
    }
}

fn main() {
    let mine = Item { weight: 7 };
    println(shop::price(shop::Item::Pear(3)) + mine.weight);
}
```

```text
110
```

---

## 17. Calling C

exile calls C functions by declaring them, with C's own types where the
C side needs them, and C calls back into exile through function
pointers. Every `extern` declaration stands in a module named `raw`
(`mod raw { ... }` or `pub mod raw { ... }`); outside one it is
refused.

<!-- exile run link=examples/ffi_stub.c output=next -->
```rust
pub mod raw {
    extern fn add(a: int, b: int) -> int;
    extern fn shout();
}

fn main() {
    println(raw::add(40, 2));
    raw::shout();
}
```

```text
42
HEY
```

The bodies of `add` and `shout` are C, in
[examples/ffi_stub.c](../examples/ffi_stub.c), linked with
`--link examples/ffi_stub.c`.

[examples/ffi.exl](../examples/ffi.exl)

### C's types - `c_int` and the others

exile's `int` is C's `long`. A C function that takes C's own `int`, or
another C type, is declared with these:

| exile      | C                              |
|------------|--------------------------------|
| `c_char`   | `char` (its sign is the C compiler's choice) |
| `c_schar`  | `signed char`                  |
| `c_uchar`  | `unsigned char`                |
| `c_short`  | `short`                        |
| `c_ushort` | `unsigned short`               |
| `c_int`    | `int`                          |
| `c_uint`   | `unsigned int`                 |
| `c_long`   | `long`                         |
| `c_ulong`  | `unsigned long`                |
| `c_void`   | `void`, used only as `*c_void` |

<!-- exile run output=next -->
```rust
pub mod raw {
    extern fn putchar(c: c_int) -> c_int;
}

fn main() {
    raw::putchar(72 as c_int);            // 'H'
    raw::putchar(10 as c_int);            // '\n'
}
```

```text
H
```

[examples/ffi_libc.exl](../examples/ffi_libc.exl) | [examples/ctypes.exl](../examples/ctypes.exl)

### C headers, types, constants and variables

`@c_include` puts an `#include` into the C, and each kind of name a
header gives has its `extern` form:

<!-- exile part ffi_full -->
```rust
@c_include("ffi_full_stub.h")

pub mod raw {
    extern struct Library;                     // used only through `*Library`
    extern type ULONG;                         // a type the header defines
    extern const PRETEND_VERSION: ULONG;       // a constant the header defines
    extern var DOSBase: *Library;              // a C global

    // called `open_lib` in exile, `PretendOpenLibrary` in the C
    extern fn open_lib as PretendOpenLibrary(name: str, version: ULONG) -> *Library;

    // variadic: the format string and the arguments are the caller's to match
    extern fn print_f as printf(fmt: str, ...) -> c_int;
}
```

- An `extern struct` without fields is used only through a pointer; a
  `Library` by value is refused.
- `as` gives a C function a name of exile's own.
- An `extern var` can also be marked `chip`, for memory a device reads
  or writes; that belongs to
  [section 22](#22-owning-the-hardware---rune-ward-sigil-seal).

[examples/ffi_full.exl](../examples/ffi_full.exl) | [examples/ffi_opaque.exl](../examples/ffi_opaque.exl)

### Function pointers

A function's name is a value of type `fn(c_int) -> c_int`, so C can be
handed an exile function to call:

<!-- exile run link=examples/ffi_callback_stub.c output=next -->
```rust
pub mod raw {
    extern fn apply_int as ffi_apply_int(x: c_int, f: fn(c_int) -> c_int) -> c_int;
}

fn double_it(x: c_int) -> c_int { return x + x; }

fn main() {
    println(raw::apply_int(21, double_it) as int);

    let f: fn(c_int) -> c_int = double_it;
    println(f(50) as int);
}
```

```text
42
100
```

[examples/ffi_callback.exl](../examples/ffi_callback.exl)

### AmigaOS libraries

A call into an AmigaOS library is declared like any C function, inside
`mod raw`. `@amiga_lib(SysBase)` names the library base it goes through
and `@reg(a1)` the register each argument travels in; both record the
call's shape for the reader, and the C is the same with them and
without them. The call itself goes through the library's stub in
`amiga.lib`.

<!-- exile part amiga_lib -->
```rust
@amiga_lib(SysBase)
extern fn open_library as OpenLibrary(
    @reg(a1) name: *c_char,
    @reg(d0) version: ULONG
) -> *Library;
```

[examples/amiga_hello.exl](../examples/amiga_hello.exl) opens
`dos.library`, writes to its output and closes it.

---

## 18. Allocators

An allocator is a value the program passes to whatever allocates, so the
code that allocates does not decide where the memory comes from.

The prelude's `Allocator` is a struct of three fields:
`state: *c_void`, `alloc_fn: fn(*c_void, u32) -> *c_void` and
`free_fn: fn(*c_void, *c_void, u32)`. `a.alloc()` allocates one value of
the type its result is given, and `a.free(p)` releases it, passing the
size back to `free_fn`. An allocator can be written in exile:

<!-- exile run output=next -->
```rust
pub mod raw {
    extern fn malloc(n: c_ulong) -> *c_void;
    extern fn free(p: *c_void);
}

fn counted_alloc(_state: *c_void, n: u32) -> *c_void {
    print("alloc ");
    println(n as int);
    return raw::malloc(n as c_ulong);
}

fn counted_free(_state: *c_void, p: *c_void, n: u32) {
    print("free ");
    println(n as int);
    raw::free(p);
}

fn main() {
    let a = Allocator { state: null, alloc_fn: counted_alloc, free_fn: counted_free };
    let p: own *int = a.alloc();
    *p = 7;
    println(*p);
    a.free(p);
}
```

```text
alloc 8
7
free 8
```

- The size goes back to `free_fn` because an allocator that keeps no
  record of its blocks needs it to release one.
- `a.alloc()` takes its type from the annotation:
  `let p: own *int = a.alloc();`.
- `default_allocator()` is the allocator over C's `malloc` and `free`,
  written in `runtime/sys_host.c`. `./exilc --target host` links that
  file into a program that calls it, and `--target amiga` links
  `runtime/sys_amiga.c`. The file is looked for in `$EXILE_RUNTIME`
  when that is set; otherwise in `runtime/` of the working directory,
  then in `runtime/` beside `exilc`. `--no-runtime` leaves the `sys_*`
  functions to the files given with `--link`.

An allocator can also come from C, as here from
[examples/allocator_demo_stub.c](../examples/allocator_demo_stub.c):

<!-- exile run link=examples/allocator_demo_stub.c output=next -->
```rust
pub mod raw {
    extern fn make_c_allocator() -> Allocator;
}

fn main() {
    let a = raw::make_c_allocator();

    let p: own *int = a.alloc();
    if p != null {
        *p = 42;
        println(*p);
    }
    a.free(p);
}
```

```text
42
```

The `free` stands after the `if`, so `p` is released on both paths. An
owner freed on one branch and kept on the other is refused, because the
compiler releases owners at fixed places in the C, with nothing recorded
at run time:

<!-- exile refuse output=next -->
```rust
fn main() {
    let a = default_allocator();
    let p: own *int = a.alloc();
    if p != null {
        *p = 42;
        println(*p);
        a.free(p);
    }
}
```

```text
error: 'p' is moved out on one branch but stays owned on the other — auto-drop is static (no runtime drop flags); consume it on every path or on none
```

[examples/allocator_demo.exl](../examples/allocator_demo.exl)

### Arenas - `Arena`

An `Arena` takes one buffer from an allocator, hands out pieces of it,
and releases the whole buffer at once where the arena's name goes out of
scope. It suits a tree of many small nodes that all die together.

<!-- exile run output=next -->
```rust
enum Expr {
    Lit(int)
    | Add(*Expr, *Expr)         // nodes in an arena point at each other with `*`
}

fn lit(ar: *Arena, v: int) -> *Expr {
    let n: *Expr = ar.alloc_borrowed();
    *n = Expr::Lit(v);
    return n;
}

fn main() {
    let a = default_allocator();
    let mut ar = Arena::with_capacity(a, 4096 as u32);
    let n = lit(&ar, 42);
    match *n { Expr::Lit(v) => { println(v); } | _ => { } }
}
```

```text
42
```

- `ar.alloc_borrowed()` gives a `*T` of the type its result is given.
  The node belongs to the arena, so nothing releases it by itself, and
  the program writes no `free` for it.
- When the buffer is used up, `alloc_borrowed()` gives `null`.
- The arena's buffer is an `own *u8` field, released as any owner is
  ([section 10](#10-pointers-and-memory)). The nodes are used while the
  arena is alive; the compiler does not check that.

[examples/arena.exl](../examples/arena.exl)

---

## 19. Prelude collections

The prelude's collections hold their values in memory from an
allocator, and release it where the collection's name goes out of scope.

`StringBuilder`, `String`, `Vec<T>` and `HashMap<K, V>` each own a
buffer ([section 10](#10-pointers-and-memory)): assigning one moves it,
and it is released at the end of its scope. `String` also has `free()`,
which releases it before then. The collections are written in exile in
the prelude, and only the allocator's two functions are C.

### `StringBuilder`

A `StringBuilder` is a buffer of bytes the program appends to. The
`fmt` methods of [section 15](#15-traits) write into one.

<!-- exile run output=next -->
```rust
fn main() {
    let a = default_allocator();
    let mut sb = StringBuilder::with_capacity(a, 16 as u32);
    sb.push_str("Hi ");
    sb.push_int(2026);
    sb.push_byte('!' as u8);
    println(sb.length() as int);
    let v = sb.as_slice();
    println(v[0] as int);
}
```

```text
8
72
```

- Its methods: `with_capacity`, `push_byte`, `push_str`, `push_int`
  (the number in decimal), `length` and `as_slice`. The buffer grows as
  it is written.
- `as_slice()` gives a read-only `Slice<u8>` of the bytes.

[examples/string_builder.exl](../examples/string_builder.exl)

### `String`

A `String` is a string the program owns, ending in a NUL byte, so
`as_str()` gives a C string.

<!-- exile run output=next -->
```rust
fn main() {
    let a = default_allocator();
    let s = String::with_str(a, "Hello, exile!");
    println(s.length() as int);

    let mut sb = StringBuilder::with_capacity(a, 16 as u32);
    sb.push_str("built ");
    sb.push_int(2026);
    let b = String::build(sb);
    println(b.length() as int);
    println(b.as_str());
}
```

```text
13
10
built 2026
```

- Its methods: `with_str`, `empty`, `build`, `length`, `as_slice`,
  `as_str` and `free`.
- `String::build(sb)` takes the builder's buffer without copying it, and
  `sb` cannot be used after.
- `eq`, `hash` and `clone` work on the text: two `String`s with the same
  text are equal, and `clone` allocates a copy.

[examples/string.exl](../examples/string.exl)

### `Vec<T>`

A `Vec<T>` is an array that grows.

<!-- exile run output=next -->
```rust
fn main() {
    let a = default_allocator();
    let mut v: Vec<int> = Vec::with_capacity(a, 8 as u32);
    v.push(10); v.push(20); v.push(30);
    println(v.length() as int);
    match v.get(1 as u32) {
        Option::Some(x) => { println(x); }
        | Option::None  => { println(-1); }
    }
    let mut sum = 0;
    for x in v.iter() { sum = sum + x; }
    println(sum);
}
```

```text
3
20
60
```

- Its methods: `with_capacity`, `length`, `push`, `get`, `as_slice` and
  `iter`.
- `get(i)` gives the element in `Option::Some`, or `Option::None` past
  the end.
- `iter()` gives an iterator, so `for x in v.iter()` works
  ([section 7](#7-loops)).

An element that owns nothing, such as an `int`, comes out of `get` and
`for` as a copy. An element that owns memory, such as a `String`, comes
out as a view of what the `Vec` still holds: the program reads it where
it is, and `clone()` makes a `String` of its own.

<!-- exile run output=next -->
```rust
fn keep(s: String) { println(s.length() as int); }

fn main() {
    let a = default_allocator();
    let mut words: Vec<String> = Vec::with_capacity(a, 8 as u32);
    words.push(String::with_str(a, "one"));
    words.push(String::with_str(a, "three"));
    for w in words.iter() { println(w.as_str()); }
    let Option::Some(first) = words.get(0 as u32) else { return; };
    keep(first.clone());
}
```

```text
one
three
3
```

Moving such an element out, to a parameter or into another collection
with `push`, is refused, since the `Vec` would release it again:

<!-- exile refuse output=next -->
```rust
fn keep(s: String) { println(s.length() as int); }

fn main() {
    let a = default_allocator();
    let mut words: Vec<String> = Vec::with_capacity(a, 8 as u32);
    words.push(String::with_str(a, "one"));
    let Option::Some(first) = words.get(0 as u32) else { return; };
    keep(first);
}
```

```text
error: cannot move 'first' - it is a view of what a collection or a pointer's target still owns, so moving it would release that owner twice; read it where it is, or take the owner out with a call that hands it over
```

Returning one from the function that declared the `Vec` is refused too,
since the `Vec` is released when that function ends:

<!-- exile refuse output=next -->
```rust
fn longest(a: Allocator) -> String {
    let mut words: Vec<String> = Vec::with_capacity(a, 8 as u32);
    words.push(String::with_str(a, "one"));
    words.push(String::with_str(a, "three"));
    let Option::Some(w) = words.get(1 as u32) else { return String::empty(a); };
    return w;
}

fn main() {
    let s = longest(default_allocator());
    println(s.as_str());
}
```

```text
error: cannot return a view of what 'words' holds - 'words' is released when the function ends, and the caller would read freed memory; take it out first with 'replace' (let mut o = m; replace(&o.text, Option::None) hands it over), or return a copy
```

`return w.clone();` gives the caller a `String` of its own. A view of
what the caller holds, such as an element of a `Vec` that came in through
a pointer, can be returned.

[examples/vec.exl](../examples/vec.exl)

### Iterator adapters

An iterator ([section 7](#7-loops)) is changed by adapters, which make
a new iterator over it, and used up by `fold` or `collect`.

<!-- exile run output=next -->
```rust
fn main() {
    let a = default_allocator();
    let mut v: Vec<int> = Vec::with_capacity(a, 8 as u32);
    v.push(10); v.push(20); v.push(30);

    let scale: int = 10;
    let m = v.iter().map(|x: int| -> int x * scale);
    let mut sum: int = 0;
    for x in m { sum = sum + x; }
    println(sum);
}
```

```text
600
```

- `map(f)` and `filter(p)` take a lambda or a value with an `impl Fn1`
  ([section 15](#15-traits)); `take(n)` stops after `n` items and
  `enumerate()` gives `(u32, item)` pairs.
- `fold(init, f)` combines the items, `f` taking two arguments, and
  `collect(a)` puts them into a new `Vec` allocated through `a`.
- The adapters allocate nothing: counted with an allocator of the
  program's own, a chain of `filter`, `map` and `fold` makes no
  allocation, and `collect` makes one.
- Each adapter is a struct of the prelude (`Map<I, F>`, `Take<I>`, ...),
  and `Map { inner: v.iter(), f: ... }` builds one by hand.

Over a `Vec` whose elements own memory, the closure gets each element
as a view, as `for` does: it reads the element where it is, and moving
it on is refused. A `map` that builds new values, `clone()` included,
gives values the program owns.

<!-- exile run output=next -->
```rust
fn main() {
    let a = default_allocator();
    let mut words: Vec<String> = Vec::with_capacity(a, 8 as u32);
    words.push(String::with_str(a, "one"));
    words.push(String::with_str(a, "three"));
    let total = words.iter()
        .map(|w: String| -> u32 w.length())
        .fold(0 as u32, |acc: u32, n: u32| -> u32 acc + n);
    println(total as int);
}
```

```text
8
```

`collect` of such views is refused, because the new `Vec` would hold the
owners the first one holds:

<!-- exile refuse output=next -->
```rust
fn main() {
    let a = default_allocator();
    let mut words: Vec<String> = Vec::with_capacity(a, 8 as u32);
    words.push(String::with_str(a, "one"));
    let copies: Vec<String> = words.iter().collect(a);
    println(copies.length() as int);
}
```

```text
error: cannot collect views of what a collection still owns - the new collection would hold each owner the first one holds, and both would release it; collect what the elements hold that owns nothing, or build the owners the new collection needs
```

[examples/combinator_map.exl](../examples/combinator_map.exl),
[examples/combinator_filter.exl](../examples/combinator_filter.exl),
[examples/combinator_take_enumerate.exl](../examples/combinator_take_enumerate.exl),
[examples/combinator_fold_collect.exl](../examples/combinator_fold_collect.exl)

### `HashMap<K, V>`

A `HashMap<K, V>` finds a value by its key. `K` implements `Hash` and
`Eq`.

<!-- exile run output=next -->
```rust
fn main() {
    let a = default_allocator();
    let mut m: HashMap<int, int> = HashMap::with_capacity(a, 8 as u32);
    m.insert(1, 100);
    m.insert(2, 200);
    if m.contains(2) { println(1); } else { println(0); }
    match m.get(1) {
        Option::Some(v) => { println(v); }
        | Option::None => { println(-1); }
    }
    m.remove(1);
    println(m.length() as int);
}
```

```text
1
100
1
```

- Its methods: `with_capacity`, `length`, `contains`, `get`, `insert`,
  `remove` and `iter`.
- `iter()` gives `(K, V)` pairs:
  `for kv in m.iter() { let (k, v) = kv; ... }`.
- A `HashMap<String, int>` finds a key by its text, since `String`'s
  `eq` and `hash` work on the text.

[examples/hashmap.exl](../examples/hashmap.exl)

### Strings - `mod str`

`mod str` works on `str` values, which are C strings.

<!-- exile run output=next -->
```rust
fn main() {
    let a = "hello";
    if a == "hello" { println(1); } else { println(0); }
    println(str::length(a) as int);
    println(str::cmp(a, "world"));
    println(str::hash("a") as int);
    let b = str::as_bytes(a);
    println(b[0] as int);
}
```

```text
1
5
-15
97
104
```

- `==` and `!=` on two `str` compare the text, through `str::eq`.
- `str::length` is C's `strlen`; `str::cmp` is negative, zero or
  positive, as C's `strcmp` is; `str::as_bytes` gives a `Slice<u8>` of
  the bytes.

[examples/str_ops.exl](../examples/str_ops.exl)

`str::from_slice` goes the other way, from bytes to a `str`:

<!-- exile run output=next -->
```rust
fn main() {
    let a = default_allocator();
    let mut ar = Arena::with_capacity(a, 1024 as u32);

    let src = "fn greet";
    let bytes = str::as_bytes(src);
    let kw = str::from_slice(&ar, bytes[0..2]);
    let name = str::from_slice(&ar, bytes[3..8]);

    println(kw);
    println(name);
}
```

```text
fn
greet
```

- `str::from_slice(arena, slice)` copies the bytes into the arena and
  ends them with a NUL. A lexer keeps names as slices of its source and
  makes each into a `str` once.
- The `str` lives as long as the arena, and needs no `free`. The arena
  is sized for all the strings it will hold.

[examples/str_from_slice.exl](../examples/str_from_slice.exl)

---

## 20. Profiles and tiers

A profile says how much of the language a program allows itself, so the
compiler warns where a program for a small machine uses a feature that
costs code.

```sh
./exilc --profile core     ...
./exilc --profile standard ...
./exilc --profile full     ...
```

`full` is the default for `--target c` and `--target host`, and
`standard` for `--target amiga`. The profile changes warnings only: the
C is the same under all three.

What it warns about today is a generic function the program declares.
Each type a generic function is used with adds a copy of its body to the
C ([section 13](#13-generics)), so a generic function counts as `full`
and is warned about, at each call, under `core` and `standard`:
`generic fn 'id' is tier=full but compiled under --profile=core; each
instantiation adds a body copy`. `@tier(core)` or `@tier(standard)` on
the function sets its tier, and a profile at that tier or above accepts
it without a warning.

<!-- exile run output=next -->
```rust
@tier(core)     fn id<T>(x: T) -> T { return x; }
@tier(standard) struct Pair<A, B> { fst: A, snd: B }
@tier(full)     enum Maybe<T> { Just(T) | Nothing }

fn main() {
    println(id(42));
    let p = Pair { fst: 1, snd: 2 };
    println(p.fst);
    let m: Maybe<int> = Maybe::Just(7);
    println(match m { Maybe::Just(n) => n | Maybe::Nothing => 0 });
}
```

```text
42
1
7
```

This program compiles without a warning under every profile.
`@tier` is accepted on a struct and an enum too, and changes nothing
there today.

[examples/tier.exl](../examples/tier.exl)

---

## 21. Attributes (`@...`)

An attribute tells the compiler something about a declaration that its
signature does not: `@name` or `@name(args)`, written before the
declaration.

| attribute                     | on                          | what it does                                                       |
|-------------------------------|-----------------------------|--------------------------------------------------------------------|
| `@must_use`                   | `fn`, `enum`                | warns where the function's result, or a value of the enum, is discarded |
| `@derive(Trait, ...)`         | `struct`, `enum`            | writes the `impl` of `Eq`, `Hash`, `Clone` or `Debug`              |
| `@move`                       | `struct`                    | makes a value usable once: after it is moved, its name is refused  |
| `@escapes`                    | `fn`                        | lets the function return the address of its own storage            |
| `@debug`                      | `struct`, `enum`            | gives the type a printed form, so `println(v)` prints it            |
| `@tier(core\|standard\|full)` | `fn`, `struct`, `enum`      | the declaration's tier ([section 20](#20-profiles-and-tiers))      |
| `@c_include("path.h")`        | the top level               | puts `#include "path.h"` into the C ([section 17](#17-calling-c))  |
| `@reg(d0..d7\|a0..a6)`        | a parameter of an `extern fn` | the register an AmigaOS call takes it in; the C is the same ([section 17](#17-calling-c)) |
| `@amiga_lib(BaseName)`        | `extern fn`                 | the AmigaOS library base of the call; the C is the same ([section 17](#17-calling-c)) |
| `@doc("text")`                | any declaration             | a documentation string, checked to be a string and then dropped    |

### `@must_use`

`@must_use` on a function makes a call whose result is thrown away a
warning:

<!-- exile run warns output=next
7:5: warning: call result is `@must_use`; bind it or use `let _ = ...`
-->
```rust
@must_use
fn classify(n: int) -> int {
    return n;
}

fn main() {
    classify(19);                        // warns

    let r: int = classify(19);
    println(r);

    let _ignored: int = classify(19);
}
```

```text
19
```

On an enum it makes any value of the enum thrown away a warning,
whichever function made it. `Option<T>` and `Result<T, E>` are marked
this way in the prelude, so a discarded `Result` warns:

<!-- exile run warns output=next
7:5: warning: unused 'Result<i32, str>' value (marked `@must_use`); bind it or use `let _ = ...`
-->
```rust
fn try_div(n: int, d: int) -> Result<int, str> {
    if d == 0 { return Result::Err("div by zero"); }
    return Result::Ok(n / d);
}

fn main() {
    try_div(10, 0);                      // warns

    let _ = try_div(10, 0);

    let Result::Ok(q) = try_div(10, 2) else { return; };
    println(q);
}
```

```text
5
```

- A result is kept by binding it, `let r = call();`, or thrown away on
  purpose with `let _ = call();` or a name that starts with `_`.
- `@must_use` stands on a `fn` or an `enum`; on a struct, an `impl` or
  a `mod` it is refused.

### `@debug`

`println` prints numbers, `bool` and strings. A struct or an enum
marked `@debug` is printed too, field by field:

<!-- exile run output=next -->
```rust
@debug
struct Point { x: int, y: int }

@debug
enum Shape {
    Circle(int)
    | Rect { w: int, h: int }
}

fn main() {
    let p = Point { x: 3, y: 4 };
    println(p);

    println(Shape::Circle(5));
    println(Shape::Rect { w: 8, h: 2 });
}
```

```text
Point { x: 3, y: 4 }
Shape::Circle(5)
Shape::Rect { w: 8, h: 2 }
```

- Each field is a number, a `bool`, a `str`, a pointer (printed as C's
  `%p` prints it) or a type marked `@debug`. A tuple, a function pointer
  or an opaque C type is refused: `field 't' of type (i32, i32) is not
  debug-able (mark the type `@debug`, or remove `@debug` from the
  struct)`.
- A generic struct prints with its type arguments:
  `Pair<i32, bool> { fst: 1, snd: true }`.
- `println(v)` ends the line and `print(v)` does not, as for a number.

[examples/debug_attr.exl](../examples/debug_attr.exl)

### `@derive(...)`

`@derive(Trait, ...)` on a struct or an enum writes the `impl` a
programmer would write by hand, and the derived type meets bounds like
any other:

<!-- exile run output=next -->
```rust
@derive(Eq, Hash, Clone)
struct Point { x: int, y: int }

fn all_equal<T: Eq>(a: T, b: T) -> bool { a.eq(b) }

fn main() {
    let p = Point { x: 3, y: 4 };
    let q = Point { x: 3, y: 4 };
    if all_equal(p, q.clone()) { println(1); } else { println(0); }
}
```

```text
1
```

- `Eq` compares field by field, and `ne` comes with it.
- `Hash` combines the fields' hashes. `Hash` asks for `Eq`, so deriving
  `Hash` alone is refused.
- `Clone` copies the value.
- `Debug` writes `fmt_debug`, which writes the value as text into a
  `StringBuilder` ([section 15](#15-traits)). `@derive(Display)` is
  refused.

[examples/derive.exl](../examples/derive.exl),
[examples/derive_debug.exl](../examples/derive_debug.exl)

### `@move`

A struct marked `@move` is used once: passing it by value, assigning it
or calling a method that takes `self` moves it, and the name is refused
after that. A method that takes `*const self` reads it without moving
it.

<!-- exile refuse output=next -->
```rust
@move
struct Buf { n: int }

fn make_buf() -> Buf { return Buf { n: 1 }; }
fn sink(b: Buf) { println(b.n); }       // takes b

fn main() {
    let b = make_buf();
    sink(b);
    sink(b);
}
```

```text
error: use of 'b' after it was consumed at 9:10 (move-marked types are use-at-most-once — borrow with '&b' / take '*const Buf' or clone to keep the source live)
```

A struct with an `own` field is used once without the mark
([section 10](#10-pointers-and-memory)); the prelude's collections are
such structs. `@move` is for a type that owns no memory and still must
not be copied.

### `@escapes`

A function that returns the address of its own local is refused, and
so is one that returns it inside a struct:

<!-- exile refuse output=next -->
```rust
fn make() -> Slice<int> {
    let arr: [int; 3] = [1, 2, 3];
    return Slice { ptr: &arr[0], len: 3 as u32 };
}
```

```text
error: returning a value that embeds the address of a local binding — the local goes out of scope at the end of its enclosing block, leaving the caller with a dangling borrow.  Wrap the storage in a caller-owned region, return a copy / `String::with_str(...)` instead of a borrow, or — for arena/region-allocated returns — mark the fn `@escapes` (forward-compat hatch)
```

- An address that came in through a parameter can be returned, since
  the caller owns what it points at. An address pushed into a `Vec` of
  the same function is accepted.
- `@escapes` on the function accepts such a return. It is meant for
  memory the compiler does not see the owner of, such as an arena's;
  the program then answers for the memory, as it does for a `*T`.

[examples/escape_pass.exl](../examples/escape_pass.exl)

### `@doc("...")` and `///`

`///` lines and `@doc("...")` attach documentation to a declaration.
The compiler checks that `@doc` has a string, and keeps neither in the
C.

<!-- exile part doc -->
```rust
/// Doubles its input.
/// Lines stack.
fn dbl(x: int) -> int { x + x }

@doc("Adds two integers - the explicit attribute form.")
fn add(a: int, b: int) -> int { a + b }

/// A point in 2D space.
struct Point { x: int, y: int }
```

[examples/doc_comments.exl](../examples/doc_comments.exl)

---

## 22. Owning the hardware - `rune`, `ward`, `sigil`, `seal`

exile declares the Amiga's hardware registers: what each one is, which
module owns it, and which writes have to happen with no interrupt
between them. The compiler checks every access against the
declarations, and the C holds the accesses and nothing else.

In C a register is a pointer: nothing records that `$DFF040` belongs to
the blitter driver, nothing makes the access `volatile`, and nothing
notices when two writes that belong together are split by an interrupt.
In exile each of those is a declaration. A module claims a range of
addresses, and the claim exists only while the program compiles.

### `rune` - one register, with its width and direction in the type

A `rune` names one hardware register: its address, the width of an
access, and whether the program may read it, write it, or both. Its
element is a register: an integer (`u8` to `i32`, or a C integer type),
an `addr`, or a fixed array of one, a register file. Anything else is
refused where it is named.

<!-- exile c copper -->
```rust
rune cop1lc:  u32 at 0xDFF080 write;   // COP1LC - the copper list pointer
rune copjmp1: u16 at 0xDFF088 write;   // COPJMP1 - strobe to restart it

fn program_copper(list_addr: u32) { cop1lc.write(list_addr); }
fn start_copper()                 { copjmp1.strobe(); }

fn main() { program_copper(4096); start_copper(); }
```

A rune at file scope is a `const` pointer in the C, named like a
`const`: `ex_` at the root, the module's path inside a module (`m__r`).
It is reached by its bare name in its own module and below. Like a
function, a module's rune is the module's own unless it is declared
`pub rune`; then another module reaches it as `m::r`, and without `pub`
it is refused: `rune 'm::r' is private to module 'm'`.

<!-- exile emits copper lines -->
```c
volatile unsigned long *const ex_cop1lc = (volatile unsigned long *)14676096UL;
volatile unsigned short *const ex_copjmp1 = (volatile unsigned short *)14676104UL;
```

Every rune is `volatile` in the C. `.write(v)` is one store of the
rune's width, and `.strobe()`, for a register whose write only matters
for its timing, is a store of zero: `*ex_copjmp1 = 0;`.

The direction is part of the type, so it is checked:

<!-- exile refuse output=next -->
```rust
fn main() {
    rune cop1lc: u32 at 0xDFF080 write;
    cop1lc.write(cop1lc.read());
}
```

```text
error: cannot read a write-only rune
```

A rune is a value. `write rune<u16>` is a type, so a register passes to
a function as a register:

<!-- exile part burst -->
```rust
fn burst(r: write rune<u16>) { r.write(64); }
```

A generic function can take the element from its caller:
`fn get<T>(r: read rune<T>) -> T` takes `T` from the rune it is given,
and `fn first<T>(r: read rune<[T; 2]>) -> T` a register file's element.
Only the element comes from the caller; the size is written out, and
the direction is checked against the rune passed in.

The programs above are compiled. The `volatile` accesses are also run:
[tests/rune/ram_roundtrip.exl](../tests/rune/ram_roundtrip.exl) points a
rune at a cell in RAM, writes, reads back and compares, built at `-O2`
for the 68000 and run in an emulator.

The address is RAM because a chipset register cannot be read back in an
emulator: at `0xDFF180`, COLOR00, the run would show the syntax and
check nothing. In RAM the store can be read back, so the numbers that
print are the numbers that reached memory. The address does not change
what a rune does: one access, at the declared width, that the C compiler
may not drop, widen or reorder, as the C above shows.

[tests/rune/](../tests/rune/)

### `ward` - a block of registers

Registers come in blocks, and the NDK describes them as one large
`struct Custom` at `$DFF000`. A `ward` is such a struct whose layout the
compiler checks.

<!-- exile c ward -->
```rust
ward Custom {
    bltcon0: u16 at 0x040 write;
    bltsize: u16 at 0x058 write;
}

fn main() {
    ward custom: Custom at 0xDFF000;
    custom.bltcon0.write(0x09F0);
    custom.bltsize.write(64);
}
```

The instance takes no storage. The program above emits two stores and
nothing else:

<!-- exile emits ward lines -->
```c
*((volatile unsigned short *)(14675968UL + 64UL)) = 2544;
*((volatile unsigned short *)(14675968UL + 88UL)) = 64;
```

The base and the offset stay apart in the C, so the register is still
readable there.

A field is a rune, with a rune's width, direction and one store per
write. The ward adds the layout, and the layout is checked: two fields
that overlap are refused.

<!-- exile refuse output=next -->
```rust
ward Bad {
    a: u32 at 0x00 write;
    b: u16 at 0x02 write;
}
```

```text
error: ward 'Bad' fields 'a' [0, 4) and 'b' [2, 4) overlap
```

[tests/ward/](../tests/ward/)

### `sigil` - the claim, and who holds it

A rune or a ward says what a register is. A `sigil` names a range of
addresses as a resource, and `own` gives it to one module.

<!-- exile refuse output=next -->
```rust
sigil Blitter { 0xDFF040 .. 0xDFF05A }

mod gfx {
    own Blitter;
    rune bltsize: u16 at 0xDFF058 write;
    pub fn go() { bltsize.write(64); }
}

mod sound {
    pub fn steal() { rune bltsize: u16 at 0xDFF058 write; }
}
```

```text
error: address 0xDFF058 belongs to resource 'Blitter', claimed by 'gfx'
```

The error stands at the declaration, not at the write: a module that
does not own the range cannot name a register in it at all.

The claim leaves nothing in the C, and the repository keeps that as a
comparison of two files, the same program with the claim and without
it:

```sh
./exilc --target c --c-out /tmp/gated.c   tests/sigil/equality/gated.exl
./exilc --target c --c-out /tmp/ungated.c tests/sigil/equality/ungated.exl
cmp /tmp/gated.c /tmp/ungated.c    # silent: identical
```

As [section 1](#1-what-exile-is) says, the checking happens while the
program compiles, and the C carries nothing for it.

[tests/sigil/](../tests/sigil/)

### `seal` - a sequence no interrupt splits

Programming a blit takes eight register writes. An interrupt between two
of them leaves the hardware half set up. `seal` marks the region that
has to run without one.

The region is left exactly once for each entry, on every way out of it:

<!-- exile part seal -->
```rust
fn seq(n: int) -> Option<int> {
    let mut i = 0;
    while i < 3 {
        seal {
            println(1);
            if n == 0 { return Option::None; }
            if n == 1 { break; }
            if n == 2 { i = i + 1; continue; }
            println(2);
        }
        i = i + 1;
    }
    return Option::Some(9);
}
```

`return`, `break`, `continue` and a `try` that returns early each leave
the region and restore the interrupt state. On the host the program
counts entries against exits and prints the balance when it ends:

```sh
./exilc --target host -o seq tests/seal/exits.exl
./seq
```

```text
1
2
...
seal-balance 0 misnest 0
```

The blitter sequence runs too:
[tests/seal/consumer_ram.exl](../tests/seal/consumer_ram.exl) is the
driver with its registers moved to RAM, built for the 68000 and run in
an emulator. The chipset is not in the emulator, so the run checks the
order of the stores and the balance of the region, not the registers.

The C a seal gives depends on the target. The region becomes a call into
two functions:

```c
__seal0 = sys_seal_enter();
/* the region */
sys_seal_exit(__seal0);
```

On bare hardware `sys_seal_enter` raises the 68000's interrupt mask to 7
and returns the old status register, and `sys_seal_exit` puts it back.
Under AmigaOS the status register belongs to exec, so there the pair is
`Disable()` and `Enable()`, and the value carries exec's nesting depth
instead. The value is opaque so that one rule covers both.

A seal belongs in an interrupt handler too. The hardware runs a handler
with its own level masked, but a seal raises the mask to the top, which
keeps a higher level from cutting into a sequence the chip has to see
whole. A handler pays one instruction for it, the restore before an
`rte` that would restore the status register anyway. A read-modify-write
of a pair such as INTENAR and INTENA has to be sealed in a handler as
anywhere else.

[tests/seal/](../tests/seal/)

### All four together

[tests/seal/blitter_setup.exl](../tests/seal/blitter_setup.exl) programs
a blit at the addresses of the Hardware Reference Manual: a `sigil` owns
the chip's range, a `ward` lays the NDK's layout over it, the fields are
runes and one goes to a function as `write rune<u16>`, and a `seal`
holds the sequence together.

The `ndk::` names come from an NDK written as exile declarations: sigils
for who owns which addresses, wards with their instances, and the atomic
groups that belong to them. This program uses the small one beside it,
`tests/seal/ndk/mod.exl`; the full one is
[tests/kernel/ndk/mod.exl](../tests/kernel/ndk/mod.exl). It describes the
chip and no operating system, so one file serves a program under
AmigaOS and one on bare hardware. Compiled alone it gives the C its
constants as `#define`s and nothing of its sigils, wards and runes,
which `make selfhost-ndk` checks.

<!-- exile part blitter -->
```rust
mod gfx {
    own Blitter;
    own DmaControl;

    fn start(size: write rune<u16>, v: u16) { size.write(v); }

    pub fn blit(src: u32, dst: u32, size: u16) {
        seal {
            let old = custom.dmaconr.read();
            custom.bltcon0.write(2544);      // 0x09F0 - minterm D = A
            custom.bltcon1.write(0);
            custom.bltafwm.write(65535);
            custom.bltalwm.write(65535);
            custom.bltapt.write(src);
            custom.bltdpt.write(dst);
            start(custom.bltsize, size);
            custom.dmacon.write(ndk::DMAF_SETCLR | (old & ndk::DMAF_BLITTER));
        }
    }
}
```

The C it emits, checked line by line against a stored copy by
`make selfhost-seal`:

<!-- exile emits blitter lines -->
```c
__seal0 = sys_seal_enter();
old = *((volatile unsigned short *)(14675968UL + 2UL));
*((volatile unsigned short *)(14675968UL + 64UL)) = 2544;
*((volatile unsigned short *)(14675968UL + 66UL)) = 0;
*((volatile unsigned short *)(14675968UL + 68UL)) = 65535;
*((volatile unsigned short *)(14675968UL + 70UL)) = 65535;
*((volatile unsigned long *)(14675968UL + 80UL)) = src;
*((volatile unsigned long *)(14675968UL + 84UL)) = dst;
gfx__start((volatile unsigned short *)(14675968UL + 88UL), size);
*((volatile unsigned short *)(14675968UL + 150UL)) = ndk__DMAF_SETCLR | (old & ndk__DMAF_BLITTER);
sys_seal_exit(__seal0);
```

Ten stores and one pair of calls: what is left is the driver as it would
be written by hand.

The `dmaconr` read is there because `DMACON` at `$DFF096` is write-only
and its bit 15 chooses set or clear, so the current state is read from
`DMACONR` at `$DFF002`. The same set-or-clear bit is why turning a
channel on needs no seal: one write changes the bits it names and leaves
the others. The seal is for the sequence.

### `chip` - memory a device reads or writes

A device also reaches ordinary memory: a buffer the blitter fills, a
list the copper follows. Nothing in a plain declaration tells the C
compiler that such memory can change between two reads. `chip` on an
`extern var` says it can, and says which way the device uses it.

<!-- exile c chipvars
extern volatile struct ex_arr16_u8 BUF;
extern volatile struct ex_arr8_u16 LIST;
extern volatile struct ex_arr4_u8 FIFO;
-->
```rust
mod raw {
    extern var BUF:  [u8; 16] chip writes;      // the device fills it
    extern var LIST: [u16; 8] chip reads;       // the device follows it
    extern var FIFO: [u8; 4]  chip reads writes;
}
```

The case this was measured on: read a buffer, start a transfer, poll,
read the buffer again. The C exile emitted had both reads, with the
`volatile` poll between them, and the m68k C compiler still dropped the
second read, because it saw two loads of the same memory and doubled
the first. With `chip` the buffer is `volatile` in the C, and
`make selfhost-chip` keeps both halves: the unmarked buffer's m68k code
still doubles the read, and the marked one's declaration is
`volatile`.

The mark is part of the type, so it stays with a pointer into that
memory, `*chip T`, and a function that fills a buffer keeps it:

<!-- exile part put_move -->
```rust
fn put_move(l: *chip u16, i: u32, reg: u16, val: u16) -> u32 {
    l[i] = reg;
    l[i + 1 as u32] = val;
    return i + 2 as u32;
}
```

- Reading through the pointer drops the mark, but casting it away is
  refused, and so is passing a `*chip u8` where a `*u8` is expected:
  `argument 1 of 'f': expected *u8, got *chip u8`.
- Only an `extern var` carries it. The device keeps using the memory
  after any function's frame is gone, so a local, a field or a parameter
  marked `chip` is refused, in a line that says where such memory is
  declared.
- There are three directions: `chip reads`, `chip writes` and
  `chip reads writes`, in that order.

### `addr` - an address a register holds

A register that points at a buffer holds an address, and `addr` is its
type. A ward field can be an `addr`, and so can an ordinary value, so an
address can be prepared in one place and written to the register in
another, as a DMA setup does.

<!-- exile part addr -->
```rust
mod raw { extern var CHIP: [u8; 64]; extern var BUF: [u16; 4] chip writes; }

ward W {
    p:  addr at 0x00 write;
    sz: u16  at 0x08 write;
}

struct Job { dst: addr, words: u16 }

fn plan(n: u16) -> Job {
    return Job { dst: &raw::BUF[0], words: n };
}

fn start(j: *const Job) {
    ward w: W at &raw::CHIP;
    seal {
        w.p.write(j.dst);
        w.sz.write(j.words);
    }
}
```

- A pointer into memory declared `chip reads` or `chip writes` becomes
  an `addr` as an argument, a struct field, an annotated `let` or with
  `as`. A number is an address too, as an argument, a field or with
  `as`, because the register that points at a buffer is the register
  that points at a fixed chip address.
- Any other pointer is refused, a local's and a parameter's included:
  the device keeps following the address after the frame that made it
  is gone.
- An `addr` does not turn back into a number: `addr as int` is refused,
  and so is a `*chip` pointer cast to `u32`. A function that returns an
  `addr` writes `as addr` in its `return`.
- An `addr` field and a `u32` field written with the same number emit
  the same C, which a gate checks.

[tests/ward/](../tests/ward/)

### What the hardware rules do not check

Each of these is a program that compiles, kept as a fixture that has to
go on compiling:

1. **A missing seal.** The compiler seals where the program says; it
   does not know which writes ought to be sealed. The blitter sequence
   with no seal compiles.
2. **One level of interrupts.** A seal masks all of them; there is no
   form for masking level 3 alone.
3. **A race with code outside the seal.** A seal makes its own sequence
   indivisible and says nothing about another part of the program that
   writes the same register without one.
4. **The length of a region.** Entering a seal is cheap on the 68000,
   but holding one delays every interrupt: audio, disk DMA. A seal
   around a loop compiles without a word.

### `atomic` - the registers a region is about

A seal makes a sequence indivisible, and does not say which registers
the sequence is about. A save of `DMACON` read outside the region, with
only the restore inside, is the bug a seal exists to prevent, and a seal
alone accepts it. An `atomic` clause names the registers, in the ward
that declares them:

<!-- exile part atomic -->
```rust
ward Custom {
    dmaconr: u16 at 0x002 readwrite;
    dmacon:  u16 at 0x096 readwrite;

    atomic { dmaconr, dmacon }
}
```

From it come two rules. Every access to a member is inside a `seal`:
`field 'dmaconr' of ward 'Custom' is in an atomic group and must be
accessed inside a seal`. And within one function, every access to the
members of one group is inside the same seal: `... whose members are
accessed in a different seal region - one group, one region`. The
second rule is why the unit is the group and not the field: two seals,
each holding half of a pair, pass the first.

The clause is part of the ward and is not inferred or widened where the
ward is used. The check looks at one function's text: a helper called
from inside a seal is not covered, since covering it would need an
analysis of the calls. The order of the writes inside a group is not
covered either; the blitter needs `BLTSIZE` written last, and that is a
property a group does not state.

The clause, like the rest of this section, leaves nothing in the C: a
program with it and the same program without it emit the same C.

---

## 23. Where to next

Every program in this document is compiled by `make docs-tutorial` and
run where it runs on the host, against the output shown under it.

Every feature here has a program in [`examples/`](../examples/), one
file for each. An order to read them in:

1. The basics: `hello_world`, `arithmetic`, `if_else`, `while_loop`,
   `functions`.
2. Data: `integers`, `floats`, `tuples`, `structs`, `pointers`, `heap`,
   `own_ptr`, `slice`, `sub_slicing`, `scoped_projection`, `defer`.
3. Types and functions: `enums`, `literal_match`, `active_patterns`,
   `generics`, `methods`, `generic_methods`, `generic_impl`, `traits`,
   `associated_types`, `lambdas`, `closures_a2`, `fn_trait`,
   `for_iterator`, `derive`, `display`, `modules`, `multi_file`.
4. The prelude's collections: `string_builder`, `string`, `vec`,
   `hashmap`, `str_ops`, `combinator_map`, `combinator_filter`,
   `combinator_take_enumerate`, `combinator_fold_collect`,
   `enum_heap_box`, `arena`.
5. C and AmigaOS: `ffi`, `ffi_libc`, `ffi_opaque`, `ffi_full`,
   `ffi_callback`, `ctypes`, `allocator_demo`, `amiga_hello`.

[`CHANGELOG.md`](../CHANGELOG.md) records what each release changed;
the language's limits are in [section 1](#1-what-exile-is).
