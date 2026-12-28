# Fixtures where the reference COMPILES and its own output is the problem

`tests/refdefect` next door is for inputs the reference aborts on. These are not
those: both compilers accept every file here, and the divergence is in what comes
out. Three classes, by filename prefix, because the gate walks them differently.

## `named_*` - declarations the reference's own artefact never uses

Naming a prelude type whose methods touch strings makes the reference emit
`#include <string.h>` and struct declarations for that type's machinery. Its own
C then uses none of it: no `strlen`, no `memset`, no `memcpy`, and each extra
struct is declared once and referenced nowhere. The port materialises prelude
methods on demand, so it emits what it references and nothing else.

The gate does not compare against a fixed list of lines. It reads the diff and
requires that every line unique to the reference be an include or a struct
declaration, that the port add nothing of its own, and that each extra struct be
mentioned exactly once in the reference's output. The day one of them is used,
the difference stops being dead weight and the gate goes red - which is the only
thing that keeps a registered divergence from outliving its reason.

## `released_*` - the same dead declarations, and an enum the port releases

Where the program holds an enum whose payload owns a `String`, the reference
never releases it (#128) and the port does: it emits release glue, a
`static void __drop_enum_N(struct ... *__e)` per enum, declared before the
functions and defined after them, and a `__drop_enum_N(&x);` statement where
the binding leaves its scope. Both files here also name the prelude type that
makes the reference emit the dead declarations of `named_`.

The gate strikes the glue from the port's C - each forward declaration, each
body, each call statement - and holds what is left exactly as a `named_`
fixture's C is held. The glue's shape is part of the assertion: the port
naming `__drop_enum_` anywhere else is red. So is a `released_` file whose port
C has no glue (the port stopped releasing the enum, or the release went
missing), and one whose reference C has glue of its own (the leak is gone on
that side, so the release is not the port's alone). A `named_` file whose port
emits glue is red too, and the gate says the file belongs here.

The port's C names one thing more: its `String` carries how many bytes its buffer
was taken with (#531), where the reference's gives back one byte fewer than
`build` took. In `named_` and `released_` alike the gate strikes that field from
the declaration of `String` before it reads the diff, and a declaration without
it is red - the strike has then outlived its reason.

The output still builds and runs against `.expected`, as in every class. The
gate refuses to run with fewer than two `released_` fixtures: one reaches the
glue through a binding, the other through a payload nested in another enum's
payload, which the glue releases through a second function.

## `dropped_*` - a call the reference emits and a callee it removed

An uncalled method or fn whose body calls a prelude method: the reference keeps
the body and drops the callee, so its C contains a call to a function it never
defines. Where the build stops depends on the callee: one returning a scalar or
nothing fails to LINK; one returning a struct fails to COMPILE, its implicit
declaration's `int` assigned to the struct. The assertion is on neither place
and not on an exit status - an ordinary failure exits non-zero too. It is on the
mechanism: the build names an implicit declaration of a function, and the
reference's C defines none of the functions it names.

## The classes are ORDERED, not parallel

A shape can have both faces at once: an uncalled method whose body calls
`push_int` makes the reference emit the dead include AND drop the callee. The
rule is that the BUILD decides. A fixture whose reference output does not build
belongs under `dropped_`, whatever else is also true of it.

This is not a filing preference. Class A asserts that the port adds nothing, and
for such a shape that is false - the port defines the whole chain the reference
dropped, some sixty lines of it. Filed as `named_` the fixture is red, and the
gate says which way to move it rather than leaving the reader to work it out.

That red is also the only proof available for class A's one-way assertion: every
other shape either diverges by declarations alone or uses a string, and a program
that uses a string makes the divergence vanish before the arm can fire.

## What both classes assert about the port

That its output builds, runs, and prints exactly the `.expected` file beside the
fixture. A registered divergence is only defensible while the side that diverges
is the side that works, so the gate makes that executable rather than claimed.

Every fixture needs its `.expected`; the gate refuses an empty one, refuses a
name without a class prefix, and refuses to run with fewer than two `named_`
fixtures - one shape is a lower bound, and the set of types that trigger this was
measured rather than assumed.
