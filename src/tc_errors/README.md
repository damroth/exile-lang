Fixtures for the typecheck-diagnostics gate (`make selfhost-port-tc-errors`).

Each file is a program the reference implementation REJECTS.  The gate runs both
compilers and byte-compares the first diagnostic line, position included — the same
shape as `src/lex_errors` (12) and `src/parse_errors` (46).

The corpus grows one ERROR FAMILY at a time, mirroring how the typecheck port itself
grew one construct at a time.  Family 1 — name resolution:

  undefined_variable            undefined variable 'x'
  no_such_field                 struct 'P' has no field 'y'
  no_such_field_through_ptr     ... reached through a `*const P`
  unknown_function              unknown function 'f'
  unknown_qualified_function    unknown function 'm::g'

Why this family first: it is the only one measured to FABRICATE a value.  Before
this, `p.y` on a struct without `y` elaborated to a NULL placeholder, and the port
emitted C that COMPILED and printed garbage.  The other families accept invalid
programs; this one produced invalid code.

Family 2 — mutability:

  assign_to_immutable           cannot assign to immutable 'x'
  assign_to_immutable_param     ... (or mark the parameter `mut`)
  mutate_field_of_immutable     cannot mutate field of immutable 'p'
  assign_into_immutable_array   cannot assign into immutable 'arr'
  assign_to_renamed_sibling     names `v`, not the minted `v__1`
  assign_to_foreach_element     names `x`, not the minted `__fv1`

The last two exist because this is the first family whose messages NAME A BINDING,
and the compiler mints names the user never wrote: disjoint siblings (`v` -> `v__1`),
the `for` counter (`i` -> `__fv1`), a scoped projection (`x` -> `x__with0`).  The
scope carries a map back to the source name, and these fixtures pin it — an error
naming a binding the user did not write is a bug in the compiler, not a hint.

Two rules this family had to mirror exactly, both discovered by measuring rather
than by reading:
  * Mutation THROUGH A POINTER is ungated (`p.x = 9` where `p: *P`) — it is pointee
    mutation, governed by the pointer's constness, not the binding's.  Without this
    the prelude itself fails to elaborate: `Vec::push(self: *Vec<T>)` writes
    `self.ptr[i]`, and `self` is not a `mut` param.
  * The counter of `for i in 0..n` IS mutable; the element of `for x in <iterator>`
    is NOT.  Two desugars, two answers.

Family 4 — the loan rule:

  loan_rvalue_let               `let q: *P = new(al) P { ... }`
  loan_rvalue_call_arg          a call argument
  loan_rvalue_method_receiver   a method receiver
  loan_rvalue_struct_field      a struct-literal field
  loan_rvalue_variant_arg       an enum-variant payload
  loan_rvalue_assign_field      `h.r = new(al) ...`
  loan_rvalue_assign_deref      `*ps = new(al) ...`

An `own *T` flowing into a borrow slot (`*T` / `*const T`) is a LOAN: the value is
restamped to the slot's type so the move pass keeps the OWNER live for its own
free/drop.  Only a PLACE can lend — the owner keeps living somewhere else, so the
loan has something to outlive.  A fresh owned RVALUE (`new(a) ...`, an own-returning
call) in a borrow slot leaves the allocation with no owner at all.

One fixture per slot kind, because the rule is one choke-point in the reference and
the port had it at THREE of the ten slots — with no rvalue rejection at any of them.
The failure mode was not a consistent leak: measured on the port before this,
`let q: *P = new(...)` came out ASan-clean (the drop pass rescued it by provenance),
adding an explicit `free` produced a DOUBLE FREE, and passing the rvalue as a call
argument LEAKED.  Unpredictable is worse than wrong.

Family 5 — the `null` literal:

  null_needs_annotation         `let n = null;` — nothing to infer a pointee from
  deref_null                    `*null`

`null` has a type of its own (TNullPtr) that is polymorphic over pointers and has no
C spelling.  Three separate relations shipped without a case for it — typ_eq (found
by the let-annotation check), is_ptr_ty (found by the loan rule), and the inference
path here — each invisible until something finally asked.  They now all ask through
`ir::is_nullish` / `ir::is_ptr_like` rather than matching TNullPtr inline, which is
what makes a fourth instance structurally harder rather than merely unlikely.

## Family 6+7 — calls: method, arity, argument type, return type

`no_such_method` was a FABRICATION, not a silent accept: `p.nie_ma()` fell into the
`defer_expr` placeholder and codegen emitted `printf("%d\n", ((void *)0))` — C that
compiles and prints garbage.  The reference funnels every call through one checker;
the port had none, so these went in as one choke-point (`check_call`).

The return rule is EQUALITY (`typ_eq`), not coercion.  A `*T` may be LENT into a
`*const T` slot, but a fn declaring `*T` must return a `*T`.  The bidirectional
`expected` seeds inner inference; it does not relax the contract.

## Family 8 — unknown type

The type-name resolver had no failure mode at all.  Every unresolved name became a
struct out of thin air, so `let x: Nieznany = 1;` typechecked and codegen emitted
`struct ex_Nieznany x;` — C that does not compile.

This is the base of the type system, not a leaf: every other check reads the types
this relation produces, and the relation could not say "no".  Adding the failure
mode immediately convicted three defects in the compiler's OWN signature tables,
each of which had been resolving annotations in the wrong scope and silently
inventing a second type: parameter types without the module path, parameter types
without the fn's type parameters, and a generic method's return type without its
own type parameters.  None was reachable by any gate before, because the wrong
type was DEAD — nothing ever compared it.  They are pinned now: revert any of the
three and `examples/generic_methods.exl` fails with `unknown type 'T'`.

Positions match the reference by construction: it reports the ENCLOSING construct
(the fn, the struct, the let), never the annotation, so the collectors thread the
item's own pos.  The port's prelude types are BUILT-IN where the reference's are
prelude SOURCE — so its struct table holds them and ours does not.  `is_builtin_struct`
names them; without it the check would reject every `StringBuilder`.

## Family 9+10 — try / orelse / match

`try` and `orelse` both lower to a two-arm match, and `match` is what they lower
into — so the three land together.

The port's guard was `is_enum_ty`, not "is an Option or a Result".  A user enum
sailed into the desugar and was matched against the prelude's `Ok`/`Err` tags —
C emitted for a value the scrutinee never had.  `try` is the one construct that
returns from a function you are not looking at; the shape rule is what makes that
sound, which is why it carries three separate messages (not an Option/Result, no
return type at all, wrong Option/Result shape).

Writing the check found the mirror bug in the relation under it: the reference
accepts `enum | integer | c_int | bool` as a scrutinee, and the port's
`is_scalar_ty` had no `TCInt` case.  Shipping the diagnostic without that would
have rejected `match c { 65 => ... }` on a c_int — a program the reference
accepts.  Third instance of the same lesson (see the null note above).

## Family 11 — the value shapes

What a value must BE for a construct to touch it: field access and method calls
need a struct (or an enum, for methods), indexing needs an array or Slice, `E::C`
needs `C` to exist.

This closed the last known fabrication.  `println(x.foo)` on an i32 emitted
`printf("%d\n", ((void *)0))` — 109 bytes of C that compiles and prints garbage.
It walked past the no-fabrication gate because nothing in CODEGEN fabricated: the
typecheck placeholder did (`defer_expr` → `TNullLit` → a perfectly legal
`((void *)0)` at a value site).  Same failure class, different mechanism.  The fix
is not a wider gate — it is the diagnostic.  A placeholder that never survives
cannot fabricate.

Two things this family says about the contract:

- `no method 'm' on T` is only right once T IS a struct or enum.  On an i32 the
  reference says `method call '.m()' requires a struct or enum value` — there is
  no method table for i32 to be missing from.  (Family 6 got this wrong; the
  shape probe caught it.)
- Error PRECEDENCE is pinned, not incidental.  The reference resolves an index's
  BASE before its index, so `x[true]` on an i32 reports the base.  The gate
  compares the first line, so the order IS the contract —
  `index_base_before_index.exl` exists to say so.

## Family 12 — the operators, and the bottom of the arc

One choke-point (`finish_binop`) carried the result-type table and none of its
rejections.  Eleven messages: integer operands, incompatible widths, division and
modulo by zero, `%` on floats, shift range, `==` between incompatible types, `==`
without an Eq impl, mixed-width float comparison, logical operands, `!`, `~`.

Behind one of them sat a feature that was never ported.  `==` on a struct is not a
C `==` (cc rejects aggregate comparison) — it lowers to `P__eq(&a, &b)`.  The port
emitted raw `a == b` EVEN WITH `@derive(Eq)`: the derive generated the function and
the operator never called it.  C that does not compile, on a valid program, and no
example does `a == b` on a struct — so nothing ever asked.

"Does T implement Eq" is answered by a registry, not a name-match: `MethodInfo`
carries `mi_trait`, the trait a method came FROM.  A method merely NAMED `eq` in a
bare `impl P { ... }` is not an Eq impl, and both compilers reject the operator
for it.

The rest of this family is the arc's accounting: every remaining `defer_expr` got a
behavioural PROBE rather than a reading, which turned up eight more live silences
nobody had listed — `++` on a non-literal (reported at the operand), calling a
`const`, `new(a) E::C(...)`, `m::NIEZNANY`, `len` arity and `len` on a non-array,
and value-`if` without an else / with a block branch / with disagreeing branches.

One placeholder remains and it is NOT dead: the statement catch-all swallows
`let ... else`, which the port never implemented.  That is a feature gap, not a
diagnostic gap, and it is recorded rather than papered over.

Family - an or-pattern's rules in the reference's order: each alternative's own
contract, no bind, no payload, no variant twice. The payload rule was never
ported, so `O::S(C::B) | O::N` was accepted and lowered to a `case` that matched
every `S`; two errors in one or-pattern pin the order:

  or_pattern_payload_alternative            S(C::B) | N, accepted and matching every S
  or_pattern_wildcard_payload_alternative   S(_) is a payload too
  or_pattern_struct_payload_alternative     S { c: C::B }
  or_pattern_payload_before_a_repeat        the payload before N twice
  or_pattern_alternative_contract_before_a_repeat
  or_pattern_bind_before_a_repeat
  or_pattern_bind_before_a_payload
  or_pattern_alternative_contract_before_a_bind      (the order held before the round)
  or_pattern_alternative_contract_before_a_payload

And one of a generic instance named in its parameters' order:
`generic_struct_literal_instance_read_as_its_parameters_order` - a literal whose
fields name `Q<A, B>`'s parameters out of order beside an annotated `Q<bool, int>`
took that instance's layout, and an `i32` field read as `bool` was accepted.

Family - a variant pattern's payload against the variant's form, the reference's
one case analysis: a tuple payload binds every field of a tuple variant (a bare
name binds none), a struct payload names fields of a struct variant, either form
given to the other variant is refused. The port held only a payload given to a
unit variant: a payload's variant named bare was accepted and its arm matched
every payload, and as a later arm it became an exhaustiveness query shorter than
its columns, read past its end - signal 11 where two such arms met
(`two_payload_variants_named_bare`, `two_field_and_struct_variants_named_bare`).

  payload_variant_named_bare                     O::S => .., accepted
  payload_variant_named_bare_in_a_later_arm      the short query, no signal
  payload_variant_named_bare_before_its_payload_form   C that cc refused
  two_field_variant_named_bare, struct_variant_named_bare
  payload_variant_named_bare_where_no_arm_is_a_catch_all   the exhaustiveness line before
  option_some_named_bare, generic_enum_variant_named_bare(_in_a_generic_fn),
  module_enum_variant_named_bare, payload_variant_named_bare_in_a_payload,
  payload_variant_named_bare_behind_a_guard
  or_pattern_payload_variant_named_bare, or_pattern_struct_variant_named_bare
  or_pattern_arity_before_a_repeat, ..._of_a_later_alternative_before_a_bind,
  ..._before_a_payload          the arity is an alternative's own contract
  struct_variant_given_a_tuple_payload, tuple_variant_given_struct_fields,
  tuple_variant_given_empty_struct_fields, unit_variant_given_empty_struct_fields,
  tuple_variant_given_its_internal_field_name
  let_else_payload_variant_named_bare            (let-else's own line, held before)

Family - an integer literal takes the expected type only where its value fits
it, else it is `i32` and the site's own check names the mismatch; an array's
later element may be a literal that fits the first's type. The port let any
expected integer type through, so an out-of-range literal was truncated in
silence - 300 printed 44 in a branch, a return, an arm or beside an operand:

  int_literal_out_of_range_in_an_if_branch, _in_an_else_branch, _in_a_match_arm,
  _in_an_arm_tail, _in_a_fn_tail, _in_a_return, _in_an_array_literal,
  _in_an_array_repeat, _beside_an_operand, _in_a_comparison, _shifted,
  _complemented, _in_a_closure_return, _for_an_i8

Family - an arithmetic or bitwise operator over two integers of one signedness
takes the wider type. The port took the left operand's, so `a + b` with an `i8`
on the left fit an `i8` and printed -56:

  operator_result_wider_than_its_narrow_left_operand,
  operator_result_beside_a_negated_unfitting_literal,
  bitwise_result_wider_than_its_narrow_left_operand,
  operator_result_wider_than_its_return_type

Family - a value written through `*` and a variant's payload are elaborated
with no expected type and then held to the slot: coercible, or a literal that
fits. The port seeded them with the slot's type, so `-1` became 255 in a `u8`
and `Option::None` inferred its parameter:

  deref_store_of_a_negative_literal_into_a_u8, _of_a_sum_of_literals_into_a_u8,
  _of_an_if_of_literals_into_a_u8, deref_store_of_option_none,
  variant_argument_negative_literal_into_a_u8, _sum_of_literals_into_a_u8,
  variant_argument_option_none, struct_variant_field_negative_literal_into_a_u8,
  struct_variant_field_option_none

Family - a `*self` method needs a `*T` receiver or a mutable place: a `let mut`
binding or a `mut` parameter, a field or an element of one, or a place reached
through a `*T`; a `*const T` receiver is read-only. Asked after the arguments
and the void result, before an owned rvalue's loan, on every kind of method, by
the method's whole path. The port never asked, and mutated what was declared
immutable:

  mut_method_on_an_immutable_let, _parameter, _a_const_pointer_parameter,
  _a_field_of_an_immutable_let, _a_field_through_a_const_pointer,
  _an_element_of_an_immutable_array, _a_field_of_an_element_of_an_immutable_array,
  _a_deref_of_a_const_pointer, _a_call_result, _an_arm_binding,
  _a_let_else_binding, _an_immutable_sibling_of_a_mutable_let,
  _an_iterator_element, mut_method_through_self_in_a_const_method,
  _through_self_taken_by_value, _on_a_captured_mutable_let,
  _on_a_closure_parameter, mut_method_whose_value_is_used_on_a_parameter,
  generic_mut_method_on_an_immutable_let, generic_struct_mut_method_on_an_immutable_let,
  generic_struct_mut_method_on_a_const_pointer, prelude_mut_method_on_an_immutable_vec,
  prelude_mut_method_on_a_const_vec_pointer,
  prelude_mut_method_on_an_immutable_string_builder,
  trait_mut_method_on_an_immutable_let, trait_default_mut_method_on_an_immutable_let,
  module_type_mut_method_named_by_its_path, module_type_mut_method_on_a_const_pointer,
  enum_mut_method_on_an_immutable_let, mut_method_on_an_immutable_owner,
  mut_method_on_an_owned_rvalue_before_its_loan, mut_method_in_a_generic_fn_instance
  argument_before_an_owned_rvalue_receiver_loan  the order: the loan after the arguments
  argument_before_a_mut_receiver, arity_before_a_mut_receiver,
  void_result_before_a_mut_receiver, argument_before_a_read_only_receiver,
  generic_method_argument_before_a_mut_receiver,
  generic_method_void_result_before_a_mut_receiver,
  generic_struct_argument_before_a_mut_receiver
                                                 the order (held before)

Family - rows owed by the review of K1's round of rules, each a guard the
round's harness did not hold: the void result before a generic struct's
receiver rule, a literal past the first element's type after a narrow element,
and a C integer type's operand beside a sum of literals past its bound:

  generic_struct_void_result_before_a_mut_receiver,
  array_literal_not_fitting_after_a_narrow_element,
  cast_c_short_of_a_sum_past_its_bound


Family - a body the port lifts or a view's, through the scope pass, the binding
registry and the return check as every fn's: a lambda's, a closure's, a lambda
in a lambda, in a module, in a generic fn, in a view, and a view's own body -
each refused in the line its named fn twin gets (shadow_nested_block,
shadow_dup_same_block, shadow_param, shadow_param_nested, assign_to_immutable,
assign_to_immutable_param, assign_to_renamed_sibling, return_missing_*):

  closure_assigns_its_parameter_after_a_let_mut_of_the_name,
  closure_body_block_binding_its_parameters_name,
  closure_body_let_nested_in_its_let,
  generic_fn_lambda_body_let_nested_in_its_let,
  lambda_assigns_a_renamed_immutable_sibling,
  lambda_assigns_an_immutable_let_named_like_a_let_mut,
  lambda_assigns_its_parameter,
  lambda_assigns_its_parameter_after_a_let_mut_of_the_name,
  lambda_body_let_named_like_its_parameter,
  lambda_body_let_nested_in_a_let_after_a_for_of_its_name,
  lambda_body_let_nested_in_its_let,
  lambda_body_let_twice_in_one_block,
  lambda_in_a_lambda_body_let_named_like_its_parameter,
  module_lambda_body_let_twice_in_one_block,
  module_view_without_a_return_on_every_path,
  view_assigns_its_parameter,
  view_body_let_named_like_its_parameter,
  view_body_let_nested_in_its_let,
  view_lambda_body_let_twice_in_one_block,
  view_without_a_return_on_every_path


Family - an array holding `null` meets a written array type as the reference
compares it, `null` only against `null`, so the reference's line stands where the
port used to abort in mangling; and the guards of the port's own late refusal of
a tuple or array holding `null`, which stands after every check the reference
makes, and of a `null` binding that no longer names a type parameter but still
meets the other binding in the conflict check (#333):

  array_of_null_against_an_annotated_array,
  array_of_null_as_an_array_argument,
  array_of_null_in_an_array_field,
  array_of_null_then_a_type_error,
  array_repeat_of_null_returned_as_an_array,
  generic_enum_annotated_int_given_null,
  null_then_int_as_one_type_parameter,
  tuple_of_null_then_a_type_error_in_a_later_fn


Family - an array whose element holds `null` at a depth - a tuple's member -
meets a written array type as the reference's `=` compares it, `null` only
against `null` at every depth, so the reference's line stands (owed by K2a's
review):

  array_of_tuples_holding_null_as_an_array_argument,
  array_of_tuples_holding_null_in_an_array_field


Family - a `raw` declaration's annotation holding a generic, written or through
an alias - an extern var's, an extern const's, an extern struct's field - is
resolved among the builtins as the reference resolves it: its first unknown name
in the reference's line, and where the reference meets it, every extern const's
before every extern var's before every extern struct's field, ahead of every
struct field, signature and body (#312, as the user decided for K2c):

  extern_const_of_a_user_generic_struct,
  extern_const_refused_before_an_extern_var_written_first,
  extern_struct_field_of_a_user_generic_struct,
  extern_var_array_of_a_generic,
  extern_var_const_pointer_to_a_generic,
  extern_var_fn_pointer_names_its_result_before_its_parameters,
  extern_var_fn_pointer_returning_a_generic,
  extern_var_fn_pointer_taking_a_generic,
  extern_var_in_a_module_written_first_refused_first,
  extern_var_of_a_generic_alias,
  extern_var_of_a_module_generic_struct,
  extern_var_of_a_user_generic_enum,
  extern_var_of_a_user_generic_struct,
  extern_var_of_an_alias_to_a_generic,
  extern_var_of_option,
  extern_var_of_option_of_a_program_struct_names_the_struct,
  extern_var_of_option_of_vec_names_the_inner,
  extern_var_of_option_read_by_a_let_else,
  extern_var_of_vec,
  extern_var_of_vec_moved_out_twice,
  extern_var_option_of_an_extern_struct_names_option,
  extern_var_own_pointer_to_a_generic,
  extern_var_pointer_to_a_generic,
  extern_var_pointer_to_an_alias_of_an_alias_to_a_generic,
  extern_var_refused_before_a_body,
  extern_var_refused_before_a_fn_signature,
  extern_var_refused_before_a_struct_field,
  extern_var_refused_before_an_extern_struct_field_written_first,
  extern_var_tuple_of_a_program_struct_and_a_generic_names_the_struct,
  extern_var_tuple_of_an_int_and_a_generic


Family - a generic fn taken as a value, the port refusing it after every check
the reference makes: where a check of the reference's names the program first -
a call through the value, an annotation, a count of arguments, a type error later
in the same fn or a later one, a statement with no effect - its line stands, and
the port's own `could not infer` line only where the reference stops in codegen
(#351):

  generic_fn_value_against_an_annotation,
  generic_fn_value_beside_a_later_type_error,
  generic_fn_value_beside_a_statement_with_no_effect,
  generic_fn_value_beside_a_type_error_in_a_later_fn,
  generic_fn_value_called_through,
  generic_fn_value_called_with_too_few_arguments


Family - an associated type projected through an impl that names its target's
parameters otherwise is bound by the declaration's names, as the reference
binds it: the impl's own parameter stays unbound, or another parameter's type
stands in - the reference's defect, mirrored until it is decided (#362):

  associated_type_annotating_a_let_through_renamed_impl_parameters,
  associated_type_annotating_a_let_through_swapped_impl_parameters,
  associated_type_projected_through_renamed_impl_parameters,
  associated_type_projected_through_swapped_impl_parameters


Family - `with` over a value that is no place: the projection takes its
target's address, so the target is a binding, a field, an index or a deref, as
the reference's `is_lvalue` asks of the elaborated target (#386):

  with_target_a_bit_not,
  with_target_a_bool_literal,
  with_target_a_cast,
  with_target_a_float_literal,
  with_target_a_fn_calls_result,
  with_target_a_fn_name,
  with_target_a_method_calls_result,
  with_target_a_negation,
  with_target_a_new,
  with_target_a_new_variant,
  with_target_a_not,
  with_target_a_size_of,
  with_target_a_static_method_calls_result,
  with_target_a_str_literal,
  with_target_a_struct_literal,
  with_target_a_tuple,
  with_target_a_tuple_variant,
  with_target_a_unit_variant,
  with_target_a_value_if,
  with_target_a_value_match,
  with_target_a_vec_length,
  with_target_an_address,
  with_target_an_array_literal,
  with_target_an_array_repeat,
  with_target_an_indirect_calls_result,
  with_target_an_int_literal,
  with_target_an_operators_result,
  with_target_before_a_later_error,
  with_target_in_a_generic_instance,
  with_target_in_a_method,
  with_target_null


Family - an owning binding that starts as `null` owns nothing, and drop never
tracks it: refused at the `let`, after its annotation and before its name, for
the literal itself only, as the reference asks (#388):

  own_binding_starts_as_null,
  own_binding_starts_as_null_before_a_later_fns_error,
  own_binding_starts_as_null_before_its_c_keyword_name,
  own_binding_starts_as_null_in_a_generic_instance,
  own_binding_starts_as_null_in_a_loop,
  own_binding_starts_as_null_in_a_method,
  own_binding_starts_as_null_in_a_with_body,
  own_binding_starts_as_null_mut,
  own_binding_starts_as_null_of_an_enum,
  own_binding_starts_as_null_parenthesised,
  own_binding_starts_as_null_read


Family - a `new` names the prelude's `Allocator` it takes the memory from, and
is checked as the literal or the constructor it heap-allocates: a struct's
fields first and its allocator after, a variant's allocator first and its
arguments after, as the reference checks them (#389, #406):

  new_allocator_a_modules_struct_named_allocator,
  new_allocator_a_pointer_to_an_allocator,
  new_allocator_a_str,
  new_allocator_an_int_for_a_struct,
  new_allocator_an_int_for_a_tuple_variant,
  new_allocator_an_int_for_a_unit_variant,
  new_allocator_of_another_type_after_a_field_type,
  new_allocator_of_another_type_before_a_payload_type,
  new_allocator_of_another_type_before_an_unknown_variant,
  new_allocator_undefined_after_a_field_type,
  new_generic_struct_missing_a_field,
  new_generic_struct_without_an_allocator,
  new_generic_variant_without_an_allocator,
  new_module_struct_without_an_allocator,
  new_module_variant_without_an_allocator,
  new_struct_missing_a_field,
  new_struct_with_a_field_twice,
  new_struct_with_an_unknown_field,
  new_struct_without_an_allocator,
  new_struct_without_an_allocator_after_a_missing_field,
  new_struct_without_an_allocator_after_an_unknown_field,
  new_tuple_variant_without_an_allocator,
  new_unit_variant_with_an_argument,
  new_unit_variant_without_an_allocator,
  new_variant_payload_of_another_type,
  new_variant_with_no_arguments,
  new_variant_with_too_many_arguments,
  new_variant_without_an_allocator_before_an_undefined_payload,
  new_variant_without_an_allocator_before_an_unknown_enum,
  new_variant_without_an_allocator_before_an_unknown_variant,
  new_variant_without_an_allocator_before_its_arity,
  new_variant_without_an_allocator_before_its_payload_type,
  new_without_an_allocator_as_a_field,
  new_without_an_allocator_as_an_argument,
  new_without_an_allocator_before_a_later_error,
  new_without_an_allocator_in_a_generic_instance,
  new_without_an_allocator_returned


Family - an assignment's target in the reference's order: a binding, which is
`mut`; an extern var, by its C name - a path's last segment; then the refusal
by what the name is - an extern const, a constant the scope walk finds,
nothing - and an extern var's value held to its type (#391, #271):

  assign_to_a_child_module_const_by_a_relative_path,
  assign_to_a_module_const_by_its_path,
  assign_to_a_module_const_by_its_path_before_a_later_error,
  assign_to_a_module_const_by_its_path_before_its_value,
  assign_to_a_module_const_by_its_path_in_its_module,
  assign_to_a_module_const_in_a_child_module,
  assign_to_a_module_fn_by_its_path,
  assign_to_a_name_in_an_undefined_module,
  assign_to_a_nested_module_const_by_its_path,
  assign_to_a_private_module_const_by_its_path,
  assign_to_a_qualified_extern_const,
  assign_to_an_enum_variant_by_its_path,
  assign_to_an_extern_array_by_its_path_an_int,
  assign_to_an_extern_const_by_its_bare_name,
  assign_to_an_extern_const_from_a_module,
  assign_to_an_extern_var_by_its_bare_name_a_str,
  assign_to_an_extern_var_by_its_path_a_bool,
  assign_to_an_extern_var_by_its_path_a_call_of_another_int,
  assign_to_an_extern_var_in_its_module_a_pointer,
  assign_to_an_undefined_name_by_a_path,
  assign_in_a_module_whose_fn_shares_a_root_constants_name,
  assign_to_an_extern_const_in_its_module_beside_a_root_constant,
  assign_to_an_extern_const_in_its_module_beside_a_root_fn,
  index_into_an_extern_const_named_like_another_modules_extern_var_array,
  index_into_an_extern_var_declared_after_an_extern_const_array_of_its_name,
  index_into_an_extern_var_named_like_another_modules_extern_const_array


Family - a struct literal's `..base` is a value of the literal's own type, a
generic literal's an instance made from it by its record (#206); a plain
literal checks its base, then its fields' types, then lends them, after every
field and the base are elaborated, as the reference does (#215):

  lit_base_a_pointer_to_its_struct,
  lit_base_a_str,
  lit_base_a_struct_without_the_missing_field,
  lit_base_an_enum,
  lit_base_an_int,
  lit_base_of_a_modules_struct_named_alike,
  lit_base_of_another_struct,
  lit_base_of_another_struct_before_a_fields_type,
  lit_base_of_another_struct_before_a_later_error,
  lit_base_of_another_struct_in_a_generic_instance,
  lit_base_of_the_root_struct_in_a_module_literal,
  lit_field_type_after_a_later_fields_elaboration,
  lit_field_type_before_a_later_fields_loan,
  lit_field_type_before_an_earlier_fields_loan,
  lit_generic_base_a_plain_struct,
  lit_generic_base_an_int,
  lit_generic_base_of_another_generic,
  lit_generic_base_of_another_generic_before_a_fields_type,
  lit_new_base_of_another_struct,
  lit_new_base_of_another_struct_before_a_fields_type,
  lit_new_field_type_after_a_later_fields_elaboration,
  lit_new_field_type_before_an_earlier_fields_loan,
  lit_new_generic_base_of_another_generic,
  lit_new_without_an_allocator_after_its_base


Family - a builtin's own argument lines, as the reference's `bcheck` arms give
them: `mem_zero`'s pointer, `ptr_offset`'s base and count of arguments, an
owner `println` cannot print (#404):

  builtin_mem_zero_a_str_and_a_count,
  builtin_mem_zero_a_str_and_a_u32_count,
  builtin_mem_zero_null_and_a_count,
  builtin_print_an_owned_pointer,
  builtin_println_an_owned_pointer,
  builtin_ptr_offset_no_argument,
  builtin_ptr_offset_null_and_a_count,
  builtin_ptr_offset_one_argument,
  builtin_ptr_offset_three_arguments
