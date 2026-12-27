# Chapter 13: Kinds and Type Constructors

> **New files**
>
> - `src/kinds.rs`
>
> **Changed files**
>
> - `src/types.rs`
> - `src/typecheck.rs`
> - `src/core_lint.rs`
> - `src/ast.rs`
> - `src/core.rs`
> - `src/core_type.rs`
> - `src/data.rs`
> - `src/elaborate.rs`
> - `src/lexer.rs`
> - `src/lib.rs`
> - `src/main.rs`
> - `src/parse.rs`
> - `src/rename.rs`

## Motivation

`Int` describes a value. `Maybe Int` does too. But `Maybe` on its own is waiting
for another type before it can describe a value. We already handle this by
counting a datatype's arguments. What happens when one of those arguments is
itself something like `Maybe`?

Consider a field with type `f a`. Here `f` must accept a type, while `a` fills
that argument. We need a way to describe their different jobs. These descriptions
are called _kinds_. They look reassuringly familiar, using arrows and `*` instead
of the richer collection of ordinary types.

Much of the machinery we need is already familiar too. We'll infer kinds by
solving equations, just as we inferred types. It's a nice example of a compiler
idea earning its keep a second time.

## The Language, Now

```fun
data Wrap f a = Wrap (f a)

unwrap :: Wrap Maybe Int -> Maybe Int
unwrap (Wrap x) = x

main = unwrap (Wrap (Just 42))
```

`Wrap` has kind `(* -> *) -> * -> *`. Let's work out where those arrows
come from before looking at the inference code.

```fun
type Pair a = (a,a)

type Count = Int

addPair :: Pair Count -> Count
addPair (x,y) = x + y

main = addPair (20,22)
```

A synonym introduces no constructor or runtime representation. It must be fully
applied, even where a partially applied datatype would have the right kind.
Cycles are rejected, including unused cycles. `E0301` reports a kind mismatch,
`E0302` a partial synonym, and `E0303` a synonym cycle. The type constructors
`[]`, `(,)`, `(,,)`, and `(->)` may appear unapplied where their kinds permit.

## Theory

Read `Maybe :: * -> *` much like a function type. It accepts one type of
values and produces another. Applying it to `Int :: *` gives `Maybe Int :: *`.
The kind application rule writes down that same step.

$$
\frac{\Gamma \vdash f : \kappa \to \sigma \quad \Gamma \vdash a : \kappa}
{\Gamma \vdash f\ a : \sigma}\;\text{(Application)}
$$

### Follow One Field

In `data Wrap f a = Wrap (f a)`, the field `f a` must describe a value, so
its kind is `*`. Give `a` an unknown kind `k`. Application then requires
`f` to have kind `k -> *`. That's all the field tells us. Once the declaration
group is checked, we default the still unknown `k` to `*`.

Now read the declaration's parameters from left to right. `Wrap` accepts an
`f` of kind `* -> *`, then an `a` of kind `*`, and produces a value type.
We get `(* -> *) -> * -> *`. `Wrap Maybe Int` fits each slot. `Wrap Int Int`
fails at the first one because `Int` cannot accept a type argument.

The familiar unifier does most of this work. Its arrows now connect kinds
instead of types. For recursive declarations we first give every head a
provisional kind, check the whole dependency group, and only then default
what remains unknown. Defaulting earlier could commit us before another
field supplies its constraints.

Function arguments and results must each have kind `*`. A constructor field must
also have kind `*`. A value cannot inhabit the unapplied type constructor
`Maybe`. The distinction between kinds and types follows the presentation of
higher-order type operators in Pierce [@pierce2002]. Fun infers kinds but does
not add type-level lambdas or explicit kind annotations.

Synonym substitution follows the Haskell report's fully applied convention
[@haskell2010]. Expanding arguments before entering a synonym permits
`Id (Id Int)` without mistaking the repeated name for a declaration cycle.
A stack of definitions detects actual recursion during expansion.

## Implementation

Kinds classify type constructors in the same way that types classify terms.
The implementation combines kind unification, an occurs check, and dependency
ordering to infer those classifications.

```rust
{{#include ../../crates/ch13_kinds/src/kinds.rs:kind}}
```

`Store::unify` follows solutions, compares arrow structure, and rejects a
metavariable occurring inside its own proposed solution. `finish` defaults
unsolved cells only after all fields in a declaration component were checked.

```rust
{{#include ../../crates/ch13_kinds/src/kinds.rs:kind-unify}}
```

The declaration pass first installs every head, then reuses Chapter 9's Tarjan
implementation. Signatures infer implicit variable kinds against that closed
table. The immutable datatype environment validates synonym use and converts
the expanded syntax to inference types.

The type store now records a kind on each metavariable. Instantiating a scheme
copies its quantified kinds as well as freshening its variables. Unification of
`f a` with `Maybe Int` separates the final application from each side, solving
`f = Maybe` and `a = Int` without requiring either to be a value type.

Core keeps a kind table keyed by unique type binder identities. Lint independently
checks applications, constructor arguments, and function operands against it.
Internal type variables absent from every enclosing scheme receive a closed
witness of the right kind. These compiler-only type constants have no values or
source syntax and disappear at erasure. This extends the `Int` witness used in
Chapter 10 to kinds for which `Int` is unsuitable.

## Running It

```text
$ cd crates/ch13_kinds
$ cargo run -q -- run tests/programs/kinds/wrapper.fun --lint
Just 42
$ cargo run -q -- dump --pass=types tests/programs/kinds/wrapper.fun
main : Maybe Int
$ cargo run -q -- check tests/programs/kinds/synonym-self.fun
E0303
```

The last command rejects a cycle in the synonym definitions. Try a partially
applied datatype constructor next, then a partially applied synonym. The former
can be useful at a higher kind, while the latter is rejected by our synonym
rules. Having the same apparent number of missing arguments doesn't make the
two declarations interchangeable.

## Exercises

1. **Warm-up.** Infer the kind of `data Compose f g a = Compose (f (g a))`.
2. **Intermediate.** Explain why `data Bad f = Bad (f f)` fails the occurs check.
3. **Intermediate.** Trace kind inference through mutually dependent declarations.
4. **Advanced.** Find a term whose elaboration needs an internal witness of kind
   `* -> *`, and inspect the corresponding Core application.

## Further Reading

- **Haskell 2010 Language Report** [@haskell2010], sections 4.2 and 4.6. These
  sections define the synonym and kind inference rules we use, which require
  synonyms to be fully applied and default any undetermined kind to `*`.
- **Types and Programming Languages** [@pierce2002], chapters 29 and 30. These
  chapters provide background on type operators and System F-omega, which add
  functions at the type level where Fun has only constructors.
