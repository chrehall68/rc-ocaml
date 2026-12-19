# RC-OCaml

## Language

Our compiler supports a subset of OCaml. OCaml is a primarily functional
language that also has support for imperative and object-oriented styles.

## Language Constructs

Our subset aimed to support the imperative and functional aspects
of OCaml. Thus, our language supports features like function currying,
closures, pattern matching, and algebraic data types.

In fact, we support almost all the constructs
described in [the OCaml docs](https://ocaml.org/manual/5.3/language.html).
However, we do not support:

- try/catch expressions (due to time constraints)
- polymorphic type expressions:
  - This might sound confusing since we support polymorphic types.
    Polymorphic type expressions refers to the
    OCaml dot construct in type expressions, which allows let
    bindings and type annotations such as the following:
    `let a: 'a 'b 'c . ('a*'b*'c)`
- arrays (also due to time constraints)
  - technically they could just be implemented as OCamlObjects just like
    everything else, but we just ran out of time to do that
- modules (also due to time constraints)

## Jasmin Code Generation

### Functions

In order to support closures, we decided that we can represent every "function"
in our source language as a sequence of unary closures. A closure captures its
environment, which are listed as fields of the class.

```
.class public (program name)$(function id)
.super AbstractClosure$

.field (any captured fields from the environment)

.method public <init>()V
  .limit stack 1
  .limit locals 1
  aload 0
  invokespecial AbstractClosure$/<init>()V
  return
.end method

.method public apply(Ljava/lang/Object;)Ljava/lang/Object;
  .limit stack (determined based on operations)
  .limit locals (determined based on operations)
  (whatever we need to do)
  areturn
.end method
```

### OCaml Objects

In order to support variant objects, we wrap all variables in an OCamlObject.
The OCamlObject consists of: `variantID: int` and `fields: Object[]`.  
The `variantID` uniquely identifies the variant constructor while `fields`
supports multiple fields, as is the case with tuples and records.

### Java Runtime

We also include our own implementations for the following
- structural equality (like java .equals())
- `int_of_string`
- `string_of_float`

## Building and Running

You'll need `haskell`, `cabal`, and a `jdk` (java) installed.  
First, run the following to set up your environment
```sh
cabal build
```

To run a specific program, we first compile the program, and then run it.  
To compile a program, run
```sh
cabal run rc-ocaml <program-path>
```
It will print the list of generated `.class` files and write them in the `./out` directory

If compilation was successful, you can run the program
```sh
java -cp ./out <class-name>
```

### Examples
We have several sample programs in `./e2e/programs`  
- Note, some of these programs are designed to have compiler errors and/or runtime errors  

An example of a working program is `logic.ml`:
```sh
cabal run rc-ocaml e2e/programs/logic.ml
java -cp ./out Logic
```

An example of a program with compile errors is `recovery.ml`:
```sh
cabal run rc-ocaml e2e/programs/recovery.ml
```
