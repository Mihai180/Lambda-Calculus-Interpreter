# Lambda Calculus Interpreter

A complete interpreter for the **untyped lambda calculus**, implemented in pure Haskell.

It supports β-reduction with capture-avoiding substitution, multiple evaluation strategies, a custom parser, macro expansion, and a small standard library based on Church encodings.

---

## Features

- β-reduction with alpha-renaming
- Normal order and applicative order evaluation
- Step-by-step reduction
- Custom parser (no external libraries)
- Macro system with evaluation context
- REPL interface
- Standard library:
  - Booleans (TRUE, FALSE, AND, OR, NOT, XOR)
  - Pairs (PAIR, FIRST, SECOND)
  - Church numerals (N0, N1, N2, SUCC, ADD, MULT, etc.)

---

## Lambda Representation

```haskell
data Lambda
  = Var String
  | App Lambda Lambda
  | Abs String Lambda
  | Macro String
```

---

## Evaluation Strategies

**Normal Order**  
Reduces the outermost-leftmost redex.

**Applicative Order**  
Reduces the innermost-leftmost redex.

Both strategies can be executed step-by-step until normal form.

---

## Macro System

Macros are evaluated using a context:

```haskell
type Context = [(String, Lambda)]
```

Undefined macros produce an error (`Either String`).

---

## Running the REPL

```bash
runhaskell main.hs
```

Available commands:

```
:q     quit
:r     reset context
:ctx   show current context
```

---

## Running Tests

```bash
runhaskell test.hs
```

---

## Project Structure

```
Lambda.hs      -- Core reduction logic
Parser.hs      -- Custom parser
Binding.hs     -- Macro context and evaluation
Default.hs     -- Standard library
Main.hs        -- REPL
```

---

## Concepts Demonstrated

- Functional programming in Haskell
- Capture-avoiding substitution
- Evaluation strategy implementation
- Custom parser combinators
- Monadic error handling (Maybe / Either)
- Church encodings

---
