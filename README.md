# brainfuck-typelevel

Brainfuck interpreter running entirely at the GHC type level. No runtime — the type checker *is* the interpreter.

```haskell
:kind! TapeToList (BrainFuck "++++++++++[>+++++++>+++++++<<-]")
-- = '[0, 70, 70, 0, 0, 0, 0, 0, 0, 0, 0]
```

## Running

```bash
ghci bs.hs
```

Then use `:kind!` to evaluate programs. No dependencies beyond base.

For non-trivial programs you may need to bump the reduction depth:

```haskell
{-# OPTIONS_GHC -freduction-depth=10000 #-}
```

## Reading the result

`BrainFuck` returns a `Tape`, which is a zipper — the left list is stored **in reverse** so that movement is O(1) at the type level:

```haskell
data Tape = Tape [Nat] Nat [Nat]
--               ↑      ↑    ↑
--   (reversed) left  curr  right
```

Use `TapeToList` to get a flat `[Nat]`:

```haskell
:kind! TapeToList (BrainFuck "+++>++")
-- = '[3, 2, 0, ...]
```

Or `GetCell` if you only care about the current pointer:

```haskell
:kind! GetCell (BrainFuck "+++")
-- = 3
```

## Tape size

Defaults to 10 cells on each side. Use `NewTape` for a custom size:

```haskell
type MyResult = Eval (Parse (UnconsSymbol "...")) (NewTape 50)
```
