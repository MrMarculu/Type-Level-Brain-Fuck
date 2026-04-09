{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -freduction-depth=10000 #-}

import GHC.TypeLits
import Data.Kind (Type)

type family ToSymbol (c :: Char) where
    ToSymbol c = ConsSymbol c ""

type family Repeat (n :: Nat) (t :: Nat) :: [Nat] where
    Repeat 0 _ = '[]
    Repeat n t = t ': Repeat (n-1) t

data Action = Increment | Decrement | Plus | Minus | While [Action]

data Tape = Tape [Nat] Nat [Nat]

type family DefaultTape :: Tape where
    DefaultTape = 'Tape (Repeat 10 0) 0 (Repeat 10 0)

type family NewTape (n :: Nat) :: Tape where
    NewTape n = 'Tape (Repeat n 0) 0 (Repeat n 0)

type family BrainFuck (s :: Symbol) where
    BrainFuck s = Eval (Parse (UnconsSymbol s)) DefaultTape

-- Parser 

type family Parse (e :: Maybe (Char, Symbol)) :: [Action] where
    Parse ('Just '( '>', s)) = Increment ': Parse (UnconsSymbol s)
    Parse ('Just '( '<', s)) = Decrement ': Parse (UnconsSymbol s)
    Parse ('Just '( '+', s)) = Plus      ': Parse (UnconsSymbol s)
    Parse ('Just '( '-', s)) = Minus     ': Parse (UnconsSymbol s)
    Parse ('Just '( '[', s)) = ParseLoop (LoopSpan 1 (UnconsSymbol s) "")
    Parse ('Just '( ']', s)) = TypeError (Text "Unmatched closing bracket ']'")
    Parse ('Just '( c,   s)) = TypeError (Text "Unknown char `" :<>: ShowType c :<>: Text "`")
    Parse 'Nothing           = '[]

type family ParseLoop (s :: (Symbol, Symbol)) :: [Action] where
    ParseLoop '(acc, str) = While (Parse (UnconsSymbol acc)) ': Parse (UnconsSymbol str)

type family LoopSpan (c :: Nat) (s :: Maybe (Char, Symbol)) (acc :: Symbol)
        :: (Symbol, Symbol) where
    LoopSpan 1 ('Just '( ']', str)) acc = '(acc, str)            
    LoopSpan n ('Just '( '[', str)) acc = LoopSpan (n+1) (UnconsSymbol str) acc
    LoopSpan n ('Just '( ']', str)) acc = LoopSpan (n-1) (UnconsSymbol str) acc
    LoopSpan n ('Just '( c,   str)) acc =
        LoopSpan n (UnconsSymbol str) (AppendSymbol acc (ToSymbol c))
    LoopSpan _ 'Nothing             _   = TypeError (Text "Unbalanced brackets")

-- Eval 

type family Eval (a :: [Action]) (t :: Tape) :: Tape where
    Eval '[]                    t = t
    Eval (Increment ': rest)    t = Eval rest (MvRight t)
    Eval (Decrement ': rest)    t = Eval rest (MvLeft t)
    Eval (Plus      ': rest)    t = Eval rest (IncrementPtr t)
    Eval (Minus     ': rest)    t = Eval rest (DecrementPtr t)
    Eval (While body ': rest)   t = Eval rest (EvalWhileBody body t)

type family EvalWhileBody (body :: [Action]) (t :: Tape) :: Tape where
    EvalWhileBody body t = EvalWhileBodyHelper (GetCell t) body t

type family EvalWhileBodyHelper (n :: Nat) (body :: [Action]) (t :: Tape) :: Tape where
    EvalWhileBodyHelper 0 body t = t
    EvalWhileBodyHelper _ body t = EvalWhileBody body (Eval body t)

-- Tape ops 

type family MvLeft (t :: Tape) :: Tape where
    MvLeft ('Tape '[]       _ _) = TypeError (Text "Tape underflow: moved left past start")
    MvLeft ('Tape (l ': ls) f r) = 'Tape ls l (f ': r)

type family MvRight (t :: Tape) :: Tape where
    MvRight ('Tape _  _ '[])       = TypeError (Text "Tape overflow: moved right past end")
    MvRight ('Tape ls f (r ': rs)) = 'Tape (f ': ls) r rs

type family IncrementPtr (t :: Tape) :: Tape where
    IncrementPtr ('Tape l 255 r) = TypeError (Text "Cell overflow: value exceeded 255")
    IncrementPtr ('Tape l f   r) = 'Tape l (f+1) r

type family DecrementPtr (t :: Tape) :: Tape where
    DecrementPtr ('Tape l 0 r) = TypeError (Text "Cell underflow: cannot decrement past 0")
    DecrementPtr ('Tape l f r) = 'Tape l (f-1) r

type family GetCell (t :: Tape) :: Nat where
    GetCell ('Tape _ f _) = f

type family Reverse (xs :: [k]) :: [k] where
    Reverse '[]       = '[]
    Reverse (x ': xs) = Append (Reverse xs) '[x]

type family Append (xs :: [k]) (ys :: [k]) :: [k] where
    Append '[]       ys = ys
    Append (x ': xs) ys = x ': Append xs ys

type family TapeToList (t :: Tape) :: [Nat] where
    TapeToList ('Tape l f r) = Append (Reverse l) (f ': r)

--  Testes 

type Test  = TapeToList (BrainFuck "++++++++++[>+++++++>+++++++<<-]>+++++++++>+++<")
type Test2 = TapeToList (BrainFuck "+++++++++[>+++++++>+++++++>+++>+++++++>++++++>+++++++>++++++<<<<<<<-]>+++++++++>+++>++>++++++>+++++++++>++++++++>++++<<<<<<<")
