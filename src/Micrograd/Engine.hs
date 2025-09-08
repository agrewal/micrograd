module Micrograd.Engine
  ( Op (..),
    evaluate,
  )
where

data Op
  = Scalar Double
  | Negate Op
  | Abs Op
  | ReLU Op
  | Add Op Op
  | Signum Op
  | Multiply Op Op
  | Divide Op Op
  | Exponentiate Op Op
  deriving (Eq, Show)

instance Num Op where
  (+) = Add
  (*) = Multiply
  negate = Negate
  abs = Abs
  signum = Signum
  fromInteger x = Scalar (fromInteger x)

instance Fractional Op where
  (/) = Divide
  fromRational x = Scalar (fromRational x)

instance Floating Op where
  (**) = Exponentiate

evaluate :: Op -> Double
evaluate op = case op of
  Scalar x -> x
  Abs x -> abs (evaluate x)
  Signum x -> signum (evaluate x)
  Negate x -> negate (evaluate x)
  ReLU x -> max 0 (evaluate x)
  Add x y -> evaluate x + evaluate y
  Multiply x y -> evaluate x * evaluate y
  Exponentiate x y -> evaluate x ** evaluate y
  Divide x y -> evaluate x / evaluate y
