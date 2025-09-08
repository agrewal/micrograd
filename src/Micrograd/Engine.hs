-- {-# LANGUAGE ExistentialQuantification #-}
-- {-# LANGUAGE GADTs #-}

module Micrograd.Engine
  ( Op (..),
    evaluate,
    backward,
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

backward :: Op -> Double -> Double
backward op grad = case op of
  Scalar _ -> grad
  Abs x -> backward x (grad * signum (evaluate x))
  Signum _ -> 0
  Negate x -> backward x (negate grad)
  ReLU x -> if evaluate x > 0 then backward x grad else 0
  Add x y -> backward x grad + backward y grad
  Multiply x y ->
    backward x (grad * evaluate y) + backward y (grad * evaluate x)
  Exponentiate x y ->
    backward x (grad * evaluate y * (evaluate x ** (evaluate y - 1)))
      + backward y (grad * (evaluate x ** evaluate y) * log (evaluate x))
  Divide x y ->
    backward x (grad / evaluate y)
      + backward y (negate grad * evaluate x / (evaluate y ** 2))
