{-# OPTIONS_GHC -Wno-missing-methods #-}

module Micrograd.Engine
  ( Op (..),
    evaluate,
    evaluateNoVars,
    var,
  )
where

import Data.IntMap.Lazy (IntMap)
import Data.IntMap.Lazy qualified as IntMap
import Data.Maybe (fromMaybe)
import Prelude hiding (lookup)

data Op
  = Constant Double
  | Var Int
  | Negate Op
  | Abs Op
  | ReLU Op
  | Add Op Op
  | Signum Op
  | Multiply Op Op
  | Divide Op Op
  | Exponentiate Op Op
  deriving (Eq, Show)

var :: Int -> Op
var = Var

instance Num Op where
  (+) = Add
  (*) = Multiply
  negate = Negate
  abs = Abs
  signum = Signum
  fromInteger x = Constant (fromInteger x)

instance Fractional Op where
  (/) = Divide
  fromRational x = Constant (fromRational x)

instance Floating Op where
  (**) = Exponentiate

evaluate :: IntMap Double -> Op -> Double
evaluate m op = case op of
  Constant x -> x
  Abs x -> abs (evaluate m x)
  Signum x -> signum (evaluate m x)
  Negate x -> negate (evaluate m x)
  ReLU x -> max 0 (evaluate m x)
  Add x y -> evaluate m x + evaluate m y
  Multiply x y -> evaluate m x * evaluate m y
  Exponentiate x y -> evaluate m x ** evaluate m y
  Divide x y -> evaluate m x / evaluate m y
  Var i -> fromMaybe (error ("Variable " ++ show i ++ " not found")) (IntMap.lookup i m)

evaluateNoVars :: Op -> Double
evaluateNoVars = evaluate IntMap.empty
