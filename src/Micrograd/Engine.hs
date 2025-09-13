{-# OPTIONS_GHC -Wno-missing-methods #-}

module Micrograd.Engine
  ( Op (..),
    evaluate,
    evaluateNoVars,
    evaluateWithBackwardGradient,
    var,
    constant,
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

constant :: Double -> Op
constant = Constant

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
evaluate d op = case op of
  Constant x -> x
  Abs x -> abs (evaluate d x)
  Signum x -> signum (evaluate d x)
  Negate x -> negate (evaluate d x)
  ReLU x -> max 0 (evaluate d x)
  Add x y -> evaluate d x + evaluate d y
  Multiply x y -> evaluate d x * evaluate d y
  Exponentiate x y -> evaluate d x ** evaluate d y
  Divide x y -> evaluate d x / evaluate d y
  Var i -> fromMaybe (error ("Variable " ++ show i ++ " not found")) (IntMap.lookup i d)

evaluateNoVars :: Op -> Double
evaluateNoVars = evaluate IntMap.empty

-- Backward gradient evaluation
-- var data, op, upstream gradient, (current value, gradients for vars)
evaluateWithBackwardGradient :: IntMap Double -> Op -> Double -> (Double, IntMap Double)
evaluateWithBackwardGradient d op g = case op of
  Constant x -> (x, IntMap.empty)
  Var i -> (fromMaybe (error ("Variable " ++ show i ++ " not found")) (IntMap.lookup i d), IntMap.singleton i g)
  Negate x ->
    let (valX, gradX) = evaluateWithBackwardGradient d x (-g)
     in (negate valX, gradX)
  Abs x ->
    let (valX, gradX) = evaluateWithBackwardGradient d x (g * signum valX)
     in (abs valX, gradX)
  ReLU x ->
    let (valX, gradX) = evaluateWithBackwardGradient d x (if valX > 0 then g else 0)
     in (max 0 valX, gradX)
  Signum x ->
    let (valX, gradX) = evaluateWithBackwardGradient d x 0
     in (signum valX, gradX)
  Add x y ->
    let (valX, gradX) = evaluateWithBackwardGradient d x g
        (valY, gradY) = evaluateWithBackwardGradient d y g
     in (valX + valY, IntMap.unionWith (+) gradX gradY)
  Multiply x y ->
    let (valX, gradX) = evaluateWithBackwardGradient d x (g * valY)
        (valY, gradY) = evaluateWithBackwardGradient d y (g * valX)
     in (valX * valY, IntMap.unionWith (+) gradX gradY)
  Divide x y ->
    let (valX, gradX) = evaluateWithBackwardGradient d x (g / valY)
        (valY, gradY) = evaluateWithBackwardGradient d y (-(g * valX / (valY * valY)))
     in (valX / valY, IntMap.unionWith (+) gradX gradY)
  Exponentiate x y ->
    let (valX, gradX) = evaluateWithBackwardGradient d x (g * valY * (valX ** (valY - 1)))
        (valY, gradY) = evaluateWithBackwardGradient d y (g * (valX ** valY) * log valX)
     in (valX ** valY, IntMap.unionWith (+) gradX gradY)
    where
