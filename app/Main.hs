module Main where

import Data.IntMap.Lazy (IntMap)
import Data.IntMap.Lazy qualified as IntMap
import Micrograd.Engine

main :: IO ()
main = do
  -- let a :: Op = -4
  -- let b :: Op = 2
  let a = var 0
  let b = var 1
  let c = a + b
  let d = a * b + b ** 3
  let c' = c + c + 1
  let c'' = c' + 1 + c' + (-a)
  let d' = d + d * 2 + ReLU (b + a)
  let d'' = d' + 3 * d' + ReLU (b - a)
  let e = c'' - d''
  let f = e ** 2
  let g = f / 2.0
  let g' = g + 10 / f
  let m :: IntMap Double = IntMap.fromList [(0, -4), (1, 2)]
  putStrLn $ "g': " ++ show g'
  putStrLn $ "g' evaluated: " ++ show (evaluate m g')
  let (val, grad) = evaluateWithBackwardGradient m g' 1
  putStrLn $ "g' evaluated with backward gradient: " ++ show val
  putStrLn $ "Gradient: " ++ show grad
