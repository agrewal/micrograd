module Micrograd.NN where

import Control.Monad.Random.Strict
import Data.IntMap.Lazy (IntMap)
import Data.IntMap.Lazy qualified as IntMap
import Data.Maybe (fromMaybe)
import Micrograd.Engine
import Prelude hiding (lookup)

data Neuron = Neuron
  { weights :: [Int],
    bias :: Int
  }
  deriving (Show, Eq)

randomNeuron :: Int -> IntMap Double -> Int -> Rand StdGen (Neuron, IntMap Double, Int)
randomNeuron numWeights weightMap totalWeights = do
  let wsIndices = [totalWeights .. totalWeights + numWeights - 1]
      bIndex = totalWeights + numWeights
  wsValues <- replicateM numWeights (getRandomR (-1.0, 1.0))
  bValue <- getRandomR (-1.0, 1.0)
  let newWeightMap = IntMap.union weightMap (IntMap.fromList (zip wsIndices wsValues ++ [(bIndex, bValue)]))
  pure (Neuron wsIndices bIndex, newWeightMap, totalWeights + numWeights + 1)

-- Alternative simpler version without weight map management
-- randomNeuron :: Int -> Rand StdGen Neuron
-- randomNeuron n = do
--   ws <- replicateM n (getRandomR (-1.0, 1.0))
--   b <- getRandomR (-1.0, 1.0)
--   pure (Neuron ws b)

newtype Layer = Layer [Neuron]
  deriving (Show, Eq)

-- randomLayer :: Int -> Int -> Rand StdGen Layer
-- randomLayer numInputs numNeurons = do
--   ns <- replicateM numNeurons (randomNeuron numInputs)
--   pure (Layer ns)
--

randomLayer :: Int -> Int -> IntMap Double -> Int -> Rand StdGen (Layer, IntMap Double, Int)
randomLayer numInputs numNeurons weightMap totalWeights = do
  let go 0 wm tw acc = pure (Layer (reverse acc), wm, tw)
      go n wm tw acc = do
        (neuron, newWm, newTw) <- randomNeuron numInputs wm tw
        go (n - 1) newWm newTw (neuron : acc)
  go numNeurons weightMap totalWeights []

newtype MLP = MLP [Layer]
  deriving (Show, Eq)

randomMLP :: [Int] -> IntMap Double -> Int -> Rand StdGen (MLP, IntMap Double, Int)
randomMLP layerSizes weightMap totalWeights = do
  let go [] wm tw acc = pure (MLP (reverse acc), wm, tw)
      go [_] wm tw acc = pure (MLP (reverse acc), wm, tw) -- No layer to create for the last size
      go (n1 : n2 : ns) wm tw acc = do
        (layer, newWm, newTw) <- randomLayer n1 n2 wm tw
        go (n2 : ns) newWm newTw (layer : acc)
  go layerSizes weightMap totalWeights []

class Module a where
  forward :: a -> [Op] -> [Op]

instance Module Neuron where
  forward (Neuron ws b) inputs =
    let wVars = map Var ws
        bVar = Var b
        z = sum (zipWith (*) wVars inputs) + bVar
     in [ReLU z]

instance Module Layer where
  forward (Layer neurons) inputs =
    concatMap (`forward` inputs) neurons

instance Module MLP where
  forward (MLP layers) inputs = case layers of
    [] -> inputs
    (l : ls) -> forward (MLP ls) (forward l inputs)

class WeightMap a where
  getWeight :: a -> Int -> Double

instance WeightMap (IntMap Double) where
  getWeight wm i = fromMaybe (error ("Weight " ++ show i ++ " not found")) (IntMap.lookup i wm)
