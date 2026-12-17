module QPP.Semantics.Stabilizer where

import QPP.Syntax
import QPP.Semantics

data Row = Row
  { negative :: Bit
  , xBits :: [Bit]
  , zBits :: [Bit]
  } deriving (Eq, Show)

type Tableau = [Row]

type StateT = Tableau

data OpT = OpT { runOp :: Tableau -> Tableau }

allZero :: [Bit] -> Bool
allZero [0] = True
allZero (0:bs) = allZero bs
allZero _ = False

zRow :: Int -> Int -> Row
zRow n q = Row 0 (replicate n 0)
           [Bit (j == q) | j <- [0 .. n-1]]

zeroTableau :: Int -> Tableau
zeroTableau n = [zRow n q | q <- [0 .. n-1]]

ket :: [Bit] -> Tableau
ket bs = if allZero bs 
         then zeroTableau $ length bs
         else error $ "Only all zero kets are supported"

evalOp :: QOp -> OpT
evalOp = undefined

apply :: OpT -> StateT -> StateT
apply = undefined

applyOp :: QOp -> StateT -> StateT
applyOp = undefined

measure1 :: (StateT, Outcomes, RNG) -> Nat -> (StateT, Outcomes, RNG)
measure1 = undefined

evalStep :: (StateT, Outcomes, RNG) -> Step -> (StateT, Outcomes, RNG)
evalStep = undefined

evalProg :: Program -> StateT -> RNG -> (StateT, Outcomes, RNG)
evalProg = undefined