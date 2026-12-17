-- Exercise scaffold: the imports below are unused until the hole is filled.
{-# OPTIONS_GHC -Wno-unused-imports #-}
-- | Stabilizer semantics — an exercise hole. Fill in the backend interface
--   described in "QPP.Semantics": `StateT`, `OpT`, `ket`, `evalOp`, `apply`,
--   `measure1`, and `evalStep`/`evalProg` (the latter two via
--   `evalStepWith`/`evalProgWith`).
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

ket :: [Bit] -> Tableau
ket = undefined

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