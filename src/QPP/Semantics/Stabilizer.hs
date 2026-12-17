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
applyOp e ψ = case e of
    Id _          -> undefined
    Phase θ       -> undefined
    Permute ks    -> undefined
    R u θ         -> undefined
    C u           -> undefined
    DirectSum u v -> undefined
    Compose u v   -> undefined
    Adjoint u     -> undefined
    Tensor u v    -> undefined
    X             -> undefined
    Y             -> undefined
    Z             -> undefined
    H             -> undefined
    SX            -> undefined

overlap :: [Bit] -> [Bit] -> Int
overlap xs zs = length (filter (== 1) (zipWith (*) xs zs))

commutes :: Row -> Row -> Bool
commutes p q = even (overlap (xBits p) (zBits q)
                  + overlap (zBits p) (xBits q))

multiplyRows :: Row -> Row -> Row
multiplyRows p q
  | not (commutes p q) = error "multiplyRows: rows anticommute"
  | otherwise = Row (Bit (k `mod` 4 == 2)) xs zs
  where
    xs = zipWith (+) (xBits p) (xBits q)
    zs = zipWith (+) (zBits p) (zBits q)
    phase r = 2 * fromEnum (negative r)
            + overlap (xBits r) (zBits r)
    k = phase p + phase q
      + 2 * overlap (zBits p) (xBits q)
      - overlap xs zs

bits :: Row -> [Bit]
bits p = xBits p ++ zBits p

reduceRow :: Tableau -> Row -> Row
reduceRow tab target = go 0 tab target
  where
    width = length (bits target)
    go _ [] p = p
    go j rows p
      | j == width = p
      | otherwise =
        case break (\g -> bits g !! j == 1) rows of
          (_, []) -> go (j+1) rows p
          (before, pivot : after) ->
            let clear g =
                  if bits g !! j == 1
                  then multiplyRows g pivot
                  else g
            in go (j+1) (map clear (before ++ after))
                        (clear p)

measureZ :: Int -> Tableau -> RNG -> (Tableau, Bit, RNG)
measureZ q tab rng =
  case break (\g -> xBits g !! q == 1) tab of
    (_, []) ->
      let reduced = reduceRow tab observable
      in (tab, negative reduced, rng)
    (before, pivot : after) ->
      case rng of
        [] -> error "measureZ: empty random supply"
        r : rest ->
          let b = Bit (r >= 0.5)
              clear g =
                if xBits g !! q == 1
                then multiplyRows g pivot
                else g
              measured = observable { negative = b }
              tab' = map clear before ++ [measured]
                                      ++ map clear after
          in (tab', b, rest)
  where
    observable = zRow (length tab) q

measure1 :: (StateT, Outcomes, RNG) -> Nat -> (StateT, Outcomes, RNG)
measure1 (_, _, []) _ = error $ error "Random numbers exhausted."
measure1 (state, outcomes, rng) n = 
  let (state', outcome, rng') = measureZ n state rng
  in (state', outcome:outcomes, rng')

evalStep :: (StateT, Outcomes, RNG) -> Step -> (StateT, Outcomes, RNG)
evalStep = undefined

evalProg :: Program -> StateT -> RNG -> (StateT, Outcomes, RNG)
evalProg = undefined