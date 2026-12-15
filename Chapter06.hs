module Chapter06 where

import QPP
import QPP.Semantics.Matrix
import Data.Ratio (denominator)
import Chapter02
import Chapter03 (sameMatrix)
import Chapter04

data Row = Row
  { negative :: Bit
  , xBits :: [Bit]
  , zBits :: [Bit]
  } deriving (Eq, Show)

type Tableau = [Row]

bits :: Row -> [Bit]
bits p = xBits p ++ zBits p

identityRow :: Int -> Row
identityRow n = Row 0 (replicate n 0)
                      (replicate n 0)

zRow :: Int -> Int -> Row
zRow n q = Row 0 (replicate n 0)
           [Bit (j == q) | j <- [0 .. n-1]]

zeroTableau :: Int -> Tableau
zeroTableau n = [zRow n q | q <- [0 .. n-1]]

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

sGate :: QOp
sGate = Phase (1/4) ⊗ R Z (1/2)

setAt :: Int -> a -> [a] -> [a]
setAt q value xs = take q xs ++ [value] ++ drop (q+1) xs

hRow :: Int -> Row -> Row
hRow q p = Row (negative p + x * z)
               (setAt q z (xBits p))
               (setAt q x (zBits p))
  where
    x = xBits p !! q
    z = zBits p !! q

sRow :: Int -> Row -> Row
sRow q p = Row (negative p + x * z)
               (xBits p)
               (setAt q (z + x) (zBits p))
  where
    x = xBits p !! q
    z = zBits p !! q

cnotRow :: Int -> Int -> Row -> Row
cnotRow a b p = Row (negative p + flipSign) xs zs
  where
    xa = xBits p !! a
    xb = xBits p !! b
    za = zBits p !! a
    zb = zBits p !! b
    flipSign = xa * zb * (xb + za + 1)
    xs = setAt b (xb + xa) (xBits p)
    zs = setAt a (za + zb) (zBits p)

applyH :: Int -> Tableau -> Tableau
applyH q tab = map (hRow q) tab

applyS :: Int -> Tableau -> Tableau
applyS q tab = map (sRow q) tab

applyCNOT :: Int -> Int -> Tableau -> Tableau
applyCNOT a b tab = map (cnotRow a b) tab

bellTableau :: Tableau
bellTableau = applyCNOT 0 1 (applyH 0 (zeroTableau 2))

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

tGate :: QOp
tGate = Phase (1/8) ⊗ R Z (1/4)

isCoordinateAxis :: QOp -> Bool
isCoordinateAxis a = a `elem` [X, Y, Z]

isHalfInteger :: Rational -> Bool
isHalfInteger θ = denominator (2 * θ) == 1

isPauliString :: QOp -> Bool
isPauliString (Id _) = True
isPauliString (Tensor u v) = isPauliString u && isPauliString v
isPauliString u = isCoordinateAxis u

nonCliffordCount :: QOp -> Int
nonCliffordCount (R a θ)
  | isHalfInteger θ && isCoordinateAxis a = 0
  | otherwise = 1
nonCliffordCount (C u)
  | isPauliString u = 0
  | otherwise = 1
nonCliffordCount (Tensor u v) = nonCliffordCount u + nonCliffordCount v
nonCliffordCount (DirectSum _ _) = 1
nonCliffordCount (Compose u v) = nonCliffordCount u + nonCliffordCount v
nonCliffordCount (Adjoint u) = nonCliffordCount u
nonCliffordCount _ = 0
