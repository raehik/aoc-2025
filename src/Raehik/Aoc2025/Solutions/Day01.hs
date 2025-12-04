{-# LANGUAGE UndecidableInstances #-}

module Raehik.Aoc2025.Solutions.Day01 where

import GHC.TypeNats
import Data.Type.Ord ( type OrdCond )
import Symparsec qualified
import Symparsec.Parser.Natural qualified as Symparsec
import Symparsec.Parser.Natural.Digits qualified as X
import Symparsec.Parser.While.Predicates qualified as X
import DeFun.Core
import GHC.TypeError qualified as TE

data Direction = L | R
data Rotation n = Rotation
  { direction :: Direction
  , distance  :: n
  }
type PRotation = Rotation Natural

-- | 0 -> this value, inclusive.
type DialMax = 99
type DialClicks = DialMax+1

type Turn :: Natural -> PRotation -> Natural
type family Turn position rotation where
    Turn position ('Rotation L distance) = TurnL position (distance `Mod` DialClicks)
    Turn position ('Rotation R distance) = (position + distance) `Mod` DialClicks

type TurnL position distance =
    IfNatLte distance position (position - distance) (position + 100 - distance)

-- common util I write
type IfNatLte n m fThen fElse = OrdCond (CmpNat n m) fThen fThen fElse

type Part1 :: [PRotation] -> Natural
type Part1 rs = Part1' 0 50 rs

type Part1' :: Natural -> Natural -> [PRotation] -> Natural
type family Part1' zeroes position rotations where
    Part1' zeroes position (r:rs) = Part1'' zeroes rs (Turn position r)
    Part1' zeroes position '[]    = zeroes
type family Part1'' zeroes rs newPosition where
    Part1'' zeroes rs 0           = Part1' (zeroes+1) 0           rs
    Part1'' zeroes rs newPosition = Part1' zeroes     newPosition rs

type Example :: [PRotation]
type Example =
    '[ 'Rotation L 68
     , 'Rotation L 30
     , 'Rotation R 48
     , 'Rotation L 5
     , 'Rotation R 60
     , 'Rotation L 55
     , 'Rotation L 1
     , 'Rotation L 99
     , 'Rotation R 14
     , 'Rotation L 82
     ]

type ParseRotation = Symparsec.LiftA2 (Con2 'Rotation)
    (Symparsec.Token DirectionPredicateSym)
    (Symparsec.NatBaseWhile 10 X.ParseDigitDecSym)

type family DirectionPredicate ch where
    DirectionPredicate 'L' = Just L
    DirectionPredicate 'R' = Just R
    DirectionPredicate _   = Nothing
type DirectionPredicateSym :: Char ~> Maybe Direction
data DirectionPredicateSym ch
type instance App DirectionPredicateSym ch = DirectionPredicate ch

type ParseRotations = ParseRotation `Symparsec.SepBy` Symparsec.TakeWhile1 (X.IsChar '\n')

type Extract :: Either e (a, x) -> a
type family Extract eea where
    Extract (Right '(a, _)) = a
    Extract (Left  e) = TE.TypeError (TE.Text "no, bad")
