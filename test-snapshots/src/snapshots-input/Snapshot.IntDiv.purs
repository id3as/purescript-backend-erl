-- @inline Snapshot.IntDiv.divBy never
-- @inline Snapshot.IntDiv.modBy never
-- @inline Snapshot.IntDiv.divBy1000 never
-- @inline Snapshot.IntDiv.divDifferenceBy1000 never
-- @inline Snapshot.IntDiv.divByMinus3 never
-- @inline Snapshot.IntDiv.quotBy never
-- @inline Snapshot.IntDiv.remBy never
module Snapshot.IntDiv where

import Prelude

import Data.Int (quot, rem)
import Effect (Effect)
import Test.Assert (assert')

-- `div` on Int is Euclidean (the remainder is never negative, so it rounds
-- down for a positive divisor) and `x div 0` is 0. Erlang's `div` truncates
-- toward zero, and raises on 0.
divBy :: Int -> Int -> Int
divBy x y = x `div` y

modBy :: Int -> Int -> Int
modBy x y = x `mod` y

-- A positive constant divisor, the common case
divBy1000 :: Int -> Int
divBy1000 x = x `div` 1000

-- A dividend that is not a variable, so it must be evaluated once
divDifferenceBy1000 :: Int -> Int -> Int
divDifferenceBy1000 a b = (a - b) `div` 1000

-- A negative constant divisor
divByMinus3 :: Int -> Int
divByMinus3 x = x `div` (-3)

-- `quot` and `rem` truncate toward zero: Erlang's `div` and `rem`
quotBy :: Int -> Int -> Int
quotBy x y = x `quot` y

remBy :: Int -> Int -> Int
remBy x y = x `rem` y

main :: Effect Unit
main = do
  assert' "1999 div 1000" $ divBy1000 1999 == 1
  assert' "0 div 1000" $ divBy1000 0 == 0
  assert' "-1 div 1000" $ divBy1000 (-1) == -1
  assert' "-1000 div 1000" $ divBy1000 (-1000) == -1
  assert' "-1001 div 1000" $ divBy1000 (-1001) == -2
  assert' "(1 - 1025) div 1000" $ divDifferenceBy1000 1 1025 == -2
  assert' "7 div 2" $ divBy 7 2 == 3
  assert' "-7 div 2" $ divBy (-7) 2 == -4
  assert' "7 div -2" $ divBy 7 (-2) == -3
  assert' "-7 div -2" $ divBy (-7) (-2) == 4
  assert' "7 div 0" $ divBy 7 0 == 0
  assert' "-7 div 0" $ divBy (-7) 0 == 0
  assert' "7 div -3" $ divByMinus3 7 == -2
  assert' "-7 div -3" $ divByMinus3 (-7) == 3
  assert' "-6 div -3" $ divByMinus3 (-6) == 2
  assert' "-7 mod 2" $ modBy (-7) 2 == 1
  assert' "-7 mod -2" $ modBy (-7) (-2) == 1
  assert' "div and mod agree" $ divBy (-7) 2 * 2 + modBy (-7) 2 == -7
  -- 2^53 + 1: past what a float holds exactly
  let big = 2097152 * 2097152 * 2048 + 1
  assert' "(2^53 + 1) div 1" $ divBy big 1 == big
  assert' "-(2^53 + 1) div 2" $ divBy (negate big) 2 == negate (2097152 * 2097152 * 1024) - 1
  assert' "-7 quot 2" $ quotBy (-7) 2 == -3
  assert' "-7 rem 2" $ remBy (-7) 2 == -1
