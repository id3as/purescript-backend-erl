module Snapshot.OrdCompare where

-- `compare` through the prelude's primitive Ord dictionaries, with the
-- Ordering used as a value. These should compile to native comparisons, not
-- to a call through data_ord@ps:ordInt() and its curried compare.

import Prelude

import Effect (Effect)
import Test.Assert (assert)

compareInts :: Int -> Int -> Ordering
compareInts = compare

compareStrings :: String -> String -> Ordering
compareStrings = compare

compareNumbers :: Number -> Number -> Ordering
compareNumbers = compare

compareBooleans :: Boolean -> Boolean -> Ordering
compareBooleans = compare

compareChars :: Char -> Char -> Ordering
compareChars = compare

-- A derived instance on a record newtype: each field compared in label order.
newtype Key = Key { n :: Int, s :: String }

derive instance Eq Key
derive instance Ord Key

compareKeys :: Key -> Key -> Ordering
compareKeys = compare

-- The arguments are evaluated once, even though both comparisons use them.
compareSums :: Int -> Int -> Int -> Ordering
compareSums a b c = compare (a + b) (b + c)

-- The case the optimiser already handled: a single constructor test.
lessThanByCompare :: Int -> Int -> Boolean
lessThanByCompare a b = compare a b == LT

maxNumber :: Number -> Number -> Number
maxNumber = max

main :: Effect Unit
main = do
  assert $ compareInts 1 2 == LT
  assert $ compareInts 2 2 == EQ
  assert $ compareInts 3 2 == GT
  assert $ compareInts (-1) 0 == LT
  assert $ compareStrings "a" "b" == LT
  assert $ compareStrings "ab" "a" == GT
  assert $ compareStrings "" "" == EQ
  assert $ compareNumbers 1.5 1.25 == GT
  assert $ compareNumbers 0.0 0.0 == EQ
  assert $ compareBooleans false true == LT
  assert $ compareBooleans true true == EQ
  assert $ compareChars 'a' 'b' == LT
  assert $ compareKeys (Key { n: 1, s: "z" }) (Key { n: 2, s: "a" }) == LT
  assert $ compareKeys (Key { n: 2, s: "a" }) (Key { n: 2, s: "b" }) == LT
  assert $ compareKeys (Key { n: 2, s: "b" }) (Key { n: 2, s: "b" }) == EQ
  assert $ compareKeys (Key { n: 3, s: "a" }) (Key { n: 2, s: "b" }) == GT
  assert $ compareSums 1 2 3 == LT
  assert $ compareSums 3 2 1 == GT
  assert $ lessThanByCompare 1 2
  assert $ not (lessThanByCompare 2 2)
  assert $ maxNumber 1.0 2.0 == 2.0
