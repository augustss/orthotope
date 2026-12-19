-- Copyright 2020 Google LLC
--
-- Licensed under the Apache License, Version 2.0 (the "License");
-- you may not use this file except in compliance with the License.
-- You may obtain a copy of the License at
--
--      http://www.apache.org/licenses/LICENSE-2.0
--
-- Unless required by applicable law or agreed to in writing, software
-- distributed under the License is distributed on an "AS IS" BASIS,
-- WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
-- See the License for the specific language governing permissions and
-- limitations under the License.

-- An operation applied to its input, on the views the calls share, and the
-- count of the bytes a call allocates, for the specialisation benchmark and
-- test alike.
{-# LANGUAGE ExistentialQuantification #-}
module Call ( Call (..), call, callOnce, Form (..), View (..), views, viewName
            , n, elemsLarge, elemsFrom, whole
            , Size (..), sizeLarge, sizeSmall, sizeEmpty
            , allocatedSecond ) where

import Control.DeepSeq (NFData)
import Control.Exception (evaluate)
import Data.Typeable (Typeable)
import Data.Char (toLower)
import Data.Int (Int64)
import GHC.Conc (getAllocationCounter, setAllocationCounter)
import GHC.Exts (inline)
import System.Mem (performMajorGC)

import Summed (Summed (..))

-- | An operation, its name and its input, its result comparable to
-- another call's, the operation with its result summed, and whether it runs
-- on one view.
data Call = forall a b. (NFData a, NFData b, Eq b, Show b, Typeable b)
                     => Call String (a -> b) a (a -> Double) Bool

-- | A call and its result summed at its site, compiled as a client's own
-- @summed (f x)@ is: 'inline' unfolds the row's expression @f@ into the sum,
-- and GHC inlines the operation there as it would for a client.  The expression
-- written out twice compiles the same; 'inline' on the operation's own name, at
-- the row, inlines more, but for a class method such as @convert@.
{-# INLINE call #-}
call :: (NFData a, NFData b, Eq b, Show b, Typeable b, Summed b)
     => String -> (a -> b) -> a -> Call
call nm f x = Call nm f x (\ y -> summed (inline f y)) False

-- | A call that runs on one view, 'Strided': one whose input is no view, whose
-- arm accesses none of it or only an outer array that lies alike on every view,
-- or whose arms another row takes on every view, as that of < does the arms of
-- <=, >, >=, max and min; or one whose input lies in its vector as the row's
-- name says on that view but not on every other, or is cut out of an array that
-- fromList builds and so lies alike on every view.
{-# INLINE callOnce #-}
callOnce :: (NFData a, NFData b, Eq b, Show b, Typeable b, Summed b)
         => String -> (a -> b) -> a -> Call
callOnce nm f x = Call nm f x (\ y -> summed (inline f y)) True

-- | Whether a call's input is the view or the view normalized, every other
-- input derived from either alike.
data Form = Viewed | Normalized
  deriving Show

-- | How the view of a shape lies in its vector: 'Dense', the natural strides,
-- the whole vector in order; 'Strided', the inner dimension at the stride
-- of the outer's extent, the whole vector out of order; 'Runs', rows cut out
-- of wider ones; 'Scaled', every other element of each row; 'Bcastmid', one row
-- repeated at stride 0; 'Flip', each row reversed, at stride -1; 'Window', each
-- row one element on from the one before, so that the rows overlap; 'Bcast',
-- one column repeated at stride 0; 'Scalar', one element at stride 0
-- throughout.
data View = Dense | Strided | Runs | Scaled | Bcastmid
          | Flip | Window | Bcast | Scalar
  deriving (Eq, Show, Enum, Bounded)

-- | Every view.
views :: [View]
views = [minBound .. maxBound]

-- | The view's name, in lower case.
viewName :: View -> String
viewName v = case show v of
  c : cs -> toLower c : cs
  [] -> []

-- | The element count of the large shape, [400, 500].
n :: Int
n = 200000

-- | The elements of the large shape.
elemsLarge :: [Double]
elemsLarge = take n elemsFrom

-- | Elements without end, spread over [0, 1).
elemsFrom :: [Double]
elemsFrom = [ fromIntegral ((i * 2654435761) `mod` 1000003) / 1000003
            | i <- [0 :: Int ..] ]

-- | The elements as whole numbers, spread over [0, 200).
whole :: Integral a => [Double] -> [a]
whole = map (truncate . (* 200))

-- | A size's values but its rows, which the preprocessor's conditions read
-- and so stay a macro: the columns, a row, an element's index, the rows a
-- slice keeps, the elements per pair update2000 builds, the length of the
-- rows cut out of wider ones at elements of one or two bytes and at Bools all
-- alike, that of those at Bools that differ and at Doubles and that of those at
-- Complex Doubles, and the elements of six windows' input and the lengths of
-- the three that differ between sizes.
data Size = Size { cols, irow :: Int, ielem :: [Int], sliceRows, perPair
                 , runW, runB, runZ, twn, tw4, tw5, tw6 :: Int }

-- | The large size, [400, 500], the small, [3, 3], and the empty, [0, 3],
-- the small size's values, of which its calls read only the columns
-- and perPair.
sizeLarge, sizeSmall, sizeEmpty :: Size
sizeLarge = Size { cols = 500, irow = 7, ielem = [3, 4], sliceRows = 398
                 , perPair = 100, runW = 250, runB = 48, runZ = 24
                 , twn = 628, tw4 = 32, tw5 = 96, tw6 = 97 }
sizeSmall = Size { cols = 3, irow = 1, ielem = [1, 1], sliceRows = 1
                 , perPair = 2, runW = 2, runB = 2, runZ = 2
                 , twn = 172, tw4 = 5, tw5 = 33, tw6 = 34 }
sizeEmpty = sizeSmall

-- The bytes the thread allocates evaluating @f x@ to WHNF.
{-# NOINLINE allocated #-}
allocated :: (a -> b) -> a -> IO Int64
allocated f x = do
  setAllocationCounter maxBound
  _ <- evaluate (f x)
  c <- getAllocationCounter
  return (maxBound - c)

-- | The bytes the second of two calls allocates, the specialisation benchmark's
-- figure.  A major collection between the first call, which evaluates the part
-- of the input the calls use, and the second, so that the second follows none
-- of the indirections that evaluating the input left.
{-# NOINLINE allocatedSecond #-}
allocatedSecond :: (a -> b) -> a -> IO Int64
allocatedSecond f x = do
  _ <- allocated f x
  performMajorGC
  allocated f x
