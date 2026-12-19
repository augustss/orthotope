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

{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeApplications #-}
-- DynamicTest holds the edge cases of the code the families share, and
-- DynamicGTest's properties check the invalid operations genBadOp draws and
-- update's out-of-bounds index at every backend.  Shaped lacks the other
-- families' tests of bad shapes and arguments that its types reject, and
-- maximumA_empty, maximumA and minimumA wanting a size of at least 1.  Its
-- types accept a stride of 0 but refuse every read of the result, so it has no
-- stride_3.
module ShapedTest(test) where

import Control.DeepSeq (rnf)
import Data.Array.Convert (convert, convertE)
import qualified Data.Array.Dynamic as D
import qualified Data.Array.DynamicS as DS
import qualified Data.Array.Ranked as R
import qualified Data.Array.RankedS as RS
import Data.Array.Shape (listP, validShape, withShape, withShapeP)
import Data.Array.Shaped
import qualified Data.Array.Internal as I
import qualified Data.Array.Internal.ShapedG as SG
import qualified Data.Array.ShapedS as SS
import qualified Data.Array.ShapedU as SU
import Data.Proxy (Proxy(..))
import qualified Data.Vector as V
import Data.Word (Word8)
import Test.Framework (Test, testGroup)
import Test.Framework.Providers.HUnit (testCase)
import Test.HUnit (assertEqual)
import Text.Read (readMaybe)
import Views
  (Owns (..), assertThrowsIn, assertThrowsWith, assertWhnfThrowsIn)

test :: Test
test = testGroup "Shaped" $
  let a1, a1' :: Array [2,3] Int
      a1 = fromList [1..6]
      a1' = fromList [2..7]
      a2 :: Array [3,2] Int
      a2 = transpose @'[1,0] a1
      show_1 = assertEqual "1" "fromList @[2,3] [1,2,3,4,5,6]" (show a1)
      show_2 = assertEqual "2" "fromList @[3,2] [1,4,2,5,3,6]" (show a2)
      eq_1 = assertEqual "1" True (a1 == a1)
      eq_2 = assertEqual "2" False (a1 == a1')
      ord_1 = assertEqual "1" EQ (a1 `compare` a1)
      ord_2 = assertEqual "2" LT (a1 `compare` a1')
      shapeL_1 = assertEqual "1" [2,3] (shapeL a1)
      shapeL_2 = assertEqual "2" [3,2] (shapeL a2)
      rank_1 = assertEqual "1" 2 (rank a1)
      -- Foldable's length and null.
      foldable_1 = assertEqual "1" (6, False, 0, True)
                                   (length a1, null a1, length e, null e)
        where e = (fromList [] :: Array [2,0] Int)
      index_1 = assertEqual "1" (fromList [1,2,3]) (index a1 0)
      index_2 = assertEqual "2" (fromList [1,4]) (index a2 0)
      index_3 = assertEqual "3" (fromList [4]) (a2 `index` 0 `index` 1)
      index_4 = assertThrowsWith "<0" "index: out of bounds (-1,2)"
                                 (index a1 (-1))
      index_5 = assertThrowsIn ">" "index" (index a1 2)
      -- An extent past maxBound fails as it is read, in index or in making
      -- the array, whichever GHC evaluates first; so the array is made as
      -- a user would make it, not left undefined, which an INLINABLE index
      -- forced first.
      index_6 = assertWhnfThrowsIn "6" "Shape"
                  (index (constant 0 :: Array '[18446744073709551619] Int) 3)
      -- ShapedG's show need not know how to show a vector.
      constraints_3 = assertEqual "3" (show a1)
                                      (showG (SG.fromList [1..6]
                                                :: SG.Array [2,3] [] Int))
        where showG :: (Show a, I.Vector v, I.VecElem v a, Shape sh) =>
                       SG.Array sh v a -> String
              showG a = show a
      toList_1 = assertEqual "1" [1,2,3,4,5,6] (toList a1)
      toList_2 = assertEqual "2" [1,4,2,5,3,6] (toList a2)
      toVector_1 = assertEqual "1" (V.fromList [1,2,3,4,5,6]) (toVector a1)
      toVector_2 = assertEqual "2" (V.fromList [1,4,2,5,3,6]) (toVector a2)
      fromList_1 = assertThrowsIn "sh" "fromList"
                                  (fromList [1,2] :: Array '[] Int)
      fromList_2 = assertThrowsIn "sh" "fromList"
                                  (fromList [1,2] :: Array [4,5] Int)
      -- A list longer than the shape fails, counted no further than one past
      -- it.
      fromList_3 = assertThrowsWith "3"
                     "fromList: size mismatch ([2,3],more than 6)"
                     (fromList [1 ..] :: Array [2,3] Int)
      -- Shapes with an extent or a size past maxBound, the extent below 2^64:
      -- fromList at '[2^64+3] made GHC 9.14.1 panic, not 9.14.2.
      fromList_4 = assertThrowsIn "4" "Shape"
                                  (fromList []
                                     :: Array [4294967296, 4294967296] Int)
      fromList_5 = assertThrowsIn "5" "Shape"
                                  (fromList [1,2,3]
                                     :: Array '[9223372036854775811] Int)
      fromVector_1 = assertEqual "1" a1 (fromVector $ V.fromList [1..6])
      fromVector_2 = assertThrowsIn "2" "fromVector"
                                    (fromVector (V.fromList [1..5])
                                       :: Array [2,3] Int)
      -- Read rejects a shape other than the type's, and a list of another size.
      read_1 = do
        assertEqual "shape" (Nothing :: Maybe (Array [2,3] Int))
                            (readMaybe "fromList @[3,2] [1,2,3,4,5,6]")
        assertEqual "size" (Nothing :: Maybe (Array [2,3] Int))
                           (readMaybe "fromList @[2,3] [1,2,3]")
      normalize_1 = assertEqual "1" a1 (normalize a1)
      -- toVector of a row is a slice of the whole vector, which normalize
      -- keeps, as it keeps a normal array and one whose dimension of extent 1
      -- has stride 0, and which force copies the row out of, as it copies
      -- a normal array.
      normalize_2 = do
        assertEqual "index" True (shares row)
        assertEqual "normalize index" True (shares (normalize row))
        assertEqual "reshape index" True (shares row1)
        assertEqual "normalize reshape index" True (shares (normalize row1))
        assertEqual "normalize" True (shares (normalize big))
        assertEqual "normalize reshape reshape" True
          (shares (normalize (reshape (reshape big :: Array '[4000] Int)
                                :: Array '[4000,1] Int)))
        assertEqual "force index" False (shares (force row))
        assertEqual "force reshape index" False (shares (force row1))
        assertEqual "force" False (shares (force big))
        where big = fromList [1..4000] :: Array '[4,1000] Int
              row = index big 1
              row1 = reshape row :: Array '[1,1000] Int
              shares a = sameStorage (toVector a) (toVector big)
      reshape_1 = assertEqual "1" (fromList [1..6] :: Array '[6] Int) (reshape a1)
      reshape_2 = assertEqual "2" (fromList [1,4,2,5,3,6])
                                  (reshape a2 :: Array [1,2,3,1] Int)
      a3 :: Array '[1] Int
      a3 = fromList [5]
      a4 :: Array '[] Int
      a4 = fromList [5]
      stretch_1 = assertEqual "1" (fromList @'[3] [5,5,5]) (stretch @'[3] a3)
      stretch_2 = assertEqual "2" (fromList @[2,2,3,2] [1,1,2,2,3,3,4,4,5,5,6,6,1,1,2,2,3,3,4,4,5,5,6,6])
                                  (stretch @[2,2,3,2] (reshape @[1,2,3,1] a1))
      stretch_6 = assertThrowsIn "6" "Shape"
                                 (stretch @[4294967296, 4294967296]
                                          (fromList [7] :: Array [1,1] Int))
      stretchOuter_2 = assertWhnfThrowsIn "2" "Shape"
                                          (stretchOuter @4611686018427387904
                                             (constant 0 :: Array '[1, 4] Int))

      scalar_1 = assertEqual "1" a4 (scalar 5)
      unScalar_1 = assertEqual "1" 5 (unScalar a4)
      constant_1 = assertEqual "1" (fromList [1,1,1,1,1,1]) (constant 1 :: Array [2,3] Int)
      constant_2 = assertThrowsIn "2" "Shape"
                                  (constant 0
                                     :: Array [4294967296, 4294967296] Int)
      generate_1 = assertThrowsIn "1" "Shape"
                                  (generate (const 0)
                                     :: Array [4294967296, 4294967296] Int)
      iota_1 = assertEqual "1" (map fromIntegral [0..299::Int])
                               (toList (iota :: Array '[300] Word8))
      -- Extents past maxBound.
      iterateN_1 = assertWhnfThrowsIn "1" "Shape"
                                      (iterateN @18446744073709551617 (+ 1)
                                                (0 :: Int))
      iota_5 = assertWhnfThrowsIn "5" "Shape"
                                  (iota :: Array '[18446744073709551615] Int)
      broadcast_1 = assertEqual "1" [1,1,2,2,3,3]
                                    (toList (broadcast @'[0] @'[3,2]
                                               (index a1 0)))
      broadcast_2 = assertEqual "2" [7,7,7,7,7,7]
                                    (toList (broadcast @'[1] @'[2,3]
                                               (constant 7 :: Array '[3] Int)))
      broadcast_3 = assertEqual "3" [1,2,3,1,2,3]
                                    (toList (broadcast @'[1] @'[2,3]
                                               (fromList [1,2,3]
                                                  :: Array '[3] Int)))
      mapA_1 = assertEqual "1" (fromList [2..7]) (mapA succ a1)
      mapA_2 = assertEqual "2" (fromList [2,5,3,6,4,7]) (mapA succ a2)
      zipWithA_1 = assertEqual "1" (fromList [2,4..12]) (zipWithA (+) a1 a1)
      zipWith3A_1 = assertEqual "1" (fromList [2,6,12,20,30,42]) (zipWith3A (\ x y z -> x*y+z) a1 a1 a1)
      pad_1 = assertEqual "1" (fromList [9,9,9,9,9,9,9,9,9,9,
                                         9,9,9,1,2,3,9,9,9,9,
                                         9,9,9,4,5,6,9,9,9,9,
                                         9,9,9,9,9,9,9,9,9,9,
                                         9,9,9,9,9,9,9,9,9,9])
                              (pad @['(1,2), '(3,4)] 9 a1)
      -- Extents summing past maxBound.
      pad_3 = assertWhnfThrowsIn "3" "pad"
                (pad @'[ '(9223372036854775807, 9223372036854775807)] 0
                     (fromList [1,2,3] :: Array '[3] Int)
                   :: Array '[18446744073709551617] Int)
      -- A padded size past maxBound.
      pad_5 = assertWhnfThrowsIn "5" "pad"
                (pad @['(0,0), '(0,4294967294)] 0
                     (constant 7 :: Array [4294967296, 2] Int)
                   :: Array [4294967296, 4294967296] Int)
      -- A padded shape whose inner part has more elements than an Int counts.
      pad_6 = assertWhnfThrowsIn "6" "pad"
                (pad @'[ '(0,0), '(4611686018427387904,0)] 0
                     (constant 0 :: Array '[0,2,4] Int))
      -- A padding past maxBound.
      pad_7 = assertWhnfThrowsIn "7" "Shape"
                (pad @'[ '(18446744073709551616, 0)] 0
                     (fromList [1] :: Array '[1] Int))
      a5 :: Array '[2,3,4] Int
      a5 = fromList [1..24]
      transpose_1 = assertEqual "1" (fromList [1,2,3,4,
                                               5,6,7,8,
                                               9,10,11,12,

                                               13,14,15,16,
                                               17,18,19,20,
                                               21,22,23,24])
                                    (transpose @'[0,1,2] a5)
      transpose_2 = assertEqual "2" (fromList [1,5,9,
                                               2,6,10,
                                               3,7,11,
                                               4,8,12,

                                               13,17,21,
                                               14,18,22,
                                               15,19,23,
                                               16,20,24])
                                    (transpose @'[0,2,1] a5)
      transpose_3 = assertEqual "3" (fromList [1,2,3,4,
                                               13,14,15,16,

                                               5,6,7,8,
                                               17,18,19,20,

                                               9,10,11,12,
                                               21,22,23,24])
                                    (transpose @'[1,0,2] a5)
      transpose_4 = assertEqual "4" (fromList [1,13,
                                               2,14,
                                               3,15,
                                               4,16,

                                               5,17,
                                               6,18,
                                               7,19,
                                               8,20,

                                               9,21,
                                               10,22,
                                               11,23,
                                               12,24])
                                    (transpose @'[1,2,0] a5)
      transpose_5 = assertEqual "5" (fromList [1,5,9,
                                               13,17,21,

                                               2,6,10,

                                               14,18,22,

                                               3,7,11,
                                               15,19,23,

                                               4,8,12,
                                               16,20,24])
                                    (transpose @'[2,0,1] a5)
      transpose_6 = assertEqual "6" (fromList [1,13,
                                               5,17,
                                               9,21,

                                               2,14,
                                               6,18,
                                               10,22,

                                               3,15,
                                               7,19,
                                               11,23,

                                               4,16,
                                               8,20,
                                               12,24])
                                    (transpose @'[2,1,0] a5)
      transpose_7 = assertEqual "7" (fromList [1,2,3,4,
                                               13,14,15,16,

                                               5,6,7,8,
                                               17,18,19,20,

                                               9,10,11,12,
                                               21,22,23,24])
                                    (transpose @'[1,0] a5)
      -- A permuted shape whose inner part has more elements than an Int counts.
      transpose_10 = assertWhnfThrowsIn "10" "transpose"
                       (transpose @'[2,0,1]
                          (constant 0
                             :: Array '[4611686018427387904, 4, 0] Int))
      append_1 = assertEqual "1" (fromList [1..9])
                                 (append a1 (fromList @[1,3] [7,8,9]))
      -- Extents summing past maxBound, which the Shape class rejects in the
      -- result's type.
      append_2 = assertWhnfThrowsIn "2" "Shape"
                   (append (constant 0 :: Array '[9223372036854775807] Int)
                           (constant 0 :: Array '[9223372036854775807] Int))
      concatOuter_1 = assertEqual "1" (fromList [1,2,3,4,5,6,1,2,3,4,5,6,
                                                 1,2,3,4,5,6])
                                      (concatOuter [a1, a1, a1]
                                         :: Array [6,3] Int)
      concatOuter_6 = assertEqual "6" (fromList [])
                                      (concatOuter ([] :: [Array [2,3] Int])
                                         :: Array [0,3] Int)
      concatOuter_7 = assertThrowsIn "7" "concatOuter"
                                     (concatOuter [a1, a1] :: Array [5,3] Int)
      -- The count of arrays the extents need: too many, too few,
      -- and an infinite list, counted no further than one past the count;
      -- an extent the arrays' does not divide, counted no further than one past
      -- what fits; of arrays of extent 0, any number.
      concatOuter_8 = assertThrowsWith "8"
                        "concatOuter: outer extent mismatch ([2,2,2],4)"
                        (concatOuter [a1, a1, a1] :: Array [4,3] Int)
      concatOuter_9 = assertThrowsWith "9"
                        "concatOuter: outer extent mismatch ([2],4)"
                        (concatOuter [a1] :: Array [4,3] Int)
      concatOuter_10 = assertThrowsWith "10"
                        "concatOuter: outer extent mismatch ([2,2,2,...],4)"
                        (concatOuter (repeat a1) :: Array [4,3] Int)
      concatOuter_11 = assertThrowsWith "11"
                        "concatOuter: outer extent mismatch ([2,2,2,...],5)"
                        (concatOuter (repeat a1) :: Array [5,3] Int)
      concatOuter_12 = assertEqual "12" []
                        (toList (concatOuter
                                   (repeat (constant 0 :: Array [0,3] Int))
                                   :: Array [0,3] Int))
      -- Arrays of extent 0, here none, make no outer extent but 0.
      concatOuter_13 = assertThrowsWith "13"
                        "concatOuter: outer extent mismatch ([],2)"
                        (concatOuter ([] :: [Array [0,3] Int])
                           :: Array [2,3] Int)
      -- Too few arrays for maxBound of them, all shown.
      concatOuter_14 = assertThrowsWith "14"
                        ("concatOuter: outer extent mismatch "
                         ++ "([1,1],9223372036854775807)")
                        (concatOuter [one, one]
                           :: Array '[9223372036854775807] Int)
        where one = fromList [1] :: Array '[1] Int
      ravel_1 = assertEqual "1" (fromList @[3,2,3] [1,2,3,4,5,6,1,2,3,4,5,6,1,2,3,4,5,6])
                                (ravel $ fromList @'[3] [a1,a1,a1])
      unravel_1 = assertEqual "1" [a1,a1,a1]
                                  (toList $ unravel $ ravel $ fromList @'[3] [a1,a1,a1])
      a6 :: Array [4,5] Int
      a6 = fromList [1..20]
      window_1 = assertEqual "1" (fromList @[2,3,3,3] [1,2,3,
                                                      6,7,8,
                                                      11,12,13,

                                                      2,3,4,
                                                      7,8,9,
                                                      12,13,14,

                                                      3,4,5,
                                                      8,9,10,
                                                      13,14,15,


                                                      6,7,8,
                                                      11,12,13,
                                                      16,17,18,

                                                      7,8,9,
                                                      12,13,14,
                                                      17,18,19,

                                                      8,9,10,
                                                      13,14,15,
                                                      18,19,20])
                                 (window @[3,3] a6)
      -- A result extent past maxBound.
      window_6 = assertWhnfThrowsIn "6" "Shape"
                   (window @'[0]
                      (constant 0 :: Array '[9223372036854775807] Int))
      stride_1 = assertEqual "1" (fromList @[2,2,2] [1,3,
                                                    9,11,

                                                    13,15,
                                                    21,23])
                                 (stride @[1,2,2] a5)
      -- A type-level stride past maxBound fails as stride returns.
      stride_7 = assertWhnfThrowsIn "7" "Shape"
                                    (stride @'[18446744073709551616]
                                       (fromList [1,2,3] :: Array '[3] Int))
      rotate_1 = assertEqual "1" (fromList @[2,4,3,2]
                                           [1, 2, 3, 4, 5, 6,
                                            5, 6, 1, 2, 3, 4,
                                            3, 4, 5, 6, 1, 2,
                                            1, 2, 3, 4, 5, 6,
                                            7, 8, 9, 10, 11, 12,
                                            11, 12, 7, 8, 9, 10,
                                            9, 10, 11, 12, 7, 8,
                                            7, 8, 9, 10, 11, 12])
                                 (rotate @1 @4
                                    (fromList [1 .. 12] :: Array [2,3,2] Int))
      -- A result shape within maxBound, where the copies of the row pass it.
      rotate_2 = assertThrowsIn "2" "rotate"
                                (rotate @0 @4611686018427387905
                                        (fromList [7] :: Array '[1] Int))
      -- A result shape whose inner part has more elements than an Int counts,
      -- and a count past maxBound.
      rotate_10 = assertWhnfThrowsIn "10" "Shape"
                                    (rotate @1 @4611686018427387904
                                            (constant 0 :: Array '[0,2] Int))
      rotate_11 = assertWhnfThrowsIn "11" "Shape"
                                    (rotate @0 @18446744073709551617
                                            (fromList [7] :: Array '[1] Int))
      slice_1 = assertEqual "1" (fromList @[2,2,1] [8,12,20,24])
                                (slice @['(0,2), '(1,2), '(3,1)] a5)
      box x = scalar (Just x)
      rerank_1 = assertEqual "1" (box a5)
                                 (rerank @0 box a5)
      rerank_2 = assertEqual "2" (fromList [Just $ fromList @[3,4] [1,2,3,4,5,6,7,8,9,10,11,12],
                                            Just $ fromList @[3,4] [13,14,15,16,17,18,19,20,21,22,23,24]])
                                 (rerank @1 box a5)
      rerank_3 = assertEqual "3" (fromList @[2,3] [Just $ fromList [1,2,3,4],
                                                   Just $ fromList [5,6,7,8],
                                                   Just $ fromList [9,10,11,12],
                                                   Just $ fromList [13,14,15,16],
                                                   Just $ fromList [17,18,19,20],
                                                   Just $ fromList [21,22,23,24]])
                                 (rerank @2 box a5)
      rerank_4 = assertEqual "4" (mapA (\ x -> Just (scalar x)) a5)
                                 (rerank @3 box a5)
      -- Outer extents whose product passes maxBound, beside an empty inner one:
      -- f is applied to the first subarray, as to any other.
      rerank_5 = assertThrowsIn "5" "f"
                   (rerank @2 (\ _ -> error "f" :: Array '[0] Int)
                      (constant 0 :: Array '[4294967296, 4294967296, 0] Int))
      a7 = mapA succ a5
      dot x y = reduce (+) 0 $ zipWithA (*) x y
      rerank2_1 = assertEqual "1" (fromList [40,200,488,904,1448,2120])
                                  (rerank2 @2 dot a5 a7)
      rev_1 = assertEqual "1" (fromList [3,2,1,6,5,4])
                              (rev @'[1] a1)
      rev_2 = assertEqual "2" (fromList [6,5,4,3,2,1])
                              (rev @[0,1] a1)
      rev_4 = assertWhnfThrowsIn "4" "rev" (rev @'[0, 0] a1)
      withShapeP_1 = assertThrowsIn "1" "withShapeP"
                                    (withShapeP [-1] (\ _ -> ()))
      withShape_1 = assertThrowsIn "1" "withShape" (withShape [-1] ())
      withShape_2 = assertEqual "2" (7 :: Int) (withShape [2, 3] 7)
      -- A shape of exactly maxBound elements passes the check, in one extent
      -- and as a product.
      sizeP_1 = assertEqual "1" [maxBound, maxBound]
                  [ size (constant 0 :: Array '[9223372036854775807] Int)
                  , size (constant 0 :: Array '[7, 1317624576693539401] Int) ]
      -- A shape fails if any inner part of it has more elements than an Int
      -- counts, though an outer extent of 0 leaves it none.
      shapeRule_1 = do
        assertThrowsIn "1" "Shape"
          (shapeL (constant 0 :: Array '[0, 4611686018427387904, 4] Int))
        assertEqual "2" [4611686018427387904, 4, 0]
          (shapeL (constant 0 :: Array '[4611686018427387904, 4, 0] Int))
        assertEqual "3" [False, True]
          (map (\ s -> validShape s) [[0, 4611686018427387904, 4],
                                      [4611686018427387904, 4, 0]])
      -- A type-level list that is not a shape is not checked as one: strides
      -- whose product passes maxBound, and a permutation of 22 axes, whose
      -- inner part from 1 multiplies to 21!.
      listP_1 = do
        assertEqual "1" [1] (toList (stride @'[4294967296, 4294967296]
                                       (fromList @'[2, 2] [1 .. 4 :: Int])))
        assertEqual "2" [0 .. 21] (listP p)
        assertThrowsIn "3" "Shape" (shapeP p)
        where p = Proxy :: Proxy '[0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13,
                                   14, 15, 16, 17, 18, 19, 20, 21]
      convertE_1 = assertEqual "1" (Left "convert: shape mismatch ([2],[3])")
                                   (convertE (D.fromList [2] [1,2 :: Int])
                                      :: Either String (Array '[3] Int))
      -- convertE fails with Left where the shapes differ and where the Shaped
      -- type's shape fails, rather than throwing.
      convertE_2 = do
        assertEqual "1"
          (Left "convert: shape mismatch ([2,3],[4294967296,4294967296])")
          (() <$ (convertE (D.fromList [2, 3] [1 .. 6 :: Int])
                    :: Either String (Array '[4294967296, 4294967296] Int)))
        assertEqual "2" (Left "convert: bad shape [0,4611686018427387904,4]")
          (() <$ (convertE (D.constant [0, 4611686018427387904, 4] (0 :: Int))
                    :: Either String (Array '[0, 4611686018427387904, 4] Int)))
      -- rnf forces no element outside the view.
      rnf_1 = assertEqual "1" ()
                (rnf (index (fromList [1,2,undefined,undefined]
                               :: Array '[2,2] Int) 0))
      -- The conversions between boxings convert no element outside the view.
      convert_1 = assertEqual "1" ([1,2], [1,2])
                    (SU.toList (convert x :: SU.Array '[2] Int),
                     SS.toList (convert x :: SS.Array '[2] Int))
        where x = index (fromList [1,2,undefined,undefined]
                           :: Array '[2,2] Int) 0
      -- The conversions no other test runs, there and back where there is a way
      -- back, and convertE's Left where the shape differs.
      convert_2 = do
        let s = fromList [1 .. 6] :: Array '[2, 3] Int
            ss = convert s :: SS.Array '[2, 3] Int
            d = D.fromList [2, 3] [1 .. 6 :: Int]
            r = R.fromList [2, 3] [1 .. 6 :: Int]
            rs = RS.fromList [2, 3] [1 .. 6 :: Int]
            ds = DS.fromList [2, 3] [1 .. 6 :: Int]
        assertEqual "SU" s (convert (convert s :: SU.Array '[2, 3] Int))
        assertEqual "SS" s (convert ss)
        assertEqual "D" d (convert s)
        assertEqual "R" r (convert s)
        assertEqual "DS" ds (convert ss)
        assertEqual "convertE D" (Right s) (convertE d)
        assertEqual "convertE R" (Right s) (convertE r)
        assertEqual "convertE RS" (Right ss) (convertE rs)
        assertEqual "convertE DS" (Right ss) (convertE ds)
        assertEqual "convertE R shape"
          (Left "convert: shape mismatch ([2,3],[3,2])")
          (convertE r :: Either String (Array '[3, 2] Int))
        assertEqual "convertE RS shape"
          (Left "convert: shape mismatch ([2,3],[3,2])")
          (convertE rs :: Either String (SS.Array '[3, 2] Int))
        assertEqual "convertE DS shape"
          (Left "convert: shape mismatch ([2,3],[3,2])")
          (convertE ds :: Either String (SS.Array '[3, 2] Int))
      reduce_1 = assertEqual "1" (scalar 720) (reduce (*) 1 a1)
      reduce_2 = assertEqual "2" (fromList @'[2] [6,120])
                                 (rerank @1 (\ r -> reduce (*) 1 r) a1)
      reduce_3 = assertEqual "3" (fromList @'[3] [4,10,18])
                                 (rerank @1 (\ r -> reduce (*) 1 r) a2)
      foldrA_1 = assertEqual "1" [1,4,2,5,3,6] (foldrA (:) [] a2)
      -- An empty view at the end of a longer vector, so that reading the
      -- element at the offset fails under the bounds checks.
      allSameA_1 = assertEqual "1" True (allSameA (slice @'[ '(2,0)] a1))
      -- As allSame . toList, comparing the first element with the others only.
      allSameA_2 = assertEqual "2" [True, False, False, False, True]
                     [ allSameA (fromList [nan] :: Array '[1] Double)
                     , allSameA (fromList [nan, nan] :: Array '[2] Double)
                     , allSameA (constant nan :: Array '[3] Double)
                     , allSameA (normalize (constant nan :: Array '[3] Double))
                     , allSameA (slice @'[ '(0,1)]
                                   (fromList [nan, 1] :: Array '[2] Double)) ]
        where nan = 0 / 0 :: Double
      update_1 = assertThrowsIn "1" "update" (update a1 [([2, 0], 0)])
      -- Calls of every wrapper the module under test exports, in the order of
      -- its export list, each against its value.
      wrappers_1 = do
        assertEqual "size" 6 (size a1)
        assertEqual "shapeL" [2, 3] (shapeL a1)
        assertEqual "rank" 2 (rank a1)
        assertEqual "toList" [1 .. 6] (toList a1)
        assertEqual "fromList" [7, 8, 9]
                    (toList (fromList [7, 8, 9] :: Array '[3] Int))
        assertEqual "toVector" (V.fromList [1 .. 6]) (toVector a1)
        assertEqual "fromVector" a1 (fromVector (V.fromList [1 .. 6]))
        assertEqual "normalize" (fromList [1, 4, 2, 5, 3, 6])
                    (normalize (transpose @'[1, 0] a1))
        assertEqual "force" (fromList [1, 4, 2, 5, 3, 6])
                    (force (transpose @'[1, 0] a1))
        assertEqual "scalar" (fromList [5]) (scalar (5 :: Int))
        assertEqual "unScalar" 5 (unScalar (index (index a1 1) 1))
        assertEqual "constant" (fromList [7, 7, 7, 7])
                    (constant 7 :: Array '[2, 2] Int)
        assertEqual "reshape" (fromList [1 .. 6])
                    (reshape a1 :: Array '[3, 2] Int)
        assertEqual "stretch" (fromList [1, 2, 3, 1, 2, 3])
                    (stretch @'[2, 3] (slice @'[ '(0, 1)] a1))
        assertEqual "stretchOuter" (fromList [1, 2, 3, 1, 2, 3])
                    (stretchOuter @2 (slice @'[ '(0, 1)] a1))
        assertEqual "transpose" (fromList [1, 4, 2, 5, 3, 6])
                    (transpose @'[1, 0] a1)
        assertEqual "index" (fromList [4, 5, 6]) (index a1 1)
        assertEqual "pad" (fromList [0, 1, 2, 3, 0, 0, 4, 5, 6, 0])
                    (pad @'[ '(0, 0), '(1, 1)] 0 a1)
        assertEqual "mapA" (fromList [2 .. 7]) (mapA (+ 1) a1)
        assertEqual "zipWithA" (fromList [2, 4 .. 12])
                    (zipWithA (+) a1 a1)
        assertEqual "zipWith3A" (fromList [3, 6 .. 18])
                    (zipWith3A (\ a b c -> a + b + c) a1 a1 a1)
        assertEqual "zipWith4A" (fromList [4, 8 .. 24])
                    (zipWith4A (\ a b c d -> a + b + c + d) a1 a1 a1 a1)
        assertEqual "zipWith5A" (fromList [5, 10 .. 30])
                    (zipWith5A (\ a b c d e -> a + b + c + d + e)
                               a1 a1 a1 a1 a1)
        assertEqual "append" (fromList [1, 2, 3, 4, 5, 6,
                                        1, 2, 3, 4, 5, 6])
                    (append a1 a1)
        assertEqual "concatOuter" (fromList [4, 5, 6, 1, 2, 3])
                    (concatOuter [index a1 1, index a1 0] :: Array '[6] Int)
        assertEqual "ravel" (fromList [4, 5, 6, 1, 2, 3])
                    (ravel (fromList @'[2] [index a1 1, index a1 0]))
        assertEqual "unravel" (fromList [fromList [1, 2, 3],
                                         fromList [4, 5, 6]])
                    (unravel a1)
        assertEqual "ravel . unravel" a1 (ravel (unravel a1))
        assertEqual "window" (fromList [1, 2, 2, 3])
                    (window @'[2] (index a1 0))
        assertEqual "stride" (fromList [1, 3, 4, 6]) (stride @'[1, 2] a1)
        assertEqual "rotate" (fromList [2, 3, 1, 1, 2, 3])
                    (rotate @0 @2 (index a1 0))
        assertEqual "slice" (fromList [2, 3, 5, 6])
                    (slice @'[ '(0, 2), '(1, 2)] a1)
        assertEqual "rerank" (fromList [6, 15])
                    (rerank @1 (\ r -> reduce (+) 0 r) a1)
        assertEqual "rerank2" (fromList [14, 77]) (rerank2 @1 dot a1 a1)
        assertEqual "rev" (fromList [4, 5, 6, 1, 2, 3]) (rev @'[0] a1)
        assertEqual "reduce" (fromList [21]) (reduce (+) 0 a1)
        assertEqual "foldrA" [1 .. 6] (foldrA (:) [] a1)
        assertEqual "traverseA" (Just (fromList [2 .. 7]))
                    (traverseA (Just . (+ 1)) a1)
        assertEqual "allSameA" False (allSameA a1)
        assertEqual "sumA" 21 (sumA a1)
        assertEqual "productA" 720 (productA a1)
        assertEqual "maximumA" 6 (maximumA a1)
        assertEqual "minimumA" 1 (minimumA a1)
        assertEqual "anyA" True (anyA (> 5) a1)
        assertEqual "allA" False (allA (> 1) a1)
        assertEqual "broadcast" (fromList [1, 2, 3, 1, 2, 3])
                    (broadcast @'[1] @'[2, 3] (index a1 0))
        assertEqual "update" (fromList [9, 2, 3, 4, 5, 6])
                    (update a1 [([0, 0], 9)])
        assertEqual "generate" (fromList [0 .. 5])
                    (generate (sum . zipWith (*) [3, 1]) :: Array '[2, 3] Int)
        assertEqual "iterateN" (fromList [1, 2, 4])
                    (iterateN (* 2) 1 :: Array '[3] Int)
        assertEqual "iota" (fromList [0, 1, 2]) (iota :: Array '[3] Int)

      tests =
        [ testCase "show_1" show_1
        , testCase "show_2" show_2
        , testCase "eq_1" eq_1
        , testCase "eq_2" eq_2
        , testCase "ord_1" ord_1
        , testCase "ord_2" ord_2
        , testCase "shapeL_1" shapeL_1
        , testCase "shapeL_2" shapeL_2
        , testCase "rank_1" rank_1
        , testCase "foldable_1" foldable_1
        , testCase "index_1" index_1
        , testCase "index_2" index_2
        , testCase "index_3" index_3
        , testCase "index_4" index_4
        , testCase "index_5" index_5
        , testCase "index_6" index_6
        , testCase "constraints_3" constraints_3
        , testCase "toList_1" toList_1
        , testCase "toList_2" toList_2
        , testCase "toVector_1" toVector_1
        , testCase "toVector_2" toVector_2
        , testCase "fromList_1" fromList_1
        , testCase "fromList_2" fromList_2
        , testCase "fromList_3" fromList_3
        , testCase "fromList_4" fromList_4
        , testCase "fromList_5" fromList_5
        , testCase "fromVector_1" fromVector_1
        , testCase "fromVector_2" fromVector_2
        , testCase "read_1" read_1
        , testCase "normalize_1" normalize_1
        , testCase "normalize_2" normalize_2
        , testCase "reshape_1" reshape_1
        , testCase "reshape_2" reshape_2
        , testCase "stretch_1" stretch_1
        , testCase "stretch_2" stretch_2
        , testCase "stretch_6" stretch_6
        , testCase "stretchOuter_2" stretchOuter_2
        , testCase "scalar_1" scalar_1
        , testCase "unScalar_1" unScalar_1
        , testCase "constant_1" constant_1
        , testCase "constant_2" constant_2
        , testCase "generate_1" generate_1
        , testCase "iota_1" iota_1
        , testCase "iterateN_1" iterateN_1
        , testCase "iota_5" iota_5
        , testCase "broadcast_1" broadcast_1
        , testCase "broadcast_2" broadcast_2
        , testCase "broadcast_3" broadcast_3
        , testCase "mapA_1" mapA_1
        , testCase "mapA_2" mapA_2
        , testCase "zipWithA_1" zipWithA_1
        , testCase "zipWith3A_1" zipWith3A_1
        , testCase "pad_1" pad_1
        , testCase "pad_3" pad_3
        , testCase "pad_5" pad_5
        , testCase "pad_6" pad_6
        , testCase "pad_7" pad_7
        , testCase "transpose_1" transpose_1
        , testCase "transpose_2" transpose_2
        , testCase "transpose_3" transpose_3
        , testCase "transpose_4" transpose_4
        , testCase "transpose_5" transpose_5
        , testCase "transpose_6" transpose_6
        , testCase "transpose_7" transpose_7
        , testCase "transpose_10" transpose_10
        , testCase "append_1" append_1
        , testCase "append_2" append_2
        , testCase "concatOuter_1" concatOuter_1
        , testCase "concatOuter_6" concatOuter_6
        , testCase "concatOuter_7" concatOuter_7
        , testCase "concatOuter_8" concatOuter_8
        , testCase "concatOuter_9" concatOuter_9
        , testCase "concatOuter_10" concatOuter_10
        , testCase "concatOuter_11" concatOuter_11
        , testCase "concatOuter_12" concatOuter_12
        , testCase "concatOuter_13" concatOuter_13
        , testCase "concatOuter_14" concatOuter_14
        , testCase "ravel_1" ravel_1
        , testCase "unravel_1" unravel_1
        , testCase "window_1" window_1
        , testCase "window_6" window_6
        , testCase "stride_1" stride_1
        , testCase "stride_7" stride_7
        , testCase "rotate_1" rotate_1
        , testCase "rotate_2" rotate_2
        , testCase "rotate_10" rotate_10
        , testCase "rotate_11" rotate_11
        , testCase "slice_1" slice_1
        , testCase "rerank_1" rerank_1
        , testCase "rerank_2" rerank_2
        , testCase "rerank_3" rerank_3
        , testCase "rerank_4" rerank_4
        , testCase "rerank_5" rerank_5
        , testCase "rerank2_1" rerank2_1
        , testCase "rev_1" rev_1
        , testCase "rev_2" rev_2
        , testCase "rev_4" rev_4
        , testCase "withShapeP_1" withShapeP_1
        , testCase "withShape_1" withShape_1
        , testCase "withShape_2" withShape_2
        , testCase "sizeP_1" sizeP_1
        , testCase "shapeRule_1" shapeRule_1
        , testCase "listP_1" listP_1
        , testCase "convertE_1" convertE_1
        , testCase "convertE_2" convertE_2
        , testCase "rnf_1" rnf_1
        , testCase "convert_1" convert_1
        , testCase "convert_2" convert_2
        , testCase "reduce_1" reduce_1
        , testCase "reduce_2" reduce_2
        , testCase "reduce_3" reduce_3
        , testCase "foldrA_1" foldrA_1
        , testCase "allSameA_1" allSameA_1
        , testCase "allSameA_2" allSameA_2
        , testCase "update_1" update_1
        , testCase "wrappers_1" wrappers_1
        ]
  in  tests
