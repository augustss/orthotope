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
-- update's out-of-bounds index at every backend.  Ranked lacks Dynamic's
-- rerank_7 and rerank2_4, of more dimensions than the array has, ravel_3, of an
-- outer array of rank 2, and unravel_3, of a scalar, which its types reject.
module RankedTest(test) where

import Control.DeepSeq (rnf)
import Data.Array.Convert (convert, convertE)
import qualified Data.Array.Dynamic as D
import qualified Data.Array.DynamicS as DS
import Data.Array.Ranked
import qualified Data.Array.RankedS as RS
import qualified Data.Array.RankedU as RU
import qualified Data.Vector as V
import Data.Word (Word8)
import Test.Framework (Test, testGroup)
import Test.Framework.Providers.HUnit (testCase)
import Test.HUnit (assertEqual)
import Text.Read (readMaybe)
import Views (Owns (..), assertThrowsIn, assertThrowsWith)

test :: Test
test = testGroup "Ranked" $
  let a1, a2 :: Array 2 Int
      a1 = fromList [2,3] [1..6]
      a2 = transpose [1,0] a1
      show_1 = assertEqual "1" "fromList [2,3] [1,2,3,4,5,6]" (show a1)
      show_2 = assertEqual "2" "fromList [3,2] [1,4,2,5,3,6]" (show a2)
      eq_1 = assertEqual "1" True (a1 == a1)
      -- == looks at the shapes: the elements are alike however they are read.
      eq_3 = assertEqual "3" False
               (fromList [2,3] (replicate 6 1)
                  == (fromList [3,2] (replicate 6 1) :: Array 2 Int))
      ord_1 = assertEqual "1" EQ (a1 `compare` a1)
      -- compare orders by the shapes first: the elements order the other way.
      ord_3 = assertEqual "3" LT
                (compare (fromList [2,3] (replicate 6 2))
                         (fromList [3,2] (replicate 6 1) :: Array 2 Int))
      shapeL_1 = assertEqual "1" [2,3] (shapeL a1)
      shapeL_2 = assertEqual "2" [3,2] (shapeL a2)
      rank_1 = assertEqual "1" 2 (rank a1)
      -- Foldable's length and null.
      foldable_1 = assertEqual "1" (6, False, 0, True)
                                   (length a1, null a1, length e, null e)
        where e = (fromList [2,0] [] :: Array 2 Int)
      -- A rank past maxBound fails where it is read, and convertE to it
      -- returns Left.
      rank_3 = do
        assertThrowsIn "3" "Shape"
                       (fromList [5] [1 .. 5] :: Array 18446744073709551617 Int)
        assertEqual "convertE"
          (Left "convert: rank mismatch ([5],18446744073709551617)")
          (() <$ (convertE (D.fromList [5] [1 .. 5 :: Int])
                    :: Either String (Array 18446744073709551617 Int)))
      -- maximumA and minimumA fail on an empty array.
      maximumA_empty = do
        assertThrowsIn "max" "maximumA"
                       (maximumA (fromList [0] [] :: Array 1 Int))
        assertThrowsIn "min" "minimumA"
                       (minimumA (fromList [2, 0] [] :: Array 2 Int))
      index_1 = assertEqual "1" (fromList [3] [1,2,3]) (index a1 0)
      index_2 = assertEqual "2" (fromList [2] [1,4]) (index a2 0)
      index_3 = assertEqual "3" (fromList [] [4]) (a2 `index` 0 `index` 1)
      index_4 = assertThrowsWith "<0" "index: out of bounds (-1,[2,3])"
                                 (index a1 (-1))
      index_5 = assertThrowsIn ">" "index" (index a1 2)
      toList_1 = assertEqual "1" [1,2,3,4,5,6] (toList a1)
      toList_2 = assertEqual "2" [1,4,2,5,3,6] (toList a2)
      toVector_1 = assertEqual "1" (V.fromList [1,2,3,4,5,6]) (toVector a1)
      toVector_2 = assertEqual "2" (V.fromList [1,4,2,5,3,6]) (toVector a2)
      fromList_1 = assertThrowsIn "sh" "fromList"
                                  (fromList [] [1,2] :: Array 0 Int)
      fromList_2 = assertThrowsIn "sh" "fromList"
                                  (fromList [4,5] [1,2] :: Array 2 Int)
      -- A list longer than the shape fails, counted no further than one past
      -- it.
      fromList_3 = assertThrowsWith "3"
                                    "fromList: size mismatch ([3],more than 3)"
                                    (fromList [3] [1 ..] :: Array 1 Int)
      -- A shape of another rank than the type's fails.
      rankCheck_1 = do
        assertThrowsIn "fromList" "fromList"
                       (fromList [2,3] [1..6] :: Array 1 Int)
        assertThrowsIn "fromVector" "fromVector"
                       (fromVector [2,3] (V.fromList [1..6]) :: Array 1 Int)
        assertThrowsIn "reshape" "reshape" (reshape [6] a1 :: Array 2 Int)
        assertThrowsIn "constant" "constant" (constant [2,3] 1 :: Array 1 Int)
        assertThrowsIn "generate" "generate"
                       (generate [2] (const 0) :: Array 2 Int)
        assertThrowsIn "broadcast" "broadcast"
                       (broadcast [0] [2,3] (fromList [2] [1,2] :: Array 1 Int)
                          :: Array 1 Int)
        assertThrowsIn "window" "window" (window [2] a1 :: Array 4 Int)
      -- A shape wrong in both its rank and its size is reported for its rank.
      rankCheck_2 = do
        assertThrowsWith "fromList" "fromList: rank mismatch ([2,3],1)"
                         (fromList [2,3] [1..5] :: Array 1 Int)
        assertThrowsWith "fromVector" "fromVector: rank mismatch ([2,3],1)"
                         (fromVector [2,3] (V.fromList [1..5]) :: Array 1 Int)
        assertThrowsWith "reshape" "reshape: rank mismatch ([5],2)"
                         (reshape [5] a1 :: Array 2 Int)
      fromVector_1 = assertEqual "1" a1 (fromVector [2,3] $ V.fromList [1..6])
      fromVector_2 = assertThrowsIn "2" "fromVector"
                                    (fromVector [2, 3] (V.fromList [1 .. 5])
                                       :: Array 2 Int)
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
          (shares (normalize (reshape [4000,1] (reshape [4000] big
                                                  :: Array 1 Int)
                                :: Array 2 Int)))
        assertEqual "force index" False (shares (force row))
        assertEqual "force reshape index" False (shares (force row1))
        assertEqual "force" False (shares (force big))
        where big = fromList [4,1000] [1..4000] :: Array 2 Int
              row = index big 1
              row1 = reshape [1,1000] row :: Array 2 Int
              shares a = sameStorage (toVector a) (toVector big)
      reshape_1 = assertEqual "1" (fromList [6] [1..6] :: Array 1 Int) (reshape [6] a1)
      reshape_2 = assertEqual "2" (fromList [1,2,3,1] [1,4,2,5,3,6])
                                  (reshape [1,2,3,1] a2 :: Array 4 Int)
      -- reshape to a shape of another size fails.
      reshape_3 = assertThrowsWith "3" "reshape: size mismatch ([5],[2,3])"
                    (reshape [5] (fromList [2, 3] [1 .. 6] :: Array 2 Int)
                       :: Array 1 Int)
      a3 :: Array 1 Int
      a3 = fromList [1] [5]
      a4 :: Array 0 Int
      a4 = fromList [] [5]
      stretch_1 = assertEqual "1" (fromList [3] [5,5,5]) (stretch [3] a3)
      stretch_2 = assertEqual "2" (fromList [2,2,3,2] [1,1,2,2,3,3,4,4,5,5,6,6,1,1,2,2,3,3,4,4,5,5,6,6])
                                  (stretch [2,2,3,2] (reshape [1,2,3,1] a1 :: Array 4 Int))
      stretch_3 = assertThrowsIn "3" "stretch" (stretch [1,2] a3)
      stretch_4 = assertThrowsIn "4" "stretch" (stretch [4,3] a1)
      stretchOuter_1 =
        assertThrowsWith "1"
          "stretchOuter: needs outermost dimension of size 1 [2,3]"
          (stretchOuter 3 a1)
      scalar_1 = assertEqual "1" a4 (scalar 5)
      unScalar_1 = assertEqual "1" 5 (unScalar a4)
      constant_1 = assertEqual "1" (fromList [2,3] [1,1,1,1,1,1]) (constant [2,3] 1 :: Array 2 Int)
      iota_1 = assertEqual "1" (map fromIntegral [0..299::Int])
                               (toList (iota 300 :: Array 1 Word8))
      broadcast_1 = assertEqual "1" [1,1,2,2,3,3]
                                    (toList (broadcast [0] [3,2] (index a1 0)
                                               :: Array 2 Int))
      broadcast_2 = assertEqual "2" [7,7,7,7,7,7]
                                    (toList (broadcast [1] [2,3]
                                               (constant [3] 7 :: Array 1 Int)
                                               :: Array 2 Int))
      broadcast_3 = assertEqual "3" [1,2,3,1,2,3]
                                    (toList (broadcast [1] [2,3]
                                               (fromList [3] [1,2,3]
                                                  :: Array 1 Int)
                                               :: Array 2 Int))
      -- No array has a negative extent.
      badShape_1 = do
        mapM_ (\ (f, a) -> assertThrowsIn f f a)
          [ ("fromList", fromList [-2,-3] [1..6])
          , ("fromVector", fromVector [-2,-3] (V.fromList [1..6]))
          , ("reshape", reshape [-2,-3] a1)
          , ("stretch", stretch [-1,3] (reshape [1,3] (index a1 0)))
          , ("stretchOuter", stretchOuter (-1) (reshape [1,3] (index a1 0)))
          , ("broadcast", broadcast [1] [-1,3] (index a1 0))
          , ("slice", slice [(1,-1)] a1)
          , ("pad", pad [(-1,0)] 0 a1)
          , ("generate", generate [-1,3] (const 0)) ]
        assertThrowsIn "window" "window" (window [-1] a1 :: Array 3 Int)
        assertThrowsIn "iterateN" "iterateN" (iterateN (-1) id 0 :: Array 1 Int)
        assertThrowsIn "iota" "iota" (iota (-1) :: Array 1 Int)
      badShape_2 = assertEqual "read" Nothing
                     (readMaybe "fromList [-2,-3] [1,2,3,4,5,6]"
                        :: Maybe (Array 2 Int))
      -- Nor more elements than an Int counts.
      badShape_3 = do
        mapM_ (\ (f, a) -> assertThrowsIn f f a)
          [ ("fromList", fromList [4, h] [] :: Array 2 Int)
          , ("fromVector", fromVector [4, h] V.empty)
          , ("reshape", reshape [4, h] (fromList [0] [] :: Array 1 Int))
          , ("constant", constant [4, h] 1)
          , ("generate", generate [4, h] (const 0))
          , ("stretch", stretch [4, h + 1] (reshape [4,1] r4))
          , ("stretchOuter", stretchOuter h (reshape [1,4] r4))
          , ("broadcast", broadcast [1] [4, h] (constant [h] 0 :: Array 1 Int))
          , ("pad", pad [(h, 0)] 0 (fromList [4,4] [1..16]))
          , ("window", window [4]
                              (stretch [h] (fromList [1] [1] :: Array 1 Int))) ]
        assertEqual "read" Nothing
          (readMaybe ("fromList " ++ show [4, h] ++ " []")
             :: Maybe (Array 2 Int))
        where h = maxBound `quot` 2 + 1
              r4 = fromList [4] [1..4] :: Array 1 Int
      -- Nor a result of more, of arrays broadcast to fewer: the error names
      -- the operation.
      badShape_4 = do
        assertThrowsIn "append" "append" (append c c)
        assertThrowsIn "concatOuter" "concatOuter" (concatOuter [c, c])
        assertThrowsIn "ravel" "ravel"
                       (ravel (fromList [2] [c, c]) :: Array 3 Int)
        assertThrowsIn "rerank" "rerank"
                       (rerank @1 (\ _ -> c) one2 :: Array 3 Int)
        assertThrowsIn "rerank2" "rerank2"
                       (rerank2 @1 (\ _ _ -> c) one2 one2 :: Array 3 Int)
        where c = constant [2 ^ (61 :: Int), 3] 0 :: Array 2 Int
              one2 = fromList [2] [1, 2] :: Array 1 Int
      mapA_1 = assertEqual "1" (fromList [2,3] [2..7]) (mapA succ a1)
      mapA_2 = assertEqual "2" (fromList [3,2] [2,5,3,6,4,7]) (mapA succ a2)
      zipWithA_1 = assertEqual "1" (fromList [2,3] [2,4..12]) (zipWithA (+) a1 a1)
      zipWithA_2 = assertThrowsIn "2" "zipWithA" (zipWithA (+) a1 a2)
      zipWith3A_1 = assertEqual "1" (fromList [2,3] [2,6,12,20,30,42]) (zipWith3A (\ x y z -> x*y+z) a1 a1 a1)
      zipWith3A_2 = do
        assertThrowsIn "first" "zipWith3A" (zipWith3A f3 a2 a1 a1)
        assertThrowsIn "second" "zipWith3A" (zipWith3A f3 a1 a2 a1)
        assertThrowsIn "third" "zipWith3A" (zipWith3A f3 a1 a1 a2)
        where f3 x y z = x + y + z
      pad_1 = assertEqual "1" (fromList [5,10] [9,9,9,9,9,9,9,9,9,9,
                                                9,9,9,1,2,3,9,9,9,9,
                                                9,9,9,4,5,6,9,9,9,9,
                                                9,9,9,9,9,9,9,9,9,9,
                                                9,9,9,9,9,9,9,9,9,9])
                              (pad [(1,2),(3,4)] 9 a1)
      pad_2 = assertThrowsIn "2" "pad" (pad [(1,1),(1,1),(1,1)] 0 a1)
      -- Extents summing past maxBound.
      pad_3 = assertThrowsIn "3" "pad"
                             (pad [(maxBound, maxBound)] 0
                                  (fromList [3] [1,2,3] :: Array 1 Int))
      pad_4 = assertThrowsIn "4" "pad"
                             (pad [(0,0),(1,1)] 0
                                  (fromList [0] [] :: Array 1 Int))
      a5 :: Array 3 Int
      a5 = fromList [2,3,4] [1..24]
      transpose_1 = assertEqual "1" (fromList [2,3,4] [1,2,3,4,
                                                       5,6,7,8,
                                                       9,10,11,12,

                                                       13,14,15,16,
                                                       17,18,19,20,
                                                       21,22,23,24])
                                    (transpose [0,1,2] a5)
      transpose_2 = assertEqual "2" (fromList [2,4,3] [1,5,9,
                                                       2,6,10,
                                                       3,7,11,
                                                       4,8,12,

                                                       13,17,21,
                                                       14,18,22,
                                                       15,19,23,
                                                       16,20,24])
                                    (transpose [0,2,1] a5)
      transpose_3 = assertEqual "3" (fromList [3,2,4] [1,2,3,4,
                                                       13,14,15,16,

                                                       5,6,7,8,
                                                       17,18,19,20,

                                                       9,10,11,12,
                                                       21,22,23,24])
                                    (transpose [1,0,2] a5)
      transpose_4 = assertEqual "4" (fromList [3,4,2] [1,13,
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
                                    (transpose [1,2,0] a5)
      transpose_5 = assertEqual "5" (fromList [4,2,3] [1,5,9,
                                                       13,17,21,

                                                       2,6,10,

                                                       14,18,22,

                                                       3,7,11,
                                                       15,19,23,

                                                       4,8,12,
                                                       16,20,24])
                                    (transpose [2,0,1] a5)
      transpose_6 = assertEqual "6" (fromList [4,3,2] [1,13,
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
                                    (transpose [2,1,0] a5)
      transpose_7 = assertEqual "7" (fromList [3,2,4] [1,2,3,4,
                                                       13,14,15,16,

                                                       5,6,7,8,
                                                       17,18,19,20,

                                                       9,10,11,12,
                                                       21,22,23,24])
                                    (transpose [1,0] a5)
      transpose_8 = assertThrowsIn "8" "transpose" (transpose [0,1,2,3] a5)
      transpose_9 = assertThrowsIn "9" "transpose" (transpose [0,1,3] a5)
      append_1 = assertEqual "1" (fromList [3,3] [1..9])
                                 (append a1 (fromList [1,3] [7,8,9]))
      -- Extents summing past maxBound.
      append_2 = assertThrowsIn "2" "append"
                                (append (constant [maxBound] 0)
                                        (constant [maxBound] 0 :: Array 1 Int))
      -- Arrays whose inner dimensions differ.
      append_3 = assertThrowsIn "3" "append"
                                (append (fromList [1,2] [1,2])
                                        (fromList [1,3] [1,2,3] :: Array 2 Int))
      concatOuter_1 = assertEqual "1" (fromList [6,3] [1,2,3,4,5,6,1,2,3,4,5,6,1,2,3,4,5,6])
                                      (concatOuter [a1, concatOuter [a1,a1]])
      concatOuter_2 = assertThrowsIn "2" "concatOuter" (concatOuter [a1, a2])
      -- Extents summing past maxBound.
      concatOuter_3 = assertThrowsIn "3" "concatOuter"
                        (concatOuter [constant [maxBound] 0,
                                      constant [maxBound] 0,
                                      fromList [3] [1,2,3] :: Array 1 Int])
      concatOuter_4 = assertThrowsWith "4" "concatOuter: empty list"
                                       (concatOuter ([] :: [Array 2 Int]))
      concatOuter_5 = assertThrowsIn "5" "concatOuter"
                        (concatOuter [scalar 1, scalar 2 :: Array 0 Int])
      ravel_1 = assertEqual  "1" (fromList [3,2,3] [1,2,3,4,5,6,1,2,3,4,5,6,1,2,3,4,5,6])
                                 (ravel $ fromList [3] [a1,a1,a1])
      ravel_2 = assertThrowsIn "2" "ravel"
                               (ravel $ fromList [2] [a1, concatOuter [a1,a1]])
      unravel_1 = assertEqual "1" [a1,a1,a1]
                                  (toList $ unravel $ ravel $ fromList [3] [a1,a1,a1])
      -- Of an empty outer dimension, an empty array of arrays, as in Dynamic.
      unravel_2 = assertEqual "2" [0]
                    (shapeL (unravel (fromList [0,3] [] :: Array 2 Int)))
      a6 :: Array 2 Int
      a6 = fromList [4,5] [1..20]
      window_1 = assertEqual "1" (fromList [2,3,3,3] [1,2,3,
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
                                 (window [3,3] a6 :: Array 4 Int)
      window_2 = assertThrowsIn "2" "window" (window [3,6] a6 :: Array 4 Int)
      window_3 = assertThrowsIn "3" "window" (window [3,3,3] a6 :: Array 5 Int)
      -- The window list is checked before the shape, and the message shows
      -- an extent past maxBound as it is.
      window_4 = do
        let msg m = assertThrowsWith m m
        msg "window: rank mismatch ([0,1],[9223372036854775807])"
          (window [0, 1] (constant [maxBound] 0 :: Array 1 Int) :: Array 3 Int)
        msg "window: bad shape [9223372036854775808,0]"
          (window [0] (constant [maxBound] 0 :: Array 1 Int) :: Array 2 Int)
      stride_1 = assertEqual "1" (fromList [2,2,2] [1,3,
                                                    9,11,

                                                    13,15,
                                                    21,23])
                                 (stride [1,2,2] a5)
      stride_2 = assertThrowsIn "2" "stride" (stride [1,2,2] a1)
      stride_3 = assertThrowsIn "3" "stride" (stride [0] a1)
      stride_4 = assertThrowsIn "4" "stride" (stride [-1] a1)
      stride_5 = assertEqual "5" (fromList [1] [1])
                                 (stride [maxBound]
                                    (fromList [3] [1,2,3] :: Array 1 Int))
      -- stride with fewer strides than dimensions keeps the rest.
      stride_6 = assertEqual "6" (fromList [2, 2] [1, 2, 5, 6])
                                 (stride [2]
                                    (fromList [4, 2] [1 .. 8] :: Array 2 Int))
      -- read rejects a count of elements that is not the shape's, and a shape
      -- of another rank.
      read_1 = assertEqual "1"
                 (Nothing, Nothing, Just (fromList [2] [1, 2] :: Array 1 Int))
                 ( readMaybe "fromList [2] [1,2,3]" :: Maybe (Array 1 Int)
                 , readMaybe "fromList [2] [1,2]" :: Maybe (Array 2 Int)
                 , readMaybe "fromList [2] [1,2]" )
      rotate_1 = assertEqual "1" (fromList [2, 4, 3, 2]
                                     [1, 2, 3, 4, 5, 6,
                                      5, 6, 1, 2, 3, 4,
                                      3, 4, 5, 6, 1, 2,
                                      1, 2, 3, 4, 5, 6,
                                      7, 8, 9, 10, 11, 12,
                                      11, 12, 7, 8, 9, 10,
                                      9, 10, 11, 12, 7, 8,
                                      7, 8, 9, 10, 11, 12] :: Array 4 Int)
                           (rotate @1 4
                              (fromList [2, 3, 2] [1 .. 12] :: Array 3 Int))
      -- A result shape within maxBound, where the copies of the row pass it.
      rotate_2 = assertThrowsIn "2" "rotate"
                                (rotate @0 @1 (maxBound `quot` 2 + 2)
                                        (fromList [1] [7] :: Array 1 Int))
      -- A negative count; that d is a dimension of the array the type checks.
      rotate_3 = assertThrowsIn "3" "rotate"
                                (rotate @0 @1 (-2)
                                        (fromList [3] [1,2,3] :: Array 1 Int))
      -- A result shape past maxBound.
      rotate_4 = assertThrowsIn "4" "rotate"
                                (rotate @0 @1 (maxBound `quot` 4 + 1)
                                        (fromList [4] [1,2,3,4] :: Array 1 Int))
      -- A negative size or count and too few broadcast dimensions fail at the
      -- checks of the shape they would make, and an empty outer dimension at
      -- ravelOuter's check of its list.
      laterChecks_1 = mapM_ (\ (m, a) -> assertThrowsWith m m a)
        [ ("stretchOuter: bad shape [-1,2]",
           stretchOuter (-1) (fromList [1,2] [1,2] :: Array 2 Int))
        , ("rotate: bad shape [-2,3]",
           rotate @0 @1 (-2) (fromList [3] [1,2,3] :: Array 1 Int))
        , ("broadcast: shape mismatch ([2,3],[0],[2,3])",
           broadcast [0] [2,3] (fromList [2,3] [1..6] :: Array 2 Int))
        , ("rerank: empty outer dimension [0]",
           rerank @1 (id :: Array 1 Int -> Array 1 Int) (fromList [0,2] [])) ]
      slice_1 = assertEqual "1" (fromList [2,2,1] [8,12,20,24])
                                (slice [(0,2),(1,2),(3,1)] a5)
      slice_2 = assertThrowsIn "2" "slice" (slice [(0,0)] a4)
      slice_3 = assertThrowsIn "3" "slice" (slice [(-1,1)] a5)
      slice_4 = assertThrowsIn "4" "slice" (slice [(10,0)] a5)
      slice_5 = assertThrowsIn "5" "slice" (slice [(0,3)] a5)

      box x = scalar (Just x)
      rerank_1 = assertEqual "1" (box a5)
                                 (rerank @0 box a5)
      rerank_2 = assertEqual "2" (fromList [2] [Just $ fromList [3,4] [1,2,3,4,5,6,7,8,9,10,11,12],
                                                Just $ fromList [3,4] [13,14,15,16,17,18,19,20,21,22,23,24]])
                                 (rerank @1 box a5)
      rerank_3 = assertEqual "3" (fromList [2,3] [Just $ fromList [4] [1,2,3,4],
                                                  Just $ fromList [4] [5,6,7,8],
                                                  Just $ fromList [4] [9,10,11,12],
                                                  Just $ fromList [4] [13,14,15,16],
                                                  Just $ fromList [4] [17,18,19,20],
                                                  Just $ fromList [4] [21,22,23,24]])
                                 (rerank @2 box a5)
      rerank_4 = assertEqual "4" (mapA (\ x -> Just (scalar x)) a5)
                                 (rerank @3 box a5)
      -- Outer extents whose product passes maxBound, beside an empty inner one:
      -- f is applied to the first subarray, as to any other.
      rerank_5 = assertThrowsIn "5" "f"
                   (rerank @2 (\ _ -> error "f" :: Array 0 Int)
                      (constant [4294967296, 4294967296, 0] 0 :: Array 3 Int)
                      :: Array 2 Int)
      rerank_6 = assertThrowsIn "6" "rerank"
                   (rerank @1 (\ a -> constant [unScalar a] 0)
                      (fromList [2] [1,2] :: Array 1 Int) :: Array 2 Int)
      a7 = mapA succ a5
      dot x y = reduce (+) 0 $ zipWithA (*) x y
      rerank2_1 = assertEqual "1" (fromList [2,3] [40,200,488,904,1448,2120])
                                  (rerank2 @2 dot a5 a7)
      rerank2_2 = assertThrowsIn "2" "rerank2"
                    (rerank2 @1 (\ a _ -> constant [unScalar a] 0) v v
                       :: Array 2 Int)
        where v = fromList [2] [1,2] :: Array 1 Int
      -- Arrays whose outer dimensions differ.
      rerank2_3 = assertThrowsIn "3" "rerank2"
                                 (rerank2 @1 const (fromList [3,2] [1..6])
                                          (fromList [2,2] [1..4] :: Array 2 Int)
                                    :: Array 2 Int)
      rev_1 = assertEqual "1" (fromList [2,3] [3,2,1,6,5,4])
                              (rev [1] a1)
      rev_2 = assertEqual "2" (fromList [2,3] [6,5,4,3,2,1])
                              (rev [0,1] a1)
      rev_3 = assertThrowsIn "3" "rev" (rev [2] a1)
      convertE_1 = assertEqual "1" (Left "convert: rank mismatch ([2],2)")
                                   (convertE (D.fromList [2] [1,2 :: Int])
                                      :: Either String (Array 2 Int))
      -- rnf forces no element outside the view.
      rnf_1 = assertEqual "1" ()
                (rnf (index (fromList [2,2] [1,2,undefined,undefined]) 0
                        :: Array 1 Int))
      -- The conversions between boxings convert no element outside the view.
      convert_1 = assertEqual "1" ([1,2], [1,2])
                    (RU.toList (convert x :: RU.Array 1 Int),
                     RS.toList (convert x :: RS.Array 1 Int))
        where x = index (fromList [2,2] [1,2,undefined,undefined]) 0
                :: Array 1 Int
      -- The conversions no other test runs, there and back where there is a way
      -- back, and convertE's Left where the rank differs.
      convert_2 = do
        let r = fromList [2, 3] [1 .. 6] :: Array 2 Int
            d = D.fromList [2, 3] [1 .. 6 :: Int]
            ds = DS.fromList [2, 3] [1 .. 6 :: Int]
        assertEqual "RU" r (convert (convert r :: RU.Array 2 Int))
        assertEqual "RS" r (convert (convert r :: RS.Array 2 Int))
        assertEqual "D" d (convert r)
        assertEqual "convertE D" (Right r) (convertE d)
        assertEqual "convertE DS" (Right (convert r :: RS.Array 2 Int))
                                  (convertE ds)
        assertEqual "convertE DS rank" (Left "convert: rank mismatch ([2,3],1)")
          (convertE ds :: Either String (RS.Array 1 Int))
      reduce_1 = assertEqual "1" (scalar 720) (reduce (*) 1 a1)
      reduce_2 = assertEqual "2" (fromList [2] [6,120])
                                 (rerank @1 (\ r -> reduce (*) 1 r) a1)
      reduce_3 = assertEqual "3" (fromList [3] [4,10,18])
                                 (rerank @1 (\ r -> reduce (*) 1 r) a2)
      foldrA_1 = assertEqual "1" [1,4,2,5,3,6] (foldrA (:) [] a2)
      -- An empty view at the end of a longer vector, so that reading the
      -- element at the offset fails under the bounds checks.
      allSameA_1 = assertEqual "1" True (allSameA (slice [(2,0)] a1))
      -- As allSame . toList, comparing the first element with the others only.
      allSameA_2 = assertEqual "2" [True, False, False, False, True]
                                   (map (\ a -> allSameA a)
                                      [ fromList [1] [nan] :: Array 1 Double
                                      , fromList [2] [nan, nan]
                                      , constant [3] nan
                                      , normalize (constant [3] nan)
                                      , slice [(0,1)] (fromList [2] [nan, 1]) ])
        where nan = 0 / 0 :: Double
      -- pad and reshape need not know the rank of the array they take.
      -- Compiling the signatures below is the check; the comparison only uses
      -- the bindings.
      constraints_2 = assertEqual "2" (pad [(1,1)] 0 a1,
                                       reshape [6] a1 :: Array 1 Int)
                                      (padN a1, reshapeN a1)
        where padN :: Array n Int -> Array n Int
              padN a = pad [(1,1)] 0 a
              reshapeN :: Array n Int -> Array 1 Int
              reshapeN a = reshape [6] a
      -- Calls of every wrapper the module under test exports, in the order of
      -- its export list, each against its value.
      wrappers_1 = do
        assertEqual "size" 6 (size a1)
        assertEqual "shapeL" [2, 3] (shapeL a1)
        assertEqual "rank" 2 (rank a1)
        assertEqual "toList" [1 .. 6] (toList a1)
        assertEqual "fromList" [7, 8, 9]
                    (toList (fromList [3] [7, 8, 9] :: Array 1 Int))
        assertEqual "toVector" (V.fromList [1 .. 6]) (toVector a1)
        assertEqual "fromVector" a1 (fromVector [2, 3] (V.fromList [1 .. 6]))
        assertEqual "normalize" (fromList [3, 2] [1, 4, 2, 5, 3, 6])
                    (normalize (transpose [1, 0] a1))
        assertEqual "force" (fromList [3, 2] [1, 4, 2, 5, 3, 6])
                    (force (transpose [1, 0] a1))
        assertEqual "scalar" (fromList [] [5]) (scalar (5 :: Int))
        assertEqual "unScalar" 5 (unScalar (index (index a1 1) 1))
        assertEqual "constant" (fromList [2, 2] [7, 7, 7, 7])
                    (constant [2, 2] 7 :: Array 2 Int)
        assertEqual "reshape" (fromList [3, 2] [1 .. 6])
                    (reshape [3, 2] a1 :: Array 2 Int)
        assertEqual "stretch" (fromList [2, 3] [1, 2, 3, 1, 2, 3])
                    (stretch [2, 3] (slice [(0, 1)] a1))
        assertEqual "stretchOuter" (fromList [2, 3] [1, 2, 3, 1, 2, 3])
                    (stretchOuter 2 (slice [(0, 1)] a1))
        assertEqual "transpose" (fromList [3, 2] [1, 4, 2, 5, 3, 6])
                    (transpose [1, 0] a1)
        assertEqual "index" (fromList [3] [4, 5, 6]) (index a1 1)
        assertEqual "pad" (fromList [2, 5] [0, 1, 2, 3, 0, 0, 4, 5, 6, 0])
                    (pad [(0, 0), (1, 1)] 0 a1)
        assertEqual "mapA" (fromList [2, 3] [2 .. 7]) (mapA (+ 1) a1)
        assertEqual "zipWithA" (fromList [2, 3] [2, 4 .. 12])
                    (zipWithA (+) a1 a1)
        assertEqual "zipWith3A" (fromList [2, 3] [3, 6 .. 18])
                    (zipWith3A (\ a b c -> a + b + c) a1 a1 a1)
        assertEqual "zipWith4A" (fromList [2, 3] [4, 8 .. 24])
                    (zipWith4A (\ a b c d -> a + b + c + d) a1 a1 a1 a1)
        assertEqual "zipWith5A" (fromList [2, 3] [5, 10 .. 30])
                    (zipWith5A (\ a b c d e -> a + b + c + d + e)
                               a1 a1 a1 a1 a1)
        assertEqual "append" (fromList [4, 3] [1, 2, 3, 4, 5, 6,
                                               1, 2, 3, 4, 5, 6])
                    (append a1 a1)
        assertEqual "concatOuter" (fromList [6] [4, 5, 6, 1, 2, 3])
                    (concatOuter [index a1 1, index a1 0])
        assertEqual "ravel" (fromList [2, 3] [4, 5, 6, 1, 2, 3])
                    (ravel (fromList [2] [index a1 1, index a1 0]))
        assertEqual "unravel" (fromList [2] [fromList [3] [1, 2, 3],
                                             fromList [3] [4, 5, 6]])
                    (unravel a1)
        assertEqual "ravel . unravel" a1 (ravel (unravel a1))
        assertEqual "window" (fromList [2, 2] [1, 2, 2, 3])
                    (window [2] (index a1 0) :: Array 2 Int)
        assertEqual "stride" (fromList [2, 2] [1, 3, 4, 6]) (stride [1, 2] a1)
        assertEqual "rotate" (fromList [2, 3] [2, 3, 1, 1, 2, 3])
                    (rotate @0 @1 2 (index a1 0))
        assertEqual "slice" (fromList [2, 2] [2, 3, 5, 6])
                    (slice [(0, 2), (1, 2)] a1)
        assertEqual "rerank" (fromList [2] [6, 15])
                    (rerank @1 (\ r -> reduce (+) 0 r) a1)
        assertEqual "rerank2" (fromList [2] [14, 77]) (rerank2 @1 dot a1 a1)
        assertEqual "rev" (fromList [2, 3] [4, 5, 6, 1, 2, 3]) (rev [0] a1)
        assertEqual "reduce" (fromList [] [21]) (reduce (+) 0 a1)
        assertEqual "foldrA" [1 .. 6] (foldrA (:) [] a1)
        assertEqual "traverseA" (Just (fromList [2, 3] [2 .. 7]))
                    (traverseA (Just . (+ 1)) a1)
        assertEqual "allSameA" False (allSameA a1)
        assertEqual "sumA" 21 (sumA a1)
        assertEqual "productA" 720 (productA a1)
        assertEqual "maximumA" 6 (maximumA a1)
        assertEqual "minimumA" 1 (minimumA a1)
        assertEqual "anyA" True (anyA (> 5) a1)
        assertEqual "allA" False (allA (> 1) a1)
        assertEqual "broadcast" (fromList [2, 3] [1, 2, 3, 1, 2, 3])
                    (broadcast [1] [2, 3] (index a1 0) :: Array 2 Int)
        assertEqual "update" (fromList [2, 3] [9, 2, 3, 4, 5, 6])
                    (update a1 [([0, 0], 9)])
        assertEqual "generate" (fromList [2, 3] [0 .. 5])
                    (generate [2, 3] (sum . zipWith (*) [3, 1]) :: Array 2 Int)
        assertEqual "iterateN" (fromList [3] [1, 2, 4])
                    (iterateN 3 (* 2) (1 :: Int))
        assertEqual "iota" (fromList [3] [0, 1, 2]) (iota 3 :: Array 1 Int)

      tests =
        [ testCase "show_1" show_1
        , testCase "show_2" show_2
        , testCase "eq_1" eq_1
        , testCase "eq_3" eq_3
        , testCase "ord_1" ord_1
        , testCase "ord_3" ord_3
        , testCase "shapeL_1" shapeL_1
        , testCase "shapeL_2" shapeL_2
        , testCase "rank_1" rank_1
        , testCase "foldable_1" foldable_1
        , testCase "rank_3" rank_3
        , testCase "maximumA_empty" maximumA_empty
        , testCase "index_1" index_1
        , testCase "index_2" index_2
        , testCase "index_3" index_3
        , testCase "index_4" index_4
        , testCase "index_5" index_5
        , testCase "toList_1" toList_1
        , testCase "toList_2" toList_2
        , testCase "toVector_1" toVector_1
        , testCase "toVector_2" toVector_2
        , testCase "fromList_1" fromList_1
        , testCase "fromList_2" fromList_2
        , testCase "fromList_3" fromList_3
        , testCase "rankCheck_1" rankCheck_1
        , testCase "rankCheck_2" rankCheck_2
        , testCase "fromVector_1" fromVector_1
        , testCase "fromVector_2" fromVector_2
        , testCase "normalize_1" normalize_1
        , testCase "normalize_2" normalize_2
        , testCase "reshape_1" reshape_1
        , testCase "reshape_2" reshape_2
        , testCase "reshape_3" reshape_3
        , testCase "stretch_1" stretch_1
        , testCase "stretch_2" stretch_2
        , testCase "stretch_3" stretch_3
        , testCase "stretch_4" stretch_4
        , testCase "stretchOuter_1" stretchOuter_1
        , testCase "scalar_1" scalar_1
        , testCase "unScalar_1" unScalar_1
        , testCase "constant_1" constant_1
        , testCase "iota_1" iota_1
        , testCase "broadcast_1" broadcast_1
        , testCase "broadcast_2" broadcast_2
        , testCase "broadcast_3" broadcast_3
        , testCase "badShape_1" badShape_1
        , testCase "badShape_2" badShape_2
        , testCase "badShape_3" badShape_3
        , testCase "badShape_4" badShape_4
        , testCase "mapA_1" mapA_1
        , testCase "mapA_2" mapA_2
        , testCase "zipWithA_1" zipWithA_1
        , testCase "zipWithA_2" zipWithA_2
        , testCase "zipWith3A_1" zipWith3A_1
        , testCase "zipWith3A_2" zipWith3A_2
        , testCase "pad_1" pad_1
        , testCase "pad_2" pad_2
        , testCase "pad_3" pad_3
        , testCase "pad_4" pad_4
        , testCase "transpose_1" transpose_1
        , testCase "transpose_2" transpose_2
        , testCase "transpose_3" transpose_3
        , testCase "transpose_4" transpose_4
        , testCase "transpose_5" transpose_5
        , testCase "transpose_6" transpose_6
        , testCase "transpose_7" transpose_7
        , testCase "transpose_8" transpose_8
        , testCase "transpose_9" transpose_9
        , testCase "append_1" append_1
        , testCase "append_2" append_2
        , testCase "append_3" append_3
        , testCase "concatOuter_1" concatOuter_1
        , testCase "concatOuter_2" concatOuter_2
        , testCase "concatOuter_3" concatOuter_3
        , testCase "concatOuter_4" concatOuter_4
        , testCase "concatOuter_5" concatOuter_5
        , testCase "ravel_1" ravel_1
        , testCase "ravel_2" ravel_2
        , testCase "unravel_1" unravel_1
        , testCase "unravel_2" unravel_2
        , testCase "window_1" window_1
        , testCase "window_2" window_2
        , testCase "window_3" window_3
        , testCase "window_4" window_4
        , testCase "stride_1" stride_1
        , testCase "stride_2" stride_2
        , testCase "stride_3" stride_3
        , testCase "stride_4" stride_4
        , testCase "stride_5" stride_5
        , testCase "stride_6" stride_6
        , testCase "read_1" read_1
        , testCase "rotate_1" rotate_1
        , testCase "rotate_2" rotate_2
        , testCase "rotate_3" rotate_3
        , testCase "rotate_4" rotate_4
        , testCase "laterChecks_1" laterChecks_1
        , testCase "slice_1" slice_1
        , testCase "slice_2" slice_2
        , testCase "slice_3" slice_3
        , testCase "slice_4" slice_4
        , testCase "slice_5" slice_5
        , testCase "rerank_1" rerank_1
        , testCase "rerank_2" rerank_2
        , testCase "rerank_3" rerank_3
        , testCase "rerank_4" rerank_4
        , testCase "rerank_5" rerank_5
        , testCase "rerank_6" rerank_6
        , testCase "rerank2_1" rerank2_1
        , testCase "rerank2_2" rerank2_2
        , testCase "rerank2_3" rerank2_3
        , testCase "rev_1" rev_1
        , testCase "rev_2" rev_2
        , testCase "rev_3" rev_3
        , testCase "convertE_1" convertE_1
        , testCase "rnf_1" rnf_1
        , testCase "convert_1" convert_1
        , testCase "convert_2" convert_2
        , testCase "reduce_1" reduce_1
        , testCase "reduce_2" reduce_2
        , testCase "reduce_3" reduce_3
        , testCase "foldrA_1" foldrA_1
        , testCase "allSameA_1" allSameA_1
        , testCase "allSameA_2" allSameA_2
        , testCase "constraints_2" constraints_2
        , testCase "wrappers_1" wrappers_1
        ]
  in  tests
