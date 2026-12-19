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
-- See DynamicSTest's header for what these modules carry.
module ShapedSTest(test) where

import Data.Array.Convert (convert, convertE)
import qualified Data.Array.RankedS as RS
import qualified Data.Array.Shaped as S
import Data.Array.ShapedS
import Data.Word (Word16, Word32, Word8)
import qualified Data.Vector.Storable as V
import Test.Framework (Test, testGroup)
import Test.Framework.Providers.HUnit (testCase)
import Test.HUnit (assertEqual)
import Views (Owns (..), assertThrowsIn, assertThrowsWith)

test :: Test
test = testGroup "ShapedS" $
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
      index_1 = assertEqual "1" (fromList [1,2,3]) (index a1 0)
      index_2 = assertEqual "2" (fromList [1,4]) (index a2 0)
      index_3 = assertEqual "3" (fromList [4]) (a2 `index` 0 `index` 1)
      index_4 = assertThrowsWith "<0" "index: out of bounds (-1,2)"
                                 (index a1 (-1))
      index_5 = assertThrowsIn ">" "index" (index a1 2)
      -- index need not know that the elements are Storable.  Compiling the
      -- signature below is the check; the comparison only uses the binding.
      constraints_1 = assertEqual "1" (index a1 1) (indexN a1 1)
        where indexN :: Array '[2, 3] a -> Int -> Array '[3] a
              indexN a i = index a i
      toList_1 = assertEqual "1" [1,2,3,4,5,6] (toList a1)
      toList_2 = assertEqual "2" [1,4,2,5,3,6] (toList a2)
      toVector_1 = assertEqual "1" (V.fromList [1,2,3,4,5,6]) (toVector a1)
      toVector_2 = assertEqual "2" (V.fromList [1,4,2,5,3,6]) (toVector a2)
      fromList_1 = assertThrowsIn "sh" "fromList"
                                  (fromList [1,2] :: Array '[] Int)
      fromList_2 = assertThrowsIn "sh" "fromList"
                                  (fromList [1,2] :: Array [4,5] Int)
      fromVector_1 = assertEqual "1" a1 (fromVector $ V.fromList [1..6])
      fromVector_2 = assertThrowsIn "2" "fromVector"
                                    (fromVector (V.fromList [1..5])
                                       :: Array [2,3] Int)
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
      scalar_1 = assertEqual "1" a4 (scalar 5)
      unScalar_1 = assertEqual "1" 5 (unScalar a4)
      constant_1 = assertEqual "1" (fromList [1,1,1,1,1,1]) (constant 1 :: Array [2,3] Int)
      iota_1 = assertEqual "1" (map fromIntegral [0..299::Int])
                               (toList (iota :: Array '[300] Word8))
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
      append_1 = assertEqual "1" (fromList [1..9])
                                 (append a1 (fromList @[1,3] [7,8,9]))
      ravel_1 = assertEqual "1" (fromList @[3,2,3] [1,2,3,4,5,6,1,2,3,4,5,6,
                                                    1,2,3,4,5,6])
                                (ravel $ S.fromList @'[3] [a1,a1,a1])
      unravel_1 = assertEqual "1" [a1,a1,a1]
                                  (S.toList $ unravel $ ravel
                                    $ S.fromList @'[3] [a1,a1,a1])
      -- The conversion to the Storable Ranked module, as the boxed modules' is,
      -- and convertE of it.
      convert_3 = do
        assertEqual "convert" (RS.fromList [3,2] [1,4,2,5,3,6])
                              (convert a2 :: RS.Array 2 Int)
        assertEqual "convertE" (Right (RS.fromList [2,3] [1..6]))
                               (convertE a1 :: Either String (RS.Array 2 Int))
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
      stride_1 = assertEqual "1" (fromList @[2,2,2] [1,3,
                                                    9,11,

                                                    13,15,
                                                    21,23])
                                 (stride @[1,2,2] a5)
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
      slice_1 = assertEqual "1" (fromList @[2,2,1] [8,12,20,24])
                                (slice @['(0,2), '(1,2), '(3,1)] a5)
      a7 = mapA succ a5
      dot x y = reduce (+) 0 $ zipWithA (*) x y
      rerank2_1 = assertEqual "1" (fromList [40,200,488,904,1448,2120])
                                  (rerank2 @2 dot a5 a7)
      rev_1 = assertEqual "1" (fromList [3,2,1,6,5,4])
                              (rev @'[1] a1)
      rev_2 = assertEqual "2" (fromList [6,5,4,3,2,1])
                              (rev @[0,1] a1)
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
      bitcast_1 = assertEqual "1" [1,4,2,5,3,6]
                                  (toList (bitcast a2 :: Array [3,2] Word))
      bitcast_2 = assertEqual "2" [0x3fc00000]
                                  (toList (bitcast (fromList [1.5 :: Float]
                                                      :: Array '[1] Float)
                                             :: Array '[1] Word32))
      bitcast_3 = assertThrowsIn "3" "bitcast"
                                 (bitcast a1 :: Array [2,3] Word16)
      -- bitcast between types of size 0 fails, as between types of two sizes.
      bitcast_4 = assertThrowsIn "4" "bitcast"
                                 (bitcast (fromList [(), ()] :: Array '[2] ())
                                    :: Array '[2] ())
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
                    (ravel (S.fromList @'[2] [index a1 1, index a1 0]))
        assertEqual "unravel" (S.fromList [fromList [1, 2, 3],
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
        assertEqual "bitcast" (fromList [1 .. 6 :: Word]) (bitcast a1)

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
        , testCase "index_1" index_1
        , testCase "index_2" index_2
        , testCase "index_3" index_3
        , testCase "index_4" index_4
        , testCase "index_5" index_5
        , testCase "constraints_1" constraints_1
        , testCase "toList_1" toList_1
        , testCase "toList_2" toList_2
        , testCase "toVector_1" toVector_1
        , testCase "toVector_2" toVector_2
        , testCase "fromList_1" fromList_1
        , testCase "fromList_2" fromList_2
        , testCase "fromVector_1" fromVector_1
        , testCase "fromVector_2" fromVector_2
        , testCase "normalize_1" normalize_1
        , testCase "normalize_2" normalize_2
        , testCase "reshape_1" reshape_1
        , testCase "reshape_2" reshape_2
        , testCase "stretch_1" stretch_1
        , testCase "stretch_2" stretch_2
        , testCase "scalar_1" scalar_1
        , testCase "unScalar_1" unScalar_1
        , testCase "constant_1" constant_1
        , testCase "iota_1" iota_1
        , testCase "broadcast_1" broadcast_1
        , testCase "broadcast_2" broadcast_2
        , testCase "broadcast_3" broadcast_3
        , testCase "mapA_1" mapA_1
        , testCase "mapA_2" mapA_2
        , testCase "zipWithA_1" zipWithA_1
        , testCase "zipWith3A_1" zipWith3A_1
        , testCase "pad_1" pad_1
        , testCase "transpose_1" transpose_1
        , testCase "transpose_2" transpose_2
        , testCase "transpose_3" transpose_3
        , testCase "transpose_4" transpose_4
        , testCase "transpose_5" transpose_5
        , testCase "transpose_6" transpose_6
        , testCase "transpose_7" transpose_7
        , testCase "append_1" append_1
        , testCase "ravel_1" ravel_1
        , testCase "unravel_1" unravel_1
        , testCase "convert_3" convert_3
        , testCase "window_1" window_1
        , testCase "stride_1" stride_1
        , testCase "rotate_1" rotate_1
        , testCase "slice_1" slice_1
        , testCase "rerank2_1" rerank2_1
        , testCase "rev_1" rev_1
        , testCase "rev_2" rev_2
        , testCase "reduce_1" reduce_1
        , testCase "reduce_2" reduce_2
        , testCase "reduce_3" reduce_3
        , testCase "foldrA_1" foldrA_1
        , testCase "allSameA_1" allSameA_1
        , testCase "allSameA_2" allSameA_2
        , testCase "bitcast_1" bitcast_1
        , testCase "bitcast_2" bitcast_2
        , testCase "bitcast_3" bitcast_3
        , testCase "bitcast_4" bitcast_4
        , testCase "wrappers_1" wrappers_1
        ]
  in  tests
