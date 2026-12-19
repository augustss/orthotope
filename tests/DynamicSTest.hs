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

{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
-- The Storable and Unboxed modules carry some of their boxed module's edge
-- cases, and the Dynamic ones alone the tests of their kind's vector.  Their
-- operations wrap and unwrap the generic ones, as the boxed modules' do,
-- so the boxed tests reach the same code; Ranked and Shaped use Dynamic's
-- vector instances, which DynamicGTest runs at both kinds; and the laziness
-- tests cannot be built at these kinds, fromList evaluating every element but
-- DoNotUnboxLazy's, which DynamicUTest's lazyElems tests build.
module DynamicSTest(test) where

import Data.Array.Convert (convert)
import qualified Data.Array.Dynamic as D
import qualified Data.Array.DynamicG as G
import Data.Array.DynamicS
import qualified Data.Array.Internal.DynamicS as DS
import Data.Int (Int8)
import qualified Data.Vector.Storable as V
import qualified Data.Vector as VB
import Data.Word (Word16, Word32, Word8)
import Foreign.Ptr (castPtr)
import Foreign.Storable (Storable (..))
import Test.Framework (Test, testGroup)
import Test.Framework.Providers.HUnit (testCase)
import Test.HUnit (assertEqual)
import Test.QuickCheck (Property, (.&&.), (===))
import Views
  (Elem, Owns (..), View, assertThrowsIn, assertThrowsWith, failsWith,
   forAllView, testPropertyN, valuesG)

-- A Storable of one byte whose peek fails, naming E, on a byte it does not
-- decode.
data E = E0 | E1 deriving (Eq, Show, Enum)

instance Storable E where
  sizeOf _ = 1
  alignment _ = 1
  peek p = do
    w <- peek (castPtr p) :: IO Word8
    if w <= 1 then return (toEnum (fromIntegral w))
    else error $ "E: bad byte " ++ show w
  poke p e = poke (castPtr p) (fromIntegral (fromEnum e) :: Word8)

-- An array of E of the shape, of the bytes as they are.
bytesE :: [Int] -> [Word8] -> Array E
bytesE sh bs = fromVector sh (V.unsafeCast (V.fromList bs))

test :: Test
test = testGroup "DynamicS" $
  let a1, a2 :: Array Int
      a1 = fromList [2,3] [1..6]
      a2 = transpose [1,0] a1
      show_1 = assertEqual "1" "fromList [2,3] [1,2,3,4,5,6]" (show a1)
      show_2 = assertEqual "2" "fromList [3,2] [1,4,2,5,3,6]" (show a2)
      eq_1 = assertEqual "1" True (a1 == a1)
      eq_2 = assertEqual "2" False (a1 == a2)
      ord_1 = assertEqual "1" EQ (a1 `compare` a1)
      ord_2 = assertEqual "2" LT (a1 `compare` a2)
      shapeL_1 = assertEqual "1" [2,3] (shapeL a1)
      shapeL_2 = assertEqual "2" [3,2] (shapeL a2)
      rank_1 = assertEqual "1" 2 (rank a1)
      rank_2 = assertEqual "2" 2 (rank a2)
      index_1 = assertEqual "1" (fromList [3] [1,2,3]) (index a1 0)
      index_2 = assertEqual "2" (fromList [2] [1,4]) (index a2 0)
      index_3 = assertEqual "3" (fromList [] [4]) (a2 `index` 0 `index` 1)
      index_4 = assertThrowsWith "<0" "index: out of bounds (-1,[2,3])"
                                 (index a1 (-1))
      index_5 = assertThrowsIn ">" "index" (index a1 2)
      -- index need not know that the elements are Storable.  Compiling the
      -- signature below is the check; the comparison only uses the binding.
      constraints_1 = assertEqual "1" (index a1 1) (indexN a1 1)
        where indexN :: Array a -> Int -> Array a
              indexN a i = index a i
      toList_1 = assertEqual "1" [1,2,3,4,5,6] (toList a1)
      toList_2 = assertEqual "2" [1,4,2,5,3,6] (toList a2)
      toVector_1 = assertEqual "1" (V.fromList [1,2,3,4,5,6]) (toVector a1)
      toVector_2 = assertEqual "2" (V.fromList [1,4,2,5,3,6]) (toVector a2)
      -- toVector of a transposed view, for elements of two and of four bytes.
      toVector_9 = assertEqual "9" (V.fromList [1,4,2,5,3,6 :: Word16])
                     (toVector (transpose [1,0] (fromList [2,3] [1..6])))
      toVector_10 = assertEqual "10" (V.fromList [1,4,2,5,3,6 :: Word32])
                      (toVector (transpose [1,0] (fromList [2,3] [1..6])))
      fromList_1 = assertThrowsIn "sh" "fromList" (fromList [] [1,2::Int])
      fromList_2 = assertThrowsIn "sh" "fromList" (fromList [4,5] [1,2::Int])
      fromVector_1 = assertEqual "1" a1 (fromVector [2,3] $ V.fromList [1..6])
      fromVector_2 = assertThrowsIn "2" "fromVector"
                                    (fromVector [2,3] $ V.fromList [1..5::Int])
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
          (shares (normalize (reshape [4000,1] (reshape [4000] big))))
        assertEqual "force index" False (shares (force row))
        assertEqual "force reshape index" False (shares (force row1))
        assertEqual "force" False (shares (force big))
        where big = fromList [4,1000] [1..4000] :: Array Int
              row = index big 1
              row1 = reshape [1,1000] row
              shares a = sameStorage (toVector a) (toVector big)
      reshape_1 = assertEqual "1" (fromList [6] [1..6]) (reshape [6] a1)
      reshape_2 = assertEqual "2" (fromList [1,2,3,1] [1,4,2,5,3,6])
                                  (reshape [1,2,3,1] a2)
      a3, a4 :: Array Int
      a3 = fromList [1] [5]
      a4 = fromList [] [5]
      stretch_1 = assertEqual "1" (fromList [3] [5,5,5]) (stretch [3] a3)
      stretch_2 = assertEqual "2" (fromList [2,2,3,2] [1,1,2,2,3,3,4,4,5,5,6,6,1,1,2,2,3,3,4,4,5,5,6,6])
                                  (stretch [2,2,3,2] $ reshape [1,2,3,1] a1)
      stretch_3 = assertThrowsIn "3" "stretch" (stretch [1,2] a3)
      stretch_4 = assertThrowsIn "4" "stretch" (stretch [4,3] a1)
      scalar_1 = assertEqual "1" a4 (scalar 5)
      unScalar_1 = assertEqual "1" 5 (unScalar a4)
      unScalar_2 = assertThrowsIn "2" "unScalar" (unScalar a3)
      constant_1 = assertEqual "1" (fromList [2,3] [1,1,1,1,1,1]) (constant [2,3] (1::Int))
      iota_1 = assertEqual "1" (map fromIntegral [0..299::Int])
                               (toList (iota 300 :: Array Word8))
      broadcast_1 = assertEqual "1" [1,1,2,2,3,3]
                                    (toList (broadcast [0] [3,2] (index a1 0)))
      broadcast_2 = assertEqual "2" [7,7,7,7,7,7]
                                    (toList (broadcast [1] [2,3]
                                               (constant [3] (7 :: Int))))
      broadcast_3 = assertEqual "3" [1,2,3,1,2,3]
                                    (toList (broadcast [1] [2,3]
                                               (fromList [3] [1,2,3 :: Int])))
      mapA_1 = assertEqual "1" (fromList [2,3] [2..7]) (mapA succ a1)
      mapA_2 = assertEqual "2" (fromList [3,2] [2,5,3,6,4,7]) (mapA succ a2)
      zipWithA_1 = assertEqual "1" (fromList [2,3] [2,4..12]) (zipWithA (+) a1 a1)
      zipWithA_2 = assertThrowsIn "2" "zipWithA" (zipWithA (+) a1 a2)
      -- One E of the byte 5, which E does not decode.
      eOne = bytesE [1] [5]
      -- An empty view of a broadcast element that does not decode leaves
      -- it unread, at either argument.
      zipWithA_3 = assertEqual "3" ([], [])
                     ( toList (zipWithA (\ _ _ -> E0) (stretch [0] eOne) none)
                     , toList (zipWithA (\ _ _ -> E0) none (stretch [0] eOne)) )
        where none = fromList [0] [] :: Array E
      -- The zips of empty views over vectors of one element, here of 1 and 0,
      -- leave the elements alone, which lie outside the views.
      zipWithA_4 = assertEqual "4" [] (toList (zipWithA quot one zero))
        where one = constant [0] 1
              zero = constant [0] (0 :: Int)
      zipWith3A_1 = assertEqual "1" (fromList [2,3] [2,6,12,20,30,42]) (zipWith3A (\ x y z -> x*y+z) a1 a1 a1)
      zipWith3A_3 = assertEqual "3" [] (toList (zipWith3A f3 one zero zero))
        where f3 x y z = x `quot` (y + z)
              one = constant [0] 1
              zero = constant [0] (0 :: Int)
      pad_1 = assertEqual "1" (fromList [5,10] [9,9,9,9,9,9,9,9,9,9,
                                                9,9,9,1,2,3,9,9,9,9,
                                                9,9,9,4,5,6,9,9,9,9,
                                                9,9,9,9,9,9,9,9,9,9,
                                                9,9,9,9,9,9,9,9,9,9])
                              (pad [(1,2),(3,4)] 9 a1)
      pad_2 = assertThrowsIn "2" "pad" (pad [(1,1),(1,1),(1,1)] 0 a1)
      a5 :: Array Int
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
      concatOuter_1 = assertEqual "1" (fromList [6,3] [1,2,3,4,5,6,1,2,3,4,5,6,1,2,3,4,5,6])
                                      (concatOuter [a1, concatOuter [a1,a1]])
      concatOuter_2 = assertThrowsIn "2" "concatOuter" (concatOuter [a1, a2])
      ravel_1 = assertEqual "1" (fromList [3,2,3] [1,2,3,4,5,6,1,2,3,4,5,6,
                                                   1,2,3,4,5,6])
                                (ravel $ D.fromList [3] [a1,a1,a1])
      unravel_1 = assertEqual "1" [a1,a1,a1]
                                  (D.toList $ unravel $ ravel
                                    $ D.fromList [3] [a1,a1,a1])
      a6 :: Array Int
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
                                 (window [3,3] a6)
      window_2 = assertThrowsIn "2" "window" (window [3,6] a6)
      window_3 = assertThrowsIn "3" "window" (window [3,3,3] a6)
      stride_1 = assertEqual "1" (fromList [2,2,2] [1,3,
                                                    9,11,

                                                    13,15,
                                                    21,23])
                                 (stride [1,2,2] a5)
      stride_2 = assertThrowsIn "2" "stride" (stride [1,2,2] a1)
      stride_3 = assertThrowsIn "3" "stride" (stride [0] a1)
      stride_4 = assertThrowsIn "4" "stride" (stride [-1] a1)
      rotate_1 = assertEqual "1" (fromList [2, 4, 3, 2]
                                           [1, 2, 3, 4, 5, 6,
                                            5, 6, 1, 2, 3, 4,
                                            3, 4, 5, 6, 1, 2,
                                            1, 2, 3, 4, 5, 6,
                                            7, 8, 9, 10, 11, 12,
                                            11, 12, 7, 8, 9, 10,
                                            9, 10, 11, 12, 7, 8,
                                            7, 8, 9, 10, 11, 12])
                                 (rotate 1 4
                                   $ fromList [2, 3, 2] [1 .. 12::Int])
      slice_1 = assertEqual "1" (fromList [2,2,1] [8,12,20,24])
                                (slice [(0,2),(1,2),(3,1)] a5)
      slice_2 = assertThrowsIn "2" "slice" (slice [(0,0)] a4)
      slice_3 = assertThrowsIn "3" "slice" (slice [(-1,1)] a5)
      slice_4 = assertThrowsIn "4" "slice" (slice [(10,0)] a5)
      slice_5 = assertThrowsIn "5" "slice" (slice [(0,3)] a5)
      a7 = mapA succ a5
      dot x y = reduce (+) 0 $ zipWithA (*) x y
      rerank2_1 = assertEqual "1" (fromList [2,3] [40,200,488,904,1448,2120])
                                  (rerank2 2 dot a5 a7)
      rev_1 = assertEqual "1" (fromList [2,3] [3,2,1,6,5,4])
                              (rev [1] a1)
      rev_2 = assertEqual "2" (fromList [2,3] [6,5,4,3,2,1])
                              (rev [0,1] a1)
      rev_3 = assertThrowsIn "3" "rev" (rev [2] a1)
      reduce_1 = assertEqual "1" (scalar 720) (reduce (*) 1 a1)
      reduce_2 = assertEqual "2" (fromList [2] [6,120])
                                 (rerank 1 (\ r -> reduce (*) 1 r) a1)
      reduce_3 = assertEqual "3" (fromList [3] [4,10,18])
                                 (rerank 1 (\ r -> reduce (*) 1 r) a2)
      foldrA_1 = assertEqual "1" [1,4,2,5,3,6] (foldrA (:) [] a2)
      -- An empty view at the end of a longer vector, so that reading the
      -- element at the offset fails under the bounds checks.
      allSameA_1 = assertEqual "1" True (allSameA (slice [(2,0)] a1))
      -- As allSame . toList, comparing the first element with the others only.
      allSameA_2 = assertEqual "2" [True, False, False, False, True]
                                   (map (\ a -> allSameA a)
                                      [ fromList [1] [nan]
                                      , fromList [2] [nan, nan]
                                      , constant [3] nan
                                      , normalize (constant [3] nan)
                                      , slice [(0,1)] (fromList [2] [nan, 1]) ])
        where nan = 0 / 0 :: Double
      -- A strided view of elements of size 0.
      unit_1 = let u = fromList [2,3] (replicate 6 ()) :: Array ()
               in  assertEqual "1" 6 (V.length (toVector (transpose [1,0] u)))
      -- Rows of 600 Word8s, 600 bytes.
      wholeRuns_1 = assertEqual "1" [ fromIntegral (1000 * i + j)
                                    | i <- [0 .. 9 :: Int], j <- [0 .. 599] ]
                      (V.toList (toVector (slice [(0, 10), (0, 600)] w8)))
        where w8 = fromList [10, 1000]
                     [ fromIntegral k | k <- [0 .. 9999 :: Int] ] :: Array Word8
      bitcast_1 = assertEqual "1" [1,4,2,5,3,6]
                                  (toList (bitcast a2 :: Array Word))
      bitcast_2 = assertEqual "2" [0x3fc00000]
                                  (toList (bitcast (fromList [1] [1.5 :: Float])
                                             :: Array Word32))
      bitcast_3 = assertThrowsIn "3" "bitcast" (bitcast a1 :: Array Word16)
      -- bitcast between types of size 0 fails, as between types of two sizes.
      bitcast_4 = assertThrowsIn "4" "bitcast"
                                 (bitcast (fromList [2] [(), ()])
                                    :: Array ())
      -- Calls of every wrapper the module under test exports, in the order of
      -- its export list, each against its value.
      wrappers_1 = do
        assertEqual "size" 6 (size a1)
        assertEqual "shapeL" [2, 3] (shapeL a1)
        assertEqual "rank" 2 (rank a1)
        assertEqual "toList" [1 .. 6] (toList a1)
        assertEqual "fromList" [7, 8, 9]
                    (toList (fromList [3] [7, 8, 9] :: Array Int))
        assertEqual "toVector" (V.fromList [1 .. 6]) (toVector a1)
        assertEqual "fromVector" a1 (fromVector [2, 3] (V.fromList [1 .. 6]))
        assertEqual "normalize" (fromList [3, 2] [1, 4, 2, 5, 3, 6])
                    (normalize (transpose [1, 0] a1))
        assertEqual "force" (fromList [3, 2] [1, 4, 2, 5, 3, 6])
                    (force (transpose [1, 0] a1))
        assertEqual "scalar" (fromList [] [5]) (scalar (5 :: Int))
        assertEqual "unScalar" 5 (unScalar (index (index a1 1) 1))
        assertEqual "constant" (fromList [2, 2] [7, 7, 7, 7])
                    (constant [2, 2] (7 :: Int))
        assertEqual "reshape" (fromList [3, 2] [1 .. 6])
                    (reshape [3, 2] a1)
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
                    (ravel (D.fromList [2] [index a1 1, index a1 0]))
        assertEqual "unravel" (D.fromList [2] [fromList [3] [1, 2, 3],
                                               fromList [3] [4, 5, 6]])
                    (unravel a1)
        assertEqual "ravel . unravel" a1 (ravel (unravel a1))
        assertEqual "window" (fromList [2, 2] [1, 2, 2, 3])
                    (window [2] (index a1 0))
        assertEqual "stride" (fromList [2, 2] [1, 3, 4, 6]) (stride [1, 2] a1)
        assertEqual "rotate" (fromList [2, 3] [2, 3, 1, 1, 2, 3])
                    (rotate 0 2 (index a1 0))
        assertEqual "slice" (fromList [2, 2] [2, 3, 5, 6])
                    (slice [(0, 2), (1, 2)] a1)
        assertEqual "rerank" (fromList [2] [6, 15])
                    (rerank 1 (\ r -> reduce (+) 0 r) a1)
        assertEqual "rerank2" (fromList [2] [14, 77]) (rerank2 1 dot a1 a1)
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
                    (broadcast [1] [2, 3] (index a1 0))
        assertEqual "update" (fromList [2, 3] [9, 2, 3, 4, 5, 6])
                    (update a1 [([0, 0], 9)])
        assertEqual "generate" (fromList [2, 3] [0 .. 5])
                    (generate [2, 3] (sum . zipWith (*) [3, 1]))
        assertEqual "iterateN" (fromList [3] [1, 2, 4])
                    (iterateN 3 (* 2) (1 :: Int))
        assertEqual "iota" (fromList [3] [0, 1, 2]) (iota 3 :: Array Int)
        assertEqual "bitcast" (fromList [2, 3] [1 .. 6 :: Word]) (bitcast a1)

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
        , testCase "rank_2" rank_2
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
        , testCase "toVector_9" toVector_9
        , testCase "toVector_10" toVector_10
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
        , testCase "stretch_3" stretch_3
        , testCase "stretch_4" stretch_4
        , testCase "scalar_1" scalar_1
        , testCase "unScalar_1" unScalar_1
        , testCase "unScalar_2" unScalar_2
        , testCase "constant_1" constant_1
        , testCase "iota_1" iota_1
        , testCase "broadcast_1" broadcast_1
        , testCase "broadcast_2" broadcast_2
        , testCase "broadcast_3" broadcast_3
        , testCase "mapA_1" mapA_1
        , testCase "mapA_2" mapA_2
        , testCase "zipWithA_1" zipWithA_1
        , testCase "zipWithA_2" zipWithA_2
        , testCase "zipWithA_3" zipWithA_3
        , testCase "zipWithA_4" zipWithA_4
        , testCase "zipWith3A_1" zipWith3A_1
        , testCase "zipWith3A_3" zipWith3A_3
        , testCase "pad_1" pad_1
        , testCase "pad_2" pad_2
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
        , testCase "concatOuter_1" concatOuter_1
        , testCase "concatOuter_2" concatOuter_2
        , testCase "ravel_1" ravel_1
        , testCase "unravel_1" unravel_1
        , testCase "window_1" window_1
        , testCase "window_2" window_2
        , testCase "window_3" window_3
        , testCase "stride_1" stride_1
        , testCase "stride_2" stride_2
        , testCase "stride_3" stride_3
        , testCase "stride_4" stride_4
        , testCase "rotate_1" rotate_1
        , testCase "slice_1" slice_1
        , testCase "slice_2" slice_2
        , testCase "slice_3" slice_3
        , testCase "slice_4" slice_4
        , testCase "slice_5" slice_5
        , testCase "rerank2_1" rerank2_1
        , testCase "rev_1" rev_1
        , testCase "rev_2" rev_2
        , testCase "rev_3" rev_3
        , testCase "reduce_1" reduce_1
        , testCase "reduce_2" reduce_2
        , testCase "reduce_3" reduce_3
        , testCase "foldrA_1" foldrA_1
        , testCase "allSameA_1" allSameA_1
        , testCase "allSameA_2" allSameA_2
        , testCase "unit_1" unit_1
        , testCase "wholeRuns_1" wholeRuns_1
        , testCase "bitcast_1" bitcast_1
        , testCase "bitcast_2" bitcast_2
        , testCase "bitcast_3" bitcast_3
        , testCase "bitcast_4" bitcast_4
        , testCase "wrappers_1" wrappers_1
        ]
  -- prop_bitcast has no counterpart in DynamicUTest, the Unboxed modules
  -- exporting no bitcast.
  in  tests ++ [ testPropertyN "prop_convert" prop_convert
              , testPropertyN "prop_bitcast" (prop_bitcast @Int @Word)
              , testPropertyN "prop_bitcast to Double"
                              (prop_bitcast @Int @Double)
              , testGroup "Word8"
                  [testPropertyN "prop_bitcast" (prop_bitcast @Word8 @Int8)] ]

-- convert of a view to the boxed module and back keeps its shape and its
-- elements in order, and the vector converted is no longer than the view.
prop_convert :: View -> Property
prop_convert v =
  forAllView v $ \ y ->
  let x = DS.A y :: Array Int
      d = convert x :: D.Array Int
  in  D.shapeL d === shapeL x .&&. D.toList d === toList x
      .&&. convert d === x
      .&&. VB.length (valuesG (convert d :: G.Array VB.Vector Int))
             <= length (toList x)

-- bitcast of a view to a type b of the same size keeps the bits of each
-- element, and bitcast to a type of another size, or of size 0, fails.
prop_bitcast :: forall a b . (Elem a, Unbox a, Unbox b) => View -> Property
prop_bitcast v =
  forAllView v $ \ y ->
  let x = DS.A y :: Array a
      w = bitcast x :: Array b
  in  V.unsafeCast (toVector w) === toVector x .&&. bitcast w === x
      .&&. failsWith (msg (sizeOf (0 :: a), sizeOf (0 :: Word16)))
                     (bitcast x :: Array Word16)
      .&&. failsWith (msg (sizeOf (0 :: a), sizeOf ())) (bitcast x :: Array ())
  where msg szs = "bitcast: the types must have the same, nonzero size. "
                  ++ show szs
