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
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
-- The properties of Dynamic arrays, through DynamicG at the boxed, Storable,
-- Unboxed and list instances of Vector: over random views, but for
-- prop_shortRows, over views of short rows, and prop_rotate; with Int elements,
-- and Word8 ones at Storable and Unboxed, but for prop_allSameA, whose elements
-- are Doubles.  The list instance runs the generic code with the lists' own
-- methods.
module DynamicGTest(test) where

import Data.Array.DynamicG
import qualified Data.Array.Internal as I
import qualified Data.Array.Internal.DynamicG as DG
import Data.Array.Internal.DynamicS ()
import Data.Array.Internal.DynamicU ()
import Data.List (sort)
import qualified Data.Vector as V
import qualified Data.Vector.Storable as VS
import qualified Data.Vector.Unboxed as VU
import Data.Word (Word8)
import Foreign.Storable (Storable)
import Test.Framework (Test, testGroup)
import Test.QuickCheck
  ( Arbitrary (..), Property, choose, conjoin, counterexample, elements
  , forAll, property, shrinkList, vectorOf, (.&&.), (===), (==>) )
import Views
  ( Elem, Op (..), Owns (..), View (..), adjustAt, applyOpG, genElems, genOps
  , genShape, mkViewG, mkViewUpTo, opShape, opSource, testPropertyN, upTo )

test :: Test
test = testGroup "DynamicG" $
  backends @Int True ++ [testGroup "Word8" (unboxedBackends @Word8 False)]

-- The properties at each instance of Vector, with elements of an Elem type,
-- allSameA's, whose elements are Doubles, where asked.
backends :: forall a . (Elem a, Storable a, VU.Unbox a, Owns (VU.Vector a)) =>
            Bool -> [Test]
backends nan =
  [backend @V.Vector @a nan "boxed"] ++ unboxedBackends @a nan
  ++ [backend @[] @a nan "list"]

-- The properties at the Storable and Unboxed instances, whose code depends
-- on the element type: the boxed and list instances access the elements only
-- through their classes' methods, which the Int elements exercise as well.
unboxedBackends :: forall a . ( Elem a, Storable a, VU.Unbox a
                              , Owns (VU.Vector a) ) =>
                   Bool -> [Test]
unboxedBackends nan =
  [ backend @VS.Vector @a nan "Storable"
  , backend @VU.Vector @a nan "Unboxed"
  ]

backend :: forall v a . ( I.Vector v, I.VecElem v a, I.VecElem v Double
                        , Elem a, Ord (v a), Owns (v a) ) =>
           Bool -> String -> Test
backend nan n = testGroup n $
  [ testPropertyN "prop_allSameA" (prop_allSameA @v) | nan ] ++
  [ testPropertyN "prop_toList" (prop_toList @v @a)
  , testPropertyN "prop_compare" (prop_compare @v @a)
  , testPropertyN "prop_reduce" (prop_reduce @v @a)
  , testPropertyN "prop_pad" (prop_pad @v @a)
  , testPropertyN "prop_viewOps" (prop_viewOps @v @a)
  , testPropertyN "prop_mapAViews" (prop_mapAViews @v @a)
  , testPropertyN "prop_shortRows" (prop_shortRows @v @a nan)
  , testPropertyN "prop_rotate" (prop_rotate @v @a)
  ]

-- allSameA agrees with allSame on the list, NaN included.
prop_allSameA :: forall v . (I.Vector v, I.VecElem v Double) => View -> Property
prop_allSameA v@(View sh _) =
  forAll (elements [[1], [0 / 0], [1, 2], [0 / 0, 1],
                    [1, 1, 1, 2 :: Double]]) $ \ pool ->
  forAll (vectorOf (product sh) (elements pool)) $ \ xs ->
  let x = mkViewG v xs :: Array v Double
  in  allSameA x === I.allSame (toList x)

-- Every index of the shape, in order.
indices :: [Int] -> [[Int]]
indices sh = mapM (\ s -> [0 .. s - 1]) sh

-- The element of the array at the index.
at :: (I.Vector v, I.VecElem v a) => Array v a -> [Int] -> a
at x is = unScalar (foldl (\ a i -> index a i) x is)

-- The array laid out in the reverse order of its dimensions.
reversedLayout :: (I.Vector v, I.VecElem v a) => Array v a -> Array v a
reversedLayout x =
  transpose rv (fromList (reverse (shapeL x)) (toList (transpose rv x)))
  where rv = reverse [0 .. length (shapeL x) - 1]

-- The offset, the strides and the length of the vector of an array.
layoutOf :: (I.Vector v, I.VecElem v a) => Array v a -> (Int, [Int], Int)
layoutOf (DG.A _ t) = (I.offset t, I.strides t, I.vLength (I.values t))

-- toList, toVector and the vectors toVectorListT lists agree with indexing the
-- view element by element.
prop_toList :: forall v a . (I.Vector v, I.VecElem v a, Elem a) =>
               View -> Property
prop_toList v =
  let x = mkViewUpTo v :: Array v a
      l = map (at x) (indices (shapeL x))
      DG.A xsh tx = x
  in  toList x === l .&&. I.vToList (toVector x) === l
      .&&. concatMap I.vToList (I.toVectorListT xsh tx) === l

-- == and compare agree with comparing the lists, between a view and an array of
-- its elements with at most one of them changed, laid out in order or in the
-- reverse order of its dimensions, and between two views of one layout over
-- vectors that differ in at most one element, inside the views or outside them.
prop_compare :: forall v a . (I.Vector v, I.VecElem v a, Elem a, Ord (v a)) =>
                View -> Property
prop_compare v@(View sh _) =
  let n = product sh
      x = mkViewG v (upTo n) :: Array v a
      l = toList x
  in  forAll (choose (0, length l)) $ \ i ->
      forAll (choose (0, n)) $ \ j ->
      forAll (choose (-1, 1)) $ \ d ->
      forAll (choose (1, 3)) $ \ m ->
      let l' = adjustAt i (+ fromIntegral d) l
          y = fromList (shapeL x) l'
          -- y laid out in the reverse order of its dimensions, which no slice
          -- reads where two of them exceed one
          yt = reversedLayout y
          z = mkViewG v [ fromIntegral (if k == j then k + d else k)
                        | k <- [0 .. n - 1] ]
          -- z with its strides, at an offset m further into a longer vector
          w = case z of
            DG.A zsh (I.T zss o zv) | I.vLength zv > 0 ->
              DG.A zsh (I.T zss (o + m) (I.vAppend (I.vReplicate m 0) zv))
            _ -> z
          lz = toList z
          lw = toList w
      in  (x == y) === (l == l') .&&. compare x y === compare l l'
          .&&. compare y x === compare l' l
          .&&. (x == yt) === (l == l') .&&. compare x yt === compare l l'
          .&&. compare yt x === compare l' l
          .&&. (x == z) === (l == lz) .&&. compare x z === compare l lz
          .&&. (x == w) === (l == lw) .&&. compare x w === compare l lw

-- The reductions agree with the list's: reduce, sumA, productA, maximumA,
-- minimumA, anyA, allA and foldrA; and the vector toUnorderedVectorT gives,
-- and the vectors toUnorderedVectorListT lists, hold the list's elements in
-- some order.
prop_reduce :: forall v a . (I.Vector v, I.VecElem v a, Elem a, Eq (v a)) =>
               View -> Property
prop_reduce v@(View sh _) =
  forAll (genElems (1, 9) (product sh)) $ \ xs ->
  forAll (fromIntegral <$> choose (0, 9 :: Int)) $ \ t ->
  let x = mkViewG v xs :: Array v a
      l = toList x
      DG.A xsh tx = x
  in  reduce (+) 0 x === scalar (sum l)
      .&&. sumA x === sum l .&&. productA x === product l
      .&&. anyA (> t) x === any (> t) l .&&. allA (> t) x === all (> t) l
      .&&. (if null l then property True
            else maximumA x === maximum l .&&. minimumA x === minimum l)
      .&&. foldrA (:) [] x === l
      .&&. sort (I.vToList (I.toUnorderedVectorT xsh tx)) === sort l
      .&&. sort (concatMap I.vToList (I.toUnorderedVectorListT xsh tx))
           === sort l

-- pad agrees with indexing the view where an index falls inside it, and gives
-- the padding value elsewhere, for a pad list of any length up to the rank that
-- leaves at most 10000 elements; and padT, given a pad list of zeros of that
-- length, returns the view's own layout and shares its vector where a slice of
-- the vector does.
prop_pad :: forall v a . (Owns (v a), I.Vector v, I.VecElem v a, Elem a) =>
            View -> Property
prop_pad v =
  let x = mkViewUpTo v :: Array v a
      xsh = shapeL x
      DG.A _ t = x
      w = I.values t
  in  forAll (choose (0, length xsh)) $ \ k ->
      forAll (vectorOf k ((,) <$> choose (0, 2) <*> choose (0, 2))) $ \ ps ->
      let psh = zipWith (\ (lo, hi) s -> lo + s + hi) ps xsh ++ drop k xsh
          elemAt is = let (os, js) = splitAt k is
                          os' = zipWith (\ i (lo, _) -> i - lo) os ps
                      in  if and (zipWith (\ i s -> i >= 0 && i < s) os' xsh)
                          then at x (os' ++ js) else -1
          t' = I.padT (-1) (map (const (0, 0)) ps) xsh t
          p = pad ps (-1) x
      in  product psh <= 10000 ==>
          shapeL p === psh
          .&&. toList p === map elemAt (indices psh)
          .&&. (I.offset t', I.strides t') === (I.offset t, I.strides t)
          .&&. sameStorage (I.values t') w
               === sameStorage (I.vSlice 0 (I.vLength w) w) w

-- Each operation of a view has the shape opShape gives, and reads at every
-- index of its result the element of the array it applies to at the index
-- opSource gives.  For an Index op the two reads are one expression, so that
-- step checks the shape alone; prop_toList checks index against toList.
prop_viewOps :: forall v a . (I.Vector v, I.VecElem v a, Elem a) =>
                View -> Property
prop_viewOps (View sh ops) =
  let steps = scanl (flip applyOpG) (fromList sh (upTo (product sh))) ops
        :: [Array v a]
      step (x, op, y) =
        let xsh = shapeL x
            iss = indices (shapeL y)
        in  counterexample (show op)
              (shapeL y === opShape xsh op
               .&&. map (at y) iss === map (at x . opSource xsh op) iss)
  in  conjoin (map step (zip3 steps ops (drop 1 steps)))

-- mapA id of a view that reads every element of one part of its vector keeps
-- its strides over a copy of that part, a layout no random view starts from;
-- and mapA id of any view, under further operations, gives what the view gives:
-- its elements, its vector, its sum and normalize.
prop_mapAViews :: forall v a . (I.Vector v, I.VecElem v a, Elem a) =>
                  View -> Property
prop_mapAViews v =
  let x@(DG.A xsh tx) = mkViewUpTo v :: Array v a
      (_, ssx, _) = layoutOf x
      (_, ssm, _) = layoutOf (mapA id x)
      kept = case I.readRangeT xsh tx of
        I.Range _ _ -> ssm === ssx
        _ -> property True
  in  kept .&&. forAll (choose (0, 3) >>= \ n -> genOps n (shapeL x)) (\ ops ->
      let y = foldl (flip applyOpG) x ops
          z = foldl (flip applyOpG) (mapA id x) ops
          l = toList y
      in  toList z === l .&&. I.vToList (toVector z) === l
          .&&. sumA z === sum l .&&. toList (normalize z) === l)

-- prop_toList, prop_compare, prop_reduce and, at Doubles, prop_allSameA at
-- views of 2 to 4 rows of 2 to 17 elements: rows apart at strides 1, 2, -1, -2
-- and 0, and one row at stride 2 broadcast, where the random views, of extents
-- up to 4, have rows of 4 elements at most.
prop_shortRows :: forall v a . ( I.Vector v, I.VecElem v a, I.VecElem v Double
                               , Elem a, Ord (v a) ) =>
                  Bool -> Property
prop_shortRows nan =
  forAll (choose (2, 4)) $ \ d ->
  forAll (choose (2, 17)) $ \ r ->
  forAll (elements
            [ View [d, r + 2] [Slice [(0, d), (1, r)]]
            , View [d, 2 * r + 2] [Stride [1, 2], Slice [(0, d), (0, r)]]
            , View [d, r + 1] [Slice [(0, d), (1, r)], Rev [1]]
            , View [d, 2 * r + 2]
                   [Stride [1, 2], Rev [1], Slice [(0, d), (0, r)]]
            , View [d] [Broadcast [0] [d, r]]
            , View [2 * r] [Stride [2], Broadcast [1] [d, r]] ]) $ \ v ->
  prop_toList @v @a v .&&. prop_compare @v @a v .&&. prop_reduce @v @a v
  .&&. (if nan then prop_allSameA @v v else property True)

-- A call of rotate on an array of shape osh ++ h : t, rotating it k times
-- along dimension length osh.
data RotateCase = RotateCase [Int] Int [Int] Int
  deriving Show

instance Arbitrary RotateCase where
  arbitrary = RotateCase <$> genShape 2 <*> choose (0, 4) <*> genShape 2
                         <*> choose (0, 12)
  shrink (RotateCase osh h t k) =
    [ RotateCase osh' h t k | osh' <- shrinkList shrinkExtent osh ] ++
    [ RotateCase osh h' t k | h' <- shrinkExtent h ] ++
    [ RotateCase osh h t' k | t' <- shrinkList shrinkExtent t ] ++
    [ RotateCase osh h t k' | k' <- shrinkExtent k ]

shrinkExtent :: Int -> [Int]
shrinkExtent = filter (>= 0) . shrink

-- rotate against a list model: the i'th of the k rotations of a subarray
-- is the subarray rotated left by k-1-i rows.  An array whose elements,
-- 1 to n, the type cannot hold, past 255 in Word8, is discarded, as
-- repeated elements could hide a misplaced one.
prop_rotate :: forall v a . (I.Vector v, I.VecElem v a, Elem a, Eq (v a)) =>
               RotateCase -> Property
prop_rotate (RotateCase osh h t k) =
  let m = product t
      n = product (osh ++ h : t)
      xs = map fromIntegral [1 .. n] :: [a]
      rows ys = [ take m (drop (i * m) ys) | i <- [0 .. h - 1] ]
      rotL j rs = let j' = j `mod` max 1 h in drop j' rs ++ take j' rs
      rot ys = concat [ concat (rotL (k - 1 - i) (rows ys))
                      | i <- [0 .. k - 1] ]
      subs = [ take (h * m) (drop (j * h * m) xs)
             | j <- [0 .. product osh - 1] ]
  in  map toInteger xs == [1 .. toInteger n] ==>
      rotate (length osh) k (fromList (osh ++ h : t) xs :: Array v a)
      === fromList (osh ++ k : h : t) (concatMap rot subs)
