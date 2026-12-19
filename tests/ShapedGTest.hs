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
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
-- Shaped arrays against Dynamic ones, at the boxed, Storable, Unboxed and
-- list instances of Vector, with Int elements, and Word8 ones at Storable and
-- Unboxed: the random views of the dynamic test modules as Shaped arrays of
-- their shapes, and Shaped operations, with their arguments fixed in the types,
-- on arrays of one shape in several layouts; and fromVector's own check.  No
-- property checks the Arbitrary instance, whose arrays hold the size their type
-- gives by construction.
module ShapedGTest(test) where

import qualified Data.Array.Internal as I
import qualified Data.Array.Internal.DynamicG as DG
import Data.Array.Internal.DynamicS ()
import Data.Array.Internal.DynamicU ()
import Data.Array.Internal.Shape (withShapeP)
import qualified Data.Array.Internal.ShapedG as SG
import Data.List (zipWith4, zipWith5)
import Data.Proxy (Proxy (..))
import qualified Data.Vector as V
import qualified Data.Vector.Storable as VS
import qualified Data.Vector.Unboxed as VU
import Data.Word (Word8)
import Foreign.Storable (Storable)
import Test.Framework (Test, testGroup)
import Test.Framework.Providers.QuickCheck2 (testProperty)
import Test.QuickCheck
  (Property, choose, conjoin, counterexample, forAll, once, (.&&.), (===))
import Views
  (Elem, View, adjustAt, failsWith, forAllSliced, forAllView, nested, obsD,
   testPropertyN, upTo, wrongLengths)

test :: Test
test = testGroup "ShapedG" $
  backends @Int ++ [testGroup "Word8" (unboxedBackends @Word8)]

-- The properties at each instance of Vector, with elements of an Elem type.
backends :: forall a . (Elem a, Storable a, VU.Unbox a) => [Test]
backends =
  [backend @V.Vector @a "boxed"] ++ unboxedBackends @a
  ++ [backend @[] @a "list"]

-- The properties at the Storable and Unboxed instances, whose code depends
-- on the element type: the boxed and list instances access the elements only
-- through their classes' methods, which the Int elements exercise as well.
unboxedBackends :: forall a . (Elem a, Storable a, VU.Unbox a) => [Test]
unboxedBackends =
  [ backend @VS.Vector @a "Storable"
  , backend @VU.Vector @a "Unboxed"
  ]

backend :: forall v a . ( I.Vector v, I.VecElem v a, Ord (v a), Show (v a)
                        , Elem a ) =>
           String -> Test
backend n = testGroup n $
  testPropertyN "prop_views" (prop_views @v @a)
  : testPropertyN "prop_fromVector" (prop_fromVector @v @a)
  : [ testProperty on (prop_op f g) | (on, f, g) <- ops @v @a ]

-- A random view, as a Shaped array of its shape, gives what it does as a
-- Dynamic array or a list: its elements, their reductions but maximumA and
-- minimumA, which want a shape known not to be empty, their right fold, its
-- order against an array of its elements with at most one of them changed, and
-- the results of normalize, mapA, zipWithA, zipWith3A, zipWith4A, zipWith5A,
-- update and reduce; and it reads back from its show.
prop_views :: forall v a . ( I.Vector v, I.VecElem v a, Ord (v a), Show (v a)
                           , Elem a ) =>
              View -> Property
prop_views v = forAllView v $ \ (x@(DG.A xsh t) :: DG.Array v a) ->
  withShapeP xsh $ \ (_ :: Proxy sh) ->
    let s = SG.A t :: SG.Array sh v a
        l = DG.toList x
    in  forAll (choose (0, length l)) $ \ i ->
        let l' = adjustAt i (+ 1) l
            s' = SG.fromList l' :: SG.Array sh v a
            us = [ (map (`quot` 2) xsh, 7) | 0 `notElem` xsh ]
        in  SG.toList s === l .&&. SG.toVector s === DG.toVector x
            .&&. SG.toList (SG.normalize s) === l
            .&&. SG.sumA s === sum l .&&. SG.productA s === product l
            .&&. SG.anyA (> 0) s === any (> 0) l
            .&&. SG.allA (> 0) s === all (> 0) l
            .&&. SG.allSameA s === DG.allSameA x .&&. SG.foldrA (:) [] s === l
            .&&. (s == s') === (l == l') .&&. compare s s' === compare l l'
            .&&. SG.toList (SG.mapA (* 2) s) === map (* 2) l
            .&&. SG.toList (SG.zipWithA (-) s s') === zipWith (-) l l'
            .&&. SG.toList (SG.zipWith3A f3 s s' s) === zipWith3 f3 l l' l
            .&&. SG.toList (SG.zipWith4A f4 s s' s' s)
                 === zipWith4 f4 l l' l' l
            .&&. SG.toList (SG.zipWith5A f5 s s' s' s s')
                 === zipWith5 f5 l l' l' l l'
            .&&. obs (SG.update s us) === obsD (DG.update x us)
            .&&. SG.unScalar (SG.reduce (+) 0 s) === sum l
            .&&. read (show s) === s

-- The Shaped operation gives what the Dynamic one does on each source, once,
-- over distinct elements, where any element out of place shows: the operations
-- branch on no element, and random repeated ones could hide one.
prop_op :: forall v a . (I.Vector v, I.VecElem v a, Elem a) =>
           (SG.Array '[2,3,4] v a -> ([Int], [a]))
        -> (DG.Array v a -> ([Int], [a]))
        -> Property
prop_op f g = once $
  conjoin [ counterexample n (f s === g (toD s)) | (n, s) <- sources (upTo 60) ]

-- The Dynamic array a Shaped one is.
toD :: forall sh v a . SG.Shape sh => SG.Array sh v a -> DG.Array v a
toD a@(SG.A t) = DG.A (SG.shapeL a) t

-- The shape and the elements of an array.
obs :: (I.Vector v, I.VecElem v a, SG.Shape sh) =>
       SG.Array sh v a -> ([Int], [a])
obs a = (SG.shapeL a, SG.toList a)

-- The functions of three, four and five elements that the zips apply, each
-- argument weighted apart, so that arguments out of place show.
f3 :: Num a => a -> a -> a -> a
f3 w0 w1 w2 = w0 - 2 * w1 + 3 * w2

f4 :: Num a => a -> a -> a -> a -> a
f4 w0 w1 w2 w3 = f3 w0 w1 w2 - 4 * w3

f5 :: Num a => a -> a -> a -> a -> a -> a
f5 w0 w1 w2 w3 w4 = f4 w0 w1 w2 w3 + 5 * w4

-- Arrays of shape [2,3,4] over the elements, fresh and as views of other
-- arrays: transposed, reversed, sliced, strided and broadcast.
sources :: forall v a . (I.Vector v, I.VecElem v a) =>
           [a] -> [(String, SG.Array '[2,3,4] v a)]
sources xs =
  [ ("fresh", SG.fromList (take 24 xs))
  , ("transposed", SG.transpose @'[1,0,2] (SG.fromList @'[3,2,4] (take 24 xs)))
  , ("reversed", SG.rev @'[0,2] (SG.fromList (take 24 xs)))
  , ("sliced", SG.slice @'[ '(1,2), '(1,3), '(0,4) ]
                 (SG.fromList @'[3,4,5] (take 60 xs)))
  , ("strided", SG.stride @'[1,2] (SG.fromList @'[2,5,4] (take 40 xs)))
  , ("broadcast", SG.broadcast @'[0,2] @'[2,3,4]
                    (SG.fromList @'[2,4] (take 8 xs)))
  ]

-- The Shaped operations on an array of shape [2,3,4] and their Dynamic
-- counterparts, alone and composed, and the Shaped arrays built from
-- nothing, which ignore the source.
ops :: forall v a . (I.Vector v, I.VecElem v a, Elem a) =>
       [(String, SG.Array '[2,3,4] v a -> ([Int], [a]),
         DG.Array v a -> ([Int], [a]))]
ops =
  [ ( "transpose [2,0,1]"
    , \ a -> obs (SG.transpose @'[2,0,1] a)
    , \ x -> obsD (DG.transpose [2,0,1] x) )
  , ( "transpose [1,0]"
    , \ a -> obs (SG.transpose @'[1,0] a)
    , \ x -> obsD (DG.transpose [1,0] x) )
  , ("rev [1]", \ a -> obs (SG.rev @'[1] a), \ x -> obsD (DG.rev [1] x))
  , ("rev [0,2]", \ a -> obs (SG.rev @'[0,2] a), \ x -> obsD (DG.rev [0,2] x))
  , ( "slice [(1,1),(0,2)]"
    , \ a -> obs (SG.slice @'[ '(1,1), '(0,2) ] a)
    , \ x -> obsD (DG.slice [(1,1),(0,2)] x) )
  , ( "stride [2,2,3]"
    , \ a -> obs (SG.stride @'[2,2,3] a)
    , \ x -> obsD (DG.stride [2,2,3] x) )
  , ( "window [2,2]"
    , \ a -> obs (SG.window @'[2,2] a)
    , \ x -> obsD (DG.window [2,2] x) )
  , ( "rotate 0 3"
    , \ a -> obs (SG.rotate @0 @3 a)
    , \ x -> obsD (DG.rotate 0 3 x) )
  , ( "rotate 1 0"
    , \ a -> obs (SG.rotate @1 @0 a)
    , \ x -> obsD (DG.rotate 1 0 x) )
  , ( "rotate 2 5"
    , \ a -> obs (SG.rotate @2 @5 a)
    , \ x -> obsD (DG.rotate 2 5 x) )
  , ("index 1", \ a -> obs (SG.index a 1), \ x -> obsD (DG.index x 1))
  , ( "broadcast [0,2,3] [2,5,3,4]"
    , \ a -> obs (SG.broadcast @'[0,2,3] @'[2,5,3,4] a)
    , \ x -> obsD (DG.broadcast [0,2,3] [2,5,3,4] x) )
  , ( "reshape [6,4]"
    , \ a -> obs (SG.reshape @'[6,4] a)
    , \ x -> obsD (DG.reshape [6,4] x) )
  , ( "reshape [4,3,2]"
    , \ a -> obs (SG.reshape @'[4,3,2] a)
    , \ x -> obsD (DG.reshape [4,3,2] x) )
  , ( "reshape [24]"
    , \ a -> obs (SG.reshape @'[24] a)
    , \ x -> obsD (DG.reshape [24] x) )
  , ( "stretch [2,5,3,4] of reshape [2,1,3,4]"
    , \ a -> obs (SG.stretch @'[2,5,3,4] (SG.reshape @'[2,1,3,4] a))
    , \ x -> obsD (DG.stretch [2,5,3,4] (DG.reshape [2,1,3,4] x)) )
  , ( "stretchOuter 3 of reshape [1,2,3,4]"
    , \ a -> obs (SG.stretchOuter @3 (SG.reshape @'[1,2,3,4] a))
    , \ x -> obsD (DG.stretchOuter 3 (DG.reshape [1,2,3,4] x)) )
  , ( "pad [(1,2),(0,1)]"
    , \ a -> obs (SG.pad @'[ '(1,2), '(0,1) ] 0 a)
    , \ x -> obsD (DG.pad [(1,2),(0,1)] 0 x) )
  , ( "zipWith3A with rev [0] and rev [2]"
    , \ a -> obs (SG.zipWith3A f3 a (SG.rev @'[0] a) (SG.rev @'[2] a))
    , \ x -> obsD (DG.zipWith3A f3 x (DG.rev [0] x) (DG.rev [2] x)) )
  , ( "zipWith4A with rev [0], rev [1] and rev [2]"
    , \ a -> obs (SG.zipWith4A f4 a (SG.rev @'[0] a) (SG.rev @'[1] a)
                    (SG.rev @'[2] a))
    , \ x -> obsD (DG.zipWith4A f4 x (DG.rev [0] x) (DG.rev [1] x)
                     (DG.rev [2] x)) )
  , ( "zipWith5A with rev [0], rev [1], rev [2] and itself"
    , \ a -> obs (SG.zipWith5A f5 a (SG.rev @'[0] a) (SG.rev @'[1] a)
                    (SG.rev @'[2] a) a)
    , \ x -> obsD (DG.zipWith5A f5 x (DG.rev [0] x) (DG.rev [1] x)
                     (DG.rev [2] x) x) )
  , ( "update [([1,2,3],7),([0,1,0],5),([1,2,3],6)]"
    , \ a -> obs (SG.update a us)
    , \ x -> obsD (DG.update x us) )
  , ("append", \ a -> obs (SG.append a a), \ x -> obsD (DG.append x x))
  , ( "append of [1,3,4], itself and [0,3,4]"
    , \ a -> obs (SG.append (SG.append s1 a) s0)
    , \ x -> obsD (DG.append (DG.append d1 x) d0) )
  , ( "append of [0,3,4], itself and [1,3,4]"
    , \ a -> obs (SG.append (SG.append s0 a) s1)
    , \ x -> obsD (DG.append (DG.append d0 x) d1) )
  , ( "concatOuter of itself, rev [1] and itself"
    , \ a -> obs (SG.concatOuter @6 [a, SG.rev @'[1] a, a])
    , \ x -> obsD (DG.concatOuter [x, DG.rev [1] x, x]) )
  , ( "unravel"
    , \ a -> nested (map obs (SG.toList (uS a)))
    , \ x -> nested (map obsD (DG.toList (uD x))) )
  , ( "ravel of unravel"
    , \ a -> obs (SG.ravel (uS a))
    , \ x -> obsD (DG.ravel (uD x)) )
  -- Outer arrays of other layouts than unravel's, at stride -1, at stride 1
  -- from offset 1 to short of its end and at stride 2, and of none, and inner
  -- arrays of none.
  , ( "ravel of rev [0] of unravel"
    , \ a -> obs (SG.ravel (SG.rev @'[0] (uS a)))
    , \ x -> obsD (DG.rev [0] x) )
  , ( "ravel of rev [0] of unravel of reshape [4,6]"
    , \ a -> obs (SG.ravel (SG.rev @'[0] (u46 a)))
    , \ x -> obsD (DG.rev [0] (DG.reshape [4,6] x)) )
  , ( "ravel of slice [(1,2)] of unravel of reshape [4,6]"
    , \ a -> obs (SG.ravel (SG.slice @'[ '(1,2) ] (u46 a)))
    , \ x -> obsD (DG.slice [(1,2)] (DG.reshape [4,6] x)) )
  , ( "ravel of stride [2] of unravel of reshape [4,3,2]"
    , \ a -> obs (SG.ravel (SG.stride @'[2] (u432 a)))
    , \ x -> obsD (DG.stride [2] (DG.reshape [4,3,2] x)) )
  , ( "ravel of unravel of [0,3]"
    , const (obs (SG.ravel u03))
    , const (obsD (DG.fromList [0,3] [] :: DG.Array v a)) )
  , ( "ravel of rev [0] of unravel of [3,0]"
    , const (obs (SG.ravel (SG.rev @'[0] u30)))
    , const (obsD (DG.fromList [3,0] [] :: DG.Array v a)) )
  , ( "rerank 1 (transpose [1,0])"
    , \ a -> obs (SG.rerank @1 (\ r -> SG.transpose @'[1,0] r) a)
    , \ x -> obsD (DG.rerank 1 (\ r -> DG.transpose [1,0] r) x) )
  , ( "rerank2 2 (zipWithA (+))"
    , \ a -> obs (SG.rerank2 @2 (\ p q -> SG.zipWithA (+) p q) a a)
    , \ x -> obsD (DG.rerank2 2 (\ p q -> DG.zipWithA (+) p q) x x) )
  , ( "rev [1] of transpose [2,0,1] of broadcast [0,2,3] [2,5,3,4]"
    , \ a -> obs (SG.rev @'[1] (SG.transpose @'[2,0,1]
                                  (SG.broadcast @'[0,2,3] @'[2,5,3,4] a)))
    , \ x -> obsD (DG.rev [1] (DG.transpose [2,0,1]
                                 (DG.broadcast [0,2,3] [2,5,3,4] x))) )
  , ( "window [2] of stride [1,2,3] of rev [2]"
    , \ a -> obs (SG.window @'[2] (SG.stride @'[1,2,3] (SG.rev @'[2] a)))
    , \ x -> obsD (DG.window [2] (DG.stride [1,2,3] (DG.rev [2] x))) )
  , ( "slice [(0,2),(1,2)] of transpose [1,2,0] of index 1 of reshape [2,1,3,4]"
    , \ a -> obs (SG.slice @'[ '(0,2), '(1,2) ]
                    (SG.transpose @'[1,2,0]
                       (SG.index (SG.reshape @'[2,1,3,4] a) 1)))
    , \ x -> obsD (DG.slice [(0,2),(1,2)]
                     (DG.transpose [1,2,0]
                        (DG.index (DG.reshape [2,1,3,4] x) 1))) )
  , ( "constant [2,3] 7"
    , const (obs (SG.constant @'[2,3] 7 :: SG.Array '[2,3] v a))
    , const (obsD (DG.constant [2,3] 7 :: DG.Array v a)) )
  , ( "generate [2,3] sum"
    , const (obs (SG.generate @'[2,3] (fromIntegral . sum)
                    :: SG.Array '[2,3] v a))
    , const (obsD (DG.generate [2,3] (fromIntegral . sum) :: DG.Array v a)) )
  , ( "iota 5", const (obs (SG.iota @5 :: SG.Array '[5] v a))
    , const (obsD (DG.iota 5 :: DG.Array v a)) )
  , ( "iterateN 5 (+ 1) 0"
    , const (obs (SG.iterateN @5 (+ 1) 0 :: SG.Array '[5] v a))
    , const (obsD (DG.iterateN 5 (+ 1) 0 :: DG.Array v a)) )
  ]
  where uS a = SG.unravel a :: SG.Array '[2] V.Vector (SG.Array '[3,4] v a)
        uD x = DG.unravel x :: DG.Array V.Vector (DG.Array v a)
        u46 a = SG.unravel (SG.reshape @'[4,6] a)
                  :: SG.Array '[4] V.Vector (SG.Array '[6] v a)
        u432 a = SG.unravel (SG.reshape @'[4,3,2] a)
                   :: SG.Array '[4] V.Vector (SG.Array '[3,2] v a)
        us = [([1,2,3], 7), ([0,1,0], 5), ([1,2,3], 6)]
        -- Arrays of other outer extents for append, at its arms for an empty
        -- array on either side and its concatenation.
        s1 = SG.fromList (upTo 12) :: SG.Array '[1,3,4] v a
        s0 = SG.fromList [] :: SG.Array '[0,3,4] v a
        d1 = DG.fromList [1,3,4] (upTo 12) :: DG.Array v a
        d0 = DG.fromList [0,3,4] [] :: DG.Array v a
        -- Outer and inner arrays of no elements for ravel.
        u03 = SG.unravel (SG.fromList [] :: SG.Array '[0,3] v a)
                :: SG.Array '[0] V.Vector (SG.Array '[3] v a)
        u30 = SG.unravel (SG.fromList [] :: SG.Array '[3,0] v a)
                :: SG.Array '[3] V.Vector (SG.Array '[0] v a)

-- fromVector makes an array of the elements of a vector, here a slice of a
-- longer one, which force copies out, and fails on a vector of another length,
-- its own check.  No other property here runs force, which DynamicGTest runs in
-- prop_copy at every backend and so leaves out of its prop_fromVector.
prop_fromVector :: forall v a . (I.Vector v, I.VecElem v a, Elem a) =>
                   Property
prop_fromVector =
  forAllSliced $ \ sh xs vec ->
  withShapeP sh $ \ (_ :: Proxy sh) ->
  let s = SG.fromVector vec :: SG.Array sh v a
      wrongSize ys =
        failsWith ("fromVector: size mismatch " ++ show (sh, length ys))
                  (SG.fromVector (I.vFromList ys) :: SG.Array sh v a)
  in  obs s === (sh, xs) .&&. obs (SG.force s) === (sh, xs)
      .&&. conjoin (map wrongSize (wrongLengths xs))
