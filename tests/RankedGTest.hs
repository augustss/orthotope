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
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}
-- Ranked arrays against Dynamic ones, at the boxed, Storable, Unboxed and
-- list instances of Vector, with Int elements, and Word8 ones at Storable and
-- Unboxed: the random views of the dynamic test modules as Ranked arrays of
-- their ranks, every operation of those views and invalid ones done by Ranked,
-- and the operations whose ranks their types fix on the random views of rank
-- 3, rotate also on those of ranks 1 and 2, and the arrays built from nothing;
-- ravel of outer arrays of other layouts than unravel's, against Ranked's
-- slice, rev and stride; and fromVector's own checks.
module RankedGTest(test) where

import Control.DeepSeq (NFData, force)
import Control.Exception (ErrorCall (..), evaluate, try)
import qualified Data.Array.Internal as I
import qualified Data.Array.Internal.DynamicG as DG
import Data.Array.Internal.DynamicS ()
import Data.Array.Internal.DynamicU ()
import qualified Data.Array.Internal.RankedG as RG
import Data.List (zipWith4, zipWith5)
import Data.Proxy (Proxy (..))
import qualified Data.Vector as V
import qualified Data.Vector.Storable as VS
import qualified Data.Vector.Unboxed as VU
import Data.Word (Word8)
import Foreign.Storable (Storable)
import GHC.TypeLits (KnownNat, SomeNat (..), someNatVal, type (+))
import Test.Framework (Test, testGroup)
import Test.QuickCheck
  ( Arbitrary (..), Gen, Property, checkCoverage, choose, conjoin
  , counterexample, cover, forAll, ioProperty
  , property, suchThat, (.&&.), (===) )
import Views
  ( Elem, Op (..), View (..), adjustAt, applyOpG, failsIn, failsWith, forAllView
  , forAllSliced, genBadOp, genElems, mkViewUpTo, nested, obsD, opName
  , testPropertyN, upTo, viewShape, wrongLengths )

test :: Test
test = testGroup "RankedG" $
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
backend n = testGroup n
  [ testPropertyN "prop_views" (prop_views @v @a)
  , testPropertyN "prop_viewOps" (prop_viewOps @v @a)
  , testPropertyN "prop_badOps" (prop_badOps @v @a)
  , testPropertyN "prop_rank3" (prop_rank3 @v @a)
  , testPropertyN "prop_ravelOuter" (prop_ravelOuter @v @a)
  , testPropertyN "prop_rotate" (prop_rotate @v @a)
  , testPropertyN "prop_arbitrary" (prop_arbitrary @v @a)
  , testPropertyN "prop_fromVector" (prop_fromVector @v @a)
  ]

-- Run the continuation at the rank given, as a type.
withRank :: Int -> (forall n . KnownNat n => Proxy n -> r) -> r
withRank n f = case someNatVal (toInteger n) of
  Just (SomeNat p) -> f p
  Nothing -> error ("withRank: " ++ show n)

-- The Ranked array a Dynamic one is, and the same array at another rank,
-- the rank being only in its type.
toR :: DG.Array v a -> RG.Array n v a
toR (DG.A sh t) = RG.A sh t

retype :: RG.Array n v a -> RG.Array m v a
retype (RG.A sh t) = RG.A sh t

-- The shape and the elements of an array.
obs :: (I.Vector v, I.VecElem v a) => RG.Array n v a -> ([Int], [a])
obs a = (RG.shapeL a, RG.toList a)

-- The two are equal, or fail with the same message.
sameAs :: (NFData b, Eq b, Show b) => b -> b -> Property
sameAs a b = ioProperty $ do
  ra <- try (evaluate (force a))
  rb <- try (evaluate (force b))
  return $ case (ra, rb) of
    (Right a', Right b') -> a' === b'
    (Left (ErrorCall e), Left (ErrorCall e')) -> e === e'
    _ -> counterexample (see ra ++ " /= " ++ see rb) False
  where see = either (\ (ErrorCall e) -> "error " ++ e) show

-- The Ranked array and the Dynamic one have the same shape and elements, or
-- fail with the same message, under the name given.
same :: (I.Vector v, I.VecElem v a, Elem a) =>
        String -> RG.Array n v a -> DG.Array v a -> Property
same name r d = counterexample name (sameAs (obs r) (obsD d))

-- A random view, as a Ranked array of its rank, gives what it does as a Dynamic
-- array or a list: its elements, their reductions and right fold, its order
-- against an array of its elements with at most one of them changed, the
-- results of normalize, mapA, zipWithA, zipWith3A, zipWith4A, zipWith5A,
-- update, reduce, pad, append of the view and itself, append and concatOuter
-- of the view and, on either side, an array of any outer extent up to 4, and
-- reshape to one dimension; and it reads back from its show.  The zips of two
-- to five arrays with the view padded as an argument, update at the index its
-- shape is, and concatOuter of the view and an array of its shape fail as
-- Dynamic's do or, on a scalar, give what they do.
prop_views :: forall v a . ( I.Vector v, I.VecElem v a, Ord (v a), Show (v a)
                           , Elem a ) =>
              View -> Property
prop_views v = forAllView v $ \ (x :: DG.Array v a) ->
  let xsh = DG.shapeL x
      l = DG.toList x
      ps = [ (1, 2) | not (null xsh) ]
      us = [ (map (`quot` 2) xsh, 7) | 0 `notElem` xsh ]
      f3 w0 w1 w2 = w0 - 2 * w1 + 3 * w2
      f4 w0 w1 w2 w3 = f3 w0 w1 w2 - 4 * w3
      f5 w0 w1 w2 w3 w4 = f4 w0 w1 w2 w3 + 5 * w4
  in  withRank (length xsh) $ \ (_ :: Proxy n) ->
      let r = toR x :: RG.Array n v a
          rp = RG.pad ps 0 r
          xp = DG.pad ps 0 x
      in  forAll (choose (0, length l)) $ \ i ->
          forAll (choose (0, 4)) $ \ k ->
          forAll (genElems (-9, 9) (k * product (drop 1 xsh))) $ \ ws ->
          let l' = adjustAt i (+ 1) l
              r' = RG.fromList xsh l' :: RG.Array n v a
              xw = DG.fromList (k : drop 1 xsh) ws
              rw = toR xw :: RG.Array n v a
          in  RG.toList r === l .&&. RG.toVector r === DG.toVector x
              .&&. RG.toList (RG.normalize r) === l
              .&&. RG.sumA r === sum l .&&. RG.productA r === product l
              .&&. RG.anyA (> 0) r === any (> 0) l
              .&&. RG.allA (> 0) r === all (> 0) l
              .&&. (if null l then property True
                    else RG.maximumA r === maximum l
                         .&&. RG.minimumA r === minimum l)
              .&&. RG.allSameA r === DG.allSameA x .&&. RG.foldrA (:) [] r === l
              .&&. (r == r') === (l == l') .&&. compare r r' === compare l l'
              .&&. RG.toList (RG.mapA (* 2) r) === map (* 2) l
              .&&. RG.toList (RG.zipWithA (-) r r') === zipWith (-) l l'
              .&&. RG.toList (RG.zipWith3A f3 r r' r) === zipWith3 f3 l l' l
              .&&. RG.toList (RG.zipWith4A f4 r r' r' r)
                   === zipWith4 f4 l l' l' l
              .&&. RG.toList (RG.zipWith5A f5 r r' r' r r')
                   === zipWith5 f5 l l' l' l l'
              .&&. obs (RG.update r us) === obsD (DG.update x us)
              .&&. RG.unScalar (RG.reduce (+) 0 r) === sum l
              .&&. obs rp === obsD xp
              .&&. (if null xsh then property True
                    else obs (RG.append r r) === obsD (DG.append x x)
                         .&&. obs (RG.append r rw) === obsD (DG.append x xw)
                         .&&. obs (RG.append rw r) === obsD (DG.append xw x)
                         .&&. obs (RG.concatOuter [rw, r, rw])
                              === obsD (DG.concatOuter [xw, x, xw]))
              .&&. obs (RG.reshape @1 @n [length l] r)
                   === obsD (DG.reshape [length l] x)
              .&&. read (show r) === r
              .&&. sameAs (obs (RG.zipWithA (-) r rp))
                          (obsD (DG.zipWithA (-) x xp))
              .&&. sameAs (obs (RG.zipWith3A f3 r r rp))
                          (obsD (DG.zipWith3A f3 x x xp))
              .&&. sameAs (obs (RG.zipWith4A f4 r r r rp))
                          (obsD (DG.zipWith4A f4 x x x xp))
              .&&. sameAs (obs (RG.zipWith5A f5 r r r r rp))
                          (obsD (DG.zipWith5A f5 x x x x xp))
              .&&. sameAs (obs (RG.concatOuter [r, r', r]))
                          (obsD (DG.concatOuter [x, DG.fromList xsh l', x]))
              .&&. sameAs (obs (RG.update r [(xsh, 7)]))
                          (obsD (DG.update x [(xsh, 7)]))

-- The Ranked operation of an Op, from an array of rank n to one of rank n'.
applyOpR :: forall n n' v a . ( KnownNat n, KnownNat n', I.Vector v
                              , I.VecElem v a ) =>
            Op -> RG.Array n v a -> RG.Array n' v a
applyOpR (Transpose is) = \ a -> retype (RG.transpose is a)
applyOpR (Rev rs) = \ a -> retype (RG.rev rs a)
applyOpR (Slice sl) = \ a -> retype (RG.slice sl a)
applyOpR (Stride ts) = \ a -> retype (RG.stride ts a)
applyOpR (Window ws) = \ a -> RG.window ws a
applyOpR (Index i) = \ a -> RG.index (retype a :: RG.Array (1 + n') v a) i
applyOpR (Broadcast ds sh) = \ a -> RG.broadcast ds sh a
applyOpR op@Raw{} = \ (RG.A sh t) -> toR (applyOpG op (DG.A sh t))

-- Each operation of a random view, done by Ranked at the ranks of its
-- argument and of its result, gives what Dynamic's does.
prop_viewOps :: forall v a . (I.Vector v, I.VecElem v a, Elem a) =>
                View -> Property
prop_viewOps (View sh ops) =
  let steps = scanl (flip applyOpG) (DG.fromList sh (upTo (product sh))) ops
        :: [DG.Array v a]
      step (x, op, y) =
        withRank (DG.rank x) $ \ (_ :: Proxy n) ->
        withRank (DG.rank y) $ \ (_ :: Proxy n') ->
        counterexample (show op) (obs (applyOpR @n @n' op (toR x)) === obsD y)
  in  conjoin (map step (zip3 steps ops (drop 1 steps)))

-- The rank of the result of an operation on an array of rank n, as the
-- type of the Ranked operation fixes it, but for index of a scalar, which
-- no type allows.
opRank :: Int -> Op -> Maybe Int
opRank n (Window ws) = Just (n + length ws)
opRank n (Index _) = if n > 0 then Just (n - 1) else Nothing
opRank _ (Broadcast _ sh) = Just (length sh)
opRank _ (Raw sh _ _ _ _) = Just (length sh)
opRank n _ = Just n

-- An operation invalid on a random view, done by Ranked at the rank of the
-- view and the rank opRank gives, fails as Dynamic's does, and as soon as
-- its result is evaluated.
prop_badOps :: forall v a . (I.Vector v, I.VecElem v a, Elem a) =>
               View -> Property
prop_badOps v =
  let x = mkViewUpTo v :: DG.Array v a
  in  forAll (genBadOp (DG.shapeL x)) $ \ op ->
      case opRank (DG.rank x) op of
        Nothing -> property True
        Just r ->
          withRank (DG.rank x) $ \ (_ :: Proxy n) ->
          withRank r $ \ (_ :: Proxy n') ->
          let y = applyOpR @n @n' op (toR x)
              -- The failure is checked first, as an array returned in its place
              -- could have too many elements to compare.
          in  failsIn (opName op) y .&&. sameAs (obs y) (obsD (applyOpG op x))

-- The rank of a view.
rankOf :: View -> Int
rankOf v = length (viewShape v)

-- rotate, rerank, rerank2, unravel, ravel, stretch and stretchOuter,
-- whose types fix the ranks they take, give what Dynamic's do on the
-- random views of rank 3, or fail as they do: rotate for any dimension
-- and a number of rotations from -2 up, stretch and stretchOuter to
-- an outer extent from 0 up.  constant, generate, iota and iterateN,
-- at that extent, give what Dynamic's do too.  Over an empty outer
-- dimension, rerank and rerank2 of a function that returns scalars give
-- the empty array, where Dynamic's, which cannot know the shape of the
-- function's results, fail.
prop_rank3 :: forall v a . (I.Vector v, I.VecElem v a, Elem a) => Property
prop_rank3 =
  forAll (arbitrary `suchThat` ((== 3) . rankOf)) $ \ v ->
  forAllView v $ \ (x :: DG.Array v a) ->
  forAll (choose (-2, 9)) $ \ k ->
  let r = toR x :: RG.Array 3 v a
      xsh = DG.shapeL x
      e = max 0 k  -- an extent
      ur = RG.unravel r :: RG.Array 1 V.Vector (RG.Array 2 v a)
      ud = DG.unravel x :: DG.Array V.Vector (DG.Array v a)
      rot :: Int -> RG.Array 4 v a -> Property
      rot d a = same ("rotate " ++ show d) a (DG.rotate d k x)
      -- Over the first n dimensions, of a function that returns scalars.
      scalars n rd dd = let osh = take n (DG.shapeL x)
                        in  if product osh == 0 then rd === (osh, [])
                            else sameAs rd dd
  in  rot 0 (RG.rotate @0 @3 k r) .&&. rot 1 (RG.rotate @1 @2 k r)
      .&&. rot 2 (RG.rotate @2 @1 k r)
      .&&. same "rerank 1" (RG.rerank @1 (\ y -> RG.transpose [1,0] y) r)
                (DG.rerank 1 (\ y -> DG.transpose [1,0] y) x)
      .&&. counterexample "rerank 2"
             (scalars 2 (obs (RG.rerank @2 (\ y -> RG.reduce (+) 0 y) r))
                        (obsD (DG.rerank 2 (\ y -> DG.reduce (+) 0 y) x)))
      .&&. same "rerank2 2" (RG.rerank2 @2 (\ y z -> RG.zipWithA (+) y z) r r)
                (DG.rerank2 2 (\ y z -> DG.zipWithA (+) y z) x x)
      .&&. counterexample "rerank2 3"
             (scalars 3 (obs (RG.rerank2 @3 (\ y z -> RG.zipWithA (+) y z) r r))
                        (obsD (DG.rerank2 3 (\ y z -> DG.zipWithA (+) y z)
                                          x x)))
      .&&. counterexample "unravel"
             (sameAs (nested (map obs (RG.toList ur)))
                     (nested (map obsD (DG.toList ud))))
      .&&. same "ravel" (RG.ravel ur) (DG.ravel ud)
      .&&. same "stretch" (RG.stretch (e : xsh) (RG.reshape @4 @3 (1 : xsh) r))
                (DG.stretch (e : xsh) (DG.reshape (1 : xsh) x))
      .&&. same "stretchOuter"
                (RG.stretchOuter e (RG.reshape @4 @3 (1 : xsh) r))
                (DG.stretchOuter e (DG.reshape (1 : xsh) x))
      .&&. same "constant" (RG.constant [e, 3] 7 :: RG.Array 2 v a)
                (DG.constant [e, 3] 7)
      .&&. same "generate" (RG.generate [2, e] (fromIntegral . sum)
                              :: RG.Array 2 v a)
                (DG.generate [2, e] (fromIntegral . sum))
      .&&. same "iota" (RG.iota e :: RG.Array 1 v a) (DG.iota e)
      .&&. same "iterateN" (RG.iterateN e (+ 1) 0 :: RG.Array 1 v a)
                (DG.iterateN e (+ 1) 0)

-- As DynamicGTest's prop_ravelOuter, with inner arrays of rank 1 and 2.
prop_ravelOuter :: forall v a . (I.Vector v, I.VecElem v a, Elem a) =>
                   Property
prop_ravelOuter =
  forAll (choose (4, 6)) $ \ s ->
  ravelOuter @1 @v @a [s, 2] .&&. ravelOuter @1 @v @a [s, 0]
  .&&. ravelOuter @2 @v @a [s, 2, 3] .&&. ravelOuter @2 @v @a [s, 3, 0]

-- ravel of the array's unravel sliced from 1 to short of its end, reversed and
-- strided by 2, each against the array sliced, reversed and strided, under the
-- name of the operation.
ravelOuter :: forall n v a . ( KnownNat n, KnownNat (1 + n), I.Vector v
                             , I.VecElem v a, Elem a ) =>
              [Int] -> Property
ravelOuter [] = error "ravelOuter: rank 0"
ravelOuter sh@(s : _) =
  let r = RG.fromList sh (upTo (product sh)) :: RG.Array (1 + n) v a
      u = RG.unravel r :: RG.Array 1 V.Vector (RG.Array n v a)
      outer name f g = counterexample (name ++ " " ++ show sh)
                                      (obs (RG.ravel (f u)) === obs (g r))
  in  outer "slice" (RG.slice [(1, s - 2)]) (RG.slice [(1, s - 2)])
      .&&. outer "rev" (RG.rev [0]) (RG.rev [0])
      .&&. outer "stride" (RG.stride [2]) (RG.stride [2])

-- rotate gives what Dynamic's does, or fails as it does, on the random
-- views of ranks 1 and 2, for any dimension and a number of rotations from
-- -2 up.
prop_rotate :: forall v a . (I.Vector v, I.VecElem v a, Elem a) => Property
prop_rotate =
  forAll (arbitrary `suchThat` ((`elem` [1, 2]) . rankOf)) $ \ v ->
  forAllView v $ \ (x :: DG.Array v a) ->
  forAll (choose (-2, 9)) $ \ k ->
  let rot :: Int -> RG.Array m v a -> Property
      rot d a = same ("rotate " ++ show d) a (DG.rotate d k x)
  in  if DG.rank x == 1 then rot 0 (RG.rotate @0 @1 k (toR x :: RG.Array 1 v a))
      else rot 0 (RG.rotate @0 @2 k (toR x :: RG.Array 2 v a))
           .&&. rot 1 (RG.rotate @1 @1 k (toR x :: RG.Array 2 v a))

-- The Arbitrary instance's arrays of rank 2 hold as many elements as their
-- shapes say, and some of them are empty.
prop_arbitrary :: forall v a . (I.Vector v, I.VecElem v a, Elem a) => Property
prop_arbitrary = checkCoverage $
  forAll (arbitrary :: Gen (RG.Array 2 v a)) $ \ x ->
  cover 2 (null (RG.toList x)) "empty" $
    length (RG.toList x) === product (RG.shapeL x)

-- fromVector makes an array of the elements of a vector, here a slice of a
-- longer one, which force copies out, and fails on a vector of another length,
-- a shape of another rank and a bad shape, its own checks.  No other property
-- here runs force, which DynamicGTest runs in prop_copy at every backend and so
-- leaves out of its prop_fromVector.
prop_fromVector :: forall v a . (I.Vector v, I.VecElem v a, Elem a) =>
                   Property
prop_fromVector =
  forAllSliced $ \ sh xs vec ->
  withRank (length sh) $ \ (_ :: Proxy n) ->
  let r = RG.fromVector sh vec :: RG.Array n v a
      fails msg sh' v' = failsWith ("fromVector: " ++ msg)
                                   (RG.fromVector sh' v' :: RG.Array n v a)
      wrongSize ys = fails ("size mismatch " ++ show (sh, length ys))
                           sh (I.vFromList ys)
  in  obs r === (sh, xs) .&&. obs (RG.force r) === (sh, xs)
      .&&. conjoin (map wrongSize (wrongLengths xs))
      .&&. fails ("rank mismatch " ++ show (1 : sh, length sh)) (1 : sh) vec
      .&&. fails ("bad shape " ++ show (-1 : sh)) (-1 : sh) vec
