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

{-# OPTIONS_GHC -Wno-incomplete-uni-patterns #-}

{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveDataTypeable #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE ExplicitNamespaces #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE RoleAnnotations #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}
-- | Arrays of dynamic size, but static rank.  The arrays are polymorphic in the underlying
-- linear data structure used to store the actual values.
module Data.Array.Internal.RankedG(
  Array(..), Vector, ShapeL, VecElem,
  size, shapeL, rank,
  toList, fromList, toVector, fromVector,
  normalize, force,
  scalar, unScalar, constant,
  reshape, stretch, stretchOuter, transpose,
  index, pad,
  mapA, zipWithA, zipWith3A, zipWith4A, zipWith5A,
  append, concatOuter,
  ravel, unravel,
  window, stride, rotate,
  slice, rerank, rerank2, rev,
  reduce, foldrA, traverseA,
  allSameA,
  sumA, productA, maximumA, minimumA,
  anyA, allA,
  broadcast,
  update,
  generate, iterateN, iota,
  ) where
import Control.Monad(replicateM)
import Control.DeepSeq hiding (force)
import Data.Data(Data)
import Data.List(sort)
import GHC.Generics(Generic)
import GHC.Stack
import GHC.TypeLits(Nat, type (+), KnownNat, type (<=))
import Test.QuickCheck hiding (generate)
import Text.PrettyPrint.HughesPJClass hiding ((<>))

import Data.Array.Internal
import qualified Data.Array.Internal.DynamicG as DG
import Data.Array.Internal.Shape(natT)

-- | Arrays stored in a /v/ with values of type /a/.
type role Array nominal representational nominal
data Array (n :: Nat) v a = A !ShapeL !(T v a)
  deriving (Generic, Data)

instance (Vector v, Show a, VecElem v a) => Show (Array n v a) where
  showsPrec p a@(A s _) = showParen (p > 10) $
    showString "fromList " . showsPrec 11 s . showString " " . showsPrec 11 (toList a)
  {-# INLINABLE showsPrec #-}

instance (KnownNat n, Vector v, Read a, VecElem v a) => Read (Array n v a) where
  readsPrec p = readParen (p > 10) $ \ r1 ->
    [(fromList s xs, r4)
    | ("fromList", r2) <- lex r1, (s, r3) <- readsPrec 11 r2
    , (xs, r4) <- readsPrec 11 r3, length s == natT @n, not (badShape s)
    , product s == length xs]

instance (Vector v, Eq a, VecElem v a, Eq (v a)) => Eq (Array n v a) where
  (A s v) == (A s' v') = equalT s s' v v'
  {-# INLINE (==) #-}

instance (Vector v, Ord a, Ord (v a), VecElem v a) => Ord (Array n v a) where
  (A s v) `compare` (A s' v') = compare s s' <> compareT s v v'
  {-# INLINE compare #-}

instance (Vector v, Pretty a, VecElem v a) => Pretty (Array n v a) where
  pPrintPrec l p (A sh t) = ppT l p sh t

-- | rnf evaluates the array's fields, the vector by the vector's own rnf: at
-- Data.Vector every element, those outside the view included, where the boxed
-- modules' rnf evaluates the elements of the view alone.
instance (NFData (v a)) => NFData (Array n v a) where
  rnf (A sh v) = rnf sh `seq` rnf v
  {-# INLINE rnf #-}

-- | The number of elements in the array.
{-# INLINE size #-}
size :: Array n v a -> Int
size = product . shapeL

-- | The shape of an array, i.e., a list of the sizes of its dimensions.
-- In the linearization of the array the outermost (i.e. first list element)
-- varies most slowly.
-- O(1) time.
{-# INLINE shapeL #-}
shapeL :: Array n v a -> ShapeL
shapeL (A s _) = s

-- | The rank of an array, i.e., the number of dimensions it has.
-- O(1) time.
{-# INLINE rank #-}
rank :: forall n v a . (KnownNat n) => Array n v a -> Int
rank (A _ _) = natT @n

-- | Index into an array.  Fails if the index is out of bounds.
-- O(1) time.
{-# INLINE index #-}
index :: forall n v a . HasCallStack => Array (1+n) v a -> Int -> Array n v a
index (A (s:ss) t) i | i < 0 || i >= s =
                         error $ "index: out of bounds " ++ show (i, s:ss)
                     | otherwise = A ss $ indexT t i
index (A [] _) _ = error "index: violated contract: rank 0"

-- | Convert to a list with the elements in the linearization order.
-- O(n) time.
{-# INLINE toList #-}
toList :: forall n v a . (Vector v, VecElem v a) => Array n v a -> [a]
toList (A sh t) = toListT sh t

-- | Convert to a vector with the elements in the linearization order.
-- O(n) or O(1) time (the latter if the vector is already in the linearization order).
-- The O(1) result can be a slice of a larger vector, which it keeps alive;
-- 'force' the array first to get a vector of just its elements.
{-# INLINE toVector #-}
toVector :: forall n v a . (Vector v, VecElem v a) => Array n v a -> v a
toVector (A sh t) = toVectorT sh t

-- | Convert from a list with the elements given in the linearization order.
-- Fails if the given shape does not have the same number of elements as the list.
-- O(n) time.
{-# INLINE fromList #-}
fromList :: forall n v a . (HasCallStack, Vector v, VecElem v a, KnownNat n) =>
            ShapeL -> [a] -> Array n v a
fromList ss vs | badShape ss = error $ "fromList: bad shape " ++ show ss
               | length ss /= natT @n =
                   error $ "fromList: rank mismatch " ++ show (ss, natT @n)
               | otherwise = case vFromListExactN n vs of
                   Right v -> A ss $ T st 0 v
                   Left m -> error $ "fromList: size mismatch "
                                     ++ showShapeLength ss n m
  where n : st = getStridesT ss

-- | Convert from a vector with the elements given in the linearization order.
-- Fails if the given shape does not have the same number of elements as the
-- vector.
-- O(1) time.
{-# INLINE fromVector #-}
fromVector :: forall n v a . (HasCallStack, Vector v, VecElem v a, KnownNat n) =>
              ShapeL -> v a -> Array n v a
fromVector ss v | badShape ss = error $ "fromVector: bad shape " ++ show ss
                | length ss /= natT @n =
                    error $ "fromVector: rank mismatch " ++ show (ss, natT @n)
                | n /= l = error $ "fromVector: size mismatch " ++ show (ss, l)
                | otherwise = A ss $ T st 0 v
  where n : st = getStridesT ss
        l = vLength v

-- | Make sure the underlying vector is in the linearization order.
-- Where the elements already lie in that order in one part of the vector,
-- the result keeps that part without copying it, and so keeps the whole
-- vector alive; 'force' copies them out.
-- This is semantically an identity function, but can have big performance
-- implications.
-- O(n) or O(1) time.
{-# INLINE normalize #-}
normalize :: forall n v a . (Vector v, VecElem v a) =>
             Array n v a -> Array n v a
normalize (A sh t) = A sh $ normalizeT sh t

-- | Copy the elements of the array into a vector of their own, in the
-- linearization order, sharing no storage with another array.  At the list
-- instance a whole list need not be copied, and a lazy result keeps alive what
-- its unevaluated parts refer to.  This is especially useful for a view of
-- a large array, such as @'index' a 0@, which keeps the whole vector of @a@
-- alive, the elements it does not show included: forcing it copies just its own
-- elements and allows the large vector to be garbage collected, if nothing else
-- refers to it.
-- O(n) time.
{-# INLINE force #-}
force :: forall n v a . (Vector v, VecElem v a) => Array n v a -> Array n v a
force (A sh t) = A sh $ forceT sh t

-- | Change the shape of an array.  Fails if the arrays have different number of elements.
-- O(n) or O(1) time.
{-# INLINE reshape #-}
reshape :: forall n' n v a .
           (HasCallStack, Vector v, VecElem v a, KnownNat n') =>
           ShapeL -> Array n v a -> Array n' v a
reshape sh (A sh' t@(T ost oo v))
  | badShape sh = error $ "reshape: bad shape " ++ show sh
  | length sh /= natT @n' =
      error $ "reshape: rank mismatch " ++ show (sh, natT @n')
  | n /= n' = error $ "reshape: size mismatch " ++ show (sh, sh')
  | vLength v == 1 = A sh $ T (map (const 0) sh) 0 v  -- Fast special case for singleton vector
  | Just nst <- simpleReshape ost sh' sh = A sh $ T nst oo v
  | otherwise = A sh $ T st 0 $ toVectorT sh' t
  where n : st = getStridesT sh
        n' = product sh'

-- | Change the size of dimensions with size 1.  These dimensions can be changed
-- to any size.
-- All other dimensions must remain the same.
-- O(1) time.
{-# INLINE stretch #-}
stretch :: (HasCallStack) => ShapeL -> Array n v a -> Array n v a
stretch sh _ | badShape sh = error $ "stretch: bad shape " ++ show sh
stretch sh (A sh' vs) | Just bs <- str sh sh' = A sh $ stretchT bs vs
                      | otherwise = error $ "stretch: incompatible " ++ show (sh, sh')
  where str [] [] = Just []
        str (x:xs) (y:ys) | x == y = (False :) <$> str xs ys
                          | y == 1 = (True  :) <$> str xs ys
        str _ _ = Nothing

-- | Change the size of the outermost dimension by replication.
-- Fails if the outermost dimension is not 1 or the size is negative.
{-# INLINE stretchOuter #-}
stretchOuter :: (HasCallStack, 1 <= n) =>
                Int -> Array n v a -> Array n v a
stretchOuter s (A (1:sh) vs)
  | badShape (s:sh) = error $ "stretchOuter: bad shape " ++ show (s:sh)
  | otherwise =
      A (s:sh) $ stretchT (True : map (const False) (strides vs)) vs
stretchOuter _ (A sh _) =
  error $ "stretchOuter: needs outermost dimension of size 1 " ++ show sh

-- | Convert a value to a scalar (rank 0) array.
-- O(1) time.
{-# INLINE scalar #-}
scalar :: (Vector v, VecElem v a) => a -> Array 0 v a
scalar = A [] . scalarT

-- | Convert a scalar (rank 0) array to a value.
-- O(1) time.
{-# INLINE unScalar #-}
unScalar :: (Vector v, VecElem v a) => Array 0 v a -> a
unScalar (A _ t) = unScalarT t

-- | Make an array with all elements having the same value.
-- O(1) time.
{-# INLINE constant #-}
constant :: forall n v a . (HasCallStack, Vector v, VecElem v a, KnownNat n) =>
            ShapeL -> a -> Array n v a
constant sh | badShape sh = error $ "constant: bad shape " ++ show sh
            | length sh /= natT @n =
                error $ "constant: rank mismatch " ++ show (sh, natT @n)
            | otherwise = A sh . constantT sh

-- | Map over the array elements.
-- O(n) time.
{-# INLINE mapA #-}
mapA :: forall n v a b . (Vector v, VecElem v a, VecElem v b) =>
        (a -> b) -> Array n v a -> Array n v b
mapA f (A s t) = A s (mapT s f t)

-- | Combine the elements of two arrays.
-- Fails if the shapes differ.
-- O(n) time.
{-# INLINE zipWithA #-}
zipWithA :: forall n v a b c .
            (HasCallStack, Vector v, VecElem v a, VecElem v b, VecElem v c) =>
            (a -> b -> c) -> Array n v a -> Array n v b -> Array n v c
zipWithA f (A s t) (A s' t') | s == s' = A s (zipWithT s f t t')
                             | otherwise = error $ "zipWithA: shape mismatch " ++ show (s, s')

-- | Combine the elements of three arrays.
-- Fails if the shapes differ.
-- O(n) time.
{-# INLINE zipWith3A #-}
zipWith3A :: forall n v a b c d .
             (HasCallStack, Vector v, VecElem v a, VecElem v b, VecElem v c,
              VecElem v d) =>
             (a -> b -> c -> d) -> Array n v a -> Array n v b -> Array n v c -> Array n v d
zipWith3A f (A s t) (A s' t') (A s'' t'') | s == s' && s == s'' = A s (zipWith3T s f t t' t'')
                                          | otherwise = error $ "zipWith3A: shape mismatch " ++ show (s, s', s'')

-- | Combine the elements of four arrays.
-- Fails if the shapes differ.
-- O(n) time.
{-# INLINE zipWith4A #-}
zipWith4A :: forall n v a b c d e .
             (HasCallStack, Vector v, VecElem v a, VecElem v b, VecElem v c,
              VecElem v d, VecElem v e) =>
             (a -> b -> c -> d -> e) -> Array n v a -> Array n v b
             -> Array n v c -> Array n v d -> Array n v e
zipWith4A f (A s t) (A s' t') (A s'' t'') (A s''' t''')
  | s == s' && s == s'' && s == s''' = A s (zipWith4T s f t t' t'' t''')
  | otherwise = error $ "zipWith4A: shape mismatch " ++ show (s, s', s'', s''')

-- | Combine the elements of five arrays.
-- Fails if the shapes differ.
-- O(n) time.
{-# INLINE zipWith5A #-}
zipWith5A :: forall n v a b c d e f .
             (HasCallStack, Vector v, VecElem v a, VecElem v b, VecElem v c,
              VecElem v d, VecElem v e, VecElem v f) =>
             (a -> b -> c -> d -> e -> f) -> Array n v a -> Array n v b
             -> Array n v c -> Array n v d -> Array n v e -> Array n v f
zipWith5A f (A s t) (A s' t') (A s'' t'') (A s''' t''') (A s'''' t'''')
  | s == s' && s == s'' && s == s''' && s == s'''' =
      A s (zipWith5T s f t t' t'' t''' t'''')
  | otherwise =
      error $ "zipWith5A: shape mismatch " ++ show (s, s', s'', s''', s'''')

-- | Pad each dimension on the low and high side with the given value.
-- Fails if the padding list is longer than the rank or a padding is negative.
-- O(n) time.
-- With no padding, the result is the array itself, sharing its vector; 'force'
-- copies it out.
{-# INLINE pad #-}
pad :: forall n a v . (HasCallStack, Vector v, VecElem v a) =>
       [(Int, Int)] -> a -> Array n v a -> Array n v a
pad aps v a@(A ash at) | length aps > length ash =
                           error $ "pad: rank mismatch " ++ show (aps, ash)
                       | any (\ (l, h) -> l < 0 || h < 0) aps =
                           error $ "pad: negative padding " ++ show aps
                       | or (zipWith (\ (l, h) s -> sumOverflows [l, s, h])
                                     aps ash) =
                           error $ "pad: padding past maxBound "
                                   ++ show (aps, ash)
                       | badShape sh = error $ "pad: bad shape " ++ show sh
                       | all (== (0, 0)) aps =
                           a  -- no padding: the array itself
                       | otherwise = A sh (padT v aps ash at)
  where sh = zipWithLong2 (\ (l, h) s -> l + s + h) aps ash

-- | Do an arbitrary array transposition.
-- Fails if the transposition argument is not a permutation of the numbers
-- [0..l-1] for an l no greater than the rank of the array, whose l outermost
-- dimensions it permutes.
-- O(1) time.
{-# INLINE transpose #-}
transpose :: forall n v a . (HasCallStack, KnownNat n) =>
            [Int] -> Array n v a -> Array n v a
transpose is (A sh t) | l > n =
                          error $ "transpose: rank exceeded " ++ show (is, sh)
                      | sort is /= [0 .. l-1] =
                          error $ "transpose: not a permutation: " ++ show is
                      | otherwise = A (permute is' sh) (transposeT is' t)
  where l = length is
        n = natT @n
        is' = is ++ [l .. n-1]

-- | Append two arrays along the outermost dimension.
-- All dimensions, except the outermost, must be the same.
-- Fails if either array has rank 0.
-- O(n) time.
-- Where one array's outer extent is 0, the result is the other itself, sharing
-- its vector; 'force' copies it out.
{-# INLINE append #-}
append :: forall n v a . (HasCallStack, Vector v, VecElem v a, KnownNat n) =>
          Array n v a -> Array n v a -> Array n v a
append a@(A (sa:sh) _) b@(A (sb:sh') _)
  | sh == sh', sa == 0 = b  -- nothing to append to: the other array itself
  | sh == sh', sb == 0 = a
  -- An outer extent summing past maxBound is negative, which badShape sees.
  | sh == sh', let rsh = sa + sb : sh, not (badShape rsh) =
      fromVector rsh (vAppend (toVector a) (toVector b))
append a b = error $ "append: bad shape " ++ show (shapeL a, shapeL b)

-- | Concatenate a number of arrays into a single array.
-- Fails if the list is empty, an array has rank 0 or any but the outer
-- dimensions differ.
-- O(n) time.
-- Of one array, the result is that array itself, sharing its vector; 'force'
-- copies it out.
{-# INLINE concatOuter #-}
concatOuter :: forall n v a .
               (HasCallStack, Vector v, VecElem v a, KnownNat n) =>
               [Array n v a] -> Array n v a
concatOuter [] = error "concatOuter: empty list"
concatOuter as | any null shs = error $ "concatOuter: rank 0 array " ++ show shs
               | [a] <- as = a  -- one array: the array itself
               | not $ allSame $ map tail shs =
                 error $ "concatOuter: non-conforming inner dimensions: " ++ show shs
               | n < 0 =
                 error $ "concatOuter: outer extents summing past maxBound: "
                         ++ show (map head shs)
               | badShape sh' = error $ "concatOuter: bad shape " ++ show sh'
               | otherwise = fromVector sh' $ vConcat $ map toVector as
  where shs@(sh:_) = map shapeL as
        n = sumExtents (map head shs)
        sh' = n : tail sh

-- | Turn a rank-1 array of arrays into a single array by making the outer array into the outermost
-- dimension of the result array.  All the arrays must have the same shape,
-- and there must be at least one.
-- O(n) time.
-- Of one array, the result is a view of it, sharing its vector; 'force' copies
-- it out.
{-# INLINE ravel #-}
ravel :: forall n v v' a .
         (HasCallStack, Vector v, Vector v', VecElem v a,
          VecElem v' (Array n v a), KnownNat (1+n)) =>
         Array 1 v' (Array n v a) -> Array (1+n) v a
ravel aa =
  case toList aa of
    [] -> error "ravel: empty array"
    [A sh t] -> A (1 : sh) (insertUnitsT 0 1 t)  -- one array: a view of it
    as | badShape sh' -> error $ "ravel: bad shape " ++ show sh'
       | s : _ <- filter (/= sh) shs ->
           error $ "ravel: non-conforming inner dimensions: " ++ show [sh, s]
       | otherwise -> fromVector sh' $ vConcat $ map toVector as
      where shs@(sh:_) = map shapeL as
            sh' = length as : sh

-- | Turn an array into a nested array, this is the inverse of 'ravel'.
-- I.e., @ravel . unravel == id@ where the outermost dimension is not empty.
{-# INLINE unravel #-}
unravel :: forall n v v' a . (Vector v', VecElem v' (Array n v a)) =>
           Array (1+n) v a -> Array 1 v' (Array n v a)
unravel = rerank @1 scalar

-- | Make a window of the outermost dimensions.
-- The rank increases with the length of the window list.
-- E.g., if the shape of the array is @[10,12,8]@ and
-- the window size is @[3,3]@ then the resulting array will have shape
-- @[8,10,3,3,8]@.
--
-- E.g., @window [2] (fromList [4] [1,2,3,4]) == fromList [3,2] [1,2, 2,3, 3,4]@
-- Fails if the window list is longer than the rank or a window is negative or
-- larger than its dimension.
-- O(1) time.
--
-- If the window parameter @ws = [w1,...,wk]@ and @wa = window ws a@ then
-- @wa `index` i1 ... `index` ik == slice [(i1,w1),...,(ik,wk)] a@.
{-# INLINE window #-}
window :: forall n' n v a . (HasCallStack, KnownNat n, KnownNat n') =>
          [Int] -> Array n v a -> Array n' v a
window aws a | natT @n' /= length aws + natT @n =
                 error $ "window: rank mismatch "
                         ++ show (aws, shapeL a, natT @n')
-- The window list is checked before the shape is built, so that the shape a
-- message shows holds no error of its own; a window of 0 over an extent of
-- maxBound makes one past it, which the message shows as an Integer.
window aws (A ash (T ss o v))
  | length aws > length ash =
      error $ "window: rank mismatch " ++ show (aws, ash)
  | any (\ (w, s) -> w < 0 || w > s) (zip aws ash) =
      error $ "window: bad window size " ++ show (aws, ash)
  | badShape rsh =
      error $ "window: bad shape " ++ show rshI
  | otherwise = A rsh (T (ss' ++ ss) o v)
  where rsh = zipWith (\ w s -> s - w + 1) aws ash
              ++ aws ++ drop (length aws) ash
        rshI = zipWith (\ w s -> toInteger s - toInteger w + 1) aws ash
               ++ map toInteger (aws ++ drop (length aws) ash)
        ss' = zipWith const ss aws

-- The shape is forced here, not checked with 'badShape' as window's is:
-- its extents, each s / t rounded up, never pass the array's.
-- | Stride the outermost dimensions.
-- E.g., if the array shape is @[10,12,8]@ and the strides are
-- @[2,2]@ then the resulting shape will be @[5,6,8]@.
-- Fails if the stride list is longer than the rank or a stride is not
-- positive.
-- O(1) time.
{-# INLINE stride #-}
stride :: forall n v a . HasCallStack => [Int] -> Array n v a -> Array n v a
stride ats (A ash (T ss o v)) = length rsh `seq`  -- check now
  A rsh (T (zipWith (*) (ats ++ repeat 1) ss) o v)
  where rsh = str ats ash
        str (t:ts) (s:sh) | t <= 0 =
                              error $ "stride: non-positive stride " ++ show ats
                          | otherwise =
                              -- s / t rounded up, without overflow
                              negate (negate s `div` t) : str ts sh
        str [] sh = sh
        str _ _ = error $ "stride: rank mismatch " ++ show (ats, ash)

-- | Rotate the array k times along the d'th dimension.
-- E.g., if the array shape is @[2, 3, 2]@, d is 1, and k is 4,
-- the resulting shape will be @[2, 4, 3, 2]@.
-- Fails if k is negative, and may fail if the result has more than half of
-- 'maxBound' elements.
-- With k = 1, or along a dimension the array broadcasts, the result is a view
-- of the array, sharing its vector; 'force' copies it out.
{-# INLINABLE rotate #-}
rotate :: forall d p v a.
          (HasCallStack, KnownNat d,
          Vector v, VecElem v a,
          1 <= p,  -- d is a dimension of the array
          -- Nonsense
          (d + (p + 1)) ~ ((p + d) + 1),
          (d + p) ~ (p + d),
          1 <= p + 1,
          KnownNat ((p + d) + 1),
          KnownNat (p + 1)
          ) =>
          Int -> Array (p + d) v a -> Array (p + d + 1) v a
rotate k a@(A sh at)
  | badShape sh' = error $ "rotate: bad shape " ++ show sh'
  | 0 `elem` sh' = A sh' $ emptyT sh'  -- no elements
  | k == 1 = A sh' (insertUnitsT d 1 at)  -- one rotation: a view of the array
  | tooMany = error $ "rotate: count too large " ++ show (d, k, sh)
  -- Along a dimension of stride 0 every rotation equals the array, so the
  -- result is a view, as with k = 1.
  | 0 : _ <- drop d (strides at) = A sh' (insertUnitsT d 1 at)
  -- Normalized, as rerank of dimension 0 returns f's result itself, a view
  -- where reshape copied nothing.
  | otherwise = normalize $ rerank @d @p @(p + 1) f a
 where
  d = natT @d
  (osh, ish) = splitAt d sh
  sh' = osh ++ k : ish
  -- Whether f's c copies of a subarray hold more than maxBound elements: they
  -- hold fewer than twice the k * n of its rotations, so that happens only
  -- where those pass half of maxBound.  Tested without overflow: at the guard
  -- k >= 2 and h, n >= 1, so c is k + 1 + (k - 2) `quot` h.
  tooMany = let h = head ish
                n = product ish
                q = (k - 2) `quot` h
            in  k > maxBound - 1 - q || k + 1 + q > maxBound `quot` n
  f :: Array p v a -> Array (p + 1) v a
  f arr = let h:t = shapeL arr
              m = product t
              n = h * m
              -- copies to fit k windows n + m apart
              c = k + (k + h - 2) `quot` h
              arr' = reshape @(p + 1) @p (1:h:t) arr
              repeated = stretchOuter c arr'
              flattened = reshape @1 @(p + 1) [c * n] repeated
          -- The k windows as one view: window [n] would first view all
          -- c * n - n + 1 of them, a view whose size can pass maxBound.
          in case flattened of
               A _ (T ss o v) ->
                 reshape (k:h:t) $
                 rev @2 [0] $ A [k, n] (T (map (* (n + m)) ss ++ ss) o v)

-- | Extract a slice of an array.
-- The first argument is a list of (offset, length) pairs.
-- The length of the slicing argument must not exceed the rank of the array.
-- The extracted slice must fall within the array dimensions.
-- E.g. @slice [(1,2)] (fromList [4] [1,2,3,4]) == fromList [2] [2,3]@.
-- O(1) time.
{-# INLINE slice #-}
slice :: (HasCallStack) => [(Int, Int)] -> Array n v a -> Array n v a
slice asl (A ash (T ats ao v)) = A rsh (T ats o v)
  where (o, rsh) = slc asl ash ats
        slc ((k,n):sl) (s:sh) (t:ts) | k < 0 || n < 0 || n > s - k =
                                         error $ "slice: out of bounds "
                                                 ++ show (asl, ash)
                                     | otherwise = (i + k*t, n:ns) where (i, ns) = slc sl sh ts
        slc (_:_) [] _ =
          error $ "slice: slice list too long " ++ show (asl, ash)
        slc [] sh _ = (ao, sh)
        slc _ _ _ =
          error "slice: violated contract: not one stride per dimension"

-- Over an empty outer dimension f is never applied, so the inner shape
-- is known only for scalars.
-- | Apply a function to the subarrays /n/ levels down and make
-- the results into an array with the same /n/ outermost dimensions.
-- The /n/ must not exceed the rank of the array, none of those /n/ dimensions
-- may be empty unless the function returns scalars, and the function's results
-- must all have one shape.
-- O(n) time.
-- Over one outer index, the result is a view of the function's result,
-- sharing its vector; 'force' copies it out.
{-# INLINE rerank #-}
rerank :: forall n i o v v' a b .
          (HasCallStack, Vector v', VecElem v' b
          , KnownNat n, KnownNat o, KnownNat (n+o)) =>
          (Array i v a -> Array o v' b) -> Array (n+i) v a -> Array (n+o) v' b
rerank f (A sh t)
  | natT @o == 0, 0 `elem` osh =
    A osh $ emptyT osh
  | all (== 1) osh, [s] <- subArraysT osh t =
    case f (A ish s) of  -- one subarray: a view of f's result
      A rsh rt -> A (osh ++ rsh) (insertUnitsT 0 (length osh) rt)
  | otherwise =
  ravelOuter "rerank" osh $
  map (f . A ish) $
  subArraysT osh t
  where (osh, ish) = splitAt (natT @n) sh

-- As DynamicG's ravelOuter.
{-# INLINABLE ravelOuter #-}
ravelOuter :: (HasCallStack, Vector v, VecElem v a, KnownNat m) =>
              String -> ShapeL -> [Array n v a] -> Array m v a
ravelOuter name osh [] = error $ name ++ ": empty outer dimension " ++ show osh
ravelOuter name osh as
  | badShape sh' = error $ name ++ ": bad shape " ++ show sh'
  | s : _ <- filter (/= sh) shs =
      error $ name ++ ": non-conforming inner dimensions: " ++ show [sh, s]
  | otherwise = fromVector sh' $ vConcat $ map toVector as
  where shs@(sh:_) = map shapeL as
        sh' = osh ++ sh

-- Over an empty outer dimension f is never applied, so the inner shape
-- is known only for scalars.
-- | Apply a two-argument function to the subarrays /n/ levels down and make
-- the results into an array with the same /n/ outermost dimensions.
-- The /n/ must not exceed the rank of each array, none of those /n/ dimensions
-- may be empty unless the function returns scalars, and the function's results
-- must all have one shape.
-- Fails if the arrays differ in those /n/ outermost dimensions.
-- O(n) time.
-- Over one outer index, the result is a view of the function's result,
-- sharing its vector; 'force' copies it out.
{-# INLINE rerank2 #-}
rerank2 :: forall n i o v a b c .
           (HasCallStack, Vector v, VecElem v c,
            KnownNat n, KnownNat o, KnownNat (n+o)) =>
           (Array i v a -> Array i v b -> Array o v c) -> Array (n+i) v a -> Array (n+i) v b -> Array (n+o) v c
rerank2 f (A sha ta) (A shb tb) | osh /= osh' =
                                  error $ "rerank2: shape mismatch "
                                          ++ show (osh, osh')
                                | natT @o == 0, 0 `elem` osh =
                                  A osh $ emptyT osh
                                | all (== 1) osh, [sa] <- subArraysT osh ta,
                                  [sb] <- subArraysT osh tb =
                                  -- one subarray each: a view of f's result
                                  case f (A isha sa) (A ishb sb) of
                                    A rsh rt -> A (osh ++ rsh)
                                      (insertUnitsT 0 (length osh) rt)
                                | otherwise =
  ravelOuter "rerank2" osh $
  zipWith (\ a b -> f (A isha a) (A ishb b))
          (subArraysT osh ta)
          (subArraysT osh tb)
  where (osh, isha) = splitAt n sha
        (osh', ishb) = splitAt n shb
        n = natT @n

-- | Reverse the given dimensions, with the outermost being dimension 0.
-- Fails if a given dimension is not one of the array's, or is given twice.
-- O(1) time.
{-# INLINE rev #-}
rev :: (HasCallStack) => [Int] -> Array n v a -> Array n v a
rev rs (A sh t) | all (\ r -> r >= 0 && r < n) rs, allDistinct rs =
                    A sh (reverseT rs sh t)
                | otherwise =
                    error $ "rev: bad reverse dimension " ++ show (rs, sh)
  where n = length sh

-- | Reduce all elements of an array into a rank 0 array.
-- To reduce parts use 'rerank' and 'transpose' together with 'reduce'.
-- O(n) time.
{-# INLINE reduce #-}
reduce :: forall n v a . (Vector v, VecElem v a) =>
          (a -> a -> a) -> a -> Array n v a -> Array 0 v a
reduce f z (A sh t) = A [] $ reduceT sh f z t

-- | Right fold across all elements of an array.
{-# INLINE foldrA #-}
foldrA :: forall n v a b . (Vector v, VecElem v a) =>
          (a -> b -> b) -> b -> Array n v a -> b
foldrA f z (A sh t) = foldrT sh f z t

-- | Constrained version of 'traverse' for 'Array's.
{-# INLINE traverseA #-}
traverseA
  :: forall n v a b f . (Vector v, VecElem v a, VecElem v b, Applicative f)
  => (a -> f b) -> Array n v a -> f (Array n v b)
traverseA f (A sh t) = A sh <$> traverseT sh f t

-- | Check if all elements of the array are equal.
{-# INLINE allSameA #-}
allSameA :: forall r v a . (Vector v, VecElem v a, Eq a) => Array r v a -> Bool
allSameA (A sh t) = allSameT sh t

instance (KnownNat r, Vector v, VecElem v a, Arbitrary a) => Arbitrary (Array r v a) where
  arbitrary = do
    -- Don't generate huge number of elements; an extent of 0 makes an empty
    -- array
    ss <- replicateM (natT @r) (getSmall . getNonNegative <$> arbitrary)
      `suchThat` ((< 10000) . product)
    fromList ss <$> vector (product ss)

-- | Sum of all elements.
{-# INLINE sumA #-}
sumA :: forall r v a . (Vector v, VecElem v a, Num a) => Array r v a -> a
sumA (A sh t) = sumT sh t

-- | Product of all elements.
{-# INLINE productA #-}
productA :: forall r v a . (Vector v, VecElem v a, Num a) => Array r v a -> a
productA (A sh t) = productT sh t

-- | Maximum of all elements.
-- Of elements that compare equal, as @0.0@ and @-0.0@ do, the one returned
-- depends on the array's layout, and so does which pairs of elements it
-- compares, an element with itself among them.
-- Fails if the array is empty.
{-# INLINE maximumA #-}
maximumA :: forall r v a . (HasCallStack, Vector v, VecElem v a, Ord a) =>
            Array r v a -> a
maximumA a@(A sh t) | size a > 0 = maximumT sh t
                    | otherwise  = error $ "maximumA: empty array " ++ show sh

-- | Minimum of all elements.
-- Of elements that compare equal, as @0.0@ and @-0.0@ do, the one returned
-- depends on the array's layout, and so does which pairs of elements it
-- compares, an element with itself among them.
-- Fails if the array is empty.
{-# INLINE minimumA #-}
minimumA :: forall r v a . (HasCallStack, Vector v, VecElem v a, Ord a) =>
            Array r v a -> a
minimumA a@(A sh t) | size a > 0 = minimumT sh t
                    | otherwise  = error $ "minimumA: empty array " ++ show sh

-- | Test if the predicate holds for any element.
{-# INLINE anyA #-}
anyA :: forall r v a . (Vector v, VecElem v a) =>
        (a -> Bool) -> Array r v a -> Bool
anyA p (A sh t) = anyT sh p t

-- | Test if the predicate holds for all elements.
{-# INLINE allA #-}
allA :: forall r v a . (Vector v, VecElem v a) =>
        (a -> Bool) -> Array r v a -> Bool
allA p (A sh t) = allT sh p t

-- | Put the dimensions of the argument into the specified dimensions,
-- and just replicate the data along all other dimensions.
-- The list of dimension indices must have the same rank as the argument array
-- and it must be strictly ascending.
-- Fails if an index is not a dimension of the result or the argument's
-- dimensions differ from the result's at those indices.
{-# INLINABLE broadcast #-}
broadcast :: forall r' r v a .
             (HasCallStack, KnownNat r') =>
             [Int] -> ShapeL -> Array r v a -> Array r' v a
broadcast ds sh (A ash t) | any (\ d -> d < 0 || d >= r) ds =
                              error $ "broadcast: bad dimension index "
                                      ++ show (ash, ds, sh)
                          | not (strictlyAscending ds) =
                              error $ "broadcast: unordered dimensions "
                                      ++ show (ash, ds, sh)
                          | badShape sh =
                              error $ "broadcast: bad shape " ++ show sh
                          | length sh /= r =
                              error $ "broadcast: rank mismatch "
                                      ++ show (sh, r)
                          | permute ds sh /= ash =
                              error $ "broadcast: shape mismatch "
                                      ++ show (ash, ds, sh)
                          | otherwise =
                              A sh $ broadcastT [ i `notElem` ds
                                                | i <- [0 .. r - 1] ] t
  where r = natT @r'

-- | Update the array at the specified indices to the associated value.
-- Fails if an index is out of bounds or not of the array's rank.
-- With no updates, the result is the array itself, sharing its vector; 'force'
-- copies it out.
update :: forall n v a . (HasCallStack, Vector v, VecElem v a) =>
          Array n v a -> [([Int], a)] -> Array n v a
update (A sh t) us = case DG.update (DG.A sh t) us of DG.A _ t' -> A sh t'

-- | Generate an array with a function that computes the value for each index.
{-# INLINE generate #-}
generate :: forall n v a .
            (HasCallStack, KnownNat n, Vector v, VecElem v a) =>
            ShapeL -> ([Int] -> a) -> Array n v a
generate sh | badShape sh = error $ "generate: bad shape " ++ show sh
            | length sh /= natT @n =
                error $ "generate: rank mismatch " ++ show (sh, natT @n)
            | otherwise = A sh . generateT sh

-- | Iterate a function n times.
-- Fails if n is negative.
{-# INLINE iterateN #-}
iterateN :: forall v a .
            (HasCallStack, Vector v, VecElem v a) =>
            Int -> (a -> a) -> a -> Array 1 v a
iterateN n f | n < 0 = error $ "iterateN: negative size " ++ show n
             | otherwise = A [n] . iterateNT n f

-- | Generate a vector from 0 to n-1.
-- Each element is evaluated to weak head normal form as it is stored.
-- Fails if n is negative.
{-# INLINE iota #-}
iota :: forall v a .
        (HasCallStack, Vector v, VecElem v a, Num a) =>
        Int -> Array 1 v a
iota n | n < 0 = error $ "iota: negative size " ++ show n
       | otherwise = A [n] $ iotaT n
