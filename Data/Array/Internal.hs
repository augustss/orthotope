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
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE CPP #-}
{-# LANGUAGE DefaultSignatures #-}
{-# LANGUAGE DeriveDataTypeable #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE QuantifiedConstraints #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE RoleAnnotations #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE UndecidableSuperClasses #-}
module Data.Array.Internal(module Data.Array.Internal) where
import Control.DeepSeq
import Data.Data(Data)
import qualified Data.DList as DL
import Data.Kind (Type)
#if !MIN_VERSION_base(4,20,0)
import Data.List(foldl')
#endif
import Data.List(zipWith4, zipWith5, sortBy, sortOn, foldl1')
import Data.Proxy
import qualified Data.Vector.Generic as VG
import GHC.Exts(Constraint, build)
import GHC.Generics(Generic)
import GHC.TypeLits(KnownNat, natVal)
import Text.PrettyPrint
import Text.PrettyPrint.HughesPJClass

{- HLINT ignore "Reduce duplication" -}

-- | How a list's length differs from the number of elements
-- 'vFromListExactN' was given.
data LengthMismatch = TooShort Int  -- ^ The list is shorter, of this length.
                    | TooLong  -- ^ The list is longer.
  deriving (Eq, Show)

-- | The interface to the underlying storage of the arrays, whose operations
-- an instance writes by the vector type's own or by loops over its elements.
-- 'VecElem' is the constraint the vector type needs on its elements, such as
-- unboxed vectors' 'Unbox', or a class every type has where it needs none.
class Vector v where
  type VecElem v :: Type -> Constraint
  vIndex    :: (VecElem v a) => v a -> Int -> a
  vLength   :: (VecElem v a) => v a -> Int
  vToList   :: (VecElem v a) => v a -> [a]
  vFromList :: (VecElem v a) => [a] -> v a
  vFromListN:: (VecElem v a) => Int -> [a] -> v a
  vSingleton:: (VecElem v a) => a -> v a
  vReplicate:: (VecElem v a) => Int -> a -> v a
  vMap      :: (VecElem v a, VecElem v b) => (a -> b) -> v a -> v b
  vZipWith  :: (VecElem v a, VecElem v b, VecElem v c) => (a -> b -> c) -> v a -> v b -> v c
  vZipWith3 :: (VecElem v a, VecElem v b, VecElem v c, VecElem v d) => (a -> b -> c -> d) -> v a -> v b -> v c -> v d
  vZipWith4 :: (VecElem v a, VecElem v b, VecElem v c, VecElem v d, VecElem v e) => (a -> b -> c -> d -> e) -> v a -> v b -> v c -> v d -> v e
  vZipWith5 :: (VecElem v a, VecElem v b, VecElem v c, VecElem v d, VecElem v e, VecElem v f) => (a -> b -> c -> d -> e -> f) -> v a -> v b -> v c -> v d -> v e -> v f
  vAppend   :: (VecElem v a) => v a -> v a -> v a
  vConcat   :: (VecElem v a) => [v a] -> v a
  vFold     :: (VecElem v a) => (a -> a -> a) -> a -> v a -> a
  vSlice    :: (VecElem v a) => Int -> Int -> v a -> v a
  vSum      :: (VecElem v a, Num a) => v a -> a
  vProduct  :: (VecElem v a, Num a) => v a -> a
  vMaximum  :: (VecElem v a, Ord a) => v a -> a
  vMinimum  :: (VecElem v a, Ord a) => v a -> a
  vUpdate   :: (VecElem v a) => v a -> [(Int, a)] -> v a
  vGenerate :: (VecElem v a) => Int -> (Int -> a) -> v a
  vAll      :: (VecElem v a) => (a -> Bool) -> v a -> Bool
  vAny      :: (VecElem v a) => (a -> Bool) -> v a -> Bool

  vFromListN n = vFromList . take n

  -- | The list's elements in a vector where the list has exactly the given
  -- number of them, and otherwise how its length differs, the list walked
  -- no further than one element past that number.
  vFromListExactN :: (VecElem v a) => Int -> [a] -> Either LengthMismatch (v a)
  -- Split at n, not taken to n + 1, which wraps at maxBound.
  vFromListExactN n xs = case splitAt n xs of
    (ys, rest) | l < n -> Left (TooShort l)
               | null rest -> Right (vFromListN n ys)
               | otherwise -> Left TooLong
      where !l = length ys

  -- | The vector with its elements in storage of its own, so that it keeps
  -- alive no longer vector, as a slice of one does.  It can copy a vector that
  -- is no slice too.  The vector instances copy by the vector package's force.
  vForce :: (VecElem v a) => v a -> v a

  -- | The vector of no elements.  The default, 'emptyVector', serves the boxed,
  -- Storable and Unboxed vector instances alike.
  vEmpty :: (VecElem v a) => v a
  default vEmpty :: (VecElem v a, VG.Vector v a) => v a
  vEmpty = emptyVector

class None a
instance None a

-- This instance serves as a reference semantics.  Pretty-printing also uses it,
-- for the array of rendered elements.
instance Vector [] where
  type VecElem [] = None
  vIndex = (!!)
  vLength = length
  vToList = id
  vFromList = id
  vFromListN = take
  vSingleton = pure
  vReplicate = replicate
  vMap = map
  vZipWith = zipWith
  vZipWith3 = zipWith3
  vZipWith4 = zipWith4
  vZipWith5 = zipWith5
  vAppend = (++)
  vConcat = concat
  vFold = foldl'
  -- A slice of a list, once its spine is evaluated, is cells of its own,
  -- which keep alive no longer list.
  vForce = id
  vEmpty = []
  -- Fails on a slice out of range, as the vector instances do; on one the
  -- list runs out in, only where its end is forced.
  vSlice o n xs
    | o < 0 || n < 0 = bad
    | otherwise = let ys = dropN o xs in ys `seq` takeN n ys
    where bad = error $ "vSlice: violated contract: invalid slice " ++ show (o, n, length xs)
          dropN 0 ys = ys
          dropN k (_ : ys) = dropN (k - 1) ys
          dropN _ [] = bad
          takeN 0 _ = []
          takeN k (y : ys) = y : takeN (k - 1) ys
          takeN _ [] = bad
  vSum = sum
  vProduct = product
  vMaximum = maximum
  vMinimum = minimum
  vUpdate xs us = loop xs (sortOn fst us) 0
    where
      loop [] [] _ = []
      loop [] (_:_) _ = error "vUpdate: violated contract: index out of bounds"
      loop as [] _ = as
      loop (a:as) ias@((i,a'):ias') n =
        case compare i n of
          LT -> error "vUpdate: violated contract: bad index"
          EQ -> loop (a':as) ias' n  -- the last update at n stays, as in (//)
          GT -> a  : loop as ias  (n+1)
  vGenerate n f = map f [0 .. n-1]
  vAll = all
  vAny = any

prettyShowL :: (Pretty a) => PrettyLevel -> a -> String
prettyShowL l = render . pPrintPrec l 0

-- | The type /T/ is the internal type of arrays.  In general,
-- operations on /T/ do no sanity checking as that should be done
-- at the point of call.
--
-- A @T@ is a view of its vector: it reads the vector through the offset
-- and the strides and copies nothing, so a slice, a transposition or
-- a broadcast of an array is another @T@ view over the same vector.
--
-- To avoid manipulating the data the indexing into the vector containing
-- the data is somewhat complex.  To find where item /i/ of the outermost
-- dimension starts you calculate vector index @offset + i*strides[0]@.
-- To find where item /i,j/ of the two outermost dimensions is you
-- calculate vector index @offset + i*strides[0] + j*strides[1]@, etc.
--
-- The functions here have contracts, as README's Errors section says.  An
-- argument a caller keeping every contract can pass, and that has no result,
-- is checked in the operation that takes it, before any contract check and
-- before any call that relies on it, and the error names that operation.
type role T representational nominal
data T v a = T
    { strides :: ![Int]   -- length is tensor rank
    , offset  :: !Int     -- offset into vector of values
    , values  :: !(v a)   -- actual values
    }
    deriving (Show, Generic, Data)

-- TODO: rnf forces the whole vector, elements outside the view included,
-- and so do the generic arrays' instances, whose contexts lack the
-- Vector v and VecElem v a that 'rnfViewT' needs, and the Shaped one's
-- also the Shape sh its shape needs.  The boxed arrays' force only the
-- view, by 'rnfViewT'.
instance NFData (v a) => NFData (T v a)

-- The strides of the view and its elements, of the shape given, reduced
-- to normal form, and no element outside it: the part of the vector it reads
-- where it reads every element of one part, and otherwise its elements without
-- its broadcast dimensions, which repeat what the rest holds.
{-# INLINE rnfViewT #-}
rnfViewT :: (Vector v, VecElem v a, NFData (v a)) => ShapeL -> T v a -> ()
rnfViewT sh t@(T ss _ v) = rnf ss `seq` case readRangeT sh t of
  Range lo n -> rnf (vSlice lo n v)
  NoRange | 0 `elem` sh -> ()
          | otherwise -> let (_, rsh, r) = dropBroadcastT sh t
                         in  rnf (toVectorListT rsh r)

-- | The shape of an array is a list of its dimensions.
type ShapeL = [Int]

-- A shape with a negative extent, or with more elements than an Int counts.
-- After an extent of 0 only a negative one makes the shape bad,
-- and after the size passes maxBound so does the lack of a 0 to follow.
badShape :: ShapeL -> Bool
badShape = go 1
  where go !_ [] = False
        go !n (s : ss) | s < 0 = True
                       | s == 0 = any (< 0) ss
                       | n > maxBound `quot` s = any (< 0) ss || 0 `notElem` ss
                       | otherwise = go (n * s) ss

-- The sum of non-negative extents, or -1 where it is past 'maxBound', where
-- an extent made by adding them would wrap.
sumExtents :: [Int] -> Int
sumExtents ss =
  foldr (\ s k !n -> if n > maxBound - s then -1 else k (n + s)) id ss 0

-- Whether non-negative extents sum past 'maxBound'.
sumOverflows :: [Int] -> Bool
sumOverflows ss = sumExtents ss < 0

-- Compare two arrays of the shapes given, element by element, stopping at
-- the first element that differs.  Two views of one shape and the same strides
-- read their vectors alike, from offsets that may differ: where they read every
-- element of one part of their vectors ('readRangeT') they compare the two
-- parts, by an index loop, which allocates nothing.  Any other two views are
-- built and their vectors compared, those of the same strides without their
-- broadcast dimensions, which repeat what the rest holds.
-- TODO: compare these in place too.
--
-- The parts that two views of the same strides read whole are compared
-- in the order of the vectors, not of the views, so where they hold an
-- undefined element, x == y can fail on it where compare x y, which
-- follows the views, returns, and can return False where compare meets
-- it first and fails.
--
-- The loop is written out rather than taken from the vectors' own '==', whose
-- inner step receives every element of the first Storable vector as a thunk
-- and then boxes it (https://github.com/haskell/vector/issues/570): on two
-- Storable vectors of 60000 Doubles, at -O1 on GHC HEAD 10.1.20261120
-- (2026-12-12), it ran 3.6 times the instructions and allocated 72 bytes
-- an element.
{-# INLINABLE equalT #-}
equalT :: (Vector v, VecElem v a, Eq a, Eq (v a))
       => ShapeL -> ShapeL -> T v a -> T v a -> Bool
equalT s s' x@(T _ _ vx) y@(T _ _ vy)
  | Range lo n <- sameRangeT s s' x y =
      eqWith vx vy lo (lo + offset y - offset x) n
  | s /= s' = False
  | 0 `elem` s = True
  | strides x == strides y =
      let (_, rs, x') = dropBroadcastT s x
          (_, _, y') = dropBroadcastT s y
      in  toVectorT rs x' == toVectorT rs y'
  | otherwise = toVectorT s x == toVectorT s y
  where eqWith u w !ox !oy !k = loop u w 0
          where loop !u' !w' !i = i >= k
                  || (vIndex u' (ox + i) == vIndex w' (oy + i)
                      && loop u' w' (i + 1))

-- Note this assumes the shape is the same for both Vectors.
{-# INLINABLE compareT #-}
compareT :: (Vector v, VecElem v a, Ord a, Ord (v a))
            => ShapeL -> T v a -> T v a -> Ordering
compareT s x y = compare (toVectorT s x) (toVectorT s y)

-- Given the dimensions, return the stride in the underlying vector
-- for each dimension.  The first element of the list is the total length.
{-# INLINE getStridesT #-}
getStridesT :: ShapeL -> [Int]
getStridesT = scanr (*) 1

-- Convert an array to a list by indexing through all the elements.
-- The first argument is the array shape.
-- XXX Copy special cases from Tensor.
{-# INLINE toListT #-}
toListT :: (Vector v, VecElem v a) => ShapeL -> T v a -> [a]
toListT sh a@(T ss0 o0 v)
  | isCanonicalT (getStridesT sh) a = vToList v
  | otherwise = build $ \cons nil ->
      -- TODO: because unScalarT uses vIndex, this has unnecessary bounds
      -- checks.  We should expose an unchecked indexing function in the Vector
      -- class, add top-level bounds checks to cover the full range we'll
      -- access, and then do all accesses with the unchecked version.
      let go []     ss o rest = cons (unScalarT (T ss o v)) rest
          go (n:ns) ss o rest = foldr
            (\i -> case indexT (T ss o v) i of T ss' o' _ -> go ns ss' o')
            rest
            [0..n-1]
      in  go sh ss0 o0 nil

-- | Check if the strides are canonical, i.e., if the vector have the natural layout.
-- XXX Copy special cases from Tensor.
{-# INLINE isCanonicalT #-}
isCanonicalT :: (Vector v, VecElem v a) => [Int] -> T v a -> Bool
isCanonicalT (n:ss') (T ss o v) =
    o == 0 &&         -- Vector offset is 0
    ss == ss' &&      -- All strides are normal
    vLength v == n    -- The vector is the right size
isCanonicalT _ _ = error "isCanonicalT: violated contract: no size"

-- | The contiguous slice of its vector holding exactly the elements a view
-- accesses: its start and its length, or NoRange; each function returning one
-- says in its comment when it returns NoRange.
data Range = Range !Int !Int | NoRange
  deriving (Eq, Show)

-- The start and length of the contiguous slice of the vector holding exactly
-- the elements the array accesses, broadcasts and overlapping windows included,
-- and NoRange if it accesses no element or skips one.  Over the axes sorted
-- by absolute stride, less those of stride 0 or extent 1, the array accesses
-- one contiguous slice if each stride is at most one more than the reach
-- of the axes before it.
{-# INLINE readRangeT #-}
readRangeT :: ShapeL -> T v a -> Range
readRangeT [n] (T [s] ao _) = range3T n s 1 1 1 1 ao
readRangeT [n1, n2] (T [s1, s2] ao _) = range3T n1 s1 n2 s2 1 1 ao
readRangeT [n1, n2, n3] (T [s1, s2, s3] ao _) = range3T n1 s1 n2 s2 n3 s3 ao
readRangeT sh (T ats ao _)
  | 0 `elem` sh = NoRange
  | otherwise = go 0 $ sortOn fst [ (abs t, s) | (t, s) <- axs ]
  where axs = [ (t, s) | (t, s) <- zip ats sh, t /= 0, s /= 1 ]
        -- the lowest index the array accesses
        lo = ao + sum [ (s - 1) * t | (t, s) <- axs, t < 0 ]
        go !hi [] = Range lo (hi + 1)
        go hi ((t, s) : sts) | t <= hi + 1 = go (hi + (s - 1) * t) sts
                             | otherwise = NoRange

-- readRangeT of the first view where the second has its shape and strides,
-- and NoRange where it has not.
{-# INLINE sameRangeT #-}
sameRangeT :: ShapeL -> ShapeL -> T v a -> T v a -> Range
sameRangeT [n] [m] (T [s] ao _) (T [t] _ _) =
  if n == m && s == t then range3T n s 1 1 1 1 ao else NoRange
sameRangeT [n1, n2] [m1, m2] (T [s1, s2] ao _) (T [t1, t2] _ _) =
  if n1 == m1 && n2 == m2 && s1 == t1 && s2 == t2
  then range3T n1 s1 n2 s2 1 1 ao
  else NoRange
sameRangeT sh sh' x y | sh == sh' && strides x == strides y = readRangeT sh x
                      | otherwise = NoRange

-- readRangeT at rank 3, and at ranks 1 and 2 given axes of extent 1 and
-- stride 1: a view of the canonical strides reads all of one part, an axis of
-- extent 1 or stride 0 reaches nothing, and the axes read one part if each
-- stride is at most one more than the reach of the axes of smaller strides,
-- equal strides ordered by position.
{-# INLINE range3T #-}
range3T :: Int -> Int -> Int -> Int -> Int -> Int -> Int -> Range
range3T n1 !s1 n2 !s2 n3 !s3 ao
  | n1 == 0 || n2 == 0 || n3 == 0 = NoRange
  | s3 == 1 && s2 == n3 && s1 == n2 * n3 = Range ao (n1 * n2 * n3)
  | a1 <= 1 + lt a2 a1 r2 + lt a3 a1 r3 && a2 <= 1 + le a1 a2 r1 + lt a3 a2 r3
    && a3 <= 1 + le a1 a3 r1 + le a2 a3 r2 =
      Range (ao - neg s1 r1 - neg s2 r2 - neg s3 r3) (r1 + r2 + r3 + 1)
  | otherwise = NoRange
  where a1 = if n1 == 1 then 0 else abs s1
        a2 = if n2 == 1 then 0 else abs s2
        a3 = if n3 == 1 then 0 else abs s3
        r1 = (n1 - 1) * a1
        r2 = (n2 - 1) * a2
        r3 = (n3 - 1) * a3
        lt a b r = if a < b then r else 0
        le a b r = if a <= b then r else 0
        neg s r = if s < 0 then r else 0

-- The array without its broadcast dimensions, of stride 0 and positive extent,
-- which repeat one subarray, and without its dimensions of extent 1, whose
-- strides no walk steps by: which dimensions those are, and the shape and the
-- view of the rest.
{-# INLINE dropBroadcastT #-}
dropBroadcastT :: ShapeL -> T v a -> ([Bool], ShapeL, T v a)
dropBroadcastT sh (T ats ao v) =
  (bs, keep bs sh, T (keep bs ats) ao v)
  where bs = flags sh ats
        flags (s : ss) (t : ts) = let !b = s == 1 || t == 0 && s > 0
                                      !r = flags ss ts
                                  in  b : r
        flags _ _ = []
        keep (b : bs') (x : xs) | b = keep bs' xs
                                | otherwise = let !r = keep bs' xs in x : r
        keep _ _ = []

-- Convert a value to a scalar array.
{-# INLINE scalarT #-}
scalarT :: (Vector v, VecElem v a) => a -> T v a
scalarT = T [] 0 . vSingleton

-- Convert a scalar array to the actual value.
{-# INLINE unScalarT #-}
unScalarT :: (Vector v, VecElem v a) => T v a -> a
unScalarT (T _ o v) = vIndex v o

-- Make a constant array.
{-# INLINE constantT #-}
constantT :: (Vector v, VecElem v a) => ShapeL -> a -> T v a
constantT sh x = T (map (const 0) sh) 0 (vSingleton x)

-- Convert an array to a list of vectors, which together contain
-- all the elements in the natural order.
--
-- An invariant: the returned list has no empty vectors, an empty
-- array yielding the empty list.
-- The minimum/maximum operations rely on this invariant.
{-# INLINE toVectorListT #-}
toVectorListT :: (Vector v, VecElem v a) => ShapeL -> T v a -> [v a]
toVectorListT sh a@(T ats ao v) =
  let l : ts' = getStridesT sh
      -- Are strides ok from this point?
      oks = scanr (&&) True (zipWith (==) ats ts')
      loop (b:bs) (s:ss) (t:ts) !o =
        if b then
          -- All strides normal from this point,
          -- so just take a slice of the underlying vector.
          DL.singleton (vSlice o (s*t) v)
        else
          -- Strides are not normal, collect slices.
          DL.concat [ loop bs ss ts (i*t + o) | i <- [0 .. s-1] ]
      loop _ _ _ _ =  -- due to how @loop@ is called
        error "toVectorListT: violated contract: not one stride per dimension"
  in  if l == 0 then
        -- An empty array, no vector
        []
      else if ats == ts' && vLength v == l then
        -- All strides are normal, return entire vector
        [v]
      else if null sh then
        [vSlice ao 1 v]
      else if oks !! (length sh - 1) then  -- Special case for speed.
        -- Innermost dimension is normal, so slices are non-trivial.
        DL.toList $ loop oks sh ats ao
      else
        -- All slices would have length 1, going via a list is faster.
        [vFromListN l $ toListT sh a]

-- The view as a slice of its vector, where its elements lie one after another
-- in the linearization order there.
{-# INLINE sliceOfT #-}
sliceOfT :: (Vector v, VecElem v a) => ShapeL -> T v a -> Maybe (v a)
sliceOfT sh (T ats ao v)
  | l < 0 = Nothing
  | vLength v == l = Just v
  | otherwise = Just $ vSlice ao l v
  where !l = denseSize sh ats
        -- The size of a view of the shape and the strides, whatever the strides
        -- of its dimensions of extent 1, where its elements lie one after
        -- another in the linearization order, and otherwise -1.
        denseSize :: ShapeL -> [Int] -> Int
        denseSize (s:ss) (t:ts)
          | s == 1 = n
          | n < 0 || t /= n = -1
          | otherwise = t * s
          where !n = denseSize ss ts
        denseSize _ _ = 1

{-# INLINE toVectorT #-}
toVectorT :: (Vector v, VecElem v a) => ShapeL -> T v a -> v a
toVectorT sh a = case toVectorListT sh a of
  [v] -> v
  l -> vConcat l

-- Put the array into a vector of just its elements, in the linearization
-- order.  An array whose elements lie one after another in that order in its
-- vector, whatever the strides of its dimensions of extent 1, keeps the vector,
-- or the slice of it they fill, which keeps the whole vector alive, and
-- otherwise has them copied into a new one; 'forceT' copies them out of
-- a longer vector.
{-# INLINE normalizeT #-}
normalizeT :: (Vector v, VecElem v a) => ShapeL -> T v a -> T v a
normalizeT sh t = fromVectorT sh $ case sliceOfT sh t of
  Just v -> v
  Nothing -> toVectorT sh t

-- The view with k dimensions of stride 0 inserted before its dimension d,
-- sharing the vector: of extent 1 they add no element, and of a greater one
-- they repeat the view along them.
{-# INLINE insertUnitsT #-}
insertUnitsT :: Int -> Int -> T v a -> T v a
insertUnitsT d k (T ss o v) = T (take d ss ++ replicate k 0 ++ drop d ss) o v

-- The array with its elements in a vector of their own, in the linearization
-- order, which keeps alive no vector the array shares: the part of the vector
-- that a view reads in that order is copied by 'vForce', and any other view
-- is put into a new vector by 'toVectorT'.
{-# INLINE forceT #-}
forceT :: (Vector v, VecElem v a) => ShapeL -> T v a -> T v a
forceT sh t = fromVectorT sh $ case sliceOfT sh t of
  Just v -> vForce v
  Nothing -> toVectorT sh t

-- Convert to a list of vectors containing altogether the right elements,
-- but not necessarily in the right order.
-- This is used for reduction with commutative&associative operations.
{-# INLINE toUnorderedVectorListT #-}
toUnorderedVectorListT :: (Vector v, VecElem v a) => ShapeL -> T v a -> [v a]
toUnorderedVectorListT sh a@(T ats ao v) =
  -- Figure out if the array maps onto some contiguous slice of the vector.
  -- Do this by checking if a transposition of the array corresponds to
  -- normal strides.
  -- First sort the strides in descending order, and rearrange the shape the same way.
  -- Then compute the strides from this rearranged shape; these will be the normal
  -- strides for this shape.  If these strides agree with the sorted actual strides
  -- it is a transposition, and we can just slice out the relevant piece of the vector.
  let
    (ats', sh') = unzip $ sortBy (flip compare) $ zip ats sh
    l : ts' = getStridesT sh'
  in
      if l == 0 then
        -- An empty array, no vector
        []
      else if ats' == ts' then
        [vSlice ao l v]
      else
        toVectorListT sh a

{-# INLINE toUnorderedVectorT #-}
toUnorderedVectorT :: (Vector v, VecElem v a) => ShapeL -> T v a -> v a
toUnorderedVectorT sh a = case toUnorderedVectorListT sh a of
  [v] -> v
  l -> vConcat l

-- Convert from a vector.
{-# INLINE fromVectorT #-}
fromVectorT :: ShapeL -> v a -> T v a
fromVectorT sh = T (tail $ getStridesT sh) 0

-- The array of a shape with an extent 0, which has no elements.
{-# INLINE emptyT #-}
emptyT :: (Vector v, VecElem v a) => ShapeL -> T v a
emptyT sh = fromVectorT sh vEmpty

-- The vector of no elements that the class default 'vEmpty' is.
emptyVector :: VG.Vector v a => v a
emptyVector = VG.empty

-- Convert from a list
{-# INLINE fromListT #-}
fromListT :: (Vector v, VecElem v a) => [Int] -> [a] -> T v a
fromListT sh = fromVectorT sh . vFromListN (product sh)

-- Index into the outermost dimension of an array.
{-# INLINE indexT #-}
indexT :: T v a -> Int -> T v a
indexT (T (s : ss) o v) i = T ss (o + i * s) v
indexT _ _ = error "indexT: violated contract: rank 0"

-- Stretch the given dimensions to have arbitrary size.
-- The stretched dimensions must have size 1, and stretching is
-- done by setting the stride to 0.
{-# INLINE stretchT #-}
stretchT :: [Bool] -> T v a -> T v a
stretchT bs (T ss o v) = T (zipWith (\ b s -> if b then 0 else s) bs ss) o v

-- Map over the array elements.  A view that skips elements is mapped
-- without its broadcast dimensions, which then repeat the result.
-- Future TODO: a view that skips elements and reads others more than
-- once, as a window over a stride does, is built whole, so f runs once
-- per element of the view, not once per element it reads.  The plan: in
-- the view without its broadcast dimensions, merge every two axes of one
-- stride, of extents n and k, into one of extent n + k - 1, which leaves
-- the footprint, the elements the view reads; where the footprint reads
-- each of them once, build it with toVectorT, map f over that, and give the
-- result the view's axes at offset 0, each with the stride its footprint
-- axis has in the new vector; otherwise build the view whole, as now.
{-# INLINE mapT #-}
mapT :: (Vector v, VecElem v a, VecElem v b) => ShapeL -> (a -> b) -> T v a -> T v b
mapT sh f t = convertT sh (vMap f) (\ rsh r -> vMap f (toVectorT rsh r)) t

-- Convert the vector of an array by the first function given, which takes only
-- the part of the vector the view reads, or, where no range serves the view, by
-- the second, which takes the view without its broadcast dimensions: 'mapT' is
-- this at 'vMap' and at 'vMap' after 'toVectorT', and the conversions between
-- the boxings of the vector package take it too.  The future TODO at 'mapT'
-- holds of every use: a view that skips elements and reads others more than
-- once is built whole here.
{-# INLINE convertT #-}
convertT :: (Vector v, VecElem v a, Vector w, VecElem w b)
         => ShapeL -> (v a -> w b) -> (ShapeL -> T v a -> w b) -> T v a -> T w b
convertT sh g _ t@(T ss o v) | Range lo n <- readRangeT sh t =
  T ss (o - lo) (g (vSlice lo n v))
convertT sh _ _ _ | 0 `elem` sh = emptyT sh
convertT sh _ gs t = broadcastT bs $ fromVectorT rsh $ gs rsh r
  where (bs, rsh, r) = dropBroadcastT sh t

-- The view broadcast along the dimensions flagged True, at stride 0, each other
-- dimension taking the next of the array's strides in order.
{-# INLINE broadcastT #-}
broadcastT :: [Bool] -> T v a -> T v a
broadcastT bc (T ats o v) = T (go bc ats) o v
  where go (True : bs) ss = 0 : go bs ss
        go (False : bs) (s : ss) = s : go bs ss
        go [] _ = []
        go (False : _) [] =
          error $
            "broadcastT: violated contract: fewer strides than dimensions "
            ++ "not broadcast " ++ show (bc, ats)

-- | A shape and how a list's length differs from the shape's size of n,
-- as 'vFromListExactN' gives it, for an error of fromList: a longer list
-- reads "more than n".
showShapeLength :: ShapeL -> Int -> LengthMismatch -> String
showShapeLength sh n TooLong = "(" ++ show sh ++ ",more than " ++ show n ++ ")"
showShapeLength sh _ (TooShort l) = show (sh, l)

-- | Whether no element of the list occurs in it twice.
allDistinct :: [Int] -> Bool
allDistinct (i : is) = i `notElem` is && allDistinct is
allDistinct [] = True

-- | Whether each element of the list is less than the next.
strictlyAscending :: [Int] -> Bool
strictlyAscending (x : xs@(y : _)) = x < y && strictlyAscending xs
strictlyAscending _ = True

-- Zip two arrays with a function.
{-# INLINE zipWithT #-}
zipWithT :: (Vector v, VecElem v a, VecElem v b, VecElem v c) =>
            ShapeL -> (a -> b -> c) -> T v a -> T v b -> T v c
zipWithT sh f t@(T ss _ v) t'@(T _ _ v') =
  case (vLength v, vLength v') of
    (1, 1) | 0 `notElem` sh ->
      -- If both vectors have length 1, then it's a degenerate case and it's better
      -- to operate on the single element directly, unless the view is empty and
      -- the element lies outside it.
      T ss 0 $ vSingleton $ f (vIndex v 0) (vIndex v' 0)
    (1, _) ->
      -- First vector has length 1, so use a map instead.
      mapT sh (vIndex v 0 `f` ) t'
    (_, 1) ->
      -- Second vector has length 1, so use a map instead.
      mapT sh (`f` vIndex v' 0) t
    (_, _) ->
      let cv  = toVectorT sh t
          cv' = toVectorT sh t'
      in  fromVectorT sh $ vZipWith f cv cv'

-- Zip three arrays with a function.
{-# INLINE zipWith3T #-}
zipWith3T :: (Vector v, VecElem v a, VecElem v b, VecElem v c, VecElem v d) =>
             ShapeL -> (a -> b -> c -> d) -> T v a -> T v b -> T v c -> T v d
zipWith3T sh f (T ss _ v) (T _ _ v') (T _ _ v'') |
  -- If all vectors have length 1, then it's a degenerate case and it's better
  -- to operate on the single element directly, unless the view is empty and
  -- the element lies outside it.
  vLength v == 1, vLength v' == 1, vLength v'' == 1, 0 `notElem` sh =
    T ss 0 $ vSingleton $ f (vIndex v 0) (vIndex v' 0) (vIndex v'' 0)
zipWith3T sh f t t' t'' = fromVectorT sh $ vZipWith3 f v v' v''
  where v   = toVectorT sh t
        v'  = toVectorT sh t'
        v'' = toVectorT sh t''

-- Zip four arrays with a function.
{-# INLINE zipWith4T #-}
zipWith4T :: (Vector v, VecElem v a, VecElem v b, VecElem v c, VecElem v d, VecElem v e) => ShapeL -> (a -> b -> c -> d -> e) -> T v a -> T v b -> T v c -> T v d -> T v e
zipWith4T sh f t t' t'' t''' = fromVectorT sh $ vZipWith4 f v v' v'' v'''
  where v   = toVectorT sh t
        v'  = toVectorT sh t'
        v'' = toVectorT sh t''
        v'''= toVectorT sh t'''

-- Zip five arrays with a function.
{-# INLINE zipWith5T #-}
zipWith5T :: (Vector v, VecElem v a, VecElem v b, VecElem v c, VecElem v d, VecElem v e, VecElem v f) => ShapeL -> (a -> b -> c -> d -> e -> f) -> T v a -> T v b -> T v c -> T v d -> T v e -> T v f
zipWith5T sh f t t' t'' t''' t'''' = fromVectorT sh $ vZipWith5 f v v' v'' v''' v''''
  where v   = toVectorT sh t
        v'  = toVectorT sh t'
        v'' = toVectorT sh t''
        v'''= toVectorT sh t'''
        v''''= toVectorT sh t''''

-- Do an arbitrary transposition.  The first argument should be
-- a permutation of the dimension, i.e., the numbers [0..r-1] in some order
-- (where r is the rank of the array).
{-# INLINE transposeT #-}
transposeT :: [Int] -> T v a -> T v a
transposeT is (T ss o v) = T (permute is ss) o v

-- Return all subarrays n dimensions down.
-- The shape argument should be a prefix of the array shape.
{-# INLINE subArraysT #-}
subArraysT :: ShapeL -> T v a -> [T v a]
subArraysT sh ten = sub sh ten []
  where sub [] t = (t :)
        sub (n:ns) t = foldr (.) id [sub ns (indexT t i) | i <- [0..n-1]]

-- Reverse the given dimensions.
{-# INLINE reverseT #-}
reverseT :: [Int] -> ShapeL -> T v a -> T v a
reverseT rs sh (T ats ao v) = T rts ro v
  where (ro, rts) = rev 0 sh ats
        rev !_ [] [] = (ao, [])
        rev r (m:ms) (t:ts) | r `elem` rs = (o + (m-1)*t, -t : ts')
                            | otherwise   = (o,            t : ts')
          where (o, ts') = rev (r+1) ms ts
        rev _ _ _ =
          error "reverseT: violated contract: not one stride per dimension"

-- Reduction of all array elements.
{-# INLINE reduceT #-}
reduceT :: (Vector v, VecElem v a) =>
           ShapeL -> (a -> a -> a) -> a -> T v a -> T v a
reduceT sh f z = scalarT . foldl' (vFold f) z . toVectorListT sh

-- Right fold via toListT.
{-# INLINE foldrT #-}
foldrT
  :: (Vector v, VecElem v a) => ShapeL -> (a -> b -> b) -> b -> T v a -> b
foldrT sh f z a = foldr f z (toListT sh a)

-- Traversal via toListT/fromListT.
{-# INLINE traverseT #-}
traverseT
  :: (Vector v, VecElem v a, VecElem v b, Applicative f)
  => ShapeL -> (a -> f b) -> T v a -> f (T v b)
traverseT sh f a = fmap (fromListT sh) (traverse f (toListT sh a))

-- Fast check if all elements are equal, agreeing with allSame.  Of two or
-- more elements, the first is compared with all, itself included, which
-- gives allSame's answer as long as an element unequal to itself, as NaN
-- is, is unequal to all others.
{-# INLINABLE allSameT #-}
allSameT :: (Vector v, VecElem v a, Eq a) => ShapeL -> T v a -> Bool
allSameT sh t@(T _ ao v)
  | product sh <= 1 = True
  -- A broadcast compares its element with itself, as allSame of its list
  -- does, which a NaN fails.
  | vLength v == 1 = x == x
  | otherwise =
    -- Order does not matter, so the unordered list, which is one slice
    -- for a dense view under any transposition.  The element at index
    -- zero sits at the offset, so no slice is held for it.  Only == evaluates
    -- it, and comparing it with itself first evaluates it before the fold:
    -- without that, allSameA of a dense array of 60000 equal Doubles ran 2 to
    -- 4 times the instructions, at -O1 on GHC HEAD 10.1.20261120 (2026-12-12),
    -- the element being unboxed again at every comparison.
    x == x && all (vAll (x ==)) (toUnorderedVectorListT sh t)
  where x = vIndex v ao

newtype Rect = Rect { unRect :: [String] }  -- A rectangle of text

toRect :: String -> Rect
toRect = Rect . lines

fromRect :: Rect -> String
fromRect (Rect ls) = unlines ls

-- Make each Rect be of size h * w
rectPad :: Int -> Int -> Rect -> Rect
rectPad h w (Rect ls) = Rect $ map padL ls ++ replicate (h - length ls) mt
  where mt = replicate w ' '
        padL s = replicate (w - length s) ' ' ++ s

-- Horizontal catenation.  Assumes input rectangle are padded.
-- Adds empty space between Rects.
hcatRect :: Rect -> Rect -> Rect
hcatRect (Rect xs) (Rect ys) = Rect $ zipWith (\ x y -> x ++ " " ++ y) xs ys

-- Vertical catenation.  Assumes input rectangle are padded.
-- Adds no space between Rects.
vcatRect :: Rect -> Rect -> Rect
vcatRect (Rect xs) (Rect ys) = Rect $ xs ++ ys

rectHeight :: Rect -> Int
rectHeight = length . unRect

-- Widest line
rectWidth :: Rect -> Int
rectWidth = maximum . (0:) . map length . unRect

-- Pretty-print an array as its elements laid out in rows by its shape,
-- which is not shown otherwise: arrays of shapes [3] and [1,3] print alike,
-- and every array with no elements has no rows, so prints as the same empty
-- box, or as nothing below prettyNormal, "()" at a precedence above 10.
ppT
  :: (Vector v, VecElem v a, Pretty a)
  => PrettyLevel -> Rational -> ShapeL -> T v a -> Doc
ppT l p sh = maybeParens (p > 10) . vcat' . map text . unRect . box boxMode . ppT_ (prettyShowL l) sh
  where boxMode | l >= prettyNormal = BoxMode True True True
                | otherwise = BoxMode False False False
        vcat' = foldl' ($+$) empty

ppT_
  :: (Vector v, VecElem v a)
  => (a -> String) -> ShapeL -> T v a -> Rect
ppT_ show_ sh t = showsT sh t'
  where ss = map (toRect . show_) $ toListT sh t
        maxH = maximum $ map rectHeight ss
        maxW = maximum $ map rectWidth ss
        ss' = map (rectPad maxH maxW) ss
        t' :: T [] Rect
        t' = T (tail (getStridesT sh)) 0 ss'

showsT :: [Int] -> T [] Rect -> Rect
showsT s      _ | 0 `elem` s = Rect []  -- no elements, no rows
showsT []     t = unScalarT t
showsT s@[_]  t = foldl1' hcatRect $ toListT s t
showsT (n:ns) t = foldl1' vcat' rs
  where vcat' x y = vcatRect x (vcatRect spc y)
        spc = Rect $ replicate (length ns - 1) (replicate (rectWidth (head rs)) ' ')
        rs = [ showsT ns (indexT t i) | i <- [0..n-1] ]

data BoxMode = BoxMode { _bmBars, _bmUnicode, _bmHeader :: Bool }

prettyBoxMode :: BoxMode
prettyBoxMode = BoxMode False False False

-- Possibly draw a box around a (padded) rectangle.
box :: BoxMode -> Rect -> Rect
box BoxMode{..} (Rect ls) =
  let bar | _bmUnicode = '\x2502'
          | otherwise = '|'
      dash | _bmUnicode = '\x2500'
           | otherwise = '-'
      ls' | _bmBars = map (\ l -> if null l then l else [bar] ++ l ++ [bar]) ls
          | otherwise = ls
      h = replicate (rectWidth (Rect ls)) dash
      t | _bmUnicode = "\x250c" ++ h ++ "\x2510"
        | otherwise = "+" ++ h ++ "+"
      b | _bmUnicode = "\x2514" ++ h ++ "\x2518"
        | otherwise = t
      ls'' | _bmHeader = [t] ++ ls' ++ [b]
           | otherwise = ls'
  in  Rect ls''

zipWithLong2 :: (a -> b -> b) -> [a] -> [b] -> [b]
zipWithLong2 f (a:as) (b:bs) = f a b : zipWithLong2 f as bs
zipWithLong2 _     _     bs  = bs

-- The padded array alone, without its shape, which each caller computes or
-- takes from its type.
{-# INLINABLE padT #-}
padT :: forall v a . (Vector v, VecElem v a)
     => a -> [(Int, Int)] -> ShapeL -> T v a -> T v a
padT v aps ash at
  | all (== (0, 0)) aps = at  -- no padding: the array itself
  | otherwise = fromVectorT ss $ vConcat $ pad' aps ash st at
  where pad' :: [(Int, Int)] -> ShapeL -> [Int] -> T v a -> [v a]
        pad' [] sh _ t = toVectorListT sh t
        pad' ((l,h):ps) (s:sh) (n:ns) t =
          [vReplicate (n*l) v] ++ concatMap (pad' ps sh ns . indexT t) [0..s-1] ++ [vReplicate (n*h) v]
        pad' _ _ _ _ = error $
          "padT: violated contract: padding list longer than the rank "
          ++ show (length aps, length ash)
        _ : st = getStridesT ss
        -- The padded shape, which fails on more pairs than dimensions even
        -- where an empty dimension stops pad' before the surplus pair.
        ss = padded aps ash
        padded ((l,h):ps) (s:sh) = let !x = l+s+h; !r = padded ps sh in x : r
        padded [] sh = sh
        padded _ [] = error $
          "padT: violated contract: padding list longer than the rank "
          ++ show (length aps, length ash)

-- Check if a reshape is just adding/removing some dimensions of
-- size 1, in which case it can be done by just manipulating
-- the strides.  Given the old strides, the old shapes, and the
-- new shape it will return the possible new strides.
simpleReshape :: [Int] -> ShapeL -> ShapeL -> Maybe [Int]
simpleReshape osts os ns
  | filter (1 /=) os == filter (1 /=) ns = Just $ loop ns sts'
    -- Old and new dimensions agree where they are not 1.
    where
      -- Get old strides for non-1 dimensions
      sts' = [ st | (st, s) <- zip osts os, s /= 1 ]
      -- Insert stride 0 for all 1 dimensions in new shape.
      loop [] [] = []
      loop (1:ss)     sts  = 0  : loop ss sts
      loop (_:ss) (st:sts) = st : loop ss sts
      loop _ _ = error $
        "simpleReshape: violated contract: not one stride per dimension "
        ++ show (osts, os, ns)
simpleReshape _ _ _ = Nothing

-- Note: assumes + is commutative&associative.
{-# INLINE sumT #-}
sumT :: (Vector v, VecElem v a, Num a) => ShapeL -> T v a -> a
sumT sh = sum . map vSum . toUnorderedVectorListT sh

-- Note: assumes * is commutative&associative.
{-# INLINE productT #-}
productT :: (Vector v, VecElem v a, Num a) => ShapeL -> T v a -> a
productT sh = product . map vProduct . toUnorderedVectorListT sh

-- Note: assumes max is commutative&associative.
{-# INLINE maximumT #-}
maximumT :: (Vector v, VecElem v a, Ord a) => ShapeL -> T v a -> a
maximumT sh t
  | l == 0 = error "maximumT: violated contract: empty view"
  | otherwise = maximum $ map vMaximum $ toUnorderedVectorListT sh t
  where !l = product sh

-- Note: assumes min is commutative&associative.
{-# INLINE minimumT #-}
minimumT :: (Vector v, VecElem v a, Ord a) => ShapeL -> T v a -> a
minimumT sh t
  | l == 0 = error "minimumT: violated contract: empty view"
  | otherwise = minimum $ map vMinimum $ toUnorderedVectorListT sh t
  where !l = product sh

{-# INLINE anyT #-}
anyT :: (Vector v, VecElem v a) => ShapeL -> (a -> Bool) -> T v a -> Bool
anyT sh p = or . map (vAny p) . toUnorderedVectorListT sh

{-# INLINE allT #-}
allT :: (Vector v, VecElem v a) => ShapeL -> (a -> Bool) -> T v a -> Bool
allT sh p = and . map (vAll p) . toUnorderedVectorListT sh

{-# INLINE updateT #-}
updateT :: (Vector v, VecElem v a) => ShapeL -> T v a -> [([Int], a)] -> T v a
updateT sh t us = T ss 0 $ vUpdate (toVectorT sh t) $ map ix us
  where _ : ss = getStridesT sh
        ix (is, a) = (sum $ zipWith (*) is ss, a)

{-# INLINE generateT #-}
generateT :: (Vector v, VecElem v a) => ShapeL -> ([Int] -> a) -> T v a
generateT sh f = T ss 0 $ vGenerate s g
  where s : ss = getStridesT sh
        g i = f (toIx ss i)
        toIx [] _ = []
        toIx (n:ns) i = q : toIx ns r where (q, r) = quotRem i n

{-# INLINE iterateNT #-}
iterateNT :: (Vector v, VecElem v a) => Int -> (a -> a) -> a -> T v a
iterateNT n f x = fromListT [n] $ take n $ iterate f x

{-# INLINE iotaT #-}
iotaT :: (Vector v, VecElem v a, Num a) => Int -> T v a
-- evaluated, as a boxed vGenerate would not
iotaT n = fromVectorT [n] $
  vFromListN n [ x | i <- [0 .. n - 1], let !x = fromIntegral i ]

-------

-- | Permute the elements of a list, the first argument is indices into the original list.
-- Strict in the result's spine and in every element it selects, which every
-- caller here can afford, all permuting 'Int's.
{-# INLINE permute #-}
permute :: [Int] -> [a] -> [a]
permute is xs = go is
  where go [] = []
        go (i : is') = let !y = ix xs i; !r = go is' in y : r
        ix (y : _) 0 = y
        ix (_ : ys) k = ix ys (k - 1)
        ix [] _ = error "permute: violated contract: index out of range"

{-# INLINABLE allSame #-}
allSame :: (Eq a) => [a] -> Bool
allSame [] = True
allSame (x : xs) = all (x ==) xs

-- | Get the value of a type level Nat.
-- Use with explicit type application, i.e., @valueOf \@42@
{-# INLINE valueOf #-}
valueOf :: forall n i . (KnownNat n, Num i) => i
valueOf = fromInteger $ natVal (Proxy :: Proxy n)
