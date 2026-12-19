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

{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
module Data.Array.Convert(Convert(..)) where
import Data.Proxy
import qualified Data.Vector as V
import qualified Data.Vector.Generic as VG
import qualified Data.Vector.Unboxed as VU
import qualified Data.Vector.Storable as VS
import GHC.TypeLits(KnownNat, natVal)

import qualified Data.Array.Internal as I
import qualified Data.Array.Internal.Dynamic as D
import qualified Data.Array.Internal.DynamicG as DG
import qualified Data.Array.Internal.DynamicS as DS
import qualified Data.Array.Internal.DynamicU as DU
import qualified Data.Array.Internal.Ranked as R
import qualified Data.Array.Internal.RankedG as RG
import qualified Data.Array.Internal.RankedS as RS
import qualified Data.Array.Internal.RankedU as RU
import qualified Data.Array.Internal.Shaped as S
import qualified Data.Array.Internal.ShapedG as SG
import qualified Data.Array.Internal.ShapedS as SS
import qualified Data.Array.Internal.ShapedU as SU
import Data.Array.Internal.Shape(Shape(..))

-- A view converted between the vector package's boxings.
{-# INLINE boxingT #-}
boxingT :: (VG.Vector v a, VG.Vector w a, I.Vector v, I.VecElem v a,
            I.Vector w, I.VecElem w a)
        => [Int] -> I.T v a -> I.T w a
boxingT sh = I.convertT sh V.convert (\ sh' t -> V.convert (I.toVectorT sh' t))

class Convert a b where
  -- | Convert between two array types.
  -- If both arrays have the same flavor of boxing this is a O(1)
  -- operation. Conversion between different boxing is a O(n) operation.
  convert  :: a -> b
  -- | Convert between two array types if possible, or return error message.
  convertE :: a -> Either String b
  {-# INLINE convert #-}
  convert = either error id . convertE
  {-# INLINE convertE #-}
  convertE = Right . convert
  {-# MINIMAL convert | convertE #-}

-- Whether a shape is the one the type gives. Monomorphic, so that no client
-- calls base's list equality with Integer's dictionary.
sameShape :: [Int] -> [Integer] -> Bool
sameShape (x : xs) (y : ys) = toInteger x == y && sameShape xs ys
sameShape [] [] = True
sameShape _ _ = False

-- The checks of a conversion to a Shaped array: the shape against the type's,
-- then the type's against the check of 'shapeP', made once a dictionary.
shapedE :: Shape sh => Proxy sh -> [Int] -> r -> Either String r
shapedE p sh r | not (sameShape sh ns) = Left $ "convert: shape mismatch "
                                                ++ show (sh, ns)
               | not (validP p) = Left $ "convert: bad shape " ++ show ns
               | otherwise = Right r
  where ns = natsP p

-- The check of a conversion to a Ranked array: the shape's rank against the
-- type's.
rankedE :: KnownNat n => Proxy n -> [Int] -> r -> Either String r
rankedE p sh r
  | toInteger (length sh) /= n =
      Left $ "convert: rank mismatch " ++ show (sh, n)
  | otherwise = Right r
  where n = natVal p

-- We write these instances like "instance (a ~ b) => Convert (X a) (Y b)" so
-- that instance resolution will commit to them as soon as it knows the array
-- types, and then introduce an equality constraint on the element types.  This
-- way, if you call 'convert' on an array, type inference can propagate the
-- element type across the conversion.  If we wrote them like  "instance
-- Convert (X a) (Y a)" instead, they'd not be selected until the element types
-- of both arrays are determined to be the same by other means, which would
-- lead to unnecessary ambiguity errors.
--
-- The conversions between boxings are INLINE, or INLINABLE in Shaped, so that
-- a client specialises them at its element type: their worker, with
-- 'I.convertT' inlined into it, is too big for an unfolding of its own.
-- Without the pragmas they were called with the element's dictionary,
-- and converting a dense array of 60000 Doubles, at -O1 on GHC HEAD
-- 10.1.20261120 (2026-12-12), ran 2 to 18 times the instructions
-- and allocated 1.5 to 12 times as much.

-----

instance (a ~ b, DU.Unbox a) => Convert (D.Array a) (DU.Array b) where
  {-# INLINE convert #-}
  convert (D.A (DG.A sh t)) = DU.A (DG.A sh (boxingT sh t))

instance (a ~ b, DU.Unbox a) => Convert (DU.Array a) (D.Array b) where
  {-# INLINE convert #-}
  convert (DU.A (DG.A sh t)) = D.A (DG.A sh (boxingT sh t))

-----

instance (a ~ b, DS.Unbox a) => Convert (D.Array a) (DS.Array b) where
  {-# INLINE convert #-}
  convert (D.A (DG.A sh t)) = DS.A (DG.A sh (boxingT sh t))

instance (a ~ b, DS.Unbox a) => Convert (DS.Array a) (D.Array b) where
  {-# INLINE convert #-}
  convert (DS.A (DG.A sh t)) = D.A (DG.A sh (boxingT sh t))

-----

-- As above with the element types, we arrange to select the Convert instance
-- before the ranks are known to be equal, then constrain them to be equal.

instance (a ~ b, n ~ m, RU.Unbox a) => Convert (R.Array n a) (RU.Array m b) where
  {-# INLINE convert #-}
  convert (R.A (RG.A sh t)) = RU.A (RG.A sh (boxingT sh t))

instance (a ~ b, n ~ m, RU.Unbox a) => Convert (RU.Array n a) (R.Array m b) where
  {-# INLINE convert #-}
  convert (RU.A (RG.A sh t)) = R.A (RG.A sh (boxingT sh t))

-----

instance (a ~ b, n ~ m, RS.Unbox a) => Convert (R.Array n a) (RS.Array m b) where
  {-# INLINE convert #-}
  convert (R.A (RG.A sh t)) = RS.A (RG.A sh (boxingT sh t))

instance (a ~ b, n ~ m, RS.Unbox a) => Convert (RS.Array n a) (R.Array m b) where
  {-# INLINE convert #-}
  convert (RS.A (RG.A sh t)) = R.A (RG.A sh (boxingT sh t))

-----

instance (a ~ b, n ~ m, SU.Unbox a, S.Shape n)
         => Convert (S.Array n a) (SU.Array m b) where
  {-# INLINABLE convert #-}
  convert (S.A g@(SG.A t)) = SU.A (SG.A (boxingT (SG.shapeL g) t))

instance (a ~ b, n ~ m, SU.Unbox a, S.Shape n)
         => Convert (SU.Array n a) (S.Array m b) where
  {-# INLINABLE convert #-}
  convert (SU.A g@(SG.A t)) = S.A (SG.A (boxingT (SG.shapeL g) t))

-----

instance (a ~ b, n ~ m, SS.Unbox a, S.Shape n)
         => Convert (S.Array n a) (SS.Array m b) where
  {-# INLINABLE convert #-}
  convert (S.A g@(SG.A t)) = SS.A (SG.A (boxingT (SG.shapeL g) t))

instance (a ~ b, n ~ m, SS.Unbox a, S.Shape n)
         => Convert (SS.Array n a) (S.Array m b) where
  {-# INLINABLE convert #-}
  convert (SS.A g@(SG.A t)) = S.A (SG.A (boxingT (SG.shapeL g) t))

-----

instance (a ~ b) => Convert (R.Array n a) (D.Array b) where
  convert (R.A (RG.A sh t)) = D.A (DG.A sh t)

instance (a ~ b, KnownNat n) => Convert (D.Array a) (R.Array n b) where
  convertE (D.A (DG.A sh t)) = rankedE (Proxy :: Proxy n) sh $ R.A (RG.A sh t)

instance (a ~ b, S.Shape sh) => Convert (S.Array sh a) (D.Array b) where
  convert (S.A a@(SG.A t)) = D.A (DG.A (SG.shapeL a) t)

instance (a ~ b, S.Rank sh ~ n, S.Shape sh) => Convert (S.Array sh a) (R.Array n b) where
  convert (S.A a@(SG.A t)) = R.A (RG.A (SG.shapeL a) t)

instance (a ~ b, S.Shape sh) => Convert (D.Array a) (S.Array sh b) where
  convertE (D.A (DG.A sh t)) = shapedE (Proxy :: Proxy sh) sh $ S.A (SG.A t)

instance (a ~ b, S.Rank sh ~ n, S.Shape sh) => Convert (R.Array n a) (S.Array sh b) where
  convertE (R.A (RG.A sh t)) = shapedE (Proxy :: Proxy sh) sh $ S.A (SG.A t)

------

instance (a ~ b) => Convert (RS.Array n a) (DS.Array b) where
  convert (RS.A (RG.A sh t)) = DS.A (DG.A sh t)

instance (a ~ b, KnownNat n) => Convert (DS.Array a) (RS.Array n b) where
  convertE (DS.A (DG.A sh t)) = rankedE (Proxy :: Proxy n) sh $ RS.A (RG.A sh t)

instance (a ~ b, SS.Shape sh) => Convert (SS.Array sh a) (DS.Array b) where
  convert (SS.A a@(SG.A t)) = DS.A (DG.A (SG.shapeL a) t)

instance (a ~ b, SS.Rank sh ~ n, SS.Shape sh) => Convert (SS.Array sh a) (RS.Array n b) where
  convert (SS.A a@(SG.A t)) = RS.A (RG.A (SG.shapeL a) t)

instance (a ~ b, SS.Shape sh) => Convert (DS.Array a) (SS.Array sh b) where
  convertE (DS.A (DG.A sh t)) = shapedE (Proxy :: Proxy sh) sh $ SS.A (SG.A t)

instance (a ~ b, SS.Rank sh ~ n, SS.Shape sh) => Convert (RS.Array n a) (SS.Array sh b) where
  convertE (RS.A (RG.A sh t)) = shapedE (Proxy :: Proxy sh) sh $ SS.A (SG.A t)

------

instance (a ~ b) => Convert (D.Array a) (DG.Array V.Vector b) where
  convert (D.A a) = a

instance (a ~ b) => Convert (DU.Array a) (DG.Array VU.Vector b) where
  convert (DU.A a) = a

instance (a ~ b) => Convert (DS.Array a) (DG.Array VS.Vector b) where
  convert (DS.A a) = a

------

instance (a ~ b, n ~ m) => Convert (R.Array n a) (RG.Array m V.Vector b) where
  convert (R.A a) = a

instance (a ~ b, n ~ m) => Convert (RU.Array n a) (RG.Array m VU.Vector b) where
  convert (RU.A a) = a

instance (a ~ b, n ~ m) => Convert (RS.Array n a) (RG.Array m VS.Vector b) where
  convert (RS.A a) = a

------

instance (a ~ b, s ~ t) => Convert (S.Array s a) (SG.Array t V.Vector b) where
  convert (S.A a) = a

instance (a ~ b, s ~ t) => Convert (SU.Array s a) (SG.Array t VU.Vector b) where
  convert (SU.A a) = a

instance (a ~ b, s ~ t) => Convert (SS.Array s a) (SG.Array t VS.Vector b) where
  convert (SS.A a) = a

------

-- XXX need more conversions.
