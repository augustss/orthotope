-- Every operation of a Shaped module, included by OpsShaped once a vector kind
-- and a size with ARR the module of the kind, OPS its list on a view in a form,
-- SH the shape, ROWS its rows, SIZE the size's other values, IARR the kind's
-- internal module, CONV the module of the kind convert converts to, BOXED or
-- STORABLE defined at those kinds, CD and CR the kind's Dynamic and Ranked
-- modules at the boxed and Storable kinds, and SHT, FLAT, ROW1, SL, CAT, NN,
-- SHR, SLR, SHW, SH3, SH13, SH5, SHB, SHO, WINO, COL1, EMP, SLNR, SLC, SLA,
-- SLW, SLB, SLZ, TW4 to TW6 and TWN the type arguments of the size.  After an
-- operation's call come its calls on other inputs, each named for the operation
-- and the input; at ROWS 0 only the calls an empty array takes, on every view
-- but the window, whose type has no array of no rows.
OPS :: Form -> View -> [Call]
OPS form view =
  [ callOnce "size" (\ a -> ARR.size a) t
  , callOnce "shapeL" (\ a -> ARR.shapeL a) t
  , callOnce "rank" (\ a -> ARR.rank a) t
  , call "toList" (\ a -> sum (ARR.toList a)) t
  , callOnce "fromList" (\ xs -> ARR.fromList @SH xs)
                        (take (ROWS * cols) elemsFrom)
  , callOnce "fromList.map" (\ xs -> ARR.fromList @SH (map (+ 1) xs))
                            (take (ROWS * cols) elemsFrom)
  , call "toVector" (\ a -> ARR.toVector a) t
#if ROWS > 0
  , callOnce "toVector.word8" (\ a -> ARR.toVector a) w8
  , callOnce "toVector.int16" (\ a -> ARR.toVector a) i16
  , callOnce "toVector.bool" (\ a -> ARR.toVector a) bo
  , callOnce "toVector.double" (\ a -> ARR.toVector a) db
  , callOnce "toVector.complex" (\ a -> ARR.toVector a) cx
#endif
  , call "toUnorderedVectorT"
         (\ (IARR.A a@(SG.A u)) -> I.toUnorderedVectorT (SG.shapeL a) u) t
#if ROWS > 0
  , callOnce "toUnorderedVectorT.short"
         (\ (IARR.A a@(SG.A u)) -> I.toUnorderedVectorT (SG.shapeL a) u) t2
#endif
  , call "toUnorderedVectorListT"
         (\ (IARR.A a@(SG.A u)) -> I.toUnorderedVectorListT (SG.shapeL a) u) t
  , callOnce "fromVector" (\ v -> ARR.fromVector @SH v) (ARR.toVector d)
  , call "normalize" (\ a -> ARR.normalize a) t
  , call "force" (\ a -> ARR.force a) t
  , call "force.rank5" (\ a -> ARR.force a) tx
  , call "force.narrow" (\ a -> ARR.force a) tnr
#if ROWS > 0
  , call "force.window" (\ a -> ARR.force (ARR.window @Win a)) t
#endif
  , callOnce "scalar" (\ x -> ARR.scalar x) x0
  , callOnce "unScalar" (\ a -> ARR.unScalar a) (ARR.scalar x0)
  , callOnce "constant" (\ x -> ARR.constant @SH x) x0
  , call "reshape" (\ a -> ARR.reshape @FLAT a) t
#if ROWS > 0
  , callOnce "reshape.scalar" (\ a -> ARR.reshape @Sh0 a) t11
  , call "stretch" (\ a -> ARR.stretch @SH a) r1
  , call "stretchOuter" (\ a -> ARR.stretchOuter a `asTypeOf` t) r1
#endif
  , call "transpose" (\ a -> ARR.transpose @Perm a) t
#if ROWS > 0
  , call "index" (\ a -> ARR.index a irow) t
#endif
  -- Every element read through two indexes, the row index i varying
  -- fastest so that each element takes its own row: with j fastest, one
  -- row served a whole row of elements.
  , call "indexIndex"
         (\ a -> sum [ ARR.unScalar (ARR.index (ARR.index a i) j)
                     | j <- [0 .. cols - 1], i <- [0 .. ROWS - 1] ]) t
  , call "pad" (\ a -> ARR.pad @Pads 0 a) t
  , callOnce "pad.none" (\ a -> ARR.pad @Pads0 0 a `asTypeOf` t) t
  , call "pad.outer" (\ a -> ARR.pad @Pads1 0 a) t
#if ROWS > 0
  , callOnce "pad.outer.double" (\ a -> ARR.pad @Pads1 0 a) db
#endif
  , call "pad.rank3" (\ a -> ARR.pad @Pads3 0 a) t31
  , call "mapA" (\ a -> ARR.mapA (+ 1) a) t
  , call "mapA.column" (\ a -> ARR.mapA (+ 1) a) tc
#if ROWS > 0
  , callOnce "mapA.short" (\ a -> ARR.mapA (+ 1) a) t2t
  , callOnce "mapA.short.rank3" (\ a -> ARR.mapA (+ 1) a) t2w
#endif
  , call "zipWithA" (\ (a, b) -> ARR.zipWithA (+) a b) (t, tn)
  , call "zipWithA.singleR" (\ a -> ARR.zipWithA (+) a c) t
  , call "zipWith3A" (\ (a, b) -> ARR.zipWith3A (\ x y z -> x + y + z) a b a)
                     (t, tn)
  , call "zipWith3A.singleR"
         (\ a -> ARR.zipWith3A (\ x y z -> x + y + z) a c c) t
  , call "zipWith4A" (\ (a, b) -> ARR.zipWith4A (\ x y z u -> x + y + z + u)
                                               a b a b) (t, tn)
  , call "zipWith5A" (\ (a, b) -> ARR.zipWith5A
                                   (\ x y z u w -> x + y + z + u + w)
                                   a b a b a) (t, tn)
  , call "append" (\ (a, b) -> ARR.append a b) (t, tn)
#if ROWS > 0
  , callOnce "append.emptyL" (\ a -> ARR.append e a) t
  , callOnce "append.emptyR" (\ a -> ARR.append a e) t
  , callOnce "append.double" (\ a -> ARR.append a a) db
#endif
  , call "concatOuter" (\ (a, b) -> ARR.concatOuter @CAT [a, b]) (t, tn)
  , callOnce "concatOuter.one" (\ a -> ARR.concatOuter @ROWS [a]) t
#if ROWS > 0
  -- Each row by index and reshape, where the other families slice it: the
  -- offsets of a Shaped slice are types, and i is known only at run time.
  , call "concatOuter.map"
         (\ a -> ARR.concatOuter @ROWS
                   (map (\ i -> ARR.reshape @ROW1 (ARR.index a i))
                        [0 .. ROWS - 1]))
         t
#endif
  , call "ravel" (\ a -> ARR.ravel a) (ARR.unravel t)
#if ROWS > 0
  , call "ravel.one" (\ a -> ARR.ravel a) (ARR.unravel t1)
  , callOnce "ravel.rev" (\ a -> ARR.ravel a) (B.rev @(Vec 0) (ARR.unravel t))
#endif
  , call "unravel" (\ a -> ARR.unravel a) t
#if ROWS > 0
  , call "unravel.one" (\ a -> ARR.unravel a) t1
  , call "window" (\ a -> ARR.window @Win a) t
#endif
  -- No window.zero: Shaped's window, whose sizes are types, has no run-time arm
  -- for a window of 0.
  , call "stride" (\ a -> ARR.stride @Str22 a) t
  , call "stride.outer" (\ a -> ARR.stride @Str2 a) t
  , call "rotate" (\ a -> ARR.rotate @0 @2 a) t
  , callOnce "rotate.one" (\ a -> ARR.rotate @1 @1 a) t
  , call "rotate.inner" (\ a -> ARR.rotate @1 @2 a) t
#if ROWS > 0
  , call "slice" (\ a -> ARR.slice @SL a) t
#endif
  , call "rerank" (\ a -> ARR.rerank @1
                          (\ r -> ARR.scalar (ARR.sumA (r `asTypeOf` row)))
                          a)
                  t
#if ROWS > 0
  , call "rerank.one" (\ a -> ARR.rerank @1
                              (\ r -> ARR.scalar (ARR.sumA (r `asTypeOf` row)))
                              a)
                      t1
#endif
  , call "rerank2" (\ (a, b) -> ARR.rerank2 @1
                           (\ x y -> ARR.zipWithA (+) (x `asTypeOf` row) y) a b)
                   (t, tn)
#if ROWS > 0
  , call "rerank2.one" (\ a -> ARR.rerank2 @1
                               (\ x y -> ARR.zipWithA (+) (x `asTypeOf` row) y)
                               a a)
                       t1
#endif
  , call "rev" (\ a -> ARR.rev @Rev01 a) t
  , call "reduce" (\ a -> ARR.reduce (+) 0 a) t
  , call "foldrA" (\ a -> ARR.foldrA (+) 0 a) t
  , call "traverseA"
         (\ a -> runIdentity (ARR.traverseA (\ x -> Identity (x + 1)) a)) t
  , call "allSameA" (\ a -> ARR.allSameA a) same
#if ROWS > 0
  , callOnce "allSameA.tiers" (\ a -> ARR.allSameA a) tw
  , callOnce "allSameA.short" (\ a -> ARR.allSameA a) s2
  , callOnce "allSameA.bool" (\ a -> ARR.allSameA a) fls
  , callOnce "allSameA.int16" (\ a -> ARR.allSameA a) i16a
#endif
  , call "sumA" (\ a -> ARR.sumA a) t
  , call "productA" (\ a -> ARR.productA a) t
#if ROWS > 0
  , callOnce "sumA.short" (\ a -> ARR.sumA a) t2
  , callOnce "sumA.stride2" (\ a -> ARR.sumA a) ta
  , callOnce "sumA.word8" (\ a -> ARR.sumA a) w8
  , callOnce "sumA.int16" (\ a -> ARR.sumA a) i16
  , callOnce "productA.word8" (\ a -> ARR.productA a) w8
  , callOnce "productA.int16" (\ a -> ARR.productA a) i16
  , call "maximumA" (\ a -> ARR.maximumA a) t
  , callOnce "maximumA.one" (\ a -> ARR.maximumA a) t11
  , callOnce "maximumA.short" (\ a -> ARR.maximumA a) t2
  , call "maximumA.rank5" (\ a -> ARR.maximumA a) tx
  , call "minimumA" (\ a -> ARR.minimumA a) t
  , callOnce "minimumA.short" (\ a -> ARR.minimumA a) t2
#endif
  , call "anyA" (\ a -> ARR.anyA (> 2) a) t
#if ROWS > 0
  , callOnce "anyA.short" (\ a -> ARR.anyA (> 2) a) t2
#endif
  , call "allA" (\ a -> ARR.allA (< 2) a) t
#if ROWS > 0
  , callOnce "allA.short" (\ a -> ARR.allA (< 2) a) t2
#endif
  , call "broadcast" (\ a -> ARR.broadcast @Bc123 @SHB a) t3
#if ROWS > 0
  , call "update" (\ a -> ARR.update a [(ielem, 9)]) t
#endif
  , callOnce "update.none" (\ a -> ARR.update a []) t
  -- A pair per perPair elements built in each call, the list depending on its
  -- array so that it is not floated out of the loop.
  , call "update2000"
         (\ a -> ARR.update a [ ([i `quot` cols, i `rem` cols], fromIntegral i)
                              | i <- [0 .. ARR.size a `quot` perPair - 1] ]) t
  , callOnce "generate" (\ k -> ARR.generate (\ ix -> fromIntegral (sum ix + k))
                              `asTypeOf` t)
                      0
  , callOnce "generate.scalar"
             (\ k -> ARR.generate (\ ix -> fromIntegral (sum ix + k))
                       :: ARR.Array Sh0 Double)
             0
  , callOnce "iterateN" (\ x -> ARR.iterateN @NN (+ 1) x) x0
  , callOnce "iota" (\ k -> iota k) (ROWS * cols :: Int)
#ifdef STORABLE
  , call "bitcast" (\ a -> ARR.bitcast a :: ARR.Array SH Int64) t
#endif
  , call "convert" (\ a -> convert a :: CONV.Array SH Double) t
  , call "convertE" (\ a -> convertE a :: Either String (CONV.Array SH Double))
                    t
  , call "convert.rank5" (\ a -> convert a :: CONV.Array SH5 Double) tx
  , call "convert.column" (\ a -> convert a :: CONV.Array COL1 Double) tc
#if defined(BOXED) || defined(STORABLE)
  , callOnce "convert.dynamic" (\ a -> convert a :: CD.Array Double) t
  , callOnce "convertE.dynamic"
             (\ a -> convertE a :: Either String (CD.Array Double)) t
  , callOnce "convert.ranked" (\ a -> convert a :: CR.Array 2 Double) t
  , callOnce "convertE.ranked"
             (\ a -> convertE a :: Either String (CR.Array 2 Double)) t
#endif
#ifdef BOXED
  , call "convert.unboxed" (\ a -> convert a :: U.Array SH Double) t
  , call "convertE.unboxed"
         (\ a -> convertE a :: Either String (U.Array SH Double)) t
#endif
  , callOnce "convert.g" (\ a -> convert a `asTypeOf` IARR.unA a) t
  , callOnce "convertE.g" (\ a -> convertE a `asTypeOf` Right (IARR.unA a)) t
  , call "==" (\ (a, b) -> (a == b, b == a)) (t, tn)
  , call "==.g" (\ (a, b) -> (a == b, b == a)) (IARR.unA t, IARR.unA tn)
  -- No ==.shapes: the type of Shaped's == gives its two arrays one shape.
#if ROWS > 0
  , call "==.rank1" (\ (a, b) -> a == b) (row, rown)
#endif
  , call "==.rank3" (\ (a, b) -> a == b) (t3, t3n)
  , call "==.rank3.rev" (\ (a, b) -> a == b)
                        (ARR.rev @Rev2 t3, ARR.rev @Rev2 t3n)
  , call "==.rank5" (\ (a, b) -> a == b) (tx, txn)
#if ROWS > 0
  , call "==.units" (\ (a, b) -> a == b) (t1, r1)
#endif
  , call "/=" (\ (a, b) -> (a /= b, b /= a)) (t, tn)
  , call "/=.g" (\ (a, b) -> (a /= b, b /= a)) (IARR.unA t, IARR.unA tn)
  , call "compare" (\ (a, b) -> (compare a b, compare b a)) (t, tn)
  , call "compare.g" (\ (a, b) -> (compare a b, compare b a))
                     (IARR.unA t, IARR.unA tn)
#if ROWS > 0
  , call "<" (\ (a, b) -> (a < b, b < a)) (t, tu)
  , call "<.g" (\ (a, b) -> (a < b, b < a)) (IARR.unA t, IARR.unA tu)
  , callOnce "<=" (\ (a, b) -> (a <= b, b <= a)) (t, tu)
  , callOnce "<=.g" (\ (a, b) -> (a <= b, b <= a)) (IARR.unA t, IARR.unA tu)
  , callOnce ">" (\ (a, b) -> (a > b, b > a)) (t, tu)
  , callOnce ">.g" (\ (a, b) -> (a > b, b > a)) (IARR.unA t, IARR.unA tu)
  , callOnce ">=" (\ (a, b) -> (a >= b, b >= a)) (t, tu)
  , callOnce ">=.g" (\ (a, b) -> (a >= b, b >= a)) (IARR.unA t, IARR.unA tu)
  , callOnce "max" (\ (a, b) -> (max a b, max b a)) (t, tu)
  , callOnce "max.g" (\ (a, b) -> (max a b, max b a)) (IARR.unA t, IARR.unA tu)
  , callOnce "min" (\ (a, b) -> (min a b, min b a)) (t, tu)
  , callOnce "min.g" (\ (a, b) -> (min a b, min b a)) (IARR.unA t, IARR.unA tu)
#endif
  , call "rnf" id t
#ifdef BOXED
  , call "fmap" (\ a -> fmap (+ 1) a) t
  , call "<$" (\ a -> x0 <$ a) t
  , call "fold" (\ a -> fold a) (fmap Sum t)
  , call "foldr" (\ a -> foldr (+) 0 a) t
  , callOnce "length" (\ a -> length a) t
  , callOnce "null" (\ a -> null a) t
  , call "traverse" (\ a -> runIdentity (traverse (\ x -> Identity (x + 1)) a))
                    t
  , call "sequenceA" (\ a -> runIdentity (sequenceA a)) (fmap Identity t)
  , callOnce "pure" (\ x -> pure x `asTypeOf` t) x0
  , call "<*>" (\ a -> pure (+ 1) <*> a) t
  , call "liftA2" (\ (a, b) -> A.liftA2 (+) a b) (t, tn)
#endif
  ]
 where
  Size {..} = SIZE
  x0 = 1.5 :: Double
  d = ARR.fromList @SHT (take (ROWS * cols) elemsFrom)
  t = formed (viewOf elemsFrom)
  -- The view in the vector's order; an array of one element at stride 0
  -- throughout; the view under a dimension of two elements at stride 0, and
  -- among five dimensions, the outermost of one element and two between its
  -- own two, of two elements at stride 0 and of one, each beside its order's
  -- so; the view under a dimension of one element; the view less its last
  -- column, its rows of the other parity; and the view's first column, its
  -- inner dimension of one element.
  tn = ARR.normalize t
  c = ARR.constant @SH x0
  t3 = ARR.broadcast @Bc12 @SH3 t
  t3n = ARR.broadcast @Bc12 @SH3 tn
  tx = ARR.broadcast @Bc14 @SH5 t
  txn = ARR.broadcast @Bc14 @SH5 tn
  t31 = ARR.broadcast @Bc12 @SH13 t
  tnr = ARR.slice @SLNR t
  tc = ARR.slice @SLC t
  -- The view's first row, its type used by rows at every ROWS and its value
  -- only by rows under ROWS > 0.
  row = ARR.index t 0
#if ROWS > 0
  -- The view's first two rows, which lie in its vector as runs of two elements,
  -- a row's length of them, on the one view their calls run on, and those rows
  -- as columns, so that each run is a row; the first two rows of the view of
  -- elements all alike; the first and the third of the view's rows as columns,
  -- so that a row's two elements lie two apart; and, of the view transposed,
  -- rows cut out of wider ones at elements of one byte, at elements of two, at
  -- Bools and at Bools all alike.
  t2 = ARR.slice @Sl2 t
  t2t = ARR.transpose @Perm t2
  s2 = ARR.slice @Sl2 same
  ta = ARR.stride @Str12 (ARR.slice @SLA (ARR.transpose @Perm t))
  es = ARR.toList (ARR.transpose @Perm t)
  w8 = ARR.slice @SLW (ARR.fromList @SHT (whole es :: [Word8]))
  i16 = ARR.slice @SLW (ARR.fromList @SHT (whole es :: [Int16]))
  bo = ARR.slice @SLB (ARR.fromList @SHT (map (> 0.5) es :: [Bool]))
  fls = ARR.slice @SLW (ARR.fromList @SHT (map (> 2) es :: [Bool]))
  -- The view's first two rows as columns in windows of two, three axes whose
  -- rows are the runs of two elements; and, of the view transposed, rows cut
  -- out of wider ones at Int16s all alike, at Doubles, at the length of the
  -- Bools that differ, and, shorter, at Complex Doubles.
  t2w = ARR.window @(Vec 2) t2t
  i16a = ARR.slice @SLW (ARR.fromList @SHT (map (const 7) es :: [Int16]))
  db = ARR.slice @SLB (ARR.fromList @SHT es)
  cx = ARR.slice @SLZ (ARR.fromList @SHT (map (:+ 1) es :: [Complex Double]))
  -- The view's first row alone, its first element alone, the view with an
  -- element changed, an array of no rows to append the view to, its first row
  -- reshaped to the view's rank, and the first row of the view's order.
  t1 = ARR.slice @Sl1 t
  t11 = ARR.slice @Sl11 t
  tu = ARR.update t [(ielem, 9)]
  e = ARR.fromList @EMP []
  r1 = ARR.reshape @ROW1 row
  rown = ARR.index tn 0
  -- Windows of windows: seven dimensions at stride 1, their lengths in two
  -- tiers, up to 5 and from 32.
  tw = ARR.window @(Vec 2) (ARR.window @(Vec 3) (ARR.window @(Vec 4)
         (ARR.window @TW4 (ARR.window @TW5 (ARR.window @TW6
           (ARR.fromList @TWN (take twn elemsFrom)))))))
#endif
  same = formed (viewOf (repeat x0))
  -- The normalized copy built from the view as a list, not by normalize, so
  -- that the test of the rows checks normalize against another route.
  formed a = case form of
    Viewed -> a
    Normalized -> ARR.fromList (ARR.toList a)
  viewOf :: [Double] -> ARR.Array SH Double
  viewOf xs = case view of
    Dense -> ARR.fromList @SH (take (ROWS * cols) xs)
    Strided -> ARR.transpose @Perm (ARR.fromList @SHT (take (ROWS * cols) xs))
    Runs -> ARR.slice @SLR (ARR.fromList @SHR (take (ROWS * (cols + 2)) xs))
    Scaled -> ARR.stride @Str12 (ARR.fromList @SHW (take (ROWS * 2 * cols) xs))
    Bcastmid -> ARR.stretch @SH (ARR.fromList @ROW1 (take cols xs))
    Flip -> ARR.rev @Rev1 (ARR.fromList @SH (take (ROWS * cols) xs))
#if ROWS > 0
    Window -> ARR.window @WINO
                     (ARR.fromList @SHO (take (ROWS + cols - 1) xs))
#else
    Window -> error "viewOf: a window of no rows has no type"
#endif
    Bcast -> ARR.stretch @SH (ARR.fromList @COL1 (take ROWS xs))
    Scalar -> ARR.constant @SH (sum (take 1 xs))
  -- The size comes at run time: of a size known statically, full laziness
  -- would make the array a constant computed once.  The row gives the
  -- vector: the array's type holds the size, known only inside the case.
  iota k = case someNatVal (toInteger k) of
    Just (SomeNat p) -> ARR.toVector (ARR.iota `sizedBy` p)
    Nothing -> error "iota: negative size"
  sizedBy :: ARR.Array (Vec m) Double -> Proxy m -> ARR.Array (Vec m) Double
  sizedBy a _ = a
