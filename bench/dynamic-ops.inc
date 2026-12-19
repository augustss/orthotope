-- Every operation of a Dynamic module, included by OpsDynamic once a vector
-- kind and a size with ARR the module of the kind, OPS its list on a view in a
-- form, ROWS the shape's rows, SIZE the size's other values, IARR the kind's
-- internal module, CONV the module of the kind convert converts to, BOXED or
-- STORABLE defined at those kinds, CR and CS the kind's Ranked and Shaped
-- modules at the boxed and Storable kinds, and SHD and FLATD the Shaped shapes
-- of the view and of its elements in a row.  The call of convertE into CR is at
-- a rank one past the view's, so that it fails.  After an operation's call come
-- its calls on other inputs, each named for the operation and the input; at
-- ROWS 0 only the calls an empty array takes.
OPS :: Form -> View -> [Call]
OPS form view =
  [ callOnce "size" (\ a -> ARR.size a) t
  , callOnce "shapeL" (\ a -> ARR.shapeL a) t
  , callOnce "rank" (\ a -> ARR.rank a) t
  , call "toList" (\ a -> sum (ARR.toList a)) t
  , callOnce "fromList" (\ xs -> ARR.fromList [ROWS, cols] xs)
                        (take (ROWS * cols) elemsFrom)
  , callOnce "fromList.map" (\ xs -> ARR.fromList [ROWS, cols] (map (+ 1) xs))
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
         (\ (IARR.A (DG.A sh u)) -> I.toUnorderedVectorT sh u) t
#if ROWS > 0
  , callOnce "toUnorderedVectorT.short"
         (\ (IARR.A (DG.A sh u)) -> I.toUnorderedVectorT sh u) t2
#endif
  , call "toUnorderedVectorListT"
         (\ (IARR.A (DG.A sh u)) -> I.toUnorderedVectorListT sh u) t
  , callOnce "fromVector" (\ v -> ARR.fromVector [ROWS, cols] v)
                          (ARR.toVector d)
  , call "normalize" (\ a -> ARR.normalize a) t
  , call "force" (\ a -> ARR.force a) t
  , call "force.rank5" (\ a -> ARR.force a) tx
  , call "force.narrow" (\ a -> ARR.force a) tnr
#if ROWS > 0
  , call "force.window" (\ a -> ARR.force (ARR.window [2, 2] a)) t
#endif
  , callOnce "scalar" (\ x -> ARR.scalar x) x0
  , callOnce "unScalar" (\ a -> ARR.unScalar a) (ARR.scalar x0)
  , callOnce "constant" (\ x -> ARR.constant [ROWS, cols] x) x0
  , call "reshape" (\ a -> ARR.reshape [ROWS * cols] a) t
#if ROWS > 0
  , callOnce "reshape.scalar" (\ a -> ARR.reshape [] a) t11
  , call "stretch" (\ a -> ARR.stretch [ROWS, cols] a) r1
  , call "stretchOuter" (\ a -> ARR.stretchOuter ROWS a) r1
#endif
  , call "transpose" (\ a -> ARR.transpose [1, 0] a) t
#if ROWS > 0
  , call "index" (\ a -> ARR.index a irow) t
#endif
  -- Every element read through two indexes, the row index i varying
  -- fastest so that each element takes its own row: with j fastest, one
  -- row served a whole row of elements.
  , call "indexIndex"
         (\ a -> sum [ ARR.unScalar (ARR.index (ARR.index a i) j)
                     | j <- [0 .. cols - 1], i <- [0 .. ROWS - 1] ]) t
  , call "pad" (\ a -> ARR.pad [(0, 1), (1, 1)] 0 a) t
  , callOnce "pad.none" (\ a -> ARR.pad [(0, 0), (0, 0)] 0 a) t
  , call "pad.outer" (\ a -> ARR.pad [(1, 1)] 0 a) t
#if ROWS > 0
  , callOnce "pad.outer.double" (\ a -> ARR.pad [(1, 1)] 0 a) db
#endif
  , call "pad.rank3" (\ a -> ARR.pad [(0, 0), (1, 1), (1, 1)] 0 a) t31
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
  , call "concatOuter" (\ (a, b) -> ARR.concatOuter [a, b]) (t, tn)
  , callOnce "concatOuter.one" (\ a -> ARR.concatOuter [a]) t
#if ROWS > 0
  , call "concatOuter.map"
         (\ a -> ARR.concatOuter
                   (map (\ i -> ARR.slice [(i, 1)] a) [0 .. ROWS - 1]))
         t
  , call "ravel" (\ a -> ARR.ravel a) (ARR.unravel t)
  , call "ravel.one" (\ a -> ARR.ravel a) (ARR.unravel t1)
  , callOnce "ravel.rev" (\ a -> ARR.ravel a) (B.rev [0] (ARR.unravel t))
#endif
  , call "unravel" (\ a -> ARR.unravel a) t
#if ROWS > 0
  , call "unravel.one" (\ a -> ARR.unravel a) t1
  , call "window" (\ a -> ARR.window [2, 2] a) t
#endif
  , call "window.zero" (\ a -> ARR.window [0] a) t
  , call "stride" (\ a -> ARR.stride [2, 2] a) t
  , call "stride.outer" (\ a -> ARR.stride [2] a) t
  , call "rotate" (\ a -> ARR.rotate 0 2 a) t
  , callOnce "rotate.one" (\ a -> ARR.rotate 1 1 a) t
  , call "rotate.inner" (\ a -> ARR.rotate 1 2 a) t
#if ROWS > 0
  , call "slice" (\ a -> ARR.slice [(1, sliceRows), (1, cols - 1)] a) t
  -- ravel, rerank and rerank2 fail on an empty outer dimension, so the empty
  -- size has none of their rows.
  , call "rerank" (\ a -> ARR.rerank 1 (\ r -> ARR.scalar (ARR.sumA r)) a) t
  , call "rerank.one"
         (\ a -> ARR.rerank 1 (\ r -> ARR.scalar (ARR.sumA r)) a) t1
  , call "rerank2"
         (\ (a, b) -> ARR.rerank2 1 (\ x y -> ARR.zipWithA (+) x y) a b) (t, tn)
  , call "rerank2.one"
         (\ a -> ARR.rerank2 1 (\ x y -> ARR.zipWithA (+) x y) a a) t1
#endif
  , call "rev" (\ a -> ARR.rev [0, 1] a) t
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
  , call "broadcast" (\ a -> ARR.broadcast [1, 2, 3] [2, 2, ROWS, cols, 2] a) t3
#if ROWS > 0
  , call "update" (\ a -> ARR.update a [(ielem, 9)]) t
#endif
  , callOnce "update.none" (\ a -> ARR.update a []) t
  -- A pair per perPair elements built in each call, the list depending on its
  -- array so that it is not floated out of the loop.
  , call "update2000"
         (\ a -> ARR.update a [ ([i `quot` cols, i `rem` cols], fromIntegral i)
                              | i <- [0 .. ARR.size a `quot` perPair - 1] ]) t
  , callOnce "generate"
             (\ k -> ARR.generate [ROWS, cols]
                       (\ ix -> fromIntegral (sum ix + k) :: Double))
             0
  , callOnce "generate.scalar"
             (\ k -> ARR.generate []
                       (\ ix -> fromIntegral (sum ix + k) :: Double))
             0
  , callOnce "iterateN" (\ x -> ARR.iterateN (ROWS * cols) (+ 1) x) x0
  , callOnce "iota" (\ k -> ARR.iota k :: ARR.Array Double) (ROWS * cols)
#ifdef STORABLE
  , call "bitcast" (\ a -> ARR.bitcast a :: ARR.Array Int64) t
#endif
  , call "convert" (\ a -> convert a :: CONV.Array Double) t
  , call "convertE" (\ a -> convertE a :: Either String (CONV.Array Double)) t
  , call "convert.rank5" (\ a -> convert a :: CONV.Array Double) tx
  , call "convert.column" (\ a -> convert a :: CONV.Array Double) tc
#if defined(BOXED) || defined(STORABLE)
  , callOnce "convert.ranked" (\ a -> convert a :: CR.Array 2 Double) t
  , callOnce "convertE.ranked"
             (\ a -> convertE a :: Either String (CR.Array 3 Double)) t
  , callOnce "convert.shaped" (\ a -> convert a :: CS.Array SHD Double) t
  , callOnce "convertE.shaped"
             (\ a -> convertE a :: Either String (CS.Array FLATD Double)) t
#endif
#ifdef BOXED
  , call "convert.unboxed" (\ a -> convert a :: U.Array Double) t
  , call "convertE.unboxed"
         (\ a -> convertE a :: Either String (U.Array Double)) t
#endif
  , callOnce "convert.g" (\ a -> convert a `asTypeOf` IARR.unA a) t
  , callOnce "convertE.g" (\ a -> convertE a `asTypeOf` Right (IARR.unA a)) t
  , call "==" (\ (a, b) -> (a == b, b == a)) (t, tn)
  , call "==.g" (\ (a, b) -> (a == b, b == a)) (IARR.unA t, IARR.unA tn)
#if ROWS > 0
  , callOnce "==.shapes" (\ (a, b) -> (a == b, IARR.unA a == IARR.unA b))
                         (t, t1)
  , call "==.rank1" (\ (a, b) -> a == b) (row, rown)
#endif
  , call "==.rank3" (\ (a, b) -> a == b) (t3, t3n)
  , call "==.rank3.rev" (\ (a, b) -> a == b)
                        (ARR.rev [2] t3, ARR.rev [2] t3n)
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
#endif
  ]
 where
  Size {..} = SIZE
  x0 = 1.5 :: Double
  d = ARR.fromList [cols, ROWS] (take (ROWS * cols) elemsFrom)
  t = formed (viewOf elemsFrom)
  -- The view in the vector's order; an array of one element at stride 0
  -- throughout; the view under a dimension of two elements at stride 0, and
  -- among five dimensions, the outermost of one element and two between its
  -- own two, of two elements at stride 0 and of one, each beside its order's
  -- so; the view under a dimension of one element; the view less its last
  -- column, its rows of the other parity; and the view's first column, its
  -- inner dimension of one element.
  tn = ARR.normalize t
  c = ARR.constant [ROWS, cols] x0
  t3 = ARR.broadcast [1, 2] [2, ROWS, cols] t
  t3n = ARR.broadcast [1, 2] [2, ROWS, cols] tn
  tx = ARR.broadcast [1, 4] [1, ROWS, 2, 1, cols] t
  txn = ARR.broadcast [1, 4] [1, ROWS, 2, 1, cols] tn
  t31 = ARR.broadcast [1, 2] [1, ROWS, cols] t
  tnr = ARR.slice [(0, ROWS), (0, cols - 1)] t
  tc = ARR.slice [(0, ROWS), (0, 1)] t
#if ROWS > 0
  -- The view's first two rows, which lie in its vector as runs of two elements,
  -- a row's length of them, on the one view their calls run on, and those rows
  -- as columns, so that each run is a row; the first two rows of the view of
  -- elements all alike; the first and the third of the view's rows as columns,
  -- so that a row's two elements lie two apart; and, of the view transposed,
  -- rows cut out of wider ones at elements of one byte, at elements of two, at
  -- Bools and at Bools all alike.
  t2 = ARR.slice [(0, 2)] t
  t2t = ARR.transpose [1, 0] t2
  s2 = ARR.slice [(0, 2)] same
  ta = ARR.stride [1, 2] (ARR.slice [(0, cols), (0, 3)]
                                    (ARR.transpose [1, 0] t))
  es = ARR.toList (ARR.transpose [1, 0] t)
  w8 = ARR.slice [(0, cols), (0, runW)]
         (ARR.fromList [cols, ROWS] (whole es)) :: ARR.Array Word8
  i16 = ARR.slice [(0, cols), (0, runW)]
         (ARR.fromList [cols, ROWS] (whole es)) :: ARR.Array Int16
  bo = ARR.slice [(0, cols), (0, runB)]
         (ARR.fromList [cols, ROWS] (map (> 0.5) es)) :: ARR.Array Bool
  fls = ARR.slice [(0, cols), (0, runW)]
         (ARR.fromList [cols, ROWS] (map (> 2) es)) :: ARR.Array Bool
  -- The view's first two rows as columns in windows of two, three axes whose
  -- rows are the runs of two elements; and, of the view transposed, rows cut
  -- out of wider ones at Int16s all alike, at Doubles, at the length of the
  -- Bools that differ, and, shorter, at Complex Doubles.
  t2w = ARR.window [2] t2t
  i16a = ARR.slice [(0, cols), (0, runW)]
         (ARR.fromList [cols, ROWS] (map (const 7) es)) :: ARR.Array Int16
  db = ARR.slice [(0, cols), (0, runB)]
         (ARR.fromList [cols, ROWS] es) :: ARR.Array Double
  cx = ARR.slice [(0, cols), (0, runZ)]
         (ARR.fromList [cols, ROWS] (map (:+ 1) es))
           :: ARR.Array (Complex Double)
  -- The view's first row alone, its first element alone, the view with an
  -- element changed, an array of no rows to append the view to, the first rows
  -- of the view and of its order's, and the view's first row reshaped to the
  -- view's rank.
  t1 = ARR.slice [(0, 1)] t
  t11 = ARR.slice [(0, 1), (0, 1)] t
  tu = ARR.update t [(ielem, 9)]
  e = ARR.fromList [0, cols] []
  row = ARR.index t 0
  rown = ARR.index tn 0
  r1 = ARR.reshape [1, cols] row
  -- Windows of windows: seven dimensions at stride 1, their lengths in two
  -- tiers, up to 5 and from 32.
  tw = ARR.window [2] (ARR.window [3] (ARR.window [4]
         (ARR.window [tw4] (ARR.window [tw5] (ARR.window [tw6]
           (ARR.fromList [twn] (take twn elemsFrom)))))))
#endif
  same = formed (viewOf (repeat x0))
  -- The normalized copy built from the view as a list, not by normalize, so
  -- that the test of the rows checks normalize against another route.
  formed a = case form of
    Viewed -> a
    Normalized -> ARR.fromList (ARR.shapeL a) (ARR.toList a)
  viewOf xs = case view of
    Dense -> ARR.fromList [ROWS, cols] (take (ROWS * cols) xs)
    Strided -> ARR.transpose [1, 0]
                    (ARR.fromList [cols, ROWS] (take (ROWS * cols) xs))
    Runs -> ARR.slice [(0, ROWS), (1, cols)]
                (ARR.fromList [ROWS, cols + 2] (take (ROWS * (cols + 2)) xs))
    Scaled -> ARR.stride [1, 2]
                 (ARR.fromList [ROWS, 2 * cols] (take (ROWS * 2 * cols) xs))
    Bcastmid -> ARR.stretch [ROWS, cols]
                   (ARR.fromList [1, cols] (take cols xs))
    Flip -> ARR.rev [1] (ARR.fromList [ROWS, cols] (take (ROWS * cols) xs))
    Window -> ARR.window [cols]
                     (ARR.fromList [ROWS + cols - 1]
                                   (take (ROWS + cols - 1) xs))
    Bcast -> ARR.stretch [ROWS, cols]
                (ARR.fromList [ROWS, 1] (take ROWS xs))
    Scalar -> ARR.constant [ROWS, cols] (sum (take 1 xs))
