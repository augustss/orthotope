# Orthotope

## Disclaimer

This is not an officially supported Google product.

## Summary

This is a library for multi-dimensional arrays inspired by APL.

### See also
The orthotope-hmatrix repo contains some more functionality.

## Multi-dimensional arrays

Each array has a number of elements of the same type, and a *shape*. The shape
can be described by a list of integers that gives the size for each of the
dimensions. E.g. the array shape `[2,3]` is a 2x3 matrix (2 rows, 3
columns), and the shape `[]` is a single value (a scalar).
The number of dimensions is called the *rank* of the array.

The shape may or may not be part of the type, depending on which variant
of the API you use.

## API variants

The API comes in many variants, depending on how strongly typed it is and what
the underlying storage is.

### Types

*   `Dynamic`, the shape is not part of the type, but is checked at runtime.
    E.g., `Array Float` is an array of `Float` which can have any shape.

*   `Ranked`, the rank of the array is part of the type, but the actual sizes of
    the dimensions are checked at runtime. E.g., `Array 2 Float` is the type of
    2-dimensional arrays (i.e., matrices) of `Float`.

*   `Shaped`, the shape of the array is part of the type and is checked
    statically. E.g., `Array [2,3] Float` is the type of 2x3 arrays of `Float`.

Converting between these types is cheap since they all share the same underlying
representation.

### Storage

Each of the type variants has several storage variants, indicated by a suffix of
the module names.

*   `G` The generic array type where you can provide your own storage.

*   `S` Uses `Data.Vector.Storable` for storage.

*   `U` Uses `Data.Vector.Unboxed` for storage.

*   ` ` (empty suffix) Uses `Data.Vector` for storage.

Conversion between different storage types requires copying the data, so it is
not a cheap operation.

## API

The library API is mostly structural operations, i.e., operations that
treat the elements in a uniform way.  For more algorithmic operations,
e.g., matrix multiplication, we suggest using a different library,
like `hmatrix`.

### Errors

An operation of the array modules either returns its result or fails
with an error naming an operation whose documented check failed: the operation
itself, as in `reshape: size mismatch ([2,3],[5])`, even where a helper makes
the check for it, or an operation it called, and never a helper the modules do
not export. Such a failure breaks no contract: the error is the operation's
result, and its documentation says when it occurs, with "Fails if"
or with "must". The error's call stack reaches the line that called
the operation where the error names it, or names the operation of the same name
in another module that it wraps; where the error names an operation it called,
the stack may stop at a line inside the operation. Some failures hold throughout
and go unsaid: a shape with a negative extent or with more elements
than an `Int` counts, extents or paddings summing past `maxBound`, and,
in the `Ranked` modules, a rank other than the one the types give.
In the `Shaped` modules a shape also fails if any inner part of it,
the dimensions from some one inward, has more elements than an `Int` counts,
though an outer extent of 0 leaves the shape none: the type
`'[0, 4611686018427387904, 4]` fails for its rows
of `'[4611686018427387904, 4]`, where `Dynamic` accepts the shape
`[0, 4611686018427387904, 4]`. The `Shaped` modules check most arguments
in their types instead. A number past `maxBound` in a `Shaped` or `Ranked` type
fails where it is read. Unless the operation checks it itself, such a shape
or number fails in the `Shape` class or a function beside it, with an error
that names `Shape` rather than the operation and, for a shape, a call stack
that stops in `Shape`. An operation makes these checks before it returns,
so no array an operation returns has a shape that fails.

The functions of `Data.Array.Internal` have contracts, which the operations
establish before calling them. A call that breaks one is a bug, in orthotope
or in code calling that module directly; where it is caught, the error names
the function whose contract it is and says `violated contract`.

### Evaluation

A view, such as `index`, `slice` or `transpose` makes, shares its argument's
vector, and so can `toVector` and `normalize` where the elements fill one part
of the vector in order, and an operation that returns its argument or a part
of it, such as `pad` with no padding or `concatOuter` of one array. Such
an array keeps the vector it shares alive, the elements outside it included,
unevaluated as they are and with whatever they reference: `force` copies
the array's own elements into a vector of their own, and in the boxed modules
`rnf` evaluates only those.

### Examples using `Dynamic`

Some preliminaries:

```
> import Data.Array.Dynamic
> import Text.PrettyPrint.HughesPJClass
> pp = putStrLn . prettyShow
```

An easy way to create an array from a list is to use `fromList`;
the first argument is the shape of the array.

```
> m = fromList [2,3] [1..6]
> m
fromList [2,3] [1,2,3,4,5,6]
> shapeL m
[2,3]
> rank m
2
> size m
6
```

Arrays can be pretty printed.  They are shown in the APL way: The innermost
dimension on a line, the next dimension vertically, the next dimension
vertically with an empty line in between, and so on.  Normally a box is drawn
around the array; `pPrintPrec` at a level below `prettyNormal` draws none.

```
> pp m
┌─────┐
│1 2 3│
│4 5 6│
└─────┘
```

We can have an arbitrary number of dimensions.

```
> s = fromList [] [42]
> v = fromList [3] [7,8,9]
> a = fromList [2,3,4] [1..24]
> pp s
┌──┐
│42│
└──┘
> pp v
┌─────┐
│7 8 9│
└─────┘
> pp a
┌───────────┐
│ 1  2  3  4│
│ 5  6  7  8│
│ 9 10 11 12│
│           │
│13 14 15 16│
│17 18 19 20│
│21 22 23 24│
└───────────┘
```

Indexing into an array removes the outermost dimension of it by selecting a subarray with the given index.

```
> pp $ index v 1
┌─┐
│8│
└─┘
> shapeL $ index v 1
[]
> pp $ index a 1
┌───────────┐
│13 14 15 16│
│17 18 19 20│
│21 22 23 24│
└───────────┘
> pp $ a `index` 1 `index` 2 `index` 0
┌──┐
│21│
└──┘
```

The `scalar` and `unScalar` functions can be used to convert an element to/from an array.
```
> :type scalar 42
scalar 42 :: Num a => Array a
> :type index v 1
index v 1 :: Num a => Array a
> :type unScalar (index v 1)
unScalar (index v 1) :: Num a => a
```

The `constant` function makes an array with all identical elements.

```
> pp $ constant [2,3] 8
┌─────┐
│8 8 8│
│8 8 8│
└─────┘
```

Arrays are also instances of `Functor`, `Foldable`, and `Traversable`.

```
> pp $ fmap succ v
┌────────┐
│ 8  9 10│
└────────┘
> foldr (+) 0 a
300
```

The `transpose` operation can be used to rearrange the dimensions of an array.
The first argument describes how to transpose.

```
> shapeL a
[2,3,4]
> shapeL (transpose [1,0,2] a)
[3,2,4]
> pp $ transpose [1,0,2] a
┌───────────┐
│ 1  2  3  4│
│13 14 15 16│
│           │
│ 5  6  7  8│
│17 18 19 20│
│           │
│ 9 10 11 12│
│21 22 23 24│
└───────────┘
```

The `reshape` operation keeps the elements of an array,
but changes its shape.

```
> pp $ reshape [3,8] a
┌───────────────────────┐
│ 1  2  3  4  5  6  7  8│
│ 9 10 11 12 13 14 15 16│
│17 18 19 20 21 22 23 24│
└───────────────────────┘
```

An array can be turned into an array of arrays, where the outermost
array will have rank 1.
```
> pp $ unravel a
┌───────────────────────────┐
│┌───────────┐ ┌───────────┐│
││ 1  2  3  4│ │13 14 15 16││
││ 5  6  7  8│ │17 18 19 20││
││ 9 10 11 12│ │21 22 23 24││
│└───────────┘ └───────────┘│
└───────────────────────────┘
```

The `foldr` operation reduces an array to something of the element type.
Using `reduce` you will instead get an array result.
```
> pp $ reduce (+) 0 a
┌───┐
│300│
└───┘
```

Note how this operated on the entire array.  Using `rerank` it is possible
to use a function "deeper down".
```
> pp $ rerank 1 (reduce (+) 0) a
┌───────┐
│ 78 222│
└───────┘
> pp $ rerank 2 (reduce (+) 0) a
┌────────┐
│10 26 42│
│58 74 90│
└────────┘
> pp $ rerank 3 (reduce (+) 0) a
┌───────────┐
│ 1  2  3  4│
│ 5  6  7  8│
│ 9 10 11 12│
│           │
│13 14 15 16│
│17 18 19 20│
│21 22 23 24│
└───────────┘
```

To reduce along some dimension(s) that are not the innermost we can make them innermost by transposition.
So to sum the columns:
```
> pp $ rerank 2 (reduce (+) 0) $ transpose [0,2,1] a
┌───────────┐
│15 18 21 24│
│51 54 57 60│
└───────────┘
```


### Similar examples using `Shaped`

```
> import Data.Array.Shaped
> :set -XDataKinds
> :set -XTypeApplications
```

The shape is now given by the type.

```
> m :: Array [2,3] Integer; m = fromList [1..6]
> m
fromList @[2,3] [1,2,3,4,5,6]
> shapeL m
[2,3]
> rank m
2
> size m
6
```

The type information can be given in different ways.

```
> s :: Array '[] Integer; s = fromList [42]
> v = fromList [7,8,9] :: Array '[3] Integer
> m = fromList @[2,3,4] [1..24]
```

There are also numeric instances for shaped arrays.
They allow pointwise arithmetic on arrays with the same shape.
Numeric constants are automatically of the right shape.

```
> import Data.Array.Shaped.Instances
> pp $ v * 2
┌────────┐
│14 16 18│
└────────┘
> pp $ m + m
┌───────────┐
│ 2  4  6  8│
│10 12 14 16│
│18 20 22 24│
│           │
│26 28 30 32│
│34 36 38 40│
│42 44 46 48│
└───────────┘
```

Value arguments for `Dynamic` arrays sometimes turn into type arguments
for shaped arrays.

```
> pp $ reshape @[3,8] m
┌───────────────────────┐
│ 1  2  3  4  5  6  7  8│
│ 9 10 11 12 13 14 15 16│
│17 18 19 20 21 22 23 24│
└───────────────────────┘
```

## Tests and benchmark

`cabal test` runs the test suite, whose top-level groups are `Dynamic`,
`DynamicS`, `DynamicU`, `DynamicG`, the same four of `Ranked` and of `Shaped`,
`TypeApp`, `BenchViews` and `BenchRows`. The option `-t` selects the tests whose
name, or that of a group they are in, contains the text given: `-t Ranked`
selects `RankedS`, `RankedU` and `RankedG` too, the rows of `BenchRows` named
for them and the cases of `BenchViews` named for `Ranked`, in its groups
`specialisation` and `walks`. `-l` lists the tests.

```
cabal test --test-options='-t BenchViews'
```

`cabal bench` runs the benchmark `specialisation`, which prints the time and
the bytes allocated of each operation of the array modules, at each vector
kind, size and view, the calls written as a client writes them. It is for
checking what a change of the library costs a client: its bytes compare
exactly between two builds, its times do not. Arguments select rows by name,
and a run without them takes long.

```
cabal bench specialisation --benchmark-options='/small/'
```

Its options, among them instruction counts of its cells and comparisons
of two builds, are described with recipes in the header comment of
`bench/Specialisation.hs`, and `--help` lists them.
