## Changes

#### 0.1.0.0

- Initial version

#### 0.1.0.1

- Relax base library constraints

#### 0.1.1.0

- Remove toArrayG function and add some documentation

#### 0.1.8.0

- Various bugfixes, speedups and the new internal operations toVectorListT and toUnorderedVectorListT

#### 0.2.0.0

- These changes break the API:
  - A Shape constraint is added to the NFData instance of Shaped arrays, to the Convert instances that change the kind of vector of a Shaped array and to the result of Shaped window
  - A KnownNat constraint is added to the extent that ShapedG's stretchOuter stretches to
  - The constraint 1 <= p is added to Ranked rotate
  - The shape or rank comes before the vector and element types among the type variables of the Ranked and Shaped operations, as issue 11 (https://github.com/augustss/orthotope/issues/11) asked
  - Among the type variables, the output rank comes first in RankedG, RankedS and RankedU reshape and in every Ranked window, the functor of the boxed traverseA comes after the element types, and the vector type of RankedG rerank2 comes before the element types
  - In RankedU and ShapedU, ravel takes and unravel returns a boxed outer array
  - In Data.Array.Internal, isCanonicalT and revDropWhile are removed, equalT takes a second shape, padT returns the padded array alone, and its argument where it pads nothing, convertT takes a second function, and toVectorListT and toUnorderedVectorListT return no vector for an empty array
  - The Vector class, in Data.Array.Internal, has the new methods vEmpty and vForce, and its list instance keeps the class's contracts in vFromListN, vSlice and vUpdate
- Stricter checks:
  - Arguments are checked more strictly: the failures are documented, the errors are uniformly worded and name the operation and the shapes rejected, and the operations that check have HasCallStack
  - fromList fails on an infinite list, where it did not return
  - rev fails on a dimension given twice, where it reversed the dimension once
  - The Shape class rejects a shape with an extent or a size past maxBound, the Shaped operations fail on such a shape and on any type-level number past maxBound, and the Ranked operations fail on a rank past maxBound; such numbers were taken modulo 2^64
  - convertE returns a Left on conversion to a Shaped array of a shape the Shape class rejects or to a rank past maxBound
- Other changes of behaviour:
  - iota converts each index to the element type, where it counted in that type; so a Word8 iota past 255 has as many elements as its shape, the values wrapped, and a Float iota past 2^24 has the nearest value to each index; it also stores each element evaluated
  - mapA applies its function only to the elements of the array, where it mapped the whole vector whenever the vector was no longer than the array; so it is faster in some cases and slower in others
  - rnf of an array of the boxed modules Dynamic, Ranked and Shaped forces only the elements of the view
  - convert converts only the elements of the view
  - permute, of Data.Array.Internal, is strict in the spine of its result and in every element it selects, where it was map (xs !!)
  - The Arbitrary instances of the Dynamic and Ranked arrays also generate extents of 0, and so empty arrays
  - allSameA of a broadcast NaN is False, and of a boxed broadcast of an undefined element it fails, as allSame of its list does
  - allSameA compares the elements of a transposed dense array in the order of their vector, so on a boxed array with an undefined element it can disagree with allSame of its list
  - Where two views of the same strides access every element of one part of their vectors, == compares the two parts in the order of the vectors, so on an undefined element it can throw where compare returns, and return False where compare and the == of 0.1.8.0 throw
  - pad, append, update, concatOuter, ravel, rerank, rerank2 and rotate return, in some cases, their argument, a view of it or a view of their function's result, uncopied
- Additions:
  - force, which copies an array out of the vectors it shares
  - Operations and exported names that some array modules had and their siblings lacked are added to those siblings, except the generic modules' VecElem, the Storable and Unboxed modules' Unbox, and the Storable modules' Storable and bitcast
  - Conversions from RankedS to DynamicS and from ShapedS to RankedS
  - The Shape methods natsP and validP, the functions natT and listP, and the function validShape, which returns whether a shape passes the Shape class's check
  - A default for vFromListN, and the Vector method vFromListExactN, with a default
  - Helper operations added and exposed in Data.Array.Internal
- Many bugfixes, some speedups, and fewer constraints on some operations and instances
