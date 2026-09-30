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

-- Helpers of the test modules.
module Views(testPropertyN, assertThrowsIn, genShape) where

import Control.DeepSeq (NFData, deepseq)
import Control.Exception (ErrorCall (..), catch, evaluate)
import Test.Framework (Test, TestOptions' (..), plusTestOptions)
import Test.Framework.Providers.QuickCheck2 (testProperty)
import Test.HUnit (Assertion, assertEqual, assertFailure)
import Test.QuickCheck (Gen, Testable, choose, vectorOf)

-- A property checked on a thousand cases rather than the default hundred.
-- The count is fixed here, so --maximum-generated-tests does not raise it.
testPropertyN :: Testable p => String -> p -> Test
testPropertyN name =
  plusTestOptions mempty { topt_maximum_generated_tests = Just 1000 }
    . testProperty name

-- Evaluating the value to WHNF fails with an error whose part before its first
-- colon is the name, the assertion labelled s; the whole message is evaluated,
-- so that one failing in its text fails the assertion.
assertWhnfThrowsIn :: String -> String -> a -> Assertion
assertWhnfThrowsIn s f a = catch (evaluate a >> assertFailure s)
                                 (\ (ErrorCall e) ->
                                   length e `seq` assertEqual s f (nameIn e))

-- Forcing the value to normal form fails as in assertWhnfThrowsIn.
assertThrowsIn :: (NFData a) => String -> String -> a -> Assertion
assertThrowsIn s f a = assertWhnfThrowsIn s f (a `deepseq` a)

-- The part of an error message before its first colon: the name of the
-- function that failed.
nameIn :: String -> String
nameIn = takeWhile (/= ':')

genShape :: Int -> Gen [Int]
genShape r = do
  r' <- choose (0, r)
  vectorOf r' (choose (0, 4))
